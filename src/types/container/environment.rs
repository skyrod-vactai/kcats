//! Functionality of a kcats execution environment.
use super::{associative as assoc, dictionary as dict};
use crate::axiom;
use crate::list;
use crate::serialize;
use crate::traits::*;
use crate::types::container::dictionary::Dict;
use crate::types::container::program::Program;
use crate::types::container::{self as coll};
use crate::types::*;

use once_cell::sync::Lazy;
use std::convert::Infallible;

/// A struct to hold the state of an executing kcats program. The
/// `stack` is the data being manipulated, the `program` is program
/// remaining to be executed, and the `dictionary` is the set of
/// functions available to the program.
#[derive(Clone, PartialEq)]
pub struct Environment {
    pub stack: coll::stack::Stack,
    pub program: Program,
    pub dictionary: dict::Dictionary,
}

impl Environment {
    pub fn empty() -> Self {
        Environment {
            dictionary: dict::Dictionary {
                words: Default::default(),
                modules: Default::default(),
                lingo: dict::Words::fresh(),
                type_oracle: None,
                resolved_for: None,
            },
            stack: Default::default(),
            program: Default::default(),
        }
    }

    /// Push the [Item] onto the top of the stack.
    pub fn push<T: Fit<Item>>(&mut self, i: T) {
        self.stack.push_front(i.fit());
    }

    pub fn push_err(&mut self, mut err: Error) {
        let trace = self.program.stacktrace();
        err.add_trace(trace);
        self.stack.push_front(err.fit());
    }

    /// Pop the top [Item] from the stack, panicking if the stack is
    /// empty.
    pub fn pop(&mut self) -> Item {
        self.stack.pop_front().unwrap()
    }

    /// Returns a reference to the top stack [Item], or [None] if it's
    /// empty.
    pub fn tos(&self) -> Option<&Item> {
        self.stack.front()
    }

    /// Returns the length of this struct (as an associative
    /// structure), which is constant.
    pub fn len(&self) -> usize {
        3 // 3 fields
    }

    pub fn is_empty(&self) -> bool {
        false
    }

    /// Treats the [Environment] as an associative structure,
    /// returning one of its fields, or [None].
    pub fn get(&self, key: &assoc::KeyItem) -> Option<Item> {
        match key {
            assoc::KeyItem::Word(w) => match w.data.as_str() {
                "stack" => Some(self.stack.to_list().fit()),
                "program" => Some(self.program.clone().fit()),
                "dictionary" => Some(self.dictionary.clone().fit()),
                _ => None,
            },
            _ => None,
        }
    }

    /// Returns true if the [Environment] contains the given key,
    /// which is only true for its fixed fields.
    pub fn contains_key(&self, key: &assoc::KeyItem) -> bool {
        Word::try_derive(key.clone())
            .is_ok_and(|ref w| matches!(w.fit(), "stack" | "program" | "dictionary"))
    }

    /// Loads the core modules as part of preparing a standard
    /// environment.
    fn load_core_modules(&mut self) -> Result<(), Error> {
        // Assuming /project/core/ is in your project's root directory and part of the source
        let files: Vec<&[u8]> = vec![
            include_bytes!("../../kcats/core/stack-builtins.kcats"),
            include_bytes!("../../kcats/core/motion-builtins.kcats"),
            include_bytes!("../../kcats/core/compare-builtins.kcats"),
            include_bytes!("../../kcats/core/math-builtins.kcats"),
            include_bytes!("../../kcats/core/boolean-builtins.kcats"),
            include_bytes!("../../kcats/core/serialize-builtins.kcats"),
            include_bytes!("../../kcats/core/encode-builtins.kcats"),
            include_bytes!("../../kcats/core/strings-builtins.kcats"),
            include_bytes!("../../kcats/core/errors-builtins.kcats"),
            include_bytes!("../../kcats/core/pipes-builtins.kcats"),
            include_bytes!("../../kcats/core/collections-builtins.kcats"),
            include_bytes!("../../kcats/core/execute-builtins.kcats"),
            include_bytes!("../../kcats/core/dictionary-builtins.kcats"),
            include_bytes!("../../kcats/core/associations-builtins.kcats"),
            include_bytes!("../../kcats/core/environment-builtins.kcats"),
            include_bytes!("../../kcats/core/sets-builtins.kcats"),
            include_bytes!("../../kcats/stdlib/stack.kcats"),
            include_bytes!("../../kcats/stdlib/motion.kcats"),
            include_bytes!("../../kcats/stdlib/execute.kcats"),
            include_bytes!("../../kcats/stdlib/math.kcats"),
            include_bytes!("../../kcats/stdlib/encode.kcats"),
            include_bytes!("../../kcats/stdlib/compare.kcats"),
            include_bytes!("../../kcats/stdlib/collections.kcats"),
            include_bytes!("../../kcats/stdlib/associations.kcats"),
            include_bytes!("../../kcats/stdlib/dictionary.kcats"),
            include_bytes!("../../kcats/stdlib/environment.kcats"),
        ];

        for &file_contents in &files {
            let module =
                edn_format::canonicalize(String::from_utf8_lossy(file_contents).into_owned())?;
            match self.dictionary.words.insert_core_module(module.clone()) {
                Ok(namespace) => {
                    self.dictionary.modules.push(namespace);
                }
                Err(mut e) => {
                    e.push(fit!("content"), module.fit());
                    return Err(e);
                }
            }
        }
        Ok(())
    }

    /// Returns an error if the stack isn't at least `min_depth` deep.
    fn check_stack_depth(&self, min_depth: usize) -> Result<(), Error> {
        //println!("Checking stack has at least {} items", min_depth);
        if self.stack.len() < min_depth {
            Err(Error::stack_underflow())
        } else {
            Ok(())
        }
    }

    /// Returns an error if the stack doesn't match the given input
    /// spec. Gives helpful feedback where possible
    pub fn check_input_spec(&self, specs: &dict::StackSpec) -> Result<(), Error> {
        self.check_input_spec_in_ns(specs, &dict::Namespace::default())
    }

    /// Returns an error if the stack doesn't match `specs` when evaluated in module `def_module_ns`,
    /// delegating non-core type words to `self.dictionary.type_oracle` if attached.
    pub fn check_input_spec_in_ns(
        &self,
        specs: &dict::StackSpec,
        def_module_ns: &dict::Namespace,
    ) -> Result<(), Error> {
        self.check_stack_depth(specs.len())?;

        // Fast path: check lazily without allocating
        let all_ok = specs.iter().enumerate().all(|(i, spec)| {
            let item = self.stack.get(i).unwrap();
            spec.allowed_types()
                .iter()
                .any(|t| check_type_with_dict(item, t, &self.dictionary, def_module_ns))
        });

        if all_ok {
            Ok(())
        } else {
            // Slow path: construct error
            let actual: Vec<Item> = specs
                .iter()
                .enumerate()
                .map(|(i, spec)| {
                    let item = self.stack.get(i).unwrap();
                    let pass = spec
                        .allowed_types()
                        .iter()
                        .any(|t| check_type_with_dict(item, t, &self.dictionary, def_module_ns));
                    Item::derive(list!(spec.clone(), list!(pass, item.clone())))
                })
                .collect();

            Err(Error::expected(fit!("match-input-spec?"), actual))
        }
    }

    pub fn is_finished(&self) -> bool {
        self.program.is_empty()
    }

    /// A reducing function that loads modules one at a time. Takes an
    /// existing env, loads the given module and returns the new env with
    /// the modified dictionary that the module built.
    pub fn load_module(mut self, module: Item, is_using: bool) -> Environment {
        //println!("Loading module {:?}", module);
        //println!("Cache: {:?}", env.dictionary.lingo);
        self.push(module.clone());
        self.push(is_using);
        //println!("Loading module (should be empty?): {:?}", self.program);
        self.program
            .prepend(list!("dictionary", "⚓", "pair", "🎁", "using"));
        self = futures::executor::block_on(async move { axiom::eval(self).await });
        let item = self.pop();
        let mut dict: dict::Dictionary = match item.clone().try_fit() {
            Ok(d) => d,
            Err(_) => {
                panic!("Failed to fit Dictionary. Item was: {:?}", item);
            }
        };
        dict.resolve();
        self.dictionary = dict;
        //println!("loaded module {:?}: {:?}", module, self.dictionary);

        self
    }

    /// Registers an in-memory `.kcats` module and native Rust `Builtin` axioms into this
    /// environment's dictionary.
    pub fn register_module_with_axioms(
        &mut self,
        module_src: &str,
        axioms: &[(&'static str, &'static crate::axiom::Builtin)],
    ) -> Result<dict::Namespace, Error> {
        self.dictionary.register_module_with_axioms(module_src, axioms)
    }
}

impl Default for Environment {
    /// functions. The environment is only built once and memoized.
    fn default() -> Self {
        static INST: Lazy<Environment> = Lazy::new(|| {
            //println!("Env::default");
            let mut env = Environment {
                dictionary: dict::Dictionary {
                    words: dict::Words::builtins(),
                    modules: Default::default(),
                    lingo: dict::Words::fresh(),
                    type_oracle: None,
                    resolved_for: None,
                },
                stack: Default::default(),
                program: Default::default(),
            };

            env.load_core_modules()
                .expect("failed to load core modules");
            // add core module as default module

            env.dictionary.resolve();
            //println!("starting dictionary: {:?}", env.dictionary.modules);
            //println!("Dict has {} words", env.dictionary.words.len());
            let mut env = [
                fit!("errors"),
                fit!("time"), // good candidate for lib
                fit!("pipes"),
                fit!("methods"),
                fit!("generators"),
                fit!("debug"),
                fit!("crypto-builtins"),
                fit!("crypto"),
            ]
            .into_iter()
            .fold(env, |e, item| e.load_module(item, true));

            // need to do this again because we loaded some builtins
            // above, need to add the rust definitions back that got
            // overwritten.
            env.dictionary.resolve();

            //print!("Env: {:?}", env);
            env
        });
        INST.clone()
    }
}

/// Returns false if the [Item] is not of the type specified by
/// [Word] `w`. This allows specs to have their own little type
/// hierarchy, eg, `integer` is a `number`, `list` is a `sized` etc.
pub fn check_type(i: &Item, w: &Word) -> bool {
    //println!("Check {:?} is {:?}", w, i);
    //if *w == *S_DISPENSER {
    //   println!("Dispenser? {:?}", i);
    //}
    match (w, i) {
        (w, _) if *w == *S_ITEM => true,
        (
            w,
            Item::Standard
            | Item::Handoff(_)
            | Item::Socket(_)
            | Item::ServerSocket(_)
            | Item::StaticFile(_)
            | Item::Time
            | Item::Timer(_)
            | Item::Watch(_)
            | Item::Task(_)
            | Item::String(_)
            | Item::Bytes(_)
            | Item::Dictionary(_)
            | Item::DictEntry(_)
            | Item::Assoc(_)
            | Item::Error(_)
            | Item::Words(_)
            | Item::Env(_)
            | Item::Nothing
            | Item::List(_)
            | Item::Program(_)
            | Item::Set(_),
        ) if *w == *S_DISPENSER => true,
        (
            w,
            Item::Standard
            | Item::Handoff(_)
            | Item::Socket(_)
            | Item::StaticFile(_)
            | Item::String(_)
            | Item::Bytes(_)
            | Item::Dictionary(_)
            | Item::DictEntry(_)
            | Item::Assoc(_)
            | Item::Error(_)
            | Item::Words(_)
            | Item::Env(_)
            | Item::Nothing
            | Item::List(_)
            | Item::Program(_)
            | Item::Set(_),
        ) if *w == *S_RECEPTACLE => true,
        (w, Item::Int(_)) if *w == *S_INTEGER || *w == *S_NUMBER => true,
        (w, Item::Float(_)) if *w == *S_FLOAT || *w == *S_NUMBER => true,
        (w, Item::Char(_)) if *w == *S_CHAR => true,
        // TODO: also handle cases where bytes/string is a list
        (w, Item::Bytes(_)) if *w == *S_BYTES || *w == *S_ORDERED => true,

        (w, Item::String(_)) if *w == *S_STRING => true,
        (w, Item::Word(_)) if *w == *S_WORD => true,

        (
            w,
            Item::Standard
            | Item::Handoff(_)
            | Item::Socket(_)
            | Item::ServerSocket(_)
            | Item::StaticFile(_)
            | Item::Time
            | Item::Timer(_)
            | Item::Watch(_)
            | Item::Task(_),
        ) if *w == *S_PIPE => true,

        #[cfg(feature = "database")]
        (w, Item::GraphWatch(_)) if *w == *S_DISPENSER || *w == *S_PIPE => true,
        #[cfg(feature = "database")]
        (w, Item::StreamIn(_)) if *w == *S_RECEPTACLE || *w == *S_PIPE => true,

        (w, Item::List(_) | Item::Program(_)) if *w == *S_LIST || *w == *S_PROGRAM => true,

        (w, Item::Set(_)) if *w == *S_SET => true,

        (w, Item::Nothing) if *w == *S_BOOLEAN => true,
        (w, Item::List(l)) if *w == *S_BOOLEAN && l.is_empty() => true,
        (w, Item::Word(wd)) if *w == *S_BOOLEAN && !wd.quoted && wd.data.as_str() == "✅" => true,

        (w, Item::Assoc(_) | Item::Nothing) if *w == *S_ASSOC => true,

        (
            w,
            Item::Dictionary(_)
            | Item::DictEntry(_)
            | Item::Assoc(_)
            | Item::Error(_)
            | Item::Words(_)
            | Item::Env(_)
            | Item::Nothing,
        ) if *w == *S_ASSOCIATIVE => true,

        (w, Item::Error(_)) if *w == *S_ERROR => true,

        (w, Item::Dictionary(_)) if *w == *S_DICTIONARY => true,

        (
            w,
            Item::String(_)
            | Item::Bytes(_)
            | Item::Dictionary(_)
            | Item::DictEntry(_)
            | Item::Assoc(_)
            | Item::Error(_)
            | Item::Words(_)
            | Item::Env(_)
            | Item::Nothing
            | Item::List(_)
            | Item::Program(_)
            | Item::Set(_),
        ) if *w == *S_SIZED => true,

        (w, Item::String(_) | Item::Bytes(_) | Item::List(_) | Item::Program(_))
            if *w == *S_ORDERED =>
        {
            true
        }

        (w, Item::Env(_)) if *w == *S_ENVIRONMENT => true,
        (w, i) => {
            if !dict::is_core_spec_type(w) {
                dict::default_structural_custom_type_check(i, w)
            } else {
                false
            }
        }
    }
}

/// Dictionary-aware $O(1)$ type check: uses fast-path core type matching when `w` is a core
/// built-in type, or delegates non-core domain type words to `dict.type_oracle` when present.
pub fn check_type_with_dict(
    i: &Item,
    w: &Word,
    dict: &dict::Dictionary,
    def_module_ns: &dict::Namespace,
) -> bool {
    if dict::is_core_spec_type(w) {
        check_type(i, w)
    } else if let Some(ref oracle) = dict.type_oracle {
        oracle.check_custom_type(i, w, def_module_ns)
    } else {
        dict::default_structural_custom_type_check(i, w)
    }
}

impl TryDerive<Box<dyn Iterator<Item = Item>>> for Environment {
    fn try_derive(iter: Box<dyn Iterator<Item = Item>>) -> Result<Self, Error> {
        let mut stack: Option<coll::List> = None;
        let mut program: Option<Program> = None;
        let mut dictionary: Option<dict::Dictionary> = None;
        for i in iter {
            let (k, v): (assoc::KeyItem, Item) = i.try_fit()?;
            if k == fit!("stack") {
                stack = Some(v.try_fit()?)
            } else if k == fit!("program") {
                program = Some(v.try_fit()?)
            } else if k == fit!("dictionary") {
                let mut d = dict::Dictionary::try_derive(v)?;
                d.ensure_resolved();
                dictionary = Some(d);
            } else {
                continue;
            }
        }

        let env = Environment {
            stack: coll::stack::StackData::from_list(stack.unwrap_or_default()),
            program: program.unwrap_or_default(),
            dictionary: dictionary.unwrap_or_else(|| Environment::default().dictionary),
        };
        Ok(env)
    }
}

impl TryDerive<Item> for Environment {
    fn try_derive(i: Item) -> Result<Self, Error> {
        //println!("Convert to env: {:?}", i);
        let s = coll::Sized::try_derive(i)?;

        match s {
            coll::Sized::Env(e) => Ok(*e),
            l => l.into_iter().try_fit(),
        }
    }
}

impl TryDerive<(Item, dict::Dictionary)> for Environment {
    fn try_derive((i, d): (Item, dict::Dictionary)) -> Result<Self, Error> {
        let s = coll::Sized::try_derive(i)?;

        match s {
            coll::Sized::Env(e) => Ok(*e),
            coll::Sized::List(l) => {
                let mut env = Environment {
                    dictionary: d,
                    ..Environment::default()
                };
                let chunk = crate::compile::compile_with_dict(&l, &env.dictionary);
                env.program
                    .push_frame(crate::types::container::program::Frame {
                        chunk: std::sync::Arc::new(chunk),
                        ip: 0,
                        loop_counters: vec![],
                        restore_items: vec![],
                        restore_stack: None,
                    });
                Ok(env)
            }
            coll::Sized::Program(p) => {
                let mut env = Environment {
                    dictionary: d,
                    ..Environment::default()
                };
                env.program = p;
                Ok(env)
            }
            l => {
                let env: Environment = l.into_iter().try_fit()?;
                Ok(env)
            }
        }
    }
}

impl Derive<Environment> for Item {
    fn derive(env: Environment) -> Item {
        assoc::Associative::Env(Box::new(env)).fit()
    }
}

impl Derive<Environment> for Sometime<'static, Environment> {
    fn derive(env: Environment) -> Sometime<'static, Environment> {
        Sometime::Now(env)
    }
}

impl IntoIterator for Environment {
    type Item = assoc::Entry;
    type IntoIter = Box<dyn Iterator<Item = assoc::Entry>>;

    fn into_iter(self) -> Self::IntoIter {
        let v: Vec<(assoc::KeyItem, Item)> = vec![
            (fit!("stack"), self.stack.to_list().fit()),
            (fit!("program"), self.program.fit()),
            (fit!("dictionary"), self.dictionary.fit()),
        ];
        Box::new(v.into_iter())
    }
}

impl serialize::Display for Environment {
    fn representation(&self) -> Item {
        let a: assoc::AssociationContent = self.clone().rewrap();
        Arc::new(a).fit()
    }
}

/// When joining two identically shaped map-like structs, it's just
/// last one wins.
impl coll::Join<Environment> for Environment {
    type Output = Environment;
    type Error = Infallible;
    fn join(self, other: Self) -> Result<Self::Output, Self::Error> {
        Ok(other)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::HashSet;
    use std::sync::{Arc, Mutex};

    #[test]
    fn check_type_supports_set_and_boolean() {
        let s = Item::Set(Arc::new(HashSet::new()));
        assert!(check_type(&s, &S_SET));
        assert!(check_type(&s, &S_SIZED));
        assert!(!check_type(&s, &S_LIST));

        assert!(check_type(&Item::Nothing, &S_BOOLEAN));
        assert!(check_type(&Item::Word(fit!("✅")), &S_BOOLEAN));
        assert!(check_type(&Item::List(Box::new(coll::List::new())), &S_BOOLEAN));
        assert!(!check_type(&Item::Int(1), &S_BOOLEAN));
        assert!(!check_type(&Item::Word(fit!("other")), &S_BOOLEAN));
    }

    #[test]
    fn standalone_custom_spec_type_and_namespace_checks() {
        crate::config::configure_platform();
        let mut env = Environment::default();
        serialize::parse_input(
            &mut env,
            r#"[[type BackupOffer] [id "o1"]] association"#.to_string(),
        )
        .unwrap();
        env = futures::executor::block_on(axiom::eval(env));
        let offer_item = env.tos().unwrap().clone();

        assert!(check_type(&offer_item, &fit!("BackupOffer")));
        assert!(!check_type(&offer_item, &fit!("Shoe")));
        assert!(!check_type(&offer_item, &fit!("quux/BackupOffer")));

        let mut env2 = Environment::default();
        serialize::parse_input(
            &mut env2,
            r#"[[type quux/Order] [qty 2]] association"#.to_string(),
        )
        .unwrap();
        env2 = futures::executor::block_on(axiom::eval(env2));
        let order_item = env2.tos().unwrap().clone();
        assert!(check_type(&order_item, &fit!("quux/Order")));
        assert!(check_type(&order_item, &fit!("Order")));
        assert!(!check_type(&order_item, &fit!("AAAA/Order")));

        let mut env3 = Environment::default();
        serialize::parse_input(
            &mut env3,
            r#"[[type Order] [_schema "quux"] [qty 2]] association"#.to_string(),
        )
        .unwrap();
        env3 = futures::executor::block_on(axiom::eval(env3));
        let schema_order_item = env3.tos().unwrap().clone();
        assert!(check_type(&schema_order_item, &fit!("quux/Order")));
        assert!(!check_type(&schema_order_item, &fit!("AAAA/Order")));
    }

    struct RecordingOracle {
        expected_ns: dict::Namespace,
        seen: Arc<Mutex<Vec<(String, dict::Namespace)>>>,
    }

    impl dict::TypeOracle for RecordingOracle {
        fn check_custom_type(
            &self,
            item: &Item,
            expected: &Word,
            def_module_ns: &dict::Namespace,
        ) -> bool {
            self.seen
                .lock()
                .unwrap()
                .push((expected.data.to_string(), *def_module_ns));
            *def_module_ns == self.expected_ns
                && dict::default_structural_custom_type_check(item, expected)
        }
    }

    #[test]
    fn dictionary_type_oracle_receives_def_module_namespace_during_eval() {
        crate::config::configure_platform();
        let mut env = Environment::default();
        let mod_src = r#"[[accept-shoe [[spec [[[Shoe item]] [string]]] [definition [[id] 🔍]]]]]"#;
        let mod_ns = env
            .register_module_with_axioms(mod_src, &[])
            .expect("register custom spec module");
        let seen = Arc::new(Mutex::new(Vec::new()));
        env.dictionary.type_oracle = Some(Arc::new(RecordingOracle {
            expected_ns: mod_ns,
            seen: seen.clone(),
        }));

        serialize::parse_input(
            &mut env,
            r#"[[type Shoe] [id "s-99"]] association accept-shoe"#.to_string(),
        )
        .unwrap();
        let out = futures::executor::block_on(axiom::eval(env));
        assert_eq!(out.tos(), Some(&"s-99".to_string().fit()));
        assert_eq!(
            seen.lock().unwrap().as_slice(),
            &[("Shoe".to_string(), mod_ns)]
        );

        // Mismatched type is rejected by the oracle and produces a spec error
        let mut bad_env = Environment::default();
        bad_env.dictionary = out.dictionary.clone();
        serialize::parse_input(
            &mut bad_env,
            r#"[[type Hat] [id "h-1"]] association accept-shoe"#.to_string(),
        )
        .unwrap();
        let bad_out = futures::executor::block_on(axiom::eval(bad_env));
        assert!(matches!(bad_out.tos(), Some(Item::Error(_))));
    }

    #[test]
    fn union_spec_element_checks_and_roundtrips() {
        crate::config::configure_platform();
        let mut env = Environment::default();
        let mod_src = r#"[[accept-union [[spec [[[[Shoe string] target]] [string]]]
                          [definition [[string?] 🛡️ [🗑️] [[type] 🔍] ⚖️ ▶️]]]]]"#;
        env.register_module_with_axioms(mod_src, &[])
            .expect("register union spec module");

        let spec = env
            .dictionary
            .get_entry(&fit!("accept-union"))
            .and_then(|e| e.spec)
            .expect("union spec present");
        let roundtripped = dict::Spec::try_derive(Item::derive(spec.clone()))
            .expect("round-trip union Spec");
        assert_eq!(roundtripped, spec);
        assert_eq!(roundtripped.0[0].allowed_types().len(), 2);

        // Accepts [type Shoe]
        let mut shoe_env = env.clone();
        serialize::parse_input(
            &mut shoe_env,
            r#"[[type Shoe] [size 9]] association accept-union"#.to_string(),
        )
        .unwrap();
        let shoe_out = futures::executor::block_on(axiom::eval(shoe_env));
        assert_eq!(shoe_out.tos(), Some(&Item::Word(fit!("Shoe"))));

        // Accepts string
        let mut str_env = env.clone();
        serialize::parse_input(&mut str_env, r#""air-9" accept-union"#.to_string()).unwrap();
        let str_out = futures::executor::block_on(axiom::eval(str_env));
        assert_eq!(str_out.tos(), Some(&"air-9".to_string().fit()));

        // Rejects integer and list with match-input-spec?
        for bad_prog in ["42 accept-union", "[1 2 3] accept-union"] {
            let mut bad_env = env.clone();
            serialize::parse_input(&mut bad_env, bad_prog.to_string()).unwrap();
            let bad_out = futures::executor::block_on(axiom::eval(bad_env));
            assert!(
                matches!(bad_out.tos(), Some(Item::Error(_))),
                "expected Error for `{bad_prog}`, got {:?}",
                bad_out.tos()
            );
        }
    }

    #[test]
    fn association_vs_associative_check_type() {
        crate::config::configure_platform();
        let env = Environment::default();
        let assoc_t = fit!("association");
        let associative_t = fit!("associative");

        let assoc_item = Item::Assoc(Arc::new(assoc::AssociationContent::default()));
        assert!(check_type(&assoc_item, &assoc_t));
        assert!(check_type(&assoc_item, &associative_t));

        let dict_item = Item::Dictionary(Box::new(env.dictionary.clone()));
        let env_item = Item::Env(Box::new(env.clone()));
        let err_item = Item::Error(Error::stack_underflow());
        let words_item = Item::Words(env.dictionary.lingo.clone());

        for trait_only in [&dict_item, &env_item, &err_item, &words_item] {
            assert!(
                !check_type(trait_only, &assoc_t),
                "trait-only associative item {:?} must not match `association`",
                trait_only
            );
            assert!(
                check_type(trait_only, &associative_t),
                "associative item {:?} must match `associative`",
                trait_only
            );
        }
    }

    #[test]
    fn spec_element_named_param_vs_union_disambiguation() {
        let named_item = serialize::parse("[foo bar]".to_string())
            .unwrap()
            .pop_front()
            .unwrap();
        let named = dict::SpecElement::try_derive(named_item).unwrap();
        assert_eq!(named.elemtype, fit!("foo"));
        assert!(named.union_types.is_empty());
        assert_eq!(named.name, Some(fit!("bar")));

        let union_item = serialize::parse("[[foo bar] target]".to_string())
            .unwrap()
            .pop_front()
            .unwrap();
        let union_el = dict::SpecElement::try_derive(union_item).unwrap();
        assert_eq!(union_el.elemtype, fit!("foo"));
        assert_eq!(union_el.union_types, vec![fit!("foo"), fit!("bar")]);
        assert_eq!(union_el.name, Some(fit!("target")));

        let unnamed_union_item = serialize::parse("[[foo bar]]".to_string())
            .unwrap()
            .pop_front()
            .unwrap();
        assert!(dict::SpecElement::try_derive(unnamed_union_item).is_err());
    }

    #[test]
    fn all_default_dictionary_specs_roundtrip_and_have_no_type_name_collisions() {
        crate::config::configure_platform();
        let env = Environment::default();
        for (word, entry) in env.dictionary.words.iter() {
            let Some(spec) = &entry.spec else {
                continue;
            };
            let roundtripped = dict::Spec::try_derive(Item::derive(spec.clone()))
                .unwrap_or_else(|e| panic!("word {:?} spec failed roundtrip: {:?}", word, e));
            assert_eq!(
                &roundtripped, spec,
                "word {:?} spec did not roundtrip identically",
                word
            );
            for el in spec.0.iter().chain(spec.1.iter()) {
                if el.union_types.is_empty() {
                    if let Some(name) = el.name {
                        assert!(
                            !(dict::is_core_spec_type(&name) && name != el.elemtype),
                            "word {:?} has suspicious SpecElement [{:?} {:?}] whose param name is a different core spec type",
                            word,
                            el.elemtype,
                            name
                        );
                    }
                }
            }
        }
    }

    fn eval_with_default(base: &Environment, src: &str) -> Environment {
        let mut env = base.clone();
        serialize::parse_input(&mut env, src.to_string()).unwrap();
        futures::executor::block_on(axiom::eval(env))
    }

    #[test]
    fn tightened_core_and_stdlib_union_specs_enforce_runtime_types() {
        crate::config::configure_platform();
        let base = Environment::default();

        // xor
        assert_eq!(eval_with_default(&base, "10 12 xor").tos(), Some(&Item::Int(6)));
        let xor_bytes = eval_with_default(&base, r#""foo" encode "bar" encode xor"#);
        assert!(matches!(xor_bytes.tos(), Some(Item::Bytes(_))));
        assert!(matches!(eval_with_default(&base, "10 xor").tos(), Some(Item::Error(_))));
        assert!(matches!(eval_with_default(&base, r#""a" "b" xor"#).tos(), Some(Item::Error(_))));

        // character
        assert_eq!(
            eval_with_default(&base, "97 character").tos(),
            Some(&Item::Char('a'))
        );
        assert_eq!(
            eval_with_default(&base, r"\a character").tos(),
            Some(&Item::Char('a'))
        );
        assert!(matches!(
            eval_with_default(&base, r#""a" character"#).tos(),
            Some(Item::Error(_))
        ));

        // number
        assert_eq!(
            eval_with_default(&base, r#""12" number"#).tos(),
            Some(&Item::Int(12))
        );
        assert_eq!(
            eval_with_default(&base, r"\a number").tos(),
            Some(&Item::Int(97))
        );
        assert!(matches!(
            eval_with_default(&base, "[1] number").tos(),
            Some(Item::Error(_))
        ));

        // word
        assert_eq!(
            eval_with_default(&base, r#""foo" word"#).tos(),
            Some(&Item::Word(fit!("foo")))
        );
        assert_eq!(
            eval_with_default(&base, "[foo] word").tos(),
            Some(&Item::Word(fit!("foo")))
        );
        assert!(matches!(
            eval_with_default(&base, "42 word").tos(),
            Some(Item::Error(_))
        ));

        // remove
        assert_eq!(
            eval_with_default(&base, "[1 2] 1 remove").tos(),
            Some(&list!(Item::Int(2)).fit())
        );
        assert!(matches!(
            eval_with_default(&base, r#""abc" \a remove"#).tos(),
            Some(Item::Error(_))
        ));
        assert!(matches!(
            eval_with_default(&base, r#""abc" encode 97 remove"#).tos(),
            Some(Item::Error(_))
        ));

        // disassemble
        assert!(matches!(
            eval_with_default(&base, "[1 2 +] disassemble").tos(),
            Some(Item::List(_))
        ));
        assert!(matches!(
            eval_with_default(&base, "[+] 🍫 disassemble").tos(),
            Some(Item::List(_))
        ));
        assert!(matches!(
            eval_with_default(&base, "42 disassemble").tos(),
            Some(Item::Error(_))
        ));

        // prepend
        assert_eq!(
            eval_with_default(&base, "[1 2] 0 prepend").tos(),
            Some(&list!(Item::Int(0), Item::Int(1), Item::Int(2)).fit())
        );
        assert_eq!(
            eval_with_default(&base, r#""oo" \f prepend"#).tos(),
            Some(&"foo".to_string().fit())
        );
        assert!(matches!(
            eval_with_default(&base, r#""oo" encode 102 prepend"#).tos(),
            Some(Item::Error(_))
        ));

        // 🔍 / get excludes set
        assert!(matches!(
            eval_with_default(&base, "[1 2 3] set [0] 🔍").tos(),
            Some(Item::Error(_))
        ));

        // assign
        assert!(matches!(
            eval_with_default(&base, "[[a 1]] association [b] 2 assign").tos(),
            Some(Item::Assoc(_))
        ));
        assert!(matches!(
            eval_with_default(&base, r#""abc" [0] \x assign"#).tos(),
            Some(Item::Error(_))
        ));

        // unassign
        assert!(matches!(
            eval_with_default(&base, "[[a 1]] association [a] unassign").tos(),
            Some(Item::Assoc(_))
        ));
        assert!(matches!(
            eval_with_default(&base, "[[a 1]] association 1 unassign").tos(),
            Some(Item::Error(_))
        ));

        // error
        assert_eq!(
            eval_with_default(&base, r#""boom" error error?"#).tos(),
            Some(&fit!("✅"))
        );
        assert_eq!(
            eval_with_default(&base, "[boom] 🍫 error error?").tos(),
            Some(&fit!("✅"))
        );
        assert!(matches!(
            eval_with_default(&base, "42 error").tos(),
            Some(Item::Error(_))
        ));
    }

    #[test]
    fn associative_noop_remove_and_dictionary_ensure_resolved_avoid_cloning() {
        use crate::types::container::Mutey;
        crate::config::configure_platform();
        let base = Environment::default();
        let orig_words = base.dictionary.words.clone();

        // 1. Removing a non-existent word must not trigger `Arc::make_mut` / HashMap cloning.
        let (after_assoc, removed) =
            assoc::Associative::Words(orig_words.clone()).remove(&assoc::KeyItem::Word(fit!("nonexistent_word_xyz")));
        assert!(removed.is_none());
        let assoc::Associative::Words(after_words) = after_assoc else {
            panic!("expected Associative::Words");
        };
        assert!(Arc::ptr_eq(&orig_words, &after_words));

        // 2. Precomputing `functional` once makes subsequent `functional` evaluations no-op on `words`
        //    and lets `ensure_resolved()` skip recompiling `lingo`.
        let func_env = eval_with_default(&base, "functional");
        let Item::Dictionary(mut func_dict) = func_env.tos().cloned().expect("functional dict") else {
            panic!("expected Dictionary on stack");
        };
        func_dict.resolve();
        let lingo_before = func_dict.lingo.clone();
        let words_before = func_dict.words.clone();

        let mut verify_env = base.clone();
        verify_env.dictionary = (*func_dict).clone();
        let func_again = eval_with_default(&verify_env, "functional");
        let Item::Dictionary(mut func_dict_again) = func_again.tos().cloned().expect("functional dict 2") else {
            panic!("expected Dictionary on stack");
        };
        assert!(
            Arc::ptr_eq(&words_before, &func_dict_again.words),
            "second `functional` evaluation must not clone `words`"
        );
        func_dict_again.ensure_resolved();
        assert!(
            Arc::ptr_eq(&lingo_before, &func_dict_again.lingo),
            "ensure_resolved() should skip resolving when words and modules are unchanged"
        );

        // 3. Mutating `words` invalidates `resolved_for`, so `ensure_resolved()` does re-resolve.
        let some_word = *func_dict_again.words.keys().next().expect("non-empty words");
        func_dict_again.words.mutate().remove(&some_word);
        func_dict_again.ensure_resolved();
        assert!(
            !Arc::ptr_eq(&lingo_before, &func_dict_again.lingo),
            "ensure_resolved() must re-resolve after words mutation"
        );
    }
}
