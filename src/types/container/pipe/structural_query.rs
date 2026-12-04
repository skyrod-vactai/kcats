//! Homoiconic structural property-graph queries for `kcats` (`graph-query` & `graph-cypher`).
//!
//! Translates composable `kcats` lists and associations into canonical openCypher so
//! humans and `kcats` weaves can build, join (`🔗`), and parameterize (`🎒`) graph queries
//! as first-class data structures—while still benefiting from `graph_store`'s `DerivedRelation`
//! macro expansion, `RelationType` inverses, and SQLite recursive CTE compilation.
//!
//! # Structural Query Syntax
//!
//! Stack signature:
//! - `constraints returns graph-query`  `( [list constraints] [sized returns] -- [list rows] )`
//! - `constraints returns graph-cypher` `( [list constraints] [sized returns] -- [string cypher] )`
//!
//! ## 1. Logic Variables & Property Paths
//! - Any word ending in `?` is a query variable: `s?`, `parent?`, `sib?`, `e?`.
//! - Property access on a variable can be written either with dot notation (`s?.name`,
//!   `p?.birth_date`, `e?.depth`) or as a 2-element list (`[s? name]`).
//!
//! ## 2. Constraint Clauses (`constraints` list)
//! Because `constraints` is a flat list of clauses, query fragments can be composed
//! dynamically with `🔗` (`join`) or `📮` (`put`), and parameterized safely with `🎒` (`pack`).
//!
//! ### Node Constraints
//! - `[p? Person]` — binds `p?` with label `Person`.
//! - `[s? Person "Serena Weiss"]` — **default `name` shorthand**: an atomic 3rd element matches
//!   `name = "Serena Weiss"` (so templates like `[topic? Topic 1️⃣]` need no boilerplate!).
//! - `[s? Person [[gender "female"] [birth_year [1980 >=]]]]` — label + property constraint map.
//! - `[s? [[id "person_serena"]]]` — property constraint map without a label constraint.
//!
//! ### Property Matching: Atomic Values vs. `kcats` Postfix Predicates
//! Inside any `[prop rhs]` pair (on either a node or an edge):
//! - **Atomic value** (`"Alice"`, `1903`, `✅`, `false`) — equality (`["Alice" =]`).
//! - **Square brackets `[...]`** — treated as a **unary `kcats` predicate quotation** run with
//!   the property value on Top-of-Stack:
//!   - `[]` — **truthiness test** (`x IS NOT NULL AND x <> ''`, i.e. present & non-empty)
//!   - `[☯️]` — **falsiness / empty test** (`x IS NULL OR x = ''`)
//!   - `[20 >]`, `[5 >=]`, `["Alice" =]`, `["Alice" = ☯️]` (`x <> 'Alice'`)
//!   - `[1800 1900 between?]` (`x >= 1800 AND x < 1900`)
//!   - `["Weiss" contains?]`, `["A" starts?]`, `["Z" ends?]`
//!   - `[["Boulder" "Denver"] 🔀 contains?]` (`x IN ['Boulder', 'Denver']`)
//!   - `[zero?]`, `[positive?]`, `[negative?]`, `[even?]`, `[odd?]`
//!   - `[[[6 >] [10 <] [odd?]] [▶️] 💯]` (`AND` across predicates)
//!   - `[[[6 <] [10 >]] [▶️] 📣]` (`OR` across predicates)
//!   - `[["Lord" "King"] [contains?] 📣]` (`x CONTAINS 'Lord' OR x CONTAINS 'King'`)
//!
//! ### Edge Constraints
//! Identified by `?`-variables in both the first and last positions:
//! - **Directed (`->`)** — bare word relation:
//!   `[s? child_of p?]` → `(s)-[:child_of]->(p)`
//! - **Undirected (`-`)** — bracketed list of one or more relations:
//!   `[a? [spouse_of] b?]` → `(a)-[:spouse_of]-(b)`
//!   `[me? [child_of spouse_of] kin?]` → `(me)-[:child_of|spouse_of]-(kin)`
//! - **Variable-length paths (`*min..max`)** — optional hop bound after the relation:
//!   - `[f? part_of [1 4] folder?]` → `(f)-[:part_of*1..4]->(folder)`
//!   - `[me? [child_of spouse_of] 2 kin?]` → `(me)-[:child_of|spouse_of*2]-(kin)`
//!   - `[f? part_of * folder?]` → `(f)-[:part_of*]->(folder)`
//! - **Named edge variable & edge property constraints**:
//!   - `[a? e? knows b?]` → `(a)-[e:knows]->(b)`
//!   - `[a? rel? knows [[trust [5 >=]]] b?]` → `(a)-[rel:knows]->(b)` + `WHERE rel.trust >= 5`
//!
//! ### Optional Clauses (`OPTIONAL MATCH`)
//! - `[optional [s? child_of p?] [p? Person]]`
//! - Even if `[p? Person]` is written at top level, if `p?` only appears inside `optional`
//!   edges, its label, properties, and predicates are attached directly to the optional
//!   pattern so unmatched optional rows are never accidentally filtered out.
//!
//! ### Multi-Variable Filter Clauses (`[where [...]]`)
//! Evaluates genuine **postfix `kcats` expressions** across variables and arithmetic:
//! - `[where [rec?.id seed?.id = ☯️]]` → `rec.id <> seed.id`
//! - `[where [rel?.trust 5 >=]]` → `rel.trust >= 5`
//! - `[where [p?.price p?.qty * 100 >]]` → `(p.price * p.qty) > 100`
//! - `[where [p?.death_date ☯️ p?.birth_date [] and]]`
//!
//! ### Modifiers (`DISTINCT`, `ORDER BY`, `LIMIT`, `SKIP`)
//! - `[distinct]`
//! - `[order-by p?.birth_date]` or `[order-by [p?.birth_date desc]]`
//! - `[limit 10]`, `[skip 5]`
//!
//! ## 3. Return Projections (`returns`)
//! Either an association/pair-list `[[alias expr] ...]` or a flat list `[expr1 expr2 ...]`:
//! - Whole node/edge: `[person s?]`
//! - Property: `[name s?.name]`
//! - Aggregates: `[parents [collect distinct p?.name]]`, `[total [count distinct p?]]`
//!   (also `sum`, `avg`, `min`, `max`)
//!
//! # Examples
//!
//! ```kcats
//! ;; Default name matching + optional matches + distinct collection
//! [[s? Person "Serena Weiss"]
//!  [optional [s? child_of p?] [p? Person]]
//!  [optional [s? [sibling_of] sib?] [sib? Person]]]
//! [[person   s?.name]
//!  [parents  [collect distinct p?.name]]
//!  [siblings [collect distinct sib?.name]]]
//! graph-query
//!
//! ;; Homoiconic `kcats` postfix predicates ([] = truthy, [☯️] = empty/null, [1800 >=])
//! [[p? Person [[name ["Weiss" contains?]]
//!              [death_date [☯️]]
//!              [birth_date []]]]
//!  [order-by [p?.birth_date asc]]
//!  [limit 5]]
//! [[name p?.name] [born p?.birth_date]]
//! graph-query
//! ```

use crate::derivation::*;
use crate::types::container::{self as coll, associative as assoc, error::Error};
use crate::types::{Item, WordData};
use crate::{fit, list};
use internment::Intern;
use std::collections::{BTreeMap, HashMap, HashSet};

fn query_err(msg: impl AsRef<str>) -> Error {
    Error::create(list!("graph-query"), msg.as_ref(), Option::<Item>::None)
}

fn make_word(s: &str) -> Item {
    Item::Word(Intern::new(WordData {
        data: Intern::new(s.to_string()),
        namespace: None,
        quoted: false,
    }))
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TrustScopeSpec {
    pub self_root_address: String,
    pub contacts_stream_id: String,
    pub extra_contacts_streams: Vec<String>,
    pub extra_trusted_streams: Vec<String>,
    pub max_hops: usize,
}

fn item_as_plain_str(item: &Item) -> Result<String, Error> {
    match item {
        Item::String(s) => Ok(s.to_string()),
        Item::Word(w) => Ok(w.data.to_string()),
        other => other.clone().try_fit(),
    }
}

#[derive(Debug, Clone, Default)]
struct NodeInfo {
    label: Option<String>,
    /// Atomic literal equality properties (`{name: 'Alice', year: 1903}`).
    props: BTreeMap<String, String>,
    /// Postfix `kcats` predicate quotations (`(prop_name, quote_items)`).
    predicates: Vec<(String, Vec<Item>)>,
}

#[derive(Debug, Clone)]
struct EdgeClause {
    src: String,
    edge_var: Option<String>,
    rels: Vec<String>,
    undirected: bool,
    hops: Option<String>, // e.g. "*", "*2", "*1..4"
    props: BTreeMap<String, String>,
    predicates: Vec<(String, Vec<Item>)>,
    dst: String,
}

/// Reserved `kcats` `?`-suffixed predicate words so they are never misread as logic variables.
fn is_reserved_predicate_word(s: &str) -> bool {
    matches!(
        s.to_ascii_lowercase().as_str(),
        "any?"
            | "association?"
            | "between?"
            | "both?"
            | "bytes?"
            | "contains?"
            | "empty?"
            | "ends?"
            | "ends-with?"
            | "environment?"
            | "error?"
            | "evaluating?"
            | "even?"
            | "every?"
            | "finished?"
            | "integer?"
            | "list?"
            | "method?"
            | "negative?"
            | "not-null?"
            | "nothing?"
            | "null?"
            | "number?"
            | "odd?"
            | "pair?"
            | "pipe?"
            | "positive?"
            | "set?"
            | "something?"
            | "starts?"
            | "starts-with?"
            | "string?"
            | "variable?"
            | "within?"
            | "word?"
            | "zero?"
    )
}

/// Checks whether a word token is a `?`-suffixed variable (e.g. `p?` -> `Some("p")`,
/// `book-title?` -> `Some("book_title")`), excluding built-in `kcats` `?`-predicates.
fn parse_var_name(s: &str) -> Option<String> {
    if !s.ends_with('?') || s.len() < 2 || is_reserved_predicate_word(s) {
        return None;
    }
    let base = &s[..s.len() - 1];
    if is_valid_ident(base) {
        Some(base.replace('-', "_"))
    } else {
        None
    }
}

fn item_as_word_str(item: &Item) -> Option<&str> {
    match item {
        Item::Word(w) => Some(w.data.as_str()),
        _ => None,
    }
}

fn item_as_var(item: &Item) -> Option<String> {
    item_as_word_str(item).and_then(parse_var_name)
}

fn is_var_or_prop_ref(item: &Item) -> bool {
    if let Some(s) = item_as_word_str(item) {
        if parse_var_name(s).is_some() {
            return true;
        }
        if let Some(qdot) = s.find("?.") {
            return is_valid_ident(&s[..qdot]) && is_valid_ident(&s[qdot + 2..]);
        }
    }
    false
}

/// Accepts valid `kcats`/Cypher identifiers, including kebab-case (`first-name`, `birth-year`).
fn is_valid_ident(s: &str) -> bool {
    let mut chars = s.chars();
    let Some(first) = chars.next() else {
        return false;
    };
    if !first.is_ascii_alphabetic() && first != '_' {
        return false;
    }
    chars.all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-')
}

fn format_cypher_literal(item: &Item) -> Result<String, Error> {
    match item {
        Item::Int(i) => Ok(i.to_string()),
        Item::Float(f) => {
            if f.is_finite() {
                Ok(f.to_string())
            } else {
                Err(query_err("non-finite float in query literal"))
            }
        }
        Item::String(s) => Ok(format!("'{}'", s.replace('\'', "''"))),
        Item::Char(c) => Ok(format!("'{}'", c.to_string().replace('\'', "''"))),
        Item::Nothing => Ok("null".to_string()),
        Item::Word(w) => match w.data.as_str() {
            "✅" | "true" => Ok("true".to_string()),
            "🔳" | "false" => Ok("false".to_string()),
            "null" => Ok("null".to_string()),
            other => Ok(format!("'{}'", other.replace('\'', "''"))),
        },
        Item::List(l) => {
            if l.is_empty() {
                return Ok("[]".to_string());
            }
            let mut parts = Vec::with_capacity(l.len());
            for el in l.iter() {
                parts.push(format_cypher_literal(el)?);
            }
            Ok(format!("[{}]", parts.join(", ")))
        }
        Item::Set(s) => {
            let mut parts = Vec::with_capacity(s.len());
            for el in s.iter() {
                parts.push(format_cypher_literal(&Item::derive(el.clone()))?);
            }
            Ok(format!("[{}]", parts.join(", ")))
        }
        other => Err(Error::expected(fit!("literal"), other.clone())),
    }
}

/// Checks whether a non-empty list is a property constraint pair-list `[[prop1 rhs1] [prop2 rhs2] ...]`.
fn is_prop_constraint_list(l: &coll::List) -> bool {
    if l.is_empty() {
        return true;
    }
    l.iter().all(|el| {
        let Item::List(pair) = el else {
            return false;
        };
        if pair.len() != 2 {
            return false;
        }
        match &pair[0] {
            Item::Word(w) => {
                let s = w.data.as_str();
                is_valid_ident(s) && parse_var_name(s).is_none() && !s.contains("?.")
            }
            Item::String(s) => is_valid_ident(s),
            _ => false,
        }
    })
}

fn is_prop_constraints_item(item: &Item) -> bool {
    match item {
        Item::Assoc(_) => true,
        Item::List(l) => is_prop_constraint_list(l),
        _ => false,
    }
}

/// Parses property constraints (`[[k rhs] ...]` or `Item::Assoc`) into inline equality `props`
/// (for atomic values) and `predicates` (for bracketed `[...]` predicate quotations or `?`-vars).
fn parse_prop_constraints(
    item: &Item,
    props: &mut BTreeMap<String, String>,
    predicates: &mut Vec<(String, Vec<Item>)>,
) -> Result<(), Error> {
    let mut pairs: Vec<(String, Item)> = Vec::new();
    match item {
        Item::Nothing => return Ok(()),
        Item::List(l) => {
            if l.is_empty() {
                return Ok(());
            }
            for el in l.iter() {
                let Item::List(pair) = el else {
                    return Err(query_err(
                        "property constraints must be `[key val_or_pred]` pairs",
                    ));
                };
                if pair.len() != 2 {
                    return Err(query_err(
                        "each property constraint must have 2 elements: `[key val_or_pred]`",
                    ));
                }
                let key = match &pair[0] {
                    Item::Word(w) => w.data.to_string(),
                    Item::String(s) => s.to_string(),
                    other => return Err(Error::expected(fit!("property-key"), other.clone())),
                };
                if !is_valid_ident(&key) {
                    return Err(query_err(format!("invalid property name: {key}")));
                }
                pairs.push((key, pair[1].clone()));
            }
        }
        Item::Assoc(a) => {
            for (k, v) in a.iter() {
                let key = match k {
                    assoc::KeyItem::Word(w) => w.data.to_string(),
                    assoc::KeyItem::String(s) => s.clone(),
                    assoc::KeyItem::Int(i) => i.to_string(),
                    other => return Err(Error::expected(fit!("property-key"), other.clone())),
                };
                if !is_valid_ident(&key) {
                    return Err(query_err(format!("invalid property name: {key}")));
                }
                pairs.push((key, v.clone()));
            }
        }
        other => return Err(Error::expected(fit!("property-constraints"), other.clone())),
    }

    for (key, rhs) in pairs {
        if key == "properties" && is_prop_constraints_item(&rhs) {
            return Err(query_err(
                "attributes are top-level in graph-query: write `[[year ...]]` directly instead of nesting under `properties`",
            ));
        }
        match rhs {
            // Anything in square brackets `[...]` (including empty `[]`) is a unary predicate!
            Item::List(pred_list) => {
                let steps: Vec<Item> = pred_list.iter().cloned().collect();
                predicates.push((key, steps));
            }
            // Logic variable or `var?.prop` reference -> equality join in WHERE
            ref other if is_var_or_prop_ref(other) => {
                predicates.push((key, vec![other.clone(), make_word("=")]));
            }
            // Atomic value -> inline equality `{key: lit}`
            atomic => {
                props.insert(key, format_cypher_literal(&atomic)?);
            }
        }
    }
    Ok(())
}

fn parse_rel_spec(item: &Item) -> Result<(Vec<String>, bool), Error> {
    match item {
        Item::Word(w) => {
            let raw = w.data.as_str();
            let rels: Vec<String> = raw
                .split('|')
                .map(|r| r.trim().to_string())
                .filter(|r| !r.is_empty())
                .collect();
            if rels.is_empty() || !rels.iter().all(|r| is_valid_ident(r)) {
                return Err(query_err(format!("invalid relation name: {raw}")));
            }
            Ok((rels, false))
        }
        Item::List(l) => {
            if l.is_empty() {
                // `[]` means any relation, undirected: `-[ ]-`
                return Ok((Vec::new(), true));
            }
            let mut rels = Vec::with_capacity(l.len());
            for el in l.iter() {
                let Some(w) = item_as_word_str(el) else {
                    return Err(query_err("undirected relation list must contain words"));
                };
                if !is_valid_ident(w) {
                    return Err(query_err(format!("invalid relation name: {w}")));
                }
                rels.push(w.to_string());
            }
            Ok((rels, true))
        }
        other => Err(Error::expected(fit!("relation"), other.clone())),
    }
}

fn is_hops_item(item: &Item) -> bool {
    match item {
        Item::Word(w) => w.data.as_str() == "*",
        Item::Int(_) => true,
        Item::List(l) => match l.len() {
            1 => matches!(&l[0], Item::Int(_)),
            2 => {
                matches!(&l[0], Item::Int(_))
                    && (matches!(&l[1], Item::Int(_))
                        || matches!(&l[1], Item::Word(w) if w.data.as_str() == "*"))
            }
            _ => false,
        },
        _ => false,
    }
}

fn parse_hops_spec(item: &Item) -> Result<String, Error> {
    match item {
        Item::Word(w) if w.data.as_str() == "*" => Ok("*".to_string()),
        Item::Int(n) => {
            if *n < 1 {
                return Err(query_err("hop count must be >= 1"));
            }
            Ok(format!("*{n}"))
        }
        Item::List(l) => match l.len() {
            1 => {
                let min: i64 = l[0].clone().try_fit()?;
                Ok(format!("*{min}.."))
            }
            2 => {
                let min: i64 = l[0].clone().try_fit()?;
                if let Item::Word(w) = &l[1] {
                    if w.data.as_str() == "*" {
                        return Ok(format!("*{min}.."));
                    }
                }
                let max: i64 = l[1].clone().try_fit()?;
                Ok(format!("*{min}..{max}"))
            }
            _ => Err(query_err("hop range must be `N`, `*`, `[min]`, or `[min max]`")),
        },
        other => Err(Error::expected(fit!("hop-range"), other.clone())),
    }
}

fn parse_edge_items(items: &[Item]) -> Result<EdgeClause, Error> {
    if items.len() < 3 || items.len() > 6 {
        return Err(query_err("invalid edge constraint arity (expected 3..6 items)"));
    }
    let src = item_as_var(&items[0]).ok_or_else(|| query_err("edge source must be a ?-variable"))?;
    let dst = item_as_var(items.last().unwrap())
        .ok_or_else(|| query_err("edge target must be a ?-variable"))?;

    let mid = &items[1..items.len() - 1];
    let mut cursor = 0;

    let edge_var = if let Some(ev) = item_as_var(&mid[0]) {
        cursor += 1;
        Some(ev)
    } else {
        None
    };

    if cursor >= mid.len() {
        return Err(query_err("edge constraint missing relation"));
    }
    let (rels, undirected) = parse_rel_spec(&mid[cursor])?;
    cursor += 1;

    let mut hops = None;
    let mut props = BTreeMap::new();
    let mut predicates = Vec::new();

    while cursor < mid.len() {
        let m = &mid[cursor];
        if hops.is_none() && is_hops_item(m) {
            hops = Some(parse_hops_spec(m)?);
        } else if is_prop_constraints_item(m) {
            parse_prop_constraints(m, &mut props, &mut predicates)?;
        } else {
            return Err(query_err(
                "unexpected modifier in edge constraint (expected hop range or `[[prop val]...]`)",
            ));
        }
        cursor += 1;
    }

    Ok(EdgeClause {
        src,
        edge_var,
        rels,
        undirected,
        hops,
        props,
        predicates,
        dst,
    })
}

fn parse_node_items(
    items: &[Item],
    node_info: &mut HashMap<String, NodeInfo>,
    node_order: &mut Vec<String>,
) -> Result<(), Error> {
    let var = item_as_var(&items[0])
        .ok_or_else(|| query_err("node constraint must start with ?-variable"))?;
    if !node_order.contains(&var) {
        node_order.push(var.clone());
    }
    let entry = node_info.entry(var).or_default();

    match items.len() {
        1 => Ok(()),
        2 => {
            if let Some(lbl) = item_as_word_str(&items[1]) {
                if is_var_or_prop_ref(&items[1]) {
                    entry
                        .predicates
                        .push(("name".to_string(), vec![items[1].clone(), make_word("=")]));
                } else {
                    if !is_valid_ident(lbl) {
                        return Err(query_err(format!("invalid node type label: {lbl}")));
                    }
                    entry.label = Some(lbl.to_string());
                }
            } else if is_prop_constraints_item(&items[1]) {
                parse_prop_constraints(&items[1], &mut entry.props, &mut entry.predicates)?;
            } else {
                // Atomic shorthand: `[s? "Serena Weiss"]` -> `{name: 'Serena Weiss'}`
                entry
                    .props
                    .insert("name".to_string(), format_cypher_literal(&items[1])?);
            }
            Ok(())
        }
        3 => {
            let lbl = item_as_word_str(&items[1])
                .ok_or_else(|| query_err("node type label must be a word"))?;
            if !is_valid_ident(lbl) {
                return Err(query_err(format!("invalid node type label: {lbl}")));
            }
            entry.label = Some(lbl.to_string());

            let third = &items[2];
            if is_prop_constraints_item(third) {
                parse_prop_constraints(third, &mut entry.props, &mut entry.predicates)?;
            } else if let Item::List(pred_l) = third {
                // Non-pair-list quotation on 3rd slot -> predicate on `name`
                // e.g. `[p? Person ["Weiss" contains?]]`
                let steps: Vec<Item> = pred_l.iter().cloned().collect();
                entry.predicates.push(("name".to_string(), steps));
            } else if is_var_or_prop_ref(third) {
                // Variable/path in 3rd slot -> `name = var`
                entry
                    .predicates
                    .push(("name".to_string(), vec![third.clone(), make_word("=")]));
            } else {
                // Default `name` shorthand: `[topic? Topic "adventure"]` -> `{name: 'adventure'}`
                entry
                    .props
                    .insert("name".to_string(), format_cypher_literal(third)?);
            }
            Ok(())
        }
        _ => Err(query_err(
            "node constraint expects `[v? Type]`, `[v? Type name]`, or `[v? Type [[k val]...]]`",
        )),
    }
}

// ---------------------------------------------------------------------------
// Symbolic Postfix `kcats` Expression & Predicate Compiler
// ---------------------------------------------------------------------------

#[derive(Debug, Clone)]
enum SymItem {
    /// A scalar/node/edge expression in Cypher (e.g. `p.age`, `20`, `'Alice'`, `(a + b)`).
    Val(String),
    /// A boolean condition in Cypher (e.g. `p.age > 20`, `(p.death_date IS NULL OR p.death_date = '')`).
    Cond(String),
    /// An unevaluated `kcats` quotation `[...]`.
    Quote(Vec<Item>),
    /// A shielded quotation produced by `[...] 🛡️`.
    ShieldedQuote(Vec<Item>),
}

fn truthy_cond(val_expr: &str) -> String {
    format!("({val_expr} IS NOT NULL AND {val_expr} <> '')")
}

fn falsy_cond(val_expr: &str) -> String {
    format!("({val_expr} IS NULL OR {val_expr} = '')")
}

fn negate_cond(cond: &str) -> String {
    let trimmed = cond.trim();
    // Cleanly invert `(X IS NULL OR X = '')` <-> `(X IS NOT NULL AND X <> '')`
    if let Some(inner) = trimmed.strip_prefix('(').and_then(|s| s.strip_suffix(')')) {
        if let Some(x) = inner.strip_suffix(" IS NULL OR ").or_else(|| {
            inner
                .find(" IS NULL OR ")
                .map(|idx| &inner[..idx])
                .filter(|x| inner == format!("{x} IS NULL OR {x} = ''"))
        }) {
            return truthy_cond(x);
        }
        if let Some(x) = inner
            .find(" IS NOT NULL AND ")
            .map(|idx| &inner[..idx])
            .filter(|x| inner == format!("{x} IS NOT NULL AND {x} <> ''"))
        {
            return falsy_cond(x);
        }
    }
    // Simplify simple `lhs = rhs` into `lhs <> rhs`
    let up = trimmed.to_ascii_uppercase();
    if !up.contains(" AND ")
        && !up.contains(" OR ")
        && !up.starts_with("NOT ")
        && trimmed.matches(" = ").count() == 1
    {
        return trimmed.replacen(" = ", " <> ", 1);
    }
    format!("NOT ({trimmed})")
}

impl SymItem {
    fn into_val(self) -> Result<String, Error> {
        match self {
            SymItem::Val(v) => Ok(v),
            SymItem::Cond(c) => Ok(format!("({c})")),
            SymItem::Quote(items) => {
                let mut parts = Vec::with_capacity(items.len());
                for el in &items {
                    parts.push(format_cypher_literal(el)?);
                }
                Ok(format!("[{}]", parts.join(", ")))
            }
            SymItem::ShieldedQuote(_) => Err(query_err("unexpected shielded quotation as value")),
        }
    }

    fn into_cond(self) -> Result<String, Error> {
        match self {
            SymItem::Cond(c) => Ok(c),
            SymItem::Val(v) => match v.as_str() {
                "true" => Ok("1 = 1".to_string()),
                "false" | "null" => Ok("1 = 0".to_string()),
                _ => Ok(truthy_cond(&v)),
            },
            SymItem::Quote(items) if items.is_empty() => Ok("1 = 0".to_string()),
            SymItem::Quote(_) | SymItem::ShieldedQuote(_) => {
                Err(query_err("quotation in predicate was not executed"))
            }
        }
    }
}

fn pop1(stack: &mut Vec<SymItem>, op: &str) -> Result<SymItem, Error> {
    stack
        .pop()
        .ok_or_else(|| query_err(format!("stack underflow on `{op}` in query predicate")))
}

fn pop2(stack: &mut Vec<SymItem>, op: &str) -> Result<(SymItem, SymItem), Error> {
    let b = pop1(stack, op)?;
    let a = pop1(stack, op)?;
    Ok((a, b))
}

fn pop3(stack: &mut Vec<SymItem>, op: &str) -> Result<(SymItem, SymItem, SymItem), Error> {
    let c = pop1(stack, op)?;
    let b = pop1(stack, op)?;
    let a = pop1(stack, op)?;
    Ok((a, b, c))
}

/// Checks whether a quotation is an execution adapter like `[▶️]`, `[🛡️ ▶️]`, or `[•🛡️ ▶️]`
/// as used in `[[[6 >] [10 <]] [▶️] 💯]`.
fn is_exec_adapter(items: &[Item]) -> bool {
    match items.len() {
        1 => matches!(item_as_word_str(&items[0]), Some("▶️" | "execute")),
        2 => {
            matches!(item_as_word_str(&items[0]), Some("🛡️" | "•🛡️"))
                && matches!(item_as_word_str(&items[1]), Some("▶️" | "execute"))
        }
        _ => false,
    }
}

fn eval_symbolic_steps(
    steps: &[Item],
    stack: &mut Vec<SymItem>,
    depth: usize,
) -> Result<(), Error> {
    if depth > 32 {
        return Err(query_err("predicate nesting depth exceeded"));
    }

    for step in steps {
        match step {
            Item::Int(_) | Item::Float(_) | Item::String(_) | Item::Char(_) => {
                stack.push(SymItem::Val(format_cypher_literal(step)?));
            }
            Item::Nothing => {
                stack.push(SymItem::Quote(Vec::new()));
            }
            Item::Set(s) => {
                let elems: Vec<Item> = s.iter().cloned().map(Item::derive).collect();
                stack.push(SymItem::Quote(elems));
            }
            Item::List(l) => {
                let sub: Vec<Item> = l.iter().cloned().collect();
                // `[var? prop]` shorthand for `var.prop`
                if sub.len() == 2 {
                    if let (Some(v), Some(prop)) = (item_as_var(&sub[0]), item_as_word_str(&sub[1]))
                    {
                        if is_valid_ident(prop) {
                            stack.push(SymItem::Val(format!("{v}.{prop}")));
                            continue;
                        }
                    }
                }
                stack.push(SymItem::Quote(sub));
            }
            Item::Word(w) => {
                let tok = w.data.as_str();

                // 1. Logic variables (`p?`) and dotted property paths (`p?.age`)
                if let Some(v) = parse_var_name(tok) {
                    stack.push(SymItem::Val(v));
                    continue;
                }
                if let Some(qdot) = tok.find("?.") {
                    let var = &tok[..qdot];
                    let prop = &tok[qdot + 2..];
                    if let Some(rest) = prop.strip_prefix("properties.") {
                        return Err(query_err(format!(
                            "attributes are top-level in graph-query: use `{var}?.{rest}` instead of `{tok}`"
                        )));
                    }
                    if is_valid_ident(var) && is_valid_ident(prop) {
                        stack.push(SymItem::Val(format!("{}.{prop}", var.replace('-', "_"))));
                        continue;
                    }
                    return Err(query_err(format!("invalid property reference `{tok}`")));
                }
                if let Some(dot) = tok.find('.') {
                    let left = &tok[..dot];
                    let right = &tok[dot + 1..];
                    if is_valid_ident(left) && !right.is_empty() && !tok.starts_with("•") {
                        return Err(query_err(format!(
                            "invalid expression `{tok}` — query variables end with `?` (did you mean `{left}?.{right}`?)"
                        )));
                    }
                }

                // 2. Stack motion words
                match tok {
                    "👥" => {
                        let a = pop1(stack, tok)?;
                        stack.push(a.clone());
                        stack.push(a);
                        continue;
                    }
                    "•👥" => {
                        let (a, b) = pop2(stack, tok)?;
                        stack.push(a.clone());
                        stack.push(a);
                        stack.push(b);
                        continue;
                    }
                    "over" => {
                        let (a, b) = pop2(stack, tok)?;
                        stack.push(a.clone());
                        stack.push(b);
                        stack.push(a);
                        continue;
                    }
                    "under" => {
                        let (a, b) = pop2(stack, tok)?;
                        stack.push(b.clone());
                        stack.push(a);
                        stack.push(b);
                        continue;
                    }
                    "🔀" => {
                        let (a, b) = pop2(stack, tok)?;
                        stack.push(b);
                        stack.push(a);
                        continue;
                    }
                    "•🔀" => {
                        let (a, b, c) = pop3(stack, tok)?;
                        stack.push(b);
                        stack.push(a);
                        stack.push(c);
                        continue;
                    }
                    "🛟" => {
                        let (a, b, c) = pop3(stack, tok)?;
                        stack.push(b);
                        stack.push(c);
                        stack.push(a);
                        continue;
                    }
                    "⚓" => {
                        let (a, b, c) = pop3(stack, tok)?;
                        stack.push(c);
                        stack.push(a);
                        stack.push(b);
                        continue;
                    }
                    "flip" => {
                        let (a, b, c) = pop3(stack, tok)?;
                        stack.push(c);
                        stack.push(b);
                        stack.push(a);
                        continue;
                    }
                    "🗑️" => {
                        let _ = pop1(stack, tok)?;
                        continue;
                    }
                    "•🗑️" => {
                        let (_, b) = pop2(stack, tok)?;
                        stack.push(b);
                        continue;
                    }
                    "set" => {
                        // `[a b] set` remains a Quote of elements for `contains?` -> `IN [...]`
                        continue;
                    }
                    _ => {}
                }

                // 3. Combinators (`🛡️`, `🎭`, `▶️`, `🪄`, `🐋`, `both`, `both?`, `💯`, `📣`)
                match tok {
                    "🛡️" => {
                        match pop1(stack, tok)? {
                            SymItem::Quote(q) | SymItem::ShieldedQuote(q) => {
                                stack.push(SymItem::ShieldedQuote(q));
                            }
                            other => {
                                return Err(query_err(format!(
                                    "`🛡️` expects a quotation, got {other:?}"
                                )))
                            }
                        }
                        continue;
                    }
                    "•🛡️" | "••🛡️" => {
                        // Preserves top quotation (e.g. `[[even?] [positive?]] [▶️] •🛡️ 💯 ▶️`)
                        continue;
                    }
                    "🎭" => {
                        match pop1(stack, tok)? {
                            SymItem::Quote(mut q) | SymItem::ShieldedQuote(mut q) => {
                                q.push(make_word("☯️"));
                                stack.push(SymItem::Quote(q));
                            }
                            other => {
                                return Err(query_err(format!(
                                    "`🎭` expects a quotation, got {other:?}"
                                )))
                            }
                        }
                        continue;
                    }
                    "▶️" => {
                        match pop1(stack, tok)? {
                            SymItem::ShieldedQuote(q) => {
                                let mut cloned = stack.clone();
                                eval_symbolic_steps(&q, &mut cloned, depth + 1)?;
                                let res = pop1(&mut cloned, "🛡️ ▶️")?;
                                stack.push(res);
                            }
                            SymItem::Quote(q) => {
                                eval_symbolic_steps(&q, stack, depth + 1)?;
                            }
                            // Allow optional trailing `▶️` after `💯` / `📣`
                            SymItem::Cond(c) => stack.push(SymItem::Cond(c)),
                            SymItem::Val(v) => stack.push(SymItem::Val(v)),
                        }
                        continue;
                    }
                    "🪄" => {
                        let prog = pop1(stack, tok)?;
                        let hidden = pop1(stack, tok)?;
                        match prog {
                            SymItem::Quote(q) => eval_symbolic_steps(&q, stack, depth + 1)?,
                            SymItem::ShieldedQuote(q) => {
                                let mut cloned = stack.clone();
                                eval_symbolic_steps(&q, &mut cloned, depth + 1)?;
                                let res = pop1(&mut cloned, "🛡️ 🪄")?;
                                stack.push(res);
                            }
                            _ => return Err(query_err("`🪄` expects a quotation")),
                        }
                        stack.push(hidden);
                        continue;
                    }
                    "🐋" => {
                        let prog = pop1(stack, tok)?;
                        let hidden = pop1(stack, tok)?;
                        match prog {
                            SymItem::Quote(q) => eval_symbolic_steps(&q, stack, depth + 1)?,
                            SymItem::ShieldedQuote(q) => {
                                let mut cloned = stack.clone();
                                eval_symbolic_steps(&q, &mut cloned, depth + 1)?;
                                let res = pop1(&mut cloned, "🛡️ 🐋")?;
                                stack.push(res);
                            }
                            _ => return Err(query_err("`🐋` expects a quotation")),
                        }
                        let surfaced = pop1(stack, tok)?;
                        stack.push(hidden);
                        stack.push(surfaced);
                        continue;
                    }
                    "both" => {
                        let prog = pop1(stack, tok)?;
                        let (a, b) = pop2(stack, tok)?;
                        let (SymItem::Quote(q) | SymItem::ShieldedQuote(q)) = prog else {
                            return Err(query_err("`both` expects a quotation"));
                        };
                        let mut sa = vec![a];
                        eval_symbolic_steps(&q, &mut sa, depth + 1)?;
                        let mut sb = vec![b];
                        eval_symbolic_steps(&q, &mut sb, depth + 1)?;
                        stack.push(pop1(&mut sa, "both")?);
                        stack.push(pop1(&mut sb, "both")?);
                        continue;
                    }
                    "both?" => {
                        let prog = pop1(stack, tok)?;
                        let (a, b) = pop2(stack, tok)?;
                        let (SymItem::Quote(q) | SymItem::ShieldedQuote(q)) = prog else {
                            return Err(query_err("`both?` expects a quotation"));
                        };
                        let ca = eval_quote_to_cond(&q, vec![a], depth + 1)?;
                        let cb = eval_quote_to_cond(&q, vec![b], depth + 1)?;
                        stack.push(SymItem::Cond(format!("(({ca}) AND ({cb}))")));
                        continue;
                    }
                    "💯" | "📣" => {
                        let join_kw = if tok == "💯" { " AND " } else { " OR " };
                        let (list_sym, pred_sym) = pop2(stack, tok)?;
                        let SymItem::Quote(list_items) = list_sym else {
                            return Err(query_err(format!("`{tok}` expects a list below predicate")));
                        };
                        let (SymItem::Quote(pred_steps) | SymItem::ShieldedQuote(pred_steps)) =
                            pred_sym
                        else {
                            return Err(query_err(format!("`{tok}` expects a predicate quotation")));
                        };

                        if list_items.is_empty() {
                            stack.push(SymItem::Cond(
                                if tok == "💯" { "1 = 1" } else { "1 = 0" }.to_string(),
                            ));
                            continue;
                        }

                        let mut conds = Vec::with_capacity(list_items.len());
                        if is_exec_adapter(&pred_steps) {
                            // `[[[6 >] [10 <] [odd?]] [▶️] 💯]`: list of predicate quotations!
                            let base = match stack.last() {
                                Some(SymItem::Val(_)) => Some(stack.pop().unwrap()),
                                _ => None,
                            };
                            for sub_item in &list_items {
                                let Item::List(sub_l) = sub_item else {
                                    return Err(query_err(format!(
                                        "each element in `[...] [▶️] {tok}` must be a quotation"
                                    )));
                                };
                                let sub_steps: Vec<Item> = sub_l.iter().cloned().collect();
                                let init = base.clone().into_iter().collect();
                                conds.push(format!(
                                    "({})",
                                    eval_quote_to_cond(&sub_steps, init, depth + 1)?
                                ));
                            }
                        } else {
                            // `[["Lord" "King"] [contains?] 📣]`: run `pred_steps` on each item!
                            let base = match stack.last() {
                                Some(SymItem::Val(_)) => Some(stack.pop().unwrap()),
                                _ => None,
                            };
                            for elem in &list_items {
                                let mut init: Vec<SymItem> = base.clone().into_iter().collect();
                                eval_symbolic_steps(std::slice::from_ref(elem), &mut init, depth + 1)?;
                                conds.push(format!(
                                    "({})",
                                    eval_quote_to_cond(&pred_steps, init, depth + 1)?
                                ));
                            }
                        }

                        stack.push(SymItem::Cond(format!("({})", conds.join(join_kw))));
                        continue;
                    }
                    _ => {}
                }

                // 4. Arithmetic, transforms, unary & binary predicates
                let low = tok.to_ascii_lowercase();
                match low.as_str() {
                    "+" | "-" | "*" | "/" => {
                        let (a, b) = pop2(stack, tok)?;
                        let va = a.into_val()?;
                        let vb = b.into_val()?;
                        stack.push(SymItem::Val(format!("({va} {tok} {vb})")));
                    }
                    "mod" => {
                        let (a, b) = pop2(stack, tok)?;
                        stack.push(SymItem::Val(format!("({} % {})", a.into_val()?, b.into_val()?)));
                    }
                    "inc" => {
                        let a = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Val(format!("({a} + 1)")));
                    }
                    "dec" => {
                        let a = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Val(format!("({a} - 1)")));
                    }
                    "abs" => {
                        let a = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Val(format!("ABS({a})")));
                    }
                    "lowercase" | "lower" | "tolower" => {
                        let a = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Val(format!("toLower({a})")));
                    }
                    "uppercase" | "upper" | "toupper" => {
                        let a = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Val(format!("toUpper({a})")));
                    }
                    "📏" | "size" | "length" => {
                        let a = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Val(format!("size({a})")));
                    }
                    "id" | "type" | "labels" => {
                        let a = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Val(format!("{low}({a})")));
                    }
                    "☯️" | "not" => {
                        match pop1(stack, tok)? {
                            SymItem::Cond(c) => stack.push(SymItem::Cond(negate_cond(&c))),
                            SymItem::Val(v) => stack.push(SymItem::Cond(falsy_cond(&v))),
                            SymItem::Quote(q) if q.is_empty() => {
                                stack.push(SymItem::Cond("1 = 1".to_string()))
                            }
                            other => {
                                return Err(query_err(format!("cannot apply `☯️` to {other:?}")))
                            }
                        }
                    }
                    "empty?" | "null?" => {
                        let v = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Cond(falsy_cond(&v)));
                    }
                    "something?" | "not-null?" => {
                        let v = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Cond(truthy_cond(&v)));
                    }
                    "zero?" => {
                        let v = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Cond(format!("{v} = 0")));
                    }
                    "positive?" => {
                        let v = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Cond(format!("{v} > 0")));
                    }
                    "negative?" => {
                        let v = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Cond(format!("{v} < 0")));
                    }
                    "even?" => {
                        let v = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Cond(format!("({v} % 2) = 0")));
                    }
                    "odd?" => {
                        let v = pop1(stack, tok)?.into_val()?;
                        stack.push(SymItem::Cond(format!("({v} % 2) <> 0")));
                    }
                    "=" | "==" => {
                        let (a, b) = pop2(stack, tok)?;
                        stack.push(SymItem::Cond(format!("{} = {}", a.into_val()?, b.into_val()?)));
                    }
                    "!=" | "<>" => {
                        let (a, b) = pop2(stack, tok)?;
                        stack.push(SymItem::Cond(format!("{} <> {}", a.into_val()?, b.into_val()?)));
                    }
                    "<" | "<=" | ">" | ">=" => {
                        let (a, b) = pop2(stack, tok)?;
                        stack.push(SymItem::Cond(format!(
                            "{} {tok} {}",
                            a.into_val()?,
                            b.into_val()?
                        )));
                    }
                    "contains?" | "contains" => {
                        let (container, item) = pop2(stack, tok)?;
                        match container {
                            SymItem::Quote(elems) => {
                                let list_lit = SymItem::Quote(elems).into_val()?;
                                let item_val = item.into_val()?;
                                stack.push(SymItem::Cond(format!("{item_val} IN {list_lit}")));
                            }
                            other => {
                                stack.push(SymItem::Cond(format!(
                                    "{} CONTAINS {}",
                                    other.into_val()?,
                                    item.into_val()?
                                )));
                            }
                        }
                    }
                    "in" => {
                        let (item, list) = pop2(stack, tok)?;
                        stack.push(SymItem::Cond(format!(
                            "{} IN {}",
                            item.into_val()?,
                            list.into_val()?
                        )));
                    }
                    "starts?" | "starts-with?" | "starts-with" => {
                        let (target, prefix) = pop2(stack, tok)?;
                        stack.push(SymItem::Cond(format!(
                            "{} STARTS WITH {}",
                            target.into_val()?,
                            prefix.into_val()?
                        )));
                    }
                    "ends?" | "ends-with?" | "ends-with" => {
                        let (target, suffix) = pop2(stack, tok)?;
                        stack.push(SymItem::Cond(format!(
                            "{} ENDS WITH {}",
                            target.into_val()?,
                            suffix.into_val()?
                        )));
                    }
                    "between?" => {
                        let (val, low_b, high_b) = pop3(stack, tok)?;
                        let v = val.into_val()?;
                        let lo = low_b.into_val()?;
                        let hi = high_b.into_val()?;
                        stack.push(SymItem::Cond(format!("({v} >= {lo} AND {v} < {hi})")));
                    }
                    "within?" => {
                        let (val, target, tol) = pop3(stack, tok)?;
                        stack.push(SymItem::Cond(format!(
                            "ABS({} - {}) < {}",
                            val.into_val()?,
                            target.into_val()?,
                            tol.into_val()?
                        )));
                    }
                    "and" => {
                        let (a, b) = pop2(stack, tok)?;
                        stack.push(SymItem::Cond(format!(
                            "({}) AND ({})",
                            a.into_cond()?,
                            b.into_cond()?
                        )));
                    }
                    "or" => {
                        let (a, b) = pop2(stack, tok)?;
                        stack.push(SymItem::Cond(format!(
                            "({}) OR ({})",
                            a.into_cond()?,
                            b.into_cond()?
                        )));
                    }
                    "✅" | "true" => stack.push(SymItem::Val("true".to_string())),
                    "🔳" | "false" => stack.push(SymItem::Val("false".to_string())),
                    "null" => stack.push(SymItem::Val("null".to_string())),
                    _ => {
                        // Bare enum/symbol literal (e.g. `male`, `adventure`)
                        stack.push(SymItem::Val(format!("'{}'", tok.replace('\'', "''"))));
                    }
                }
            }
            other => {
                return Err(Error::expected(fit!("predicate-item"), other.clone()));
            }
        }
    }

    // If a combinator like `🎭` left `[base_val, Quote(q)]` without an explicit trailing `▶️`,
    // run `q` against the stack automatically.
    if matches!(stack.last(), Some(SymItem::Quote(_))) && stack.len() >= 2 {
        let Some(SymItem::Quote(q)) = stack.pop() else {
            unreachable!()
        };
        if !q.is_empty() {
            eval_symbolic_steps(&q, stack, depth + 1)?;
        }
    }

    Ok(())
}

fn eval_quote_to_cond(
    steps: &[Item],
    mut stack: Vec<SymItem>,
    depth: usize,
) -> Result<String, Error> {
    eval_symbolic_steps(steps, &mut stack, depth)?;
    let top = stack
        .pop()
        .ok_or_else(|| query_err("predicate quotation left an empty stack"))?;
    top.into_cond()
}

/// Compiles a unary property predicate `[...]` applied to `target_expr` (e.g. `p.birth_year`).
fn compile_unary_predicate(target_expr: &str, steps: &[Item]) -> Result<String, Error> {
    if steps.is_empty() {
        // `[]` -> truthiness test!
        return Ok(truthy_cond(target_expr));
    }
    eval_quote_to_cond(steps, vec![SymItem::Val(target_expr.to_string())], 0)
}

/// Compiles a `[where [...]]` postfix `kcats` predicate quotation.
fn format_predicate(item: &Item) -> Result<String, Error> {
    let Item::List(l) = item else {
        return Err(query_err("where predicate must be a list"));
    };
    let steps: Vec<Item> = l.iter().cloned().collect();
    if steps.is_empty() {
        return Err(query_err("empty where predicate"));
    }
    eval_quote_to_cond(&steps, Vec::new(), 0)
}

// ---------------------------------------------------------------------------
// Projection / Return / Order-By Formatting
// ---------------------------------------------------------------------------

/// Formats a variable, dotted property (`s?.name`), pair (`[s? name]`), or aggregate expression.
fn format_expr(item: &Item) -> Result<String, Error> {
    match item {
        Item::Word(w) => {
            let s = w.data.as_str();
            if let Some(v) = parse_var_name(s) {
                return Ok(v);
            }
            if let Some(qdot) = s.find("?.") {
                let var = &s[..qdot];
                let prop = &s[qdot + 2..];
                if let Some(rest) = prop.strip_prefix("properties.") {
                    return Err(query_err(format!(
                        "attributes are top-level in graph-query: use `{var}?.{rest}` instead of `{s}`"
                    )));
                }
                if is_valid_ident(var) && is_valid_ident(prop) {
                    return Ok(format!("{}.{prop}", var.replace('-', "_")));
                }
                return Err(query_err(format!("invalid property reference `{s}`")));
            }
            if let Some(dot) = s.find('.') {
                let left = &s[..dot];
                let right = &s[dot + 1..];
                if is_valid_ident(left) && !right.is_empty() {
                    return Err(query_err(format!(
                        "invalid expression `{s}` — query variables end with `?` (did you mean `{left}?.{right}`?)"
                    )));
                }
            }
            if matches!(s, "✅" | "true" | "🔳" | "false" | "null") {
                return format_cypher_literal(item);
            }
            if is_valid_ident(s) {
                return Err(query_err(format!(
                    "unknown return/order variable `{s}` — query variables end with `?` (did you mean `{s}?`?)"
                )));
            }
            format_cypher_literal(item)
        }
        Item::List(l) => {
            let items: Vec<Item> = l.iter().cloned().collect();
            if items.is_empty() {
                return Err(query_err("empty expression in query"));
            }
            // [var? prop] shorthand for `var.prop`
            if items.len() == 2 {
                if let (Some(v), Some(prop)) = (item_as_var(&items[0]), item_as_word_str(&items[1]))
                {
                    if is_valid_ident(prop) {
                        return Ok(format!("{v}.{prop}"));
                    }
                }
            }
            if let Some(head) = item_as_word_str(&items[0]) {
                let head_lower = head.to_ascii_lowercase();
                match head_lower.as_str() {
                    "collect" | "count" | "sum" | "avg" | "min" | "max" => {
                        let fn_sql = match head_lower.as_str() {
                            "collect" => "collect",
                            other => other,
                        };
                        if items.len() == 2 {
                            if item_as_word_str(&items[1]) == Some("*") && head_lower == "count" {
                                return Ok("COUNT(*)".to_string());
                            }
                            let inner = format_expr(&items[1])?;
                            return Ok(format!("{fn_sql}({inner})"));
                        } else if items.len() == 3
                            && item_as_word_str(&items[1])
                                .map(|w| w.eq_ignore_ascii_case("distinct"))
                                .unwrap_or(false)
                        {
                            let inner = format_expr(&items[2])?;
                            return Ok(format!("{fn_sql}(DISTINCT {inner})"));
                        } else {
                            return Err(query_err(format!("invalid `{head}` aggregate arguments")));
                        }
                    }
                    "tolower" | "lower" | "lowercase" if items.len() == 2 => {
                        return Ok(format!("toLower({})", format_expr(&items[1])?))
                    }
                    "toupper" | "upper" | "uppercase" if items.len() == 2 => {
                        return Ok(format!("toUpper({})", format_expr(&items[1])?))
                    }
                    "size" | "length" | "📏" if items.len() == 2 => {
                        return Ok(format!("size({})", format_expr(&items[1])?))
                    }
                    "id" | "type" | "labels" if items.len() == 2 => {
                        return Ok(format!("{head_lower}({})", format_expr(&items[1])?))
                    }
                    _ => {}
                }
            }
            // Fallback: allow postfix scalar expressions in projections/order-by too!
            // e.g. `[total [p?.price p?.qty *]]`
            let mut stack = Vec::new();
            if eval_symbolic_steps(&items, &mut stack, 0).is_ok() && stack.len() == 1 {
                if let SymItem::Val(v) = stack.pop().unwrap() {
                    return Ok(v);
                }
            }
            format_cypher_literal(item)
        }
        _ => format_cypher_literal(item),
    }
}

fn format_node_cypher(var: &str, info: Option<&NodeInfo>, emitted: &mut HashSet<String>) -> String {
    if !emitted.insert(var.to_string()) || info.is_none() {
        return format!("({var})");
    }
    let info = info.unwrap();
    let mut s = format!("({var}");
    if let Some(lbl) = &info.label {
        s.push(':');
        s.push_str(lbl);
    }
    if !info.props.is_empty() {
        s.push_str(" {");
        let pairs: Vec<String> = info
            .props
            .iter()
            .map(|(k, v)| format!("{k}: {v}"))
            .collect();
        s.push_str(&pairs.join(", "));
        s.push('}');
    }
    s.push(')');
    s
}

fn format_edge_cypher(
    edge: &EdgeClause,
    node_info: &HashMap<String, NodeInfo>,
    emitted: &mut HashSet<String>,
) -> String {
    let left = format_node_cypher(&edge.src, node_info.get(&edge.src), emitted);
    let right = format_node_cypher(&edge.dst, node_info.get(&edge.dst), emitted);

    let mut bracket = String::new();
    if let Some(ev) = &edge.edge_var {
        bracket.push_str(ev);
    }
    if !edge.rels.is_empty() {
        bracket.push(':');
        bracket.push_str(&edge.rels.join("|"));
    }
    if let Some(hops) = &edge.hops {
        bracket.push_str(hops);
    }
    if !edge.props.is_empty() {
        if !bracket.is_empty() {
            bracket.push(' ');
        }
        bracket.push('{');
        let pairs: Vec<String> = edge
            .props
            .iter()
            .map(|(k, v)| format!("{k}: {v}"))
            .collect();
        bracket.push_str(&pairs.join(", "));
        bracket.push('}');
    }

    let body = if bracket.is_empty() {
        String::new()
    } else {
        format!("[{bracket}]")
    };

    let arrow = if edge.undirected {
        format!("-{body}-")
    } else {
        format!("-{body}->")
    };
    format!("{left}{arrow}{right}")
}

#[derive(Default)]
struct OptionalBlock {
    nodes: HashMap<String, NodeInfo>,
    node_order: Vec<String>,
    edges: Vec<EdgeClause>,
    wheres: Vec<String>,
}

fn ensure_edge_predicates(
    edge: &mut EdgeClause,
    anon_counter: &mut usize,
    wheres_out: &mut Vec<String>,
) -> Result<(), Error> {
    if edge.predicates.is_empty() {
        return Ok(());
    }
    if edge.edge_var.is_none() {
        *anon_counter += 1;
        edge.edge_var = Some(format!("_eq{}", *anon_counter));
    }
    let ev = edge.edge_var.as_ref().unwrap().clone();
    for (prop, steps) in &edge.predicates {
        let target = format!("{ev}.{prop}");
        wheres_out.push(compile_unary_predicate(&target, steps)?);
    }
    Ok(())
}

/// Compiles a structural `(constraints, returns)` pair into a canonical openCypher string.
pub fn compile_structural_to_cypher(
    constraints_item: Item,
    returns_item: Item,
) -> Result<String, Error> {
    Ok(compile_structural_with_scope(constraints_item, returns_item)?.0)
}

/// Compiles a structural `(constraints, returns)` pair into `(cypher_string, optional_trust_scope)`.
pub fn compile_structural_with_scope(
    constraints_item: Item,
    returns_item: Item,
) -> Result<(String, Option<TrustScopeSpec>), Error> {
    let constraints_list: coll::List = constraints_item.try_fit()?;

    let mut strict_nodes: HashMap<String, NodeInfo> = HashMap::new();
    let mut strict_node_order: Vec<String> = Vec::new();
    let mut strict_edges: Vec<EdgeClause> = Vec::new();
    let mut strict_edge_vars: HashSet<String> = HashSet::new();
    let mut introduced_by_optional: HashSet<String> = HashSet::new();
    let mut optional_blocks: Vec<OptionalBlock> = Vec::new();
    let mut explicit_where_clauses: Vec<String> = Vec::new();
    let mut distinct = false;
    let mut order_by: Vec<String> = Vec::new();
    let mut limit: Option<i64> = None;
    let mut skip: Option<i64> = None;
    let mut trust_scope: Option<TrustScopeSpec> = None;
    let mut anon_edge_counter: usize = 0;

    for clause_item in constraints_list.iter() {
        let Item::List(cl) = clause_item else {
            return Err(query_err("each constraint must be a list"));
        };
        let items: Vec<Item> = cl.iter().cloned().collect();
        if items.is_empty() {
            continue;
        }

        if let Some(kw) = item_as_word_str(&items[0]) {
            match kw.to_ascii_lowercase().as_str() {
                "optional" => {
                    if items.len() < 2 {
                        return Err(query_err("`optional` requires at least one inner clause"));
                    }
                    let mut block = OptionalBlock::default();
                    for sub in &items[1..] {
                        let Item::List(sub_l) = sub else {
                            return Err(query_err("`optional` inner clause must be a list"));
                        };
                        let sub_items: Vec<Item> = sub_l.iter().cloned().collect();
                        if sub_items.is_empty() {
                            continue;
                        }
                        if item_as_word_str(&sub_items[0])
                            .map(|w| w.eq_ignore_ascii_case("where"))
                            .unwrap_or(false)
                        {
                            for p in &sub_items[1..] {
                                block.wheres.push(format_predicate(p)?);
                            }
                        } else if sub_items.len() >= 3
                            && item_as_var(&sub_items[0]).is_some()
                            && item_as_var(sub_items.last().unwrap()).is_some()
                        {
                            let ec = parse_edge_items(&sub_items)?;
                            for endpoint in [&ec.src, &ec.dst] {
                                if !strict_node_order.contains(endpoint)
                                    && !strict_edge_vars.contains(endpoint)
                                {
                                    introduced_by_optional.insert(endpoint.clone());
                                }
                            }
                            block.edges.push(ec);
                        } else {
                            parse_node_items(&sub_items, &mut block.nodes, &mut block.node_order)?;
                        }
                    }
                    optional_blocks.push(block);
                    continue;
                }
                "where" => {
                    if items.len() < 2 {
                        return Err(query_err("`where` requires a predicate list"));
                    }
                    for p in &items[1..] {
                        explicit_where_clauses.push(format_predicate(p)?);
                    }
                    continue;
                }
                "distinct" => {
                    distinct = true;
                    continue;
                }
                "limit" if items.len() == 2 => {
                    limit = Some(items[1].clone().try_fit()?);
                    continue;
                }
                "skip" | "offset" if items.len() == 2 => {
                    skip = Some(items[1].clone().try_fit()?);
                    continue;
                }
                "order-by" if items.len() >= 2 => {
                    parse_order_by(&items[1..], &mut order_by)?;
                    continue;
                }
                "trusted-scope" => {
                    if items.len() < 3 || items.len() > 5 {
                        return Err(query_err(
                            "`trusted-scope` expects `[trusted-scope self_root contacts_stream [extra_streams...] max_hops?]`",
                        ));
                    }
                    let self_root_address = item_as_plain_str(&items[1])?;
                    let (contacts_stream_id, extra_contacts_streams) = match &items[2] {
                        Item::List(cs_list) => {
                            let mut all = Vec::new();
                            for el in cs_list.iter() {
                                let s = item_as_plain_str(el)?;
                                if !s.is_empty() && !all.contains(&s) {
                                    all.push(s);
                                }
                            }
                            if all.is_empty() {
                                (String::new(), Vec::new())
                            } else {
                                let primary = all.remove(0);
                                (primary, all)
                            }
                        }
                        other => (item_as_plain_str(other)?, Vec::new()),
                    };
                    let mut extra_trusted_streams = Vec::new();
                    if items.len() >= 4 && !matches!(&items[3], Item::Nothing) {
                        let extra_list: coll::List = items[3].clone().try_fit()?;
                        for el in extra_list.iter() {
                            extra_trusted_streams.push(item_as_plain_str(el)?);
                        }
                    }
                    let max_hops = if items.len() == 5 {
                        let h: i64 = items[4].clone().try_fit()?;
                        if h < 1 {
                            return Err(query_err("`trusted-scope` max_hops must be >= 1"));
                        }
                        h as usize
                    } else {
                        6
                    };
                    trust_scope = Some(TrustScopeSpec {
                        self_root_address,
                        contacts_stream_id,
                        extra_contacts_streams,
                        extra_trusted_streams,
                        max_hops,
                    });
                    continue;
                }
                _ => {}
            }
        }

        // Edge vs Node constraint
        if items.len() >= 3
            && item_as_var(&items[0]).is_some()
            && item_as_var(items.last().unwrap()).is_some()
        {
            let ec = parse_edge_items(&items)?;
            strict_edge_vars.insert(ec.src.clone());
            strict_edge_vars.insert(ec.dst.clone());
            strict_edges.push(ec);
        } else {
            parse_node_items(&items, &mut strict_nodes, &mut strict_node_order)?;
        }
    }

    // Smart optional promotion: if a variable `v?` was first introduced inside an `optional`
    // edge and later annotated at top level with `[v? Label ...]` (without appearing in any
    // strict edge), attach its NodeInfo (including predicates!) directly onto the optional
    // pattern instead of cross-joining!
    if !introduced_by_optional.is_empty() {
        let mut moved_to_opt = Vec::new();
        for v in &strict_node_order {
            if !strict_edge_vars.contains(v) && introduced_by_optional.contains(v) {
                if let Some(info) = strict_nodes.get(v).cloned() {
                    for b in &mut optional_blocks {
                        let mentions_v = b.edges.iter().any(|e| &e.src == v || &e.dst == v)
                            || b.node_order.contains(v);
                        if mentions_v {
                            let entry = b.nodes.entry(v.clone()).or_default();
                            if entry.label.is_none() {
                                entry.label = info.label.clone();
                            }
                            for (pk, pv) in &info.props {
                                entry.props.entry(pk.clone()).or_insert_with(|| pv.clone());
                            }
                            entry.predicates.extend(info.predicates.clone());
                        }
                    }
                    moved_to_opt.push(v.clone());
                }
            }
        }
        for v in moved_to_opt {
            strict_nodes.remove(&v);
            strict_node_order.retain(|x| x != &v);
        }
    }

    // Collect strict node & edge predicates into `where_clauses` in deterministic order
    let mut where_clauses: Vec<String> = Vec::new();
    let mut emitted_pred_vars: HashSet<String> = HashSet::new();
    for var in &strict_node_order {
        if emitted_pred_vars.insert(var.clone()) {
            if let Some(info) = strict_nodes.get(var) {
                for (prop, steps) in &info.predicates {
                    let target = format!("{var}.{prop}");
                    where_clauses.push(compile_unary_predicate(&target, steps)?);
                }
            }
        }
    }
    for edge in &mut strict_edges {
        ensure_edge_predicates(edge, &mut anon_edge_counter, &mut where_clauses)?;
    }
    where_clauses.extend(explicit_where_clauses);

    // Assemble MATCH patterns
    let mut cypher_lines: Vec<String> = Vec::new();
    let mut emitted_nodes: HashSet<String> = HashSet::new();

    let mut match_patterns: Vec<String> = Vec::new();
    for edge in &strict_edges {
        match_patterns.push(format_edge_cypher(edge, &strict_nodes, &mut emitted_nodes));
    }
    for var in &strict_node_order {
        if !emitted_nodes.contains(var) {
            match_patterns.push(format_node_cypher(
                var,
                strict_nodes.get(var),
                &mut emitted_nodes,
            ));
        }
    }
    if !match_patterns.is_empty() {
        cypher_lines.push(format!("MATCH {}", match_patterns.join(", ")));
    }

    if !where_clauses.is_empty() && !match_patterns.is_empty() {
        cypher_lines.push(format!("WHERE {}", where_clauses.join(" AND ")));
        where_clauses.clear();
    }

    // Assemble OPTIONAL MATCH blocks
    for block in &mut optional_blocks {
        let mut opt_wheres = Vec::new();
        // Compile node predicates belonging only to optional nodes in this block
        let mut block_vars: Vec<String> = block.node_order.clone();
        for edge in &block.edges {
            for ep in [&edge.src, &edge.dst] {
                if !block_vars.contains(ep) {
                    block_vars.push(ep.clone());
                }
            }
        }
        for var in &block_vars {
            if !strict_nodes.contains_key(var) {
                if let Some(info) = block.nodes.get(var) {
                    for (prop, steps) in &info.predicates {
                        let target = format!("{var}.{prop}");
                        opt_wheres.push(compile_unary_predicate(&target, steps)?);
                    }
                }
            }
        }
        for edge in &mut block.edges {
            ensure_edge_predicates(edge, &mut anon_edge_counter, &mut opt_wheres)?;
        }
        opt_wheres.extend(block.wheres.clone());

        let mut opt_patterns = Vec::new();
        let mut merged_nodes = strict_nodes.clone();
        for (k, v) in &block.nodes {
            merged_nodes.insert(k.clone(), v.clone());
        }
        for edge in &block.edges {
            opt_patterns.push(format_edge_cypher(edge, &merged_nodes, &mut emitted_nodes));
        }
        for var in &block.node_order {
            if !emitted_nodes.contains(var) {
                opt_patterns.push(format_node_cypher(
                    var,
                    merged_nodes.get(var),
                    &mut emitted_nodes,
                ));
            }
        }
        if !opt_patterns.is_empty() {
            let mut line = format!("OPTIONAL MATCH {}", opt_patterns.join(", "));
            if !opt_wheres.is_empty() {
                line.push_str(&format!(" WHERE {}", opt_wheres.join(" AND ")));
            }
            cypher_lines.push(line);
        }
    }

    if !where_clauses.is_empty() {
        cypher_lines.push(format!("WHERE {}", where_clauses.join(" AND ")));
    }

    // Assemble RETURN projection
    let return_parts = format_returns(returns_item)?;
    if return_parts.is_empty() {
        return Err(query_err("returns projection cannot be empty"));
    }
    let dist_kw = if distinct { "DISTINCT " } else { "" };
    cypher_lines.push(format!("RETURN {dist_kw}{}", return_parts.join(", ")));

    if !order_by.is_empty() {
        cypher_lines.push(format!("ORDER BY {}", order_by.join(", ")));
    }
    if let Some(lim) = limit {
        cypher_lines.push(format!("LIMIT {lim}"));
    }
    if let Some(sk) = skip {
        cypher_lines.push(format!("SKIP {sk}"));
    }

    Ok((cypher_lines.join("\n"), trust_scope))
}

fn parse_order_by(items: &[Item], out: &mut Vec<String>) -> Result<(), Error> {
    for item in items {
        match item {
            Item::List(l) => {
                let sub: Vec<Item> = l.iter().cloned().collect();
                if sub.len() == 2 {
                    if let Some(dir) = item_as_word_str(&sub[1]) {
                        let d_up = dir.to_ascii_uppercase();
                        if d_up == "ASC" || d_up == "DESC" {
                            out.push(format!("{} {d_up}", format_expr(&sub[0])?));
                            continue;
                        }
                    }
                }
                // Nested list of order specs: `[[a?.last asc] [a?.first asc]]`
                if sub.iter().all(|x| matches!(x, Item::List(_))) {
                    parse_order_by(&sub, out)?;
                } else {
                    out.push(format_expr(item)?);
                }
            }
            _ => out.push(format_expr(item)?),
        }
    }
    Ok(())
}

fn format_returns(returns_item: Item) -> Result<Vec<String>, Error> {
    match &returns_item {
        Item::Assoc(a) => {
            let mut parts = Vec::with_capacity(a.len());
            for (k, v) in a.iter() {
                let alias = match k {
                    assoc::KeyItem::Word(w) => w.data.to_string(),
                    assoc::KeyItem::String(s) => s.clone(),
                    assoc::KeyItem::Int(i) => format!("col_{i}"),
                    other => return Err(Error::expected(fit!("return-alias"), other.clone())),
                };
                if !is_valid_ident(&alias) {
                    return Err(query_err(format!("invalid return alias: {alias}")));
                }
                let expr = format_expr(v)?;
                parts.push(format!("{expr} AS {alias}"));
            }
            Ok(parts)
        }
        Item::List(l) => {
            let items: Vec<Item> = l.iter().cloned().collect();
            if items.is_empty() {
                return Ok(Vec::new());
            }
            // Check whether every element is an `[alias expr]` pair where `alias` is a plain
            // non-variable, non-aggregate identifier (e.g. `[[person s?.name] [parents [collect p?.name]]]`).
            let is_pair_list = items.iter().all(|el| {
                if let Item::List(pair) = el {
                    if pair.len() == 2 {
                        if let Some(w) = item_as_word_str(&pair[0]) {
                            let low = w.to_ascii_lowercase();
                            return is_valid_ident(w)
                                && parse_var_name(w).is_none()
                                && !w.contains("?.")
                                && !matches!(
                                    low.as_str(),
                                    "collect"
                                        | "count"
                                        | "sum"
                                        | "avg"
                                        | "min"
                                        | "max"
                                        | "tolower"
                                        | "toupper"
                                        | "lowercase"
                                        | "uppercase"
                                        | "size"
                                        | "id"
                                        | "type"
                                        | "labels"
                                );
                        }
                        if matches!(&pair[0], Item::String(s) if is_valid_ident(s)) {
                            return true;
                        }
                    }
                }
                false
            });

            if is_pair_list {
                let mut parts = Vec::with_capacity(items.len());
                for el in &items {
                    let Item::List(pair) = el else { unreachable!() };
                    let alias = match &pair[0] {
                        Item::Word(w) => w.data.to_string(),
                        Item::String(s) => s.to_string(),
                        _ => unreachable!(),
                    };
                    let expr = format_expr(&pair[1])?;
                    parts.push(format!("{expr} AS {alias}"));
                }
                Ok(parts)
            } else {
                let mut parts = Vec::with_capacity(items.len());
                for el in &items {
                    parts.push(format_expr(el)?);
                }
                Ok(parts)
            }
        }
        other => Err(Error::expected(fit!("returns-list"), other.clone())),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::serialize;

    fn compile_str(constraints_src: &str, returns_src: &str) -> Result<String, Error> {
        let c_parsed = serialize::parse(constraints_src.to_string())?;
        let r_parsed = serialize::parse(returns_src.to_string())?;
        compile_structural_to_cypher(c_parsed[0].clone(), r_parsed[0].clone())
    }

    #[test]
    fn default_name_matching_and_no_4_arity() {
        let cypher = compile_str(
            r#"[[topic? Topic "adventure"] [book? Book] [book? about topic?]]"#,
            r#"[[title book?.name]]"#,
        )
        .unwrap();
        assert_eq!(
            cypher,
            "MATCH (book:Book)-[:about]->(topic:Topic {name: 'adventure'})\nRETURN book.name AS title"
        );

        // 4-arity node constraint should be rejected
        assert!(compile_str(
            r#"[[p? Person "Alice" [[age 30]]]]"#,
            r#"[[name p?.name]]"#
        )
        .is_err());
    }

    #[test]
    fn truthiness_falsiness_and_postfix_predicates() {
        // [] -> truthiness, [☯️] -> falsiness, [20 >] -> > 20, ["Alice" =] -> = 'Alice'
        let cypher = compile_str(
            r#"[[p? Person [[birth_date []]
                            [death_date [☯️]]
                            [age [20 >]]
                            [first_name ["Alice" =]]
                            [city [["Boulder" "Denver"] 🔀 contains?]]]]]"#,
            r#"[[name p?.name]]"#,
        )
        .unwrap();
        assert_eq!(
            cypher,
            "MATCH (p:Person)\nWHERE (p.birth_date IS NOT NULL AND p.birth_date <> '') AND (p.death_date IS NULL OR p.death_date = '') AND p.age > 20 AND p.first_name = 'Alice' AND p.city IN ['Boulder', 'Denver']\nRETURN p.name AS name"
        );
    }

    #[test]
    fn combinator_every_and_any_predicates() {
        // Exact nested combinator structure from kcats.org:18585!
        let cypher = compile_str(
            r#"[[n? Metric [[val [[[[[6 >] [10 <] [odd?]] [▶️] 💯] [even?]] [▶️] 📣]]]]]"#,
            r#"[[v n?.val]]"#,
        )
        .unwrap();
        assert_eq!(
            cypher,
            "MATCH (n:Metric)\nWHERE ((((n.val > 6) AND (n.val < 10) AND ((n.val % 2) <> 0))) OR ((n.val % 2) = 0))\nRETURN n.val AS v"
        );
    }

    #[test]
    fn multi_var_postfix_where_and_edge_predicates() {
        let cypher = compile_str(
            r#"[[a? Person "Alice"]
                [b? Person]
                [a? rel? knows [[trust [5 >=]] [nature "friends"]] b?]
                [where [b?.id a?.id = ☯️] [b?.score 2 * 100 >=]]]"#,
            r#"[[friend b?.name] [trust rel?.trust]]"#,
        )
        .unwrap();
        assert_eq!(
            cypher,
            "MATCH (a:Person {name: 'Alice'})-[rel:knows {nature: 'friends'}]->(b:Person)\nWHERE rel.trust >= 5 AND b.id <> a.id AND (b.score * 2) >= 100\nRETURN b.name AS friend, rel.trust AS trust"
        );
    }
    #[test]
    fn helpful_errors_on_typos_and_nested_properties() {
        // Forgot `?` on `[book]` in returns
        let err1 = compile_str(r#"[[book? Book]]"#, r#"[book]"#).unwrap_err();
        assert!(format!("{:?}", err1.reason()).contains("book?"));

        // Forgot `?` before `.` (`book.name`)
        let err2 = compile_str(r#"[[book? Book]]"#, r#"[book.name]"#).unwrap_err();
        assert!(format!("{:?}", err2.reason()).contains("book?.name"));

        // Nested `properties` (`[[properties [[year [1900 >]]]]]` or `book?.properties.year`)
        // returns an immediate helpful error instead of hanging!
        let err3 = compile_str(
            r#"[[book? Book [[properties [[year [1900 >]]]]]]]"#,
            r#"[book?.name book?.properties.year]"#,
        )
        .unwrap_err();
        assert!(format!("{:?}", err3.reason()).contains("top-level"));

        let err4 = compile_str(
            r#"[[book? Book [[year [1900 >]]]]]"#,
            r#"[book?.name book?.properties.year]"#,
        )
        .unwrap_err();
        assert!(format!("{:?}", err4.reason()).contains("book?.year"));
    }

    #[test]
    fn trusted_scope_and_var_length_edge_props() {
        let c_parsed = serialize::parse(
            r#"[[trusted-scope "alice_root_b64" "contacts_sid" ["vault_sid" "media_sid"] 5]
                [me? SubverseIdentity [[address "alice_root_b64"]]]
                [peer? SubverseIdentity]
                [me? r? introduced [1 5] [[can_introduce ✅]] peer?]]"#
                .to_string(),
        )
        .unwrap();
        let r_parsed =
            serialize::parse(r#"[[addr peer?.address] [asserter peer?._asserter]]"#.to_string())
                .unwrap();
        let (cypher, scope) =
            compile_structural_with_scope(c_parsed[0].clone(), r_parsed[0].clone()).unwrap();
        assert_eq!(
            cypher,
            "MATCH (me:SubverseIdentity {address: 'alice_root_b64'})-[r:introduced*1..5 {can_introduce: true}]->(peer:SubverseIdentity)\nRETURN peer.address AS addr, peer._asserter AS asserter"
        );
        assert_eq!(
            scope,
            Some(TrustScopeSpec {
                self_root_address: "alice_root_b64".to_string(),
                contacts_stream_id: "contacts_sid".to_string(),
                extra_contacts_streams: vec![],
                extra_trusted_streams: vec!["vault_sid".to_string(), "media_sid".to_string()],
                max_hops: 5,
            })
        );
    }
}
