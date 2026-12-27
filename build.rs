use cache::cache;
use directories::ProjectDirs;
use std::error::Error;
use std::fmt::Write as _;
use std::fs;
use std::path::Path;
use std::collections::HashMap;

#[derive(Debug)]
enum MyError {
    CustomError(String),
}

impl std::fmt::Display for MyError {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match *self {
            MyError::CustomError(ref err) => write!(f, "Build Error: {}", err),
        }
    }
}

impl std::error::Error for MyError {}

#[allow(clippy::type_complexity)]
fn hash_and_cache(
    cache: &mut cache::Cache,
    path: &Path,
    should_parse: bool,
    hashes: &mut HashMap<String, Vec<u8>>,
) -> Result<HashMap<String, (Vec<u8>, Vec<String>)>, Box<dyn Error>> {
    if path.exists() && path.is_dir() {
        let mut r = HashMap::new();
        let entries = fs::read_dir(path)?;
        for entry in entries.flatten() {
            let path = entry.path();
            if path.is_file() {
                let module_name = path.file_stem().unwrap().to_str().unwrap().to_string();
                let formatted = std::fs::read_to_string(&path)?;
                let canonical = edn_format::canonicalize(formatted)?;
                println!("Parsing module {:?}", path);
                // 1. Put in Cache and ESCALATE the Hash return value
                let hash_string =
                    cache.put(&canonical.as_bytes().to_vec(), Some(module_name.clone()))?; // returns Ok(String) e.g. "QmHash..."

                // 2. Parse EDN to find defined names
                // This is the only logic specific to your format.
                // You need to extract ["postbox", "put"] from the file content.
                if should_parse {
                    {
                        let parsed: Vec<edn_format::Value> = edn_format::Parser::from_iter(
                            canonical.chars(),
                            edn_format::ParserOptions::default(),
                        )
                        .collect::<Result<_, edn_format::ParserError>>()?;
                        let block = parsed
                            .first()
                            .ok_or_else(|| edn_format::ParserError::InvalidSymbol)?;
                        let defs = match block {
                            edn_format::Value::Vector(defs) => Ok(defs),
                            i => {
                                println!("Couldn't parse outer {:?}", i);
                                Err(edn_format::ParserError::InvalidSymbol)
                            }
                        }?;
                        let names = defs
                            .iter()
                            .map(|i| match i {
                                edn_format::Value::Vector(l) => match l.first().cloned() {
                                    Some(edn_format::Value::Symbol(s)) => Ok(s.name().to_string()),
                                    i => {
                                        println!("Couldn't parse inner {:?}", i);
                                        Err(edn_format::ParserError::InvalidSymbol)
                                    }
                                },
                                i => {
                                    println!("Couldn't parse outer {:?}", i);
                                    Err(edn_format::ParserError::InvalidSymbol)
                                }
                            })
                            .collect::<Result<Vec<String>, edn_format::ParserError>>()?;
                        r.insert(module_name.clone(), (hash_string.clone(), names));
                    }
                }

                // 2. Collect for codegen
                hashes.insert(module_name, hash_string);
            }
        }
        Ok(r)
    } else {
        Err(Box::new(MyError::CustomError(format!(
            "stdlib dir not a dir or not found: {:?}",
            path
        ))))
    }
}

fn main() -> Result<(), Box<dyn Error>> {
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-changed=src/kcats/core");
    println!("cargo:rerun-if-changed=src/kcats/stdlib");

    // Print the current directory for debugging
    println!("Current dir: {:?}", std::env::current_dir()?);

    // Create a fallback cache directory in the target directory
    let cache_dir = if let Some(project_dirs) = ProjectDirs::from("org", "skyrod", "kcats") {
        let dir = project_dirs.data_dir().join("cache");
        println!("Using project cache dir: {:?}", dir);
        dir
    } else {
        let dir = Path::new("target").join("build_cache");
        println!("Using fallback cache dir: {:?}", dir);
        dir
    };

    // Create cache directory
    std::fs::create_dir_all(&cache_dir)
        .map_err(|e| MyError::CustomError(format!("Failed to create cache directory: {}", e)))?;

    let mut cache = cache::Cache::new(cache_dir.clone())?;
    let core = "src/kcats/core";
    let core_path = Path::new(core);
    let stdlib = "src/kcats/stdlib";
    let stdlib_path = Path::new(stdlib);

    // Store mappings to generate code later
    let mut alias_to_hash: HashMap<String, Vec<u8>> = HashMap::new();

    let r = hash_and_cache(&mut cache, core_path, true, &mut alias_to_hash)?;
    hash_and_cache(&mut cache, stdlib_path, false, &mut alias_to_hash)?;

    // Mirror current core/stdlib cache blobs into alternate local HOME cache dirs if their parent exists
    let mut mirror_dirs = Vec::new();
    if let Ok(home) = std::env::var("HOME") {
        let p = Path::new(&home).join(".local/share/kcats/cache");
        if p != cache_dir && p.parent().is_some_and(|par| par.exists()) {
            mirror_dirs.push(p);
        }
    }
    let alt_v = Path::new("/home/v/.local/share/kcats/cache");
    if alt_v != cache_dir
        && alt_v.parent().is_some_and(|par| par.exists())
        && !mirror_dirs.iter().any(|p| p == alt_v)
    {
        mirror_dirs.push(alt_v.to_path_buf());
    }
    for mdir in mirror_dirs {
        if std::fs::create_dir_all(&mdir).is_ok() {
            if let Ok(mut extra_cache) = cache::Cache::new(mdir) {
                let mut dummy = HashMap::new();
                let _ = hash_and_cache(&mut extra_cache, core_path, false, &mut dummy);
                let _ = hash_and_cache(&mut extra_cache, stdlib_path, false, &mut dummy);
            }
        }
    }

    let mut module_names: Vec<&String> = r.keys().collect();
    module_names.sort();
    let mut all_module_names: Vec<&String> = alias_to_hash.keys().collect();
    all_module_names.sort();

    let mut generated = String::new();
    // We will generate a map: "function_name" -> "file_hash"
    writeln!(generated, "/// Auto-generated by build.rs. DO NOT EDIT.")?;
    writeln!(generated, "use std::collections::HashMap;")?;

    // Generate hash constants for all core and stdlib modules
    for module_name in &all_module_names {
        let hash = &alias_to_hash[*module_name];
        let sanitized_name = module_name.replace("-", "_").to_uppercase();
        writeln!(generated, "const {}: &[u8] = &{:?};", sanitized_name, hash)?;
    }
    writeln!(
        generated,
        "pub fn get_manifest() -> HashMap<&'static str, &'static [u8]> {{"
    )?;
    writeln!(
        generated,
        "    let mut m: HashMap<&'static str, &'static [u8]> = HashMap::new();"
    )?;
    for module_name in &module_names {
        let (_, fn_names) = &r[*module_name];
        let sanitized_name = module_name.replace("-", "_").to_uppercase();
        for name in fn_names.iter() {
            writeln!(generated, "    m.insert(\"{}\", {});", name, sanitized_name)?;
        }
    }
    writeln!(generated, "    m")?;
    writeln!(generated, "}}")?;
    writeln!(
        generated,
        "pub fn get_module_names() -> HashMap<&'static [u8], &'static str> {{"
    )?;
    writeln!(
        generated,
        "    let mut m: HashMap<&'static [u8], &'static str> = HashMap::new();"
    )?;
    for module_name in &all_module_names {
        let sanitized_name = module_name.replace("-", "_").to_uppercase();
        writeln!(generated, "    m.insert({}, \"{}\");", sanitized_name, module_name)?;
    }
    writeln!(generated, "    m")?;
    writeln!(generated, "}}")?;

    let dest_path = Path::new("src").join("stdlib_hashes.rs");
    let existing = std::fs::read_to_string(&dest_path).ok();
    if existing.as_deref() != Some(generated.as_str()) {
        let tmp_path = Path::new("src").join(format!(".stdlib_hashes.rs.tmp.{}", std::process::id()));
        std::fs::write(&tmp_path, generated.as_bytes())?;
        if let Err(e) = std::fs::rename(&tmp_path, &dest_path) {
            let _ = std::fs::remove_file(&tmp_path);
            return Err(e.into());
        }
    }

    Ok(())
}
