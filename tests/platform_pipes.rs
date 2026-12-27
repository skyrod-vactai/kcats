use cache::cache::Cache;
use kcats::axiom;
use kcats::config::PlatformConfig;
use kcats::serialize::{self, Emit};
use kcats::types::container::environment::Environment;
use kcats::types::container::pipe::platform::{
    NetworkSnapshot, PlatformStateHub, PowerSnapshot,
};
use std::sync::Arc;
use std::time::Duration;

fn eval_str(env: &mut Environment, code: &str) -> String {
    serialize::parse_input(env, code.to_string()).expect("parse kcats");
    let taken = std::mem::take(env);
    let rt = tokio::runtime::Runtime::new().unwrap();
    *env = rt.block_on(axiom::eval(taken));
    env.stack.to_list().iter().emit()
}

#[test]
fn platform_watch_pipes_snapshot_attend_and_sandbox() {
    kcats::config::configure_platform();
    let cfg = PlatformConfig::get().unwrap();
    let hub = Arc::new(PlatformStateHub::new(
        NetworkSnapshot {
            online: true,
            metered: false,
            saver: false,
            kind: Some("wifi".to_string()),
        },
        PowerSnapshot {
            source: "battery".to_string(),
            level: Some(88),
            charging: false,
            saver: false,
        },
    ));
    let db_path = cfg.database.unwrap().as_ref().clone();
    let cache_dir = directories::ProjectDirs::from("org", "skyrod", "kcats")
        .unwrap()
        .data_dir()
        .join("cache");
    PlatformConfig::init_with_hub(db_path, Cache::new(cache_dir).unwrap(), hub.clone()).unwrap();

    // 1. Immediate non-blocking snapshot on first `📤`
    let mut env = Environment::default();
    let out = eval_str(
        &mut env,
        "platform [network] 🔍 📤 •🗑️ [kind] 🔍",
    );
    assert_eq!(out.trim(), "wifi");

    // 2. Subsequent `📤` / `attend` awaits actual OS state updates and coalesces intermediate states
    let mut env2 = Environment::default();
    let _ = eval_str(&mut env2, "platform [power] 🔍 📤 🗑️"); // consume initial snapshot (pipe stays on ToS)

    let updater_hub = hub.clone();
    std::thread::spawn(move || {
        std::thread::sleep(Duration::from_millis(40));
        updater_hub.update_power(PowerSnapshot {
            source: "battery".to_string(),
            level: Some(42),
            charging: true,
            saver: true,
        });
    });

    let out2 = eval_str(&mut env2, "🎁 attend second [level] 🔍");
    assert_eq!(out2.trim(), "42");

    // 3. `functional` strips `platform`, while explicit pipe capability passing works!
    let mut env3 = Environment::default();
    let blocked = eval_str(
        &mut env3,
        "functional [[platform] [[reason] 🔍] 🩹 ▶️] confine",
    );
    assert!(blocked.contains("word is not defined"), "got: {blocked}");

    let mut env4 = Environment::default();
    let cap_passed = eval_str(
        &mut env4,
        "platform [network] 🔍 functional [📤 •🗑️ [online?] 🔍] confine",
    );
    assert_eq!(cap_passed.trim(), "✅");

    // 4. `configure_platform()` and `materialize::eval_snippet_on_entity` must NOT panic
    // when `$HOME` is unset (e.g. Android Zygote) and must NOT overwrite host `PlatformConfig`!
    let custom_db = std::path::PathBuf::from("/tmp/subverse_host_preserve_test.db");
    let cache_dir2 = directories::ProjectDirs::from("org", "skyrod", "kcats")
        .unwrap()
        .data_dir()
        .join("cache");
    PlatformConfig::init_with_hub(
        custom_db.clone(),
        Cache::new(cache_dir2).unwrap(),
        hub.clone(),
    )
    .unwrap();
    let prev_home = std::env::var_os("HOME");
    std::env::remove_var("HOME");
    kcats::config::configure_platform();
    let rt = tokio::runtime::Runtime::new().unwrap();
    let snip = rt
        .block_on(
            kcats::types::container::pipe::materialize::eval_snippet_on_entity(
                None,
                r#"[[type Note] [name "ok"]] association"#,
                500,
            ),
        )
        .expect("snippet evaluation succeeds without $HOME");
    if let Some(h) = prev_home {
        std::env::set_var("HOME", h);
    }
    assert!(snip.is_some());
    assert_eq!(
        PlatformConfig::get()
            .unwrap()
            .database
            .unwrap()
            .as_ref(),
        &custom_db
    );
}
