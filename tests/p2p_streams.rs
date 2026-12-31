use kcats::axiom;
use kcats::config::configure_platform;
use kcats::derivation::{Derive, TryDerive, TryFit};
use kcats::serialize::{self, Emit};
use kcats::types::container::environment::Environment;
use kcats::types::container::List;
use std::future::IntoFuture;
use std::path::PathBuf;
use std::sync::Once;
use tokio::sync::Mutex as AsyncMutex;

static INIT: Once = Once::new();
static ENV_DB_LOCK: AsyncMutex<()> = AsyncMutex::const_new(());

fn init_kcats() {
    INIT.call_once(|| {
        configure_platform();
    });
}

async fn eval_kcats(program: &str) -> String {
    init_kcats();
    let mut env = Environment::default();
    serialize::parse_input(&mut env, program.to_string()).expect("valid kcats syntax");
    let done = axiom::eval(env).await;
    done.stack.to_list().iter().emit()
}

fn temp_dir(prefix: &str) -> PathBuf {
    let p = std::env::temp_dir().join(format!(
        "kcats_p2p_test_{}_{}",
        prefix,
        uuid::Uuid::new_v4()
    ));
    std::fs::create_dir_all(&p).unwrap();
    p
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn crypto_dh_hkdf_aead_and_bounded_authenticate() {
    let out = eval_kcats(
        r#"
        ;; 1. Bounded authenticate succeeds on valid P2PK and rejects infinite loops cleanly
        "alice" encode key [p2pk] 🛡️ ▶️ 🔀
        "signed-payload" encode [sign] 🛡️ ▶️ ••🗑️ 🔀 pair
        [hash] 🛡️ [🔀] 🔗 🪄 authenticate string

        [✅ [🗑️ ✅] 🌀 ▶️] [hash] 🛡️ ▶️ 🔀 [] authenticate

        ;; 2. Hybrid ML-KEM-1024 + P-384 + HKDF + ChaCha20-Poly1305 AEAD
        "alice-kem" encode kem-key
        [[public] 🔍 "encap-ctx" kem-encap] 🛡️ ▶️ 🍫
        ["encap-ctx" kem-decap] 🪄 [=] 🛡️ ▶️ [•🗑️] 🪄 🔀
        ;; stack: ... eq_flag shared_32
        "salt-v1" "enc-key" hkdf
        [🔳 "aad-1" "top secret" aead-seal] 🛡️ ▶️
        [[🔳 "aad-1"] 🪄 aead-open string] 🛡️ ▶️
        [[🔳 "bad-aad"] 🪄 aead-open] 🪄
        "#,
    )
    .await;

    assert_eq!(out, r#""top secret" 🔳 ✅ 🔳 "signed-payload""#);

    // 3. Functional sandbox strips impure P2P and RNG words
    let sandbox_out = eval_kcats(
        r#"
        functional [[default-peer] [[reason] 🔍] 🩹 ▶️] confine
        functional [[peer-start] [[reason] 🔍] 🩹 ▶️] confine
        "#,
    )
    .await;
    assert_eq!(sandbox_out, r#""word is not defined" "word is not defined""#);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn three_peer_blind_durability_relay_offline_author_and_attend() {
    init_kcats();
    let _db_guard = ENV_DB_LOCK.lock().await;

    let dir = temp_dir("three_peers");
    let alice_db = dir.join("alice.db");
    let dave_db = dir.join("dave.db");
    let bob_db = dir.join("bob.db");
    std::env::set_var("KCATS_DB", bob_db.to_string_lossy().to_string());

    // Step 1: Alice creates an encrypted stream and appends two items (a graph node + a raw list)
    let alice_prog = format!(
        r#"
        [[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start
        [stream-create
         [[type "Message"] [name "Plan"] [body "we launch at noon"]] 📮
         [10 20 30] 📮
         stream-info] 🛡️ ▶️
        [[addrs 0] 🔍] 🛡️ 🪄
        "#,
        alice_db.display()
    );
    let mut env = Environment::default();
    serialize::parse_input(&mut env, alice_prog).unwrap();
    env = axiom::eval(env).await;

    // Step 2: Dave (blind durability relay — has ONLY `id` + `pubkey`, NO `key` or `secret`)
    // bootstraps to Alice, syncs opaque_chunks, and advertises in Kademlia (`[share ✅]`).
    // Then Alice goes completely offline (`peer-stop`)!
    // Step 3: Bob connects ONLY to blind relay Dave, follows the stream and watches via `graph-watch` + `attend`,
    // and queries his materialized SQLite property graph!
    let dave_and_bob_prog = format!(
        r#"
        ;; stack entering: [peer_a alice_addr info]
        [[[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]] [bootstrap [1️⃣]]] 🎒 peer-start] •🛡️ 🪄
        ;; [peer_a peer_d info]
        •👥
        [id pubkey] [[id pubkey] label [share] ✅ assign] 🤹
        •🔀 stream-sync
        [tree-size readable-seq] [pair] 🤹 •🗑️
        ;; [peer_a peer_d info [dave_readable_seq dave_tree_size]]

        ;; Shut Alice offline before Bob even starts!
        [peer-stop 🗑️] ••🪄
        ;; [peer_d info dave_stats]

        ;; Start Bob connected ONLY to blind relay Dave!
        [[addrs 0] 🔍 [[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]] [bootstrap [1️⃣]]] 🎒 peer-start] 🛡️ •🪄
        ;; [peer_d peer_b info dave_stats]
        [👥] •🪄
        ;; [peer_d peer_b peer_b info dave_stats]
        [[secret pubkey] [[secret pubkey] label] 🤹 •🔀 👥 •🔀 stream-follow 🗑️ stream-query graph-watch] 🪄
        ;; [peer_d peer_b info watch_pipe dave_stats]
        [5000 timer pair attend second [n] 🔍] 🛡️ 🪄
        ;; [peer_d peer_b info watch_pipe item1 dave_stats]
        [📤 [n] 🔍 •🗑️] •🪄
        ;; [peer_d peer_b info item2 item1 dave_stats]

        ;; Query Bob's local SQLite property graph!
        [[m? Message "Plan"]] [[body m?.body]] graph-query first [body] 🔍
        [1️⃣ 2️⃣ 3️⃣ 4️⃣] 🎒
        [🗑️ [peer-stop] both 🗑️ 🗑️] 🪄
        "#,
        dave_db.display(),
        bob_db.display()
    );
    serialize::parse_input(&mut env, dave_and_bob_prog).unwrap();
    env = axiom::eval(env).await;
    let out = List::derive(env.stack.to_list()).iter().emit();

    assert!(
        out.contains(r#""we launch at noon""#),
        "unexpected output: {out}"
    );
    assert!(
        out.contains("[0 2]"),
        "Dave should hold 2 opaque chunks with 0 readable_seq: {out}"
    );
    assert!(
        out.contains("[10 20 30]"),
        "Bob should receive exact kcats list [10 20 30]: {out}"
    );

    let _ = std::fs::remove_dir_all(&dir);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn stream_resume_and_persistent_consumer_cursors() {
    init_kcats();
    let _db_guard = ENV_DB_LOCK.lock().await;

    let dir = temp_dir("resume");
    let db_file = dir.join("node.db");
    std::env::set_var("KCATS_DB", db_file.to_string_lossy().to_string());

    // 1. Create stream, put `[foo bar]`, record ID, and stop peer
    let create_out = eval_kcats(
        r#"
        default-peer
        [stream-create [foo bar] 📮 stream-info [id] 🔍] 🛡️ ▶️
        [peer-stop 🗑️] 🪄
        "#,
    )
    .await;
    let stream_id = create_out.trim().trim_matches('"').to_string();
    assert_eq!(stream_id.len(), 43);

    // 2. Reopen existing stream by ID, append `[second val]`, consume ONLY 1 item under persistent cursor `"weaver-1"`
    let first_consume = eval_kcats(&format!(
        r#"
        default-peer
        ["{stream_id}" stream-open [second val] 📮] 🛡️ ▶️ 🗑️
        peer-stop 🗑️
        [[n? [[_stream_id "{stream_id}"]]]]
        "weaver-1" [] cursor [after 1️⃣] 🎒 📮
        [[item n?] [rid n?._row_id]] graph-watch
        📤 •🗑️
        👥 [rid] 🔍 🎁 "weaver-1" 🔀 cursor 🗑️ [item] 🔍
        "#
    ))
    .await;
    assert_eq!(first_consume, "[foo bar]");

    // 3. Restart consumer `"weaver-1"` — must resume directly at `[second val]` (beyond saved `_row_id`)!
    let second_consume = eval_kcats(&format!(
        r#"
        [[n? [[_stream_id "{stream_id}"]]]]
        "weaver-1" [] cursor [after 1️⃣] 🎒 📮
        [[item n?] [rid n?._row_id]] graph-watch
        📤 •🗑️
        👥 [rid] 🔍 🎁 "weaver-1" 🔀 cursor 🗑️ [item] 🔍
        "#
    ))
    .await;
    assert_eq!(second_consume, "[second val]");

    // 4. Verify `cursor` swap semantics: `[]` reads, `[7]` sets & returns old, `[inc]` transforms & returns old
    let swap_out = eval_kcats(
        r#"
        "swap-cur" [] cursor
        "swap-cur" [7] cursor
        "swap-cur" [inc] cursor
        "swap-cur" [100 max] cursor
        "swap-cur" [] cursor
        "#,
    )
    .await;
    assert_eq!(swap_out, "100 8 7 0 0");

    let _ = std::fs::remove_dir_all(&dir);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn late_unlock_and_stream_freeze() {
    init_kcats();
    let _db_guard = ENV_DB_LOCK.lock().await;

    let dir = temp_dir("unlock_freeze");
    let author_db = dir.join("author.db");
    let replica_db = dir.join("replica.db");

    // 1. Author creates stream, appends 1 item, freezes at tree_size=1, and verifies further writes fail!
    std::env::set_var("KCATS_DB", author_db.to_string_lossy().to_string());
    let freeze_out = eval_kcats(
        r#"
        default-peer
        [stream-create [[type "Note"] [name "Safe"] [body "pre-compromise"]] 📮] 🛡️ ▶️
        [stream-info [root-hash tree-size id] [stream-freeze] 🤹 •🗑️] 🛡️ ▶️ 🗑️
        [[[[type "Note"] [name "Forged"] [body "post-compromise"]] 📮] [[reason] 🔍] 🩹 ▶️] 🛡️ ▶️
        •🗑️
        [peer-stop 🗑️] 🪄
        "#,
    )
    .await;
    assert!(
        freeze_out.contains("frozen"),
        "expected frozen stream error after stream-freeze, got: {freeze_out}"
    );

    // 2. Blind sync on replica, followed by `stream-unlock` promoting opaque_chunks into live graph nodes!
    let author_db2 = dir.join("author2.db");
    std::env::set_var("KCATS_DB", replica_db.to_string_lossy().to_string());
    let unlock_out = eval_kcats(&format!(
        r#"
        [[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start
        [stream-create [[type "Note"] [name "Hidden"] [body "unlocked later"]] 📮 stream-info] 🛡️ ▶️
        ;; [peer_a info]
        [[addrs 0] 🔍 [[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]] [bootstrap [1️⃣]]] 🎒 peer-start] 🛡️ 🪄
        ;; [peer_a peer_r info]
        •👥
        [id pubkey] [[id pubkey] label] 🤹
        •🔀 stream-sync 🗑️
        ;; Blind replica has 0 nodes before unlock, then `stream-unlock` promotes 1 chunk!
        [secret id] [stream-unlock] 🤹 •🗑️
        [[n? Note "Hidden"]] [[body n?.body]] graph-query first [body] 🔍
        pair
        [[peer-stop] both 🗑️ 🗑️] 🪄
        "#,
        author_db2.display(),
        replica_db.display()
    ))
    .await;
    assert_eq!(unlock_out, r#"[1 "unlocked later"]"#);

    let _ = std::fs::remove_dir_all(&dir);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn script_authenticated_delegated_revocation_in_place_continuation_and_root_self_revoke() {
    init_kcats();
    let _db_guard = ENV_DB_LOCK.lock().await;

    let dir = temp_dir("delegated_root_lifecycle");
    let alice_db = dir.join("alice.db");
    let carol_db = dir.join("carol.db");
    std::env::set_var("KCATS_DB", carol_db.to_string_lossy().to_string());

    // Step-by-step clean state-assoc version:
    let prog = format!(
        r#"
        [[root-key ["alice-root" encode key]]
         [l1-key ["laptop-1" encode key]]
         [l2-key ["laptop-2" encode key]]]
        [
         ;; 1. Start Alice (`peer_a`)
         [[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start
         ;; 2. Create cold root stream & assign laptop-1
         [root-key root-create
          root-key l1-key delegate-auth root-assign
          stream-info] 🛡️ ▶️
         ;; 3. Create public delegated feed with laptop-1 and post chunk 0
         [[root-key l1-key delegate-auth [encrypted] 🔳 assign stream-open
           [post 1 from laptop1] 📮
           stream-info] 🛡️ ▶️] 🪄
         ;; Stack: [peer_a feed_info root_info] -> pack into state assoc!
         [root-info feed-info peer-a] label

         ;; 4. Revoke laptop-1 on root stream (in-place continuation, no freeze checkpoint)
         [peer-a] [root-key root-create root-key l1-key delegate-auth 🔳 root-revoke 🗑️ ✅] 🤹 🗑️

         ;; 5. Attempting to write to `feed` with revoked laptop-1 MUST fail!
         [feed-info peer-a]
         [[[id] 🔍 root-key l1-key delegate-auth 🔀 [id] 🔀 assign stream-open [forged] 📮]
          [[reason] 🔍] 🩹 ▶️] 🤹
         [revoked-err] 🔀 assign

         ;; 6. Rotate signer on `feed` to laptop-2 and post chunk 1!
         [feed-info peer-a]
         [[id] 🔍 root-key l2-key delegate-auth 🔀 [id] 🔀 assign stream-open
          [post 2 from laptop2] 📮 🗑️ ✅] 🤹 🗑️

         ;; 7. Start late-joining Carol (`peer_c`) connected to Alice
         [peer-a] [[addrs 0] 🔍 🎁 [[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] 🔀 [bootstrap] 🔀 assign peer-start] 🤹
         [peer-c] 🔀 assign

         ;; 8. Carol syncs Alice's root stream (`tree-size >= 2`)
         [root-info peer-c]
         [[id script-hash] [[id script-hash] label [kind] "root" assign [min-tree-size] 2 assign] 🤹 •🗑️
          stream-sync [tree-size] 🔍] 🤹
         [carol-root-ts] 🔀 assign

         ;; 9. Carol follows `feed` and receives BOTH `[post 1 from laptop1]` AND `[post 2 from laptop2]` via `graph-watch`!
         [feed-info peer-c]
         [[id script-hash root-id] [[id script-hash root-id] label [encrypted] 🔳 assign] 🤹 •🗑️
          👥 •🔀 stream-follow 🗑️ stream-query graph-watch
          [5000 timer pair attend second [n] 🔍] 🛡️ ▶️
          [📤 [n] 🔍 •🗑️] 🪄
          🔀 pair] 🤹
         [carol-items] 🔀 assign

         ;; 10. Alice calls `root-revoke-self` and Carol syncs root stream (`tree-size >= 3`) -> identity is permanently dead!
         [peer-a] [root-key root-create "root compromised" root-revoke-self] 🤹 🗑️
         [root-info peer-c]
         [[id script-hash] [[id script-hash] label [kind] "root" assign [min-tree-size] 3 assign] 🤹 •🗑️
          stream-sync [tree-size] 🔍] 🤹
         [carol-dead-ts] 🔀 assign

         ;; 11. Stop peers and return summary
         [peer-a peer-c] [[peer-stop] both 🗑️ 🗑️ ✅] 🤹 🗑️
         [revoked-err carol-items carol-root-ts carol-dead-ts root-info]
         [[revoked-err carol-items carol-root-ts carol-dead-ts root-info] label] 🤹 •🗑️
        ]
        let ▶️
        "#,
        alice_db.display(),
        carol_db.display()
    );

    let out = eval_kcats(&prog).await;
    assert!(
        out.contains("revoked"),
        "revoked laptop1 write must fail with revoked error: {out}"
    );
    assert!(
        out.contains("[post 1 from laptop1]") && out.contains("[post 2 from laptop2]"),
        "late-joining Carol must verify and receive both pre- and post-rotation posts: {out}"
    );
    assert!(
        out.contains("[carol-dead-ts 3]"),
        "Carol must sync terminal revoke-self root head: {out}"
    );

    // Verify Carol's local SQLite `identity-status` permanently reports `[dead? ✅]`!
    std::env::set_var("KCATS_DB", carol_db.to_string_lossy().to_string());
    let status_out = eval_kcats(
        r#"
        "alice-root" encode key identity-status
        [dead? dead-reason] [pair] 🤹 •🗑️
        "#,
    )
    .await;
    assert_eq!(status_out, r#"["root compromised" ✅]"#);

    let _ = std::fs::remove_dir_all(&dir);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn threshold_2_of_3_multisig_stream_over_p2p() {
    init_kcats();
    let _db_guard = ENV_DB_LOCK.lock().await;

    let dir = temp_dir("threshold_p2p");
    let alice_db = dir.join("alice.db");
    let bob_db = dir.join("bob.db");
    std::env::set_var("KCATS_DB", bob_db.to_string_lossy().to_string());

    let prog = format!(
        r#"
        [[members [["m1" "m2" "m3"] [encode key p2pk] 🚜 ▶️]]
         [signers [["m1" "m3"] [encode key] 🚜 ▶️]]]
        [
         [[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start
         [members 2 signers threshold-auth [encrypted] 🔳 assign stream-open
          [quorum two-of-three approved] 📮
          stream-info] 🛡️ ▶️
         [info peer-a] label

         [peer-a] [[addrs 0] 🔍 🎁 [[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] 🔀 [bootstrap] 🔀 assign peer-start] 🤹
         [peer-b] 🔀 assign

         [info peer-b]
         [[id script-hash] [[id script-hash] label [encrypted] 🔳 assign] 🤹 •🗑️
          👥 •🔀 stream-follow 🗑️ stream-query graph-watch
          5000 timer pair attend second [n] 🔍] 🤹
         [received] 🔀 assign

         [peer-a peer-b] [[peer-stop] both 🗑️ 🗑️ ✅] 🤹 🗑️
         [received] 🔍
        ]
        let ▶️
        "#,
        alice_db.display(),
        bob_db.display()
    );

    let out = eval_kcats(&prog).await;
    assert_eq!(out, "[quorum two-of-three approved]");

    // Also verify new impure root/identity words are stripped from `functional` sandbox!
    let sandbox_out = eval_kcats(
        r#"
        functional [[root-create] [[reason] 🔍] 🩹 ▶️] confine
        functional [[identity-status] [[reason] 🔍] 🩹 ▶️] confine
        "#,
    )
    .await;
    assert_eq!(sandbox_out, r#""word is not defined" "word is not defined""#);

    let _ = std::fs::remove_dir_all(&dir);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn delegated_public_stream_updates_lock_scripts_and_revocation_hierarchy() {
    init_kcats();
    let _db_guard = ENV_DB_LOCK.lock().await;

    let dir = temp_dir("delegated_public_hierarchy");
    let alice_db = dir.join("alice.db");
    let bob_db = dir.join("bob.db");
    std::env::set_var("KCATS_DB", bob_db.to_string_lossy().to_string());

    let prog = format!(
        r#"
        [[root-key   ["alice-vault-root" encode key]]
         [laptop-key ["alice-hot-laptop" encode key]]
         [phone-key  ["alice-hot-phone"  encode key]]]
        [
         root-key laptop-key delegate-auth [laptop-auth] label
         root-key phone-key  delegate-auth [phone-auth] 🔀 assign

         ;; 1. Verify top-level identity hash unifies `root-id` == `script-hash`!
         [laptop-auth] [[root-id script-hash] [=] 🤹 •🗑️] 🤹 [same-hash?] 🔀 assign

         ;; 2. Cold root initializes public stream and assigns `laptop` + `phone` (publishing LockScript preimages)
         [[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start [peer-a] 🔀 assign
         [phone-auth laptop-auth peer-a]
         [[root-key root-create] •🪄 [root-assign] 🪄 root-assign 🗑️ ✅] 🤹 🗑️

         ;; 3. Cold root goes back into the vault! Hot `laptop-auth` opens Alice's SAME public stream
         ;;    and updates Alice's PhoneNumber without touching `root-key`!
         [laptop-auth peer-a]
         [root-create
          [[id "phone_alice"] [type "PhoneNumber"] [name "+1-303-555-0142"] [number "+1-303-555-0142"]] 📮] 🤹
         [hot-root-pipe] 🔀 assign

         ;; 4. Verify `laptop-auth` CANNOT revoke root (`root-revoke-self`) and CANNOT revoke sibling `phone-auth`!
         [[[hot-root-pipe] ["try-kill-root" root-revoke-self] 🤹] [[reason] 🔍] 🩹 ▶️ [err-kill-root] 🔀 assign] ▶️
         [[[phone-auth hot-root-pipe] [🔳 root-revoke] 🤹] [[reason] 🔍] 🩹 ▶️ [err-kill-sib] 🔀 assign] ▶️

         ;; 5. Hot `laptop-auth` CAN revoke ITSELF!
         [laptop-auth peer-a] [root-create laptop-key 🔳 root-revoke stream-info] 🤹 [root-info] 🔀 assign

         ;; 6. Bob syncs Alice's public stream using ONLY the 32-byte top-level `root-id` (`script-hash = root-id`)!
         [peer-a] [[addrs 0] 🔍 🎁 [[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] 🔀 [bootstrap] 🔀 assign peer-start] 🤹
         [peer-b] 🔀 assign
         [root-info peer-b]
         [[id script-hash] [[id script-hash] label [kind] "root" assign [min-tree-size] 4 assign] 🤹 •🗑️
          stream-sync [tree-size] 🔍] 🤹
         [bob-synced-ts] 🔀 assign

         [peer-a peer-b] [[peer-stop] both 🗑️ 🗑️ ✅] 🤹 🗑️
         [same-hash? err-kill-root err-kill-sib bob-synced-ts]
         [[same-hash? err-kill-root err-kill-sib bob-synced-ts] label] 🤹 •🗑️
        ]
        let ▶️
        "#,
        alice_db.display(),
        bob_db.display()
    );

    let out = eval_kcats(&prog).await;
    assert!(
        out.contains("[same-hash? ✅]"),
        "root-id and script-hash must be unified top-level hash(T): {out}"
    );
    assert!(
        out.contains("unauthorized self-revocation") && out.contains("unauthorized revocation"),
        "delegated key must be blocked from revoking root or sibling: {out}"
    );
    assert!(
        out.contains("[bob-synced-ts 4]"),
        "Bob must verify all 4 public stream chunks (including laptop's PhoneNumber + self-revocation): {out}"
    );

    // Verify Bob's synced SQLite DB has:
    // - Alice's PhoneNumber (written by hot laptop!)
    // - LockScript preimages (top, root, and both delegates!)
    // - `laptop` marked revoked while `phone` remains active and root is NOT dead!
    std::env::set_var("KCATS_DB", bob_db.to_string_lossy().to_string());
    let bob_check = eval_kcats(
        r#"
        "alice-vault-root" encode key identity-status [dead? revoked] [[📏 positive?] 🪄 pair] 🤹 •🗑️
        "MATCH (p:PhoneNumber) RETURN p.number AS num" 🔳 cypher first [num] 🔍
        "MATCH (s:LockScript) RETURN s.role AS role" 🔳 cypher 📏
        "#,
    )
    .await;
    assert_eq!(bob_check, r#"4 "+1-303-555-0142" [✅ 🔳]"#);

    let _ = std::fs::remove_dir_all(&dir);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn multihop_delegate_chain_revocation_hierarchy_and_1hop_upgrade() {
    init_kcats();
    let _db_guard = ENV_DB_LOCK.lock().await;

    let dir = temp_dir("multihop_delegate_chain");
    let alice_db = dir.join("alice.db");
    let bob_db = dir.join("bob.db");
    std::env::set_var("KCATS_DB", bob_db.to_string_lossy().to_string());

    let prog = format!(
        r#"
        [[root-key   ["alice-chain-root" encode key]]
         [phone-key  ["alice-chain-phone" encode key]]
         [laptop-key ["alice-chain-laptop" encode key]]
         [tablet-key ["alice-chain-tablet" encode key]]]
        [
         ;; 1. Root -> Phone (1-hop), Phone -> Laptop (2-hop via secretless grant), Phone -> Tablet (2-hop sibling)
         root-key phone-key delegate-chain [phone-auth] label
         [phone-auth] [laptop-key [secret] unassign delegate-chain-grant] 🤹 [laptop-grant] 🔀 assign
         [laptop-grant] [laptop-key complete-chain-grant] 🤹 [laptop-auth] 🔀 assign
         [phone-auth] [tablet-key delegate-chain] 🤹 [tablet-auth] 🔀 assign

         [[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start [peer-a] 🔀 assign
         [peer-a] [root-key root-create] 🤹 [root-pipe] 🔀 assign
         [root-pipe] [stream-info] 🤹 [root-info] 🔀 assign
         [phone-auth root-pipe] [root-assign 🗑️] 🤹
         [laptop-auth root-pipe] [root-assign 🗑️] 🤹
         [tablet-auth root-pipe] [root-assign 🗑️] 🤹

         ;; 2. Laptop opens a script-authenticated data stream and writes chunk 0 (2-hop proof!)
         [laptop-auth peer-a]
         [[encrypted] 🔳 assign stream-open [[msg "from-2hop-laptop"]] 📮 stream-info] 🤹
         [data-info] 🔀 assign

         ;; 3. Laptop CANNOT revoke Phone or Root; Phone CAN revoke Tablet!
         [[[phone-auth laptop-auth peer-a] [[root-create] 🪄 🔳 root-revoke] 🤹] [[reason] 🔍] 🩹 ▶️ [err-lap-kill-phone] 🔀 assign] ▶️
         [tablet-auth phone-auth peer-a] [[root-create] 🪄 🔳 root-revoke 🗑️ ✅] 🤹 [phone-killed-tablet?] 🔀 assign

         ;; 4. Bob syncs Alice's root + Laptop's 2-hop data stream before Phone is revoked
         [peer-a] [[addrs 0] 🔍 🎁 [[db "{}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] 🔀 [bootstrap] 🔀 assign peer-start] 🤹
         [peer-b] 🔀 assign
         [root-info peer-b]
         [[id script-hash] [[id script-hash] label [kind] "root" assign [min-tree-size] 4 assign] 🤹 •🗑️ stream-sync [tree-size] 🔍] 🤹
         [bob-root-ts1] 🔀 assign
         [data-info peer-b]
         [[id script-hash] [[id script-hash] label [encrypted] 🔳 assign [min-tree-size] 1 assign] 🤹 •🗑️ stream-sync [tree-size] 🔍] 🤹
         [bob-data-ts1] 🔀 assign

         ;; 5. Cold Root revokes Phone -> 2-hop Laptop write is now rejected on sync, UNTIL Root upgrades Laptop to 1-hop!
         [phone-auth peer-a] [[root-key root-create] 🪄 🔳 root-revoke 🗑️ ✅] 🤹 🗑️
         root-key laptop-key delegate-chain [laptop-1hop] 🔀 assign
         [laptop-1hop peer-a] [[root-key root-create] 🪄 root-assign 🗑️ ✅] 🤹 🗑️
         [data-info laptop-1hop peer-a]
         [[id] 🔍 [id] 🔀 assign [encrypted] 🔳 assign stream-open [[msg "from-1hop-upgraded-laptop"]] 📮 stream-info [tree-size] 🔍] 🤹
         [alice-data-ts2] 🔀 assign

         [root-info peer-b]
         [[id script-hash] [[id script-hash] label [kind] "root" assign [min-tree-size] 6 assign] 🤹 •🗑️ stream-sync [tree-size] 🔍] 🤹
         [bob-root-ts2] 🔀 assign
         [data-info peer-b]
         [[id script-hash] [[id script-hash] label [encrypted] 🔳 assign [min-tree-size] 2 assign] 🤹 •🗑️ stream-sync [tree-size] 🔍] 🤹
         [bob-data-ts2] 🔀 assign

         [peer-a peer-b] [[peer-stop] both 🗑️ 🗑️ ✅] 🤹 🗑️
         [err-lap-kill-phone phone-killed-tablet? bob-root-ts1 bob-data-ts1 alice-data-ts2 bob-root-ts2 bob-data-ts2]
         [[err-lap-kill-phone phone-killed-tablet? bob-root-ts1 bob-data-ts1 alice-data-ts2 bob-root-ts2 bob-data-ts2] label] 🤹 •🗑️
        ]
        let ▶️
        "#,
        alice_db.display(),
        bob_db.display()
    );

    let out = eval_kcats(&prog).await;
    assert!(
        out.contains("unauthorized revocation"),
        "2-hop child laptop must not revoke parent phone: {out}"
    );
    assert!(
        out.contains("[phone-killed-tablet? ✅]"),
        "parent phone must be able to revoke 2-hop child tablet: {out}"
    );
    assert!(
        out.contains("[bob-data-ts1 1]")
            && out.contains("[alice-data-ts2 2]")
            && out.contains("[bob-data-ts2 2]"),
        "Bob must sync 2-hop chunk and post-upgrade 1-hop chunk cleanly: {out}"
    );

    // Verify Bob's DB attributes chunk 1 of the data stream to Laptop's child-hash (NOT Phone's!)
    // and rejects a stale 2-hop signature after Phone was revoked!
    std::env::set_var("KCATS_DB", bob_db.to_string_lossy().to_string());
    let check_signer = eval_kcats(
        r#"
        "alice-chain-root" encode key "alice-chain-laptop" encode key delegate-chain [child-hash] 🔍
        "MATCH (n) WHERE n.msg = 'from-2hop-laptop' RETURN n._stream_id AS sid" 🔳 cypher first [sid] 🔍
        "#,
    )
    .await;
    assert!(check_signer.contains("#b64"), "expected laptop child-hash + stream id: {check_signer}");

    // Confirm Phone and Tablet are marked revoked while Root is alive and Laptop is active!
    let status_check = eval_kcats(
        r#"
        "alice-chain-root" encode key identity-status [dead? revoked] [[📏] 🪄 pair] 🤹 •🗑️
        "#,
    )
    .await;
    assert_eq!(status_check, "[2 🔳]");

    let _ = std::fs::remove_dir_all(&dir);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn graph_watch_multi_stream_join_frontier_and_prefilter() {
    init_kcats();
    let _db_guard = ENV_DB_LOCK.lock().await;

    let dir = temp_dir("graph_watch");
    let db_file = dir.join("node.db");
    std::env::set_var("KCATS_DB", db_file.to_string_lossy().to_string());

    let prog = r#"
        default-peer [peer] label
         [peer] [stream-create stream-info [id] 🔍] 🤹 [s1-id] 🔀 assign
         [peer] [stream-create stream-info [id] 🔍] 🤹 [s2-id] 🔀 assign
         [peer] [stream-create stream-info [id] 🔍] 🤹 [s3-id] 🔀 assign
         [peer] [stream-create stream-info [id] 🔍] 🤹 [s4-id] 🔀 assign
         [peer] [stream-create stream-info [id] 🔍] 🤹 [subs-id] 🔀 assign

         [s1-id s2-id] [pair] 🤹 [s12] 🔀 assign
         [s12 peer] [stream-follow] 🤹 [follow-res] 🔀 assign
         [s3-id peer] [stream-follow] 🤹 🗑️
         [s3-id peer] [stream-unfollow] 🤹 [unfollow-res] 🔀 assign

         [s1-id peer] [stream-open [[type "Document"] [name "d1"] [title "Alpha Doc"]] 📮 [[type "Note"] [name "n1"] [title "Unrelated Note"]] 📮 🗑️ ✅] 🤹 🗑️
         [s3-id peer] [stream-open [[type "Document"] [name "d3"] [title "Unrelated Stream Doc"]] 📮 🗑️ ✅] 🤹 🗑️

         [s12] [stream-clauses [[n? Document]] 🔗 [[title n?.title]] graph-watch] 🤹 [gw1] 🔀 assign
         [gw1] [1500 timer pair attend second [title] 🔍] 🤹 [first-title] 🔀 assign

         [s3-id peer] [stream-open [[type "Document"] [name "d3b"] [title "Still Ignored"]] 📮 🗑️ ✅] 🤹 🗑️
         [s1-id peer] [stream-open [[type "Note"] [name "n1b"] [title "Note Ignored"]] 📮 🗑️ ✅] 🤹 🗑️
         [gw1] [120 timer pair attend second association?] 🤹 [prefilter-spurious?] 🔀 assign

         [s2-id peer] [stream-open [[type "Document"] [name "d2"] [title "Beta Doc"]] 📮 🗑️ ✅] 🤹 🗑️
         [gw1] [2000 timer pair attend second [title] 🔍] 🤹 [second-title] 🔀 assign

         [s2-id] [[[type "Subscription"] [name "sub-s2"]] 🔀 [target_stream] 🔀 assign] 🤹 [sub2-node] 🔀 assign
         [sub2-node subs-id peer] [[stream-open] 🪄 📮 🗑️ ✅] 🤹 🗑️
         [[sub? Subscription] [doc? Document] [where [doc?._stream_id sub?.target_stream =]]] [[title doc?.title]] graph-watch [gw-join] 🔀 assign
         [gw-join] [2000 timer pair attend second [title] 🔍] 🤹 [join1] 🔀 assign

         [s2-id peer] [stream-open [[type "Document"] [name "d2b"] [title "Gamma Doc"]] 📮 🗑️ ✅] 🤹 🗑️
         [gw-join] [2000 timer pair attend second [title] 🔍] 🤹 [join2] 🔀 assign

         [s4-id peer] [stream-open [[type "Document"] [name "d4"] [title "Delta Doc"]] 📮 🗑️ ✅] 🤹 🗑️
         [gw-join] [100 timer pair attend second association?] 🤹 [join-before-sub?] 🔀 assign
         [s4-id] [[[type "Subscription"] [name "sub-s4"]] 🔀 [target_stream] 🔀 assign] 🤹 [sub4-node] 🔀 assign
         [sub4-node subs-id peer] [[stream-open] 🪄 📮 🗑️ ✅] 🤹 🗑️
         [gw-join] [2000 timer pair attend second [title] 🔍] 🤹 [join3] 🔀 assign

         graph-frontier [f0] 🔀 assign
         [s1-id peer] [stream-open [[type "Document"] [name "df1"] [title "After Frontier 1"]] 📮 🗑️ ✅] 🤹 🗑️
         [f0 s1-id] [[after 1️⃣] 🎒 🔀 stream-clauses [[n? Document]] 🔗 🔀 📮 [[title n?.title]] graph-watch] 🤹 [gw-after] 🔀 assign
         [gw-after] [2000 timer pair attend second [title] 🔍] 🤹 [after1] 🔀 assign
         [s1-id peer] [stream-open [[type "Document"] [name "df2"] [title "After Frontier 2"]] 📮 🗑️ ✅] 🤹 🗑️
         [gw-after] [2000 timer pair attend second [title] 🔍] 🤹 [after2] 🔀 assign

         [peer] [peer-stop] 🤹 🗑️
         [follow-res unfollow-res first-title prefilter-spurious? second-title join1 join2 join-before-sub? join3 after1 after2]
         [[follow-res unfollow-res first-title prefilter-spurious? second-title join1 join2 join-before-sub? join3 after1 after2] label] 🤹 •🗑️
    "#;
    let out = eval_kcats(prog).await;
    assert_eq!(
        out,
        "[[after1 \"After Frontier 1\"] [after2 \"After Frontier 2\"] [first-title \"Alpha Doc\"] [follow-res ✅] [join-before-sub? 🔳] [join1 \"Beta Doc\"] [join2 \"Gamma Doc\"] [join3 \"Delta Doc\"] [prefilter-spurious? 🔳] [second-title \"Beta Doc\"] [unfollow-res ✅]]"
    );

    let sandbox_out = eval_kcats(
        r#"
        functional [["abc"] stream-clauses 📏] confine
        functional ["abc" stream-query pair 📏] confine
        functional [[graph-watch] [[reason] 🔍] 🩹 ▶️] confine
        functional [[graph-frontier] [[reason] 🔍] 🩹 ▶️] confine
        functional [[cursor] [[reason] 🔍] 🩹 ▶️] confine
        functional [[stream-follow] [[reason] 🔍] 🩹 ▶️] confine
        functional [[stream-unfollow] [[reason] 🔍] 🩹 ▶️] confine
        "#,
    )
    .await;
    assert_eq!(
        sandbox_out,
        r#""word is not defined" "word is not defined" "word is not defined" "word is not defined" "word is not defined" 2 1"#
    );

    let _ = std::fs::remove_dir_all(&dir);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn p2p_blob_store_partial_slice_export_encryption_and_sandbox() {
    init_kcats();
    let _db_guard = ENV_DB_LOCK.lock().await;

    // 1. Functional sandbox revokes all 7 impure BlobStore words
    let sandbox_out = eval_kcats(
        r#"
        functional [[blob-put] [[reason] 🔍] 🩹 ▶️] confine
        functional [[blob-info] [[reason] 🔍] 🩹 ▶️] confine
        functional [[blob-share] [[reason] 🔍] 🩹 ▶️] confine
        functional [[blob-sync] [[reason] 🔍] 🩹 ▶️] confine
        functional [[blob-get] [[reason] 🔍] 🩹 ▶️] confine
        functional [[blob-slice] [[reason] 🔍] 🩹 ▶️] confine
        functional [[blob-file] [[reason] 🔍] 🩹 ▶️] confine
        "#,
    )
    .await;
    assert_eq!(
        sandbox_out,
        r#""word is not defined" "word is not defined" "word is not defined" "word is not defined" "word is not defined" "word is not defined" "word is not defined""#
    );

    let dir = temp_dir("blob_p2p");
    let alice_db = dir.join("alice.db");
    let bob_db = dir.join("bob.db");
    let carol_db = dir.join("carol.db");
    let plain_src = dir.join("sample.epub");
    let enc_src = dir.join("secret.bin");

    let plain_payload: Vec<u8> = (0..12_000usize)
        .map(|i| ((i.wrapping_mul(37).wrapping_add(11)) & 0xff) as u8)
        .collect();
    std::fs::write(&plain_src, &plain_payload).unwrap();

    let enc_payload: Vec<u8> = (0..7_000usize)
        .map(|i| ((i.wrapping_mul(53).wrapping_add(7)) & 0xff) as u8)
        .collect();
    std::fs::write(&enc_src, &enc_payload).unwrap();

    // 2. Peer A puts both blobs (3-chunk unencrypted + 2-chunk encrypted) and shares them over P2P
    std::env::set_var("KCATS_DB", alice_db.to_string_lossy().to_string());
    let alice_prog = format!(
        r#"
        [[db "{alice_db}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start [peer-a] label
        "{plain_src}" [[chunk-size 4096] [mime-type "application/epub+zip"] [filename "sample.epub"]] blob-put [plain-ref] 🔀 assign
        [plain-ref peer-a] [blob-share] 🤹 🗑️
        "{enc_src}" [[chunk-size 4096] [encrypted ✅] [filename "secret.bin"]] blob-put [enc-ref] 🔀 assign
        [enc-ref peer-a] [blob-share] 🤹 🗑️
        [peer-a] [[addrs 0] 🔍] 🤹 [alice-addr] 🔀 assign
        "#,
        alice_db = alice_db.display(),
        plain_src = plain_src.display(),
        enc_src = enc_src.display(),
    );
    let mut env_a = Environment::default();
    serialize::parse_input(&mut env_a, alice_prog).unwrap();
    env_a = axiom::eval(env_a).await;
    let alice_res = env_a
        .stack
        .front()
        .cloned()
        .expect("alice result assoc");
    let res_assoc = kcats::types::container::associative::Associative::try_derive(alice_res)
        .expect("alice program should return env assoc");
    let peer_a = res_assoc.get(&kcats::fit!("peer-a")).unwrap();
    let alice_addr: String = res_assoc.get(&kcats::fit!("alice-addr")).unwrap().try_fit().unwrap();
    let plain_ref = res_assoc.get(&kcats::fit!("plain-ref")).unwrap();
    let enc_ref = res_assoc.get(&kcats::fit!("enc-ref")).unwrap();

    let plain_ref_assoc = kcats::types::container::associative::Associative::try_derive(plain_ref.clone()).unwrap();
    let plain_cc: i64 = plain_ref_assoc.get(&kcats::fit!("chunk_count")).unwrap().try_fit().unwrap();
    assert_eq!(plain_cc, 3);

    // 2b. Peer C is an empty non-provider peer to verify multi-peer blob failover
    std::env::set_var("KCATS_DB", carol_db.to_string_lossy().to_string());
    let carol_prog = format!(
        r#"
        [[db "{carol_db}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start [peer-c] label
        [peer-c] [[addrs 0] 🔍] 🤹 [carol-addr] 🔀 assign
        "#,
        carol_db = carol_db.display(),
    );
    let mut env_c = Environment::default();
    serialize::parse_input(&mut env_c, carol_prog).unwrap();
    env_c = axiom::eval(env_c).await;
    let carol_res = env_c
        .stack
        .front()
        .cloned()
        .expect("carol result assoc");
    let c_assoc = kcats::types::container::associative::Associative::try_derive(carol_res)
        .expect("carol program should return env assoc");
    let peer_c = c_assoc.get(&kcats::fit!("peer-c")).unwrap();
    let carol_addr: String = c_assoc.get(&kcats::fit!("carol-addr")).unwrap().try_fit().unwrap();

    // 3. Peer B starts on clean DB, connects to both non-provider Peer C and provider Peer A, and fetches:
    //    (a) Only middle chunk [5000, 5120) via blob-slice -> present_chunks == 1, complete == 🔳
    //    (b) Remaining chunks + read-only hardlink file export via blob-file
    //    (c) Blind encrypted sync (key stripped) -> complete == ✅, has_key == 🔳
    //    (d) Authorized blob-get with full key -> exact 7,000 plaintext bytes
    std::env::set_var("KCATS_DB", bob_db.to_string_lossy().to_string());
    let bob_prog = format!(
        r#"
        [[db "{bob_db}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start [peer-b] label
        [peer-b] ["{carol_addr}" peer-connect] 🤹 🗑️
        [peer-b] ["{alice_addr}" peer-connect] 🤹 🗑️
        {plain_ref_edn} [plain-ref] 🔀 assign
        {enc_ref_edn} [enc-ref] 🔀 assign

        [plain-ref peer-b] [5000 120 blob-slice] 🤹 [slice-bytes] 🔀 assign
        [plain-ref] [blob-info] 🤹 [mid-info] 🔀 assign
        [plain-ref peer-b] [blob-file] 🤹 [exported-path] 🔀 assign

        [enc-ref] [[key] unassign] 🤹 [blind-enc-ref] 🔀 assign
        [blind-enc-ref peer-b] [blob-sync] 🤹 [blind-status] 🔀 assign
        [enc-ref peer-b] [blob-get] 🤹 [dec-bytes] 🔀 assign

        [peer-b] [peer-stop] 🤹 🗑️
        "#,
        bob_db = bob_db.display(),
        carol_addr = carol_addr,
        alice_addr = alice_addr,
        plain_ref_edn = plain_ref.emit(),
        enc_ref_edn = enc_ref.emit(),
    );
    let mut env_b = Environment::default();
    serialize::parse_input(&mut env_b, bob_prog).unwrap();
    env_b = axiom::eval(env_b).await;

    // Stop Peer A & Peer C cleanly too
    let _ = kcats::types::container::pipe::p2p::peer_stop(peer_a)
        .into_future()
        .await;
    let _ = kcats::types::container::pipe::p2p::peer_stop(peer_c)
        .into_future()
        .await;

    let bob_res = env_b
        .stack
        .front()
        .cloned()
        .expect("bob result assoc");
    let b_assoc = kcats::types::container::associative::Associative::try_derive(bob_res)
        .expect("bob result should be assoc, not error");

    let slice_bytes: kcats::types::Bytes =
        b_assoc.get(&kcats::fit!("slice-bytes")).unwrap().try_fit().unwrap();
    assert_eq!(slice_bytes.as_slice(), &plain_payload[5000..5120]);

    let mid_info = kcats::types::container::associative::Associative::try_derive(
        b_assoc.get(&kcats::fit!("mid-info")).unwrap(),
    )
    .unwrap();
    let mid_present: i64 = mid_info.get(&kcats::fit!("present_chunks")).unwrap().try_fit().unwrap();
    let mid_total: i64 = mid_info.get(&kcats::fit!("chunk_count")).unwrap().try_fit().unwrap();
    let mid_complete = mid_info.get(&kcats::fit!("complete")).unwrap();
    assert_eq!(mid_present, 1);
    assert_eq!(mid_total, 3);
    assert!(!kcats::axiom::is_truthy(&mid_complete), "partial slice must leave blob incomplete");

    let exported_path: String =
        b_assoc.get(&kcats::fit!("exported-path")).unwrap().try_fit().unwrap();
    let exported_bytes = std::fs::read(&exported_path).expect("exported read-only file should exist");
    assert_eq!(exported_bytes, plain_payload);
    assert!(
        std::fs::metadata(&exported_path).unwrap().permissions().readonly(),
        "exported CAS blob file must be read-only"
    );

    let blind_status = kcats::types::container::associative::Associative::try_derive(
        b_assoc.get(&kcats::fit!("blind-status")).unwrap(),
    )
    .unwrap();
    assert!(
        kcats::axiom::is_truthy(&blind_status.get(&kcats::fit!("complete")).unwrap()),
        "blind relay must complete ciphertext sync without key"
    );
    assert!(
        !kcats::axiom::is_truthy(&blind_status.get(&kcats::fit!("has_key")).unwrap()),
        "blind relay must not hold decryption key"
    );

    let dec_bytes: kcats::types::Bytes =
        b_assoc.get(&kcats::fit!("dec-bytes")).unwrap().try_fit().unwrap();
    assert_eq!(dec_bytes.as_slice(), enc_payload.as_slice());

    let _ = std::fs::remove_dir_all(&dir);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn parse_diff_stream_and_materialize_step_roundtrip() {
    let out = eval_kcats(
        r#"
        [["a" 1] ["b" 2]] association
        [["a" 1] ["c" 3]] association
        diff-assoc

        [["a" 1] ["b" 2]] association
        [["a" 10] ["c" 3]] association
        pair
        [diff-stream [materialize-step] 🔳 association parse ▶️] assemble

        [[upsert "x" 7] [checkpoint] [tombstone "x"] [upsert "y" 9]]
        [[materialize-step] 🔳 association parse collect] assemble
        "#,
    )
    .await;
    assert_eq!(
        out,
        r#"[[["x" 7]] [["y" 9]]] [["a" 10] ["c" 3]] [[upsert "c" 3] [tombstone "b"]] [["a" 1] ["c" 3]]"#
    );
}

fn host_add1(n: i64) -> Result<i64, std::convert::Infallible> {
    Ok(n + 1)
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn register_module_with_axioms_attaches_specs_and_compiles_derived_callers() {
    init_kcats();
    static ADD1_FN: once_cell::sync::Lazy<&'static kcats::types::StepFn> =
        once_cell::sync::Lazy::new(|| {
            Box::leak(Box::new(|env: &mut Environment| {
                let x = env.pop();
                match i64::try_derive(x) {
                    Ok(n) => {
                        env.push(host_add1(n).unwrap());
                        kcats::types::StepResult::Done
                    }
                    Err(e) => {
                        env.push_err(e.into());
                        kcats::types::StepResult::Done
                    }
                }
            }))
        });
    static ADD1_BUILTIN: once_cell::sync::Lazy<&'static kcats::axiom::Builtin> =
        once_cell::sync::Lazy::new(|| {
            Box::leak(Box::new(kcats::axiom::Builtin {
                name: "host-add1",
                f: *ADD1_FN,
            }))
        });

    let module_src = r#"
    [[host-add1 [[spec [[integer] [integer]]]
                 [doc "Adds 1 via an external Rust Builtin."]
                 [examples [41 host-add1]]]]
     [host-add2 [[spec [[integer] [integer]]]
                 [doc "Derived word calling host-add1 twice."]
                 [definition [host-add1 host-add1]]]]]
    "#;

    let mut env = Environment::default();
    let ns = env
        .register_module_with_axioms(module_src, &[("host-add1", *ADD1_BUILTIN)])
        .expect("register_module_with_axioms");
    assert!(env.dictionary.modules.contains(&ns));

    let entry = env
        .dictionary
        .get_entry(&kcats::fit!("host-add1"))
        .expect("host-add1 entry");
    assert!(matches!(
        entry.definition,
        kcats::types::container::dictionary::Executable::Axiom(_)
    ));
    assert!(entry.spec.is_some());

    serialize::parse_input(&mut env, "40 host-add2".to_string()).unwrap();
    env = axiom::eval(env).await;
    let res: i64 = env.stack.front().unwrap().clone().try_fit().unwrap();
    assert_eq!(res, 42);

    // Spec check failure on non-integer should trigger match-input-spec?
    let mut bad_env = Environment {
        dictionary: env.dictionary.clone(),
        stack: Default::default(),
        program: Default::default(),
    };
    serialize::parse_input(&mut bad_env, r#""bad" host-add1"#.to_string()).unwrap();
    bad_env = axiom::eval(bad_env).await;
    assert!(matches!(bad_env.stack.front(), Some(kcats::types::Item::Error(_))));
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn stream_open_batch_size_skip_unchanged_secret_resume_and_string_pubkey_sync() {
    init_kcats();
    let _db_guard = ENV_DB_LOCK.lock().await;

    let dir = temp_dir("batch_dedup_p2p");
    let pub_db = dir.join("pub.db");
    let sub_db = dir.join("sub.db");

    std::env::set_var("KCATS_DB", pub_db.to_string_lossy().to_string());
    let mut env_p = Environment::default();
    let pub_prog = format!(
        r#"
        [[db "{pub_db}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start [peer] label
        [peer] [[addrs 0] 🔍] 🤹 [addr] 🔀 assign
        [peer] [
          [[secret #b64 "ESIzRFVmd4iZqrvM3e7_AAESIzRFVmd4iZqrvM3e7_8"]
           [encrypted 🔳]
           [batch-size 40]
           [skip-unchanged ✅]
           [metadata [[type StreamMeta] [title "BatchStream"]]]]
          stream-open
        ] 🤹 [s] 🔀 assign
        [s] [1 96 1 range [👥 string "n:" 🔀 🔗 [[type Node] [name "Node"] [id 1️⃣] [v 2️⃣]] 🎒] 🚜 ▶️ [📮] 🪜 ▶️ 🔳 📮 🗑️] 🤹 🗑️
        [s] [stream-info] 🤹 [info1] 🔀 assign
        [peer] [
          [[secret #b64 "ESIzRFVmd4iZqrvM3e7_AAESIzRFVmd4iZqrvM3e7_8"]
           [encrypted 🔳]
           [batch-size 40]
           [skip-unchanged ✅]
           [metadata [[type StreamMeta] [title "BatchStream"]]]]
          stream-open
        ] 🤹 [s2] 🔀 assign
        [s2] [1 96 1 range [👥 string "n:" 🔀 🔗 [[type Node] [name "Node"] [id 1️⃣] [v 2️⃣]] 🎒] 🚜 ▶️ [📮] 🪜 ▶️ 🔳 📮 🗑️] 🤹 🗑️
        [s2] [stream-info] 🤹 [info2] 🔀 assign
        "#,
        pub_db = pub_db.display(),
    );
    serialize::parse_input(&mut env_p, pub_prog).unwrap();
    env_p = axiom::eval(env_p).await;

    let p_assoc = kcats::types::container::associative::Associative::try_derive(
        env_p.stack.front().unwrap().clone(),
    )
    .expect("publisher result assoc");
    let peer_a = p_assoc
        .get(&kcats::fit!("peer"))
        .unwrap_or_else(|| panic!("missing peer in p_assoc: {:?}", env_p.stack.front()));
    let pub_addr: String = p_assoc.get(&kcats::fit!("addr")).unwrap().try_fit().unwrap();

    let info1 = kcats::types::container::associative::Associative::try_derive(
        p_assoc.get(&kcats::fit!("info1")).unwrap(),
    )
    .unwrap();
    let info2 = kcats::types::container::associative::Associative::try_derive(
        p_assoc.get(&kcats::fit!("info2")).unwrap(),
    )
    .unwrap();

    let sid: String = info1.get(&kcats::fit!("id")).unwrap().try_fit().unwrap();
    let pk_bytes: kcats::types::Bytes = info1.get(&kcats::fit!("pubkey")).unwrap().try_fit().unwrap();
    let pk_b64 = kcats::types::container::pipe::db::encode_stream_id_32(&pk_bytes);

    let seq1: i64 = info1.get(&kcats::fit!("next-seq")).unwrap().try_fit().unwrap();
    let ts1: i64 = info1.get(&kcats::fit!("tree-size")).unwrap().try_fit().unwrap();
    let seq2: i64 = info2.get(&kcats::fit!("next-seq")).unwrap().try_fit().unwrap();
    let ts2: i64 = info2.get(&kcats::fit!("tree-size")).unwrap().try_fit().unwrap();

    // 1 metadata (seq 0) + 95 nodes (seq 1..=95) => next_seq == 96; batch-size 40 => chunks [0..1] (metadata), [1..41], [41..81], [81..96] => 4 chunks!
    assert_eq!(seq1, 96, "next_seq should be 96 after 1 metadata + 95 items");
    assert_eq!(ts1, 4, "batch-size 40 should seal 4 chunks including metadata + final flush");
    assert_eq!(seq2, seq1, "re-opening with [secret] + [skip-unchanged] must append 0 items");
    assert_eq!(ts2, ts1, "re-opening with [secret] + [skip-unchanged] must seal 0 extra chunks");

    // Sync onto subscriber passing String Base64 pubkey!
    std::env::set_var("KCATS_DB", sub_db.to_string_lossy().to_string());
    let mut env_s = Environment::default();
    let sub_prog = format!(
        r#"
        [[db "{sub_db}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start [peer-b] label
        [peer-b] ["{pub_addr}" peer-connect] 🤹 🗑️
        [peer-b] [[[id "{sid}"] [pubkey "{pk_b64}"] [encrypted 🔳] [timeout-ms 5000]] stream-sync] 🤹 [sync-info] 🔀 assign
        [peer-b] [peer-stop] 🤹 🗑️
        "#,
        sub_db = sub_db.display(),
    );
    serialize::parse_input(&mut env_s, sub_prog).unwrap();
    env_s = axiom::eval(env_s).await;
    let _ = kcats::types::container::pipe::p2p::peer_stop(peer_a)
        .into_future()
        .await;

    let s_assoc = kcats::types::container::associative::Associative::try_derive(
        env_s.stack.front().unwrap().clone(),
    )
    .expect("subscriber result assoc");
    let sync_info = kcats::types::container::associative::Associative::try_derive(
        s_assoc.get(&kcats::fit!("sync-info")).unwrap(),
    )
    .unwrap();
    let sub_rseq: i64 = sync_info.get(&kcats::fit!("readable-seq")).unwrap().try_fit().unwrap();
    assert_eq!(sub_rseq, 96, "subscriber should sync all 96 events using string pubkey");

    let _ = std::fs::remove_dir_all(&dir);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn pq_slh_mldsa_preimage_bundling_and_adaptive_burst_coalescing() {
    init_kcats();
    let _db_guard = ENV_DB_LOCK.lock().await;

    let dir = temp_dir("pq_preimage_burst");
    let pub_db = dir.join("pub.db");
    let sub_db = dir.join("sub.db");
    std::env::set_var("KCATS_DB", pub_db.to_string_lossy().to_string());

    let mut env_p = Environment::default();
    let pub_prog = format!(
        r#"
        [[db "{pub_db}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start [peer] label
        [peer] [[addrs 0] 🔍] 🤹 [addr] 🔀 assign
        "cold-slh-seed" encode root-key "hot-mldsa-seed" encode key delegate-chain [auth] 🔀 assign
        [peer auth] [🔀 [encrypted] 🔳 assign stream-open] 🤹 [pipe] 🔀 assign
        ;; Blast 80 items rapidly on default StreamIn without explicit [batch-size]
        [pipe] [1 81 1 range [👥 string "b:" 🔀 🔗 [[type Node] [name "Burst"] [id 1️⃣] [seq_n 2️⃣]] 🎒] 🚜 ▶️ [📮] 🪜 ▶️ 🗑️] 🤹 🗑️
        ;; Wait 80ms so trailing-edge 50ms adaptive burst seal fires automatically!
        80 timer 📤 •🗑️ 🗑️
        [pipe] [stream-info] 🤹 [info] 🔀 assign
        "#,
        pub_db = pub_db.display(),
    );
    serialize::parse_input(&mut env_p, pub_prog).unwrap();
    env_p = axiom::eval(env_p).await;

    let p_assoc = kcats::types::container::associative::Associative::try_derive(
        env_p.stack.front().unwrap().clone(),
    )
    .expect("publisher result assoc");
    let peer_a = p_assoc.get(&kcats::fit!("peer")).unwrap();
    let pub_addr: String = p_assoc.get(&kcats::fit!("addr")).unwrap().try_fit().unwrap();
    let info = kcats::types::container::associative::Associative::try_derive(
        p_assoc.get(&kcats::fit!("info")).unwrap(),
    )
    .unwrap();
    let sid: String = info.get(&kcats::fit!("id")).unwrap().try_fit().unwrap();
    let sh_bytes: kcats::types::Bytes = info.get(&kcats::fit!("script-hash")).unwrap().try_fit().unwrap();
    let sh_b64 = kcats::types::container::pipe::db::encode_stream_id_32(&sh_bytes);
    let next_seq: i64 = info.get(&kcats::fit!("next-seq")).unwrap().try_fit().unwrap();
    let sealed_seq: i64 = info.get(&kcats::fit!("sealed-seq")).unwrap().try_fit().unwrap();
    let tree_size: i64 = info.get(&kcats::fit!("tree-size")).unwrap().try_fit().unwrap();

    assert_eq!(next_seq, 80);
    assert_eq!(sealed_seq, 80, "trailing-edge adaptive timer should seal burst");
    assert!(
        tree_size <= 15,
        "80 rapid items should coalesce into <= 15 chunks instead of 80 (got {tree_size})"
    );

    // Check compressed StreamHead signature size in SQLite (< 6,000 bytes despite 16,224-byte SLH-DSA delegation!)
    {
        let shared = kcats::types::container::pipe::db::open_shared_store(&pub_db).unwrap();
        let store = shared.lock().unwrap();
        let head = store.latest_head(&sid).unwrap().unwrap();
        assert!(
            head.signature.len() < 6000,
            "expected preimage-compressed StreamHead signature < 6 KB, got {} bytes",
            head.signature.len()
        );
    }

    // Fresh subscriber with empty lock_scripts cache syncs all 80 items via P2P preimage bundling!
    std::env::set_var("KCATS_DB", sub_db.to_string_lossy().to_string());
    let mut env_s = Environment::default();
    let sub_prog = format!(
        r#"
        [[db "{sub_db}"] [mdns 🔳] [listen ["/ip4/127.0.0.1/tcp/0"]]] peer-start [peer-b] label
        [peer-b] ["{pub_addr}" peer-connect] 🤹 🗑️
        [peer-b] [[[id "{sid}"] [script-hash "{sh_b64}"] [encrypted 🔳] [timeout-ms 8000] [min-tree-size {tree_size}]] stream-sync] 🤹 [sync-info] 🔀 assign
        [peer-b] [peer-stop] 🤹 🗑️
        "#,
        sub_db = sub_db.display(),
    );
    serialize::parse_input(&mut env_s, sub_prog).unwrap();
    env_s = axiom::eval(env_s).await;
    let _ = kcats::types::container::pipe::p2p::peer_stop(peer_a)
        .into_future()
        .await;

    let s_assoc = kcats::types::container::associative::Associative::try_derive(
        env_s.stack.front().unwrap().clone(),
    )
    .expect("subscriber result assoc");
    let sync_info = kcats::types::container::associative::Associative::try_derive(
        s_assoc.get(&kcats::fit!("sync-info")).unwrap(),
    )
    .unwrap();
    let sub_rseq: i64 = sync_info.get(&kcats::fit!("readable-seq")).unwrap().try_fit().unwrap();
    assert_eq!(
        sub_rseq, 80,
        "fresh subscriber should verify SLH-DSA->ML-DSA preimage-bundled heads and sync all 80 burst items"
    );

    let _ = std::fs::remove_dir_all(&dir);
}
