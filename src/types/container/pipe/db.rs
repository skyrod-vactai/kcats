//! Append-only Property Graph & Verifiable Stream axioms for `kcats`,
//! backed directly by the Rust `graph_store` crate.

use crate::axiom;
use crate::config;
use crate::derivation::*;
use crate::serialize::{self, Emit};
use crate::types::container::{
    self as coll, associative as assoc, environment::Environment, error::Error,
};
use crate::types::{Bytes, Item, Sometime};
use crate::{fit, list};

use graph_store::crypto::{
    derive_stream_capability, set_default_head_verifier, HeadVerifier, SigningKey, StreamHead,
    StreamKey, VerifiedScriptHead,
};
use graph_store::store::VerifiedChunk;
use graph_store::{
    encode_b64, expected_chunk_count, execute_cypher as gs_execute_cypher,
    spreading_activation as gs_spreading_activation, ActivationConfig, BlobPutOpts, BlobRef,
    BlobStatus, CommitNotice, CompileConfig, EventOp, GraphStore, StoreError, StreamEvent,
    TrustScope, DEFAULT_BLOB_CHUNK_SIZE,
};
use once_cell::sync::Lazy;
use serde_json::{Map, Value};
use sha2::{Digest, Sha256};
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::pin::Pin;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{mpsc, Arc, Mutex, Once};
use std::time::{SystemTime, UNIX_EPOCH};
use tokio::sync::{broadcast, watch};

static STORE_CACHE: Lazy<Mutex<HashMap<PathBuf, Arc<Mutex<GraphStore>>>>> =
    Lazy::new(|| Mutex::new(HashMap::new()));

static STREAM_WATCHERS: Lazy<Mutex<HashMap<(PathBuf, String), watch::Sender<u64>>>> =
    Lazy::new(|| Mutex::new(HashMap::new()));

static DB_COMMIT_BUS: Lazy<Mutex<HashMap<PathBuf, broadcast::Sender<CommitNotice>>>> =
    Lazy::new(|| Mutex::new(HashMap::new()));

static NEXT_GRAPH_WATCH_ID: AtomicU64 = AtomicU64::new(1);

tokio::task_local! {
    pub static TASK_DB_PATH: PathBuf;
}

tokio::task_local! {
    pub static TASK_PERSONA_ROOT: Option<String>;
}

pub fn current_scoped_db_path() -> Option<PathBuf> {
    TASK_DB_PATH.try_with(|p| p.clone()).ok()
}

pub async fn with_scoped_db_path<F: std::future::Future>(path: PathBuf, fut: F) -> F::Output {
    TASK_DB_PATH.scope(path, fut).await
}

pub fn current_scoped_persona_root() -> Option<String> {
    TASK_PERSONA_ROOT.try_with(|p| p.clone()).ok().flatten()
}

pub async fn with_scoped_persona_root<F: std::future::Future>(
    persona_root: Option<String>,
    fut: F,
) -> F::Output {
    TASK_PERSONA_ROOT.scope(persona_root, fut).await
}

static HEAD_VERIFIER_INIT: Once = Once::new();

enum ScriptJob {
    Verify {
        script_hash: [u8; 32],
        signing_bytes: Vec<u8>,
        script_edn: String,
        proof_item: Item,
        reply: mpsc::SyncSender<graph_store::Result<VerifiedScriptHead>>,
    },
    Sign {
        auth_script_edn: String,
        signer_prog_edn: String,
        signing_bytes: Vec<u8>,
        compress_preimages: bool,
        reply: mpsc::SyncSender<graph_store::Result<Vec<u8>>>,
    },
    BuildDelegatedBy {
        inner_root_hash: [u8; 32],
        reply: mpsc::SyncSender<graph_store::Result<(String, [u8; 32])>>,
    },
}

/// Computes the canonical SHA-256 hash of a `kcats` `Item` matching `crypto.kcats`'s `hash`.
pub fn hash_kcats_item(item: &Item) -> [u8; 32] {
    match item {
        Item::Bytes(b) => Sha256::digest(b.as_slice()).into(),
        Item::String(s) => Sha256::digest(s.as_bytes()).into(),
        other => Sha256::digest(other.emit().as_bytes()).into(),
    }
}

const MIN_PREIMAGE_EDN_LEN: usize = 64;
const MAX_PREIMAGE_DEPTH: usize = 8;
const MAX_PREIMAGE_EXPAND_BYTES: usize = 512 * 1024;
const SCRIPT_WORKER_THREADS: usize = 8;

fn walk_collect_static_preimages(item: &Item, out: &mut HashMap<[u8; 32], String>) {
    let edn = item.emit();
    if edn.len() >= MIN_PREIMAGE_EDN_LEN {
        let h: [u8; 32] = Sha256::digest(edn.as_bytes()).into();
        out.entry(h).or_insert(edn);
    }
    match item {
        Item::List(l) => {
            for el in l.iter() {
                walk_collect_static_preimages(el, out);
            }
        }
        Item::Assoc(a) => {
            for (_, v) in a.iter() {
                walk_collect_static_preimages(v, out);
            }
        }
        _ => {}
    }
}

pub fn collect_static_preimages_from_keyring(
    auth_script_edn: &str,
    signer_prog_edn: &str,
) -> HashMap<[u8; 32], String> {
    let mut out = HashMap::new();
    if let Ok(parsed) = serialize::parse(auth_script_edn.to_string()) {
        for it in parsed.iter() {
            walk_collect_static_preimages(it, &mut out);
        }
    }
    if let Ok(parsed) = serialize::parse(signer_prog_edn.to_string()) {
        for it in parsed.iter() {
            walk_collect_static_preimages(it, &mut out);
        }
    }
    out
}

fn compress_item_with_preimages(
    item: &Item,
    static_map: &HashMap<[u8; 32], String>,
) -> Item {
    if matches!(item, Item::List(_) | Item::Assoc(_)) {
        let edn = item.emit();
        if edn.len() >= MIN_PREIMAGE_EDN_LEN {
            let h: [u8; 32] = Sha256::digest(edn.as_bytes()).into();
            if static_map.contains_key(&h) {
                let tag: Item = fit!("$preimage");
                let hb: Item = h.to_vec().fit();
                return list!(tag, hb).fit();
            }
        }
    }
    match item {
        Item::List(l) => {
            let mapped: coll::List = l
                .iter()
                .map(|el| compress_item_with_preimages(el, static_map))
                .collect();
            mapped.fit()
        }
        _ => item.clone(),
    }
}

fn extract_preimage_token_hash(item: &Item) -> Option<[u8; 32]> {
    let Item::List(l) = item else {
        return None;
    };
    if l.len() != 2 || l.front() != Some(&fit!("$preimage")) {
        return None;
    }
    let Some(Item::Bytes(b)) = l.back() else {
        return None;
    };
    b.as_slice().try_into().ok()
}

fn expand_item_preimages(
    item: &Item,
    lookup: &dyn Fn(&[u8; 32]) -> Option<String>,
    depth: usize,
    budget: &mut usize,
) -> graph_store::Result<Item> {
    if depth > MAX_PREIMAGE_DEPTH {
        return Err(StoreError::InvalidSignature(
            "LockScript preimage nesting depth exceeded".into(),
        ));
    }
    if let Some(h) = extract_preimage_token_hash(item) {
        let edn = lookup(&h).ok_or_else(|| {
            StoreError::InvalidSignature(format!(
                "missing LockScript preimage for {}",
                graph_store::encode_b64(&h)
            ))
        })?;
        let actual: [u8; 32] = Sha256::digest(edn.as_bytes()).into();
        if actual != h {
            return Err(StoreError::InvalidSignature(
                "LockScript preimage SHA-256 mismatch".into(),
            ));
        }
        *budget = budget.saturating_add(edn.len());
        if *budget > MAX_PREIMAGE_EXPAND_BYTES {
            return Err(StoreError::InvalidSignature(
                "LockScript preimage expansion budget exceeded".into(),
            ));
        }
        let parsed = serialize::parse(edn)
            .map_err(|e| StoreError::InvalidSignature(format!("parse preimage: {e:?}")))?;
        let inner = parsed.front().ok_or_else(|| {
            StoreError::InvalidSignature("empty LockScript preimage".into())
        })?;
        return expand_item_preimages(inner, lookup, depth + 1, budget);
    }
    match item {
        Item::List(l) => {
            let mut out = coll::List::new();
            for el in l.iter() {
                out.push_back(expand_item_preimages(el, lookup, depth, budget)?);
            }
            Ok(out.fit())
        }
        _ => Ok(item.clone()),
    }
}

fn resolve_top_script_edn(
    slot: &Item,
    expected_hash: &[u8; 32],
    lookup: &dyn Fn(&[u8; 32]) -> Option<String>,
) -> graph_store::Result<String> {
    let mut budget = 0usize;
    let expanded = if let Item::Bytes(b) = slot {
        let h: [u8; 32] = b.as_slice().try_into().map_err(|_| {
            StoreError::InvalidSignature("script hash reference must be 32 bytes".into())
        })?;
        if &h != expected_hash {
            return Err(StoreError::InvalidSignature(
                "script hash reference does not match expected script_hash".into(),
            ));
        }
        let edn = lookup(&h).ok_or_else(|| {
            StoreError::InvalidSignature(format!(
                "missing LockScript preimage for {}",
                graph_store::encode_b64(&h)
            ))
        })?;
        let parsed = serialize::parse(edn)
            .map_err(|e| StoreError::InvalidSignature(format!("parse top preimage: {e:?}")))?;
        let inner = parsed
            .front()
            .ok_or_else(|| StoreError::InvalidSignature("empty top preimage".into()))?;
        expand_item_preimages(inner, lookup, 1, &mut budget)?
    } else if matches!(slot, Item::String(_)) {
        let Item::String(s) = slot else {
            unreachable!()
        };
        let actual: [u8; 32] = Sha256::digest(s.as_bytes()).into();
        if &actual != expected_hash {
            return Err(StoreError::InvalidSignature(
                "top-level script hash mismatch".into(),
            ));
        }
        return Ok(s.to_string());
    } else {
        expand_item_preimages(slot, lookup, 0, &mut budget)?
    };
    let edn = expanded.emit();
    let actual: [u8; 32] = Sha256::digest(edn.as_bytes()).into();
    if &actual != expected_hash {
        return Err(StoreError::InvalidSignature(
            "top-level script hash mismatch".into(),
        ));
    }
    Ok(edn)
}

fn scan_preimage_refs_in_item(
    item: &Item,
    store: &GraphStore,
    seen: &mut HashSet<[u8; 32]>,
    out: &mut Vec<([u8; 32], String)>,
    depth: usize,
) {
    if depth > MAX_PREIMAGE_DEPTH || out.len() >= 24 {
        return;
    }
    if let Some(h) = extract_preimage_token_hash(item) {
        if seen.insert(h) {
            if let Ok(Some(edn)) = store.get_lock_script(&h) {
                if let Ok(parsed) = serialize::parse(edn.clone()) {
                    for sub in parsed.iter() {
                        scan_preimage_refs_in_item(sub, store, seen, out, depth + 1);
                    }
                }
                out.push((h, edn));
            }
        }
        return;
    }
    if let Item::List(l) = item {
        for el in l.iter() {
            scan_preimage_refs_in_item(el, store, seen, out, depth);
        }
    }
}

/// Collects all `LockScript` preimages referenced by `sig_payload` from `store` (bottom-up order).
pub fn collect_head_preimages(store: &GraphStore, sig_payload: &[u8]) -> Vec<([u8; 32], String)> {
    let Ok(s) = std::str::from_utf8(sig_payload) else {
        return Vec::new();
    };
    let Ok(parsed) = serialize::parse(s.to_string()) else {
        return Vec::new();
    };
    let mut seen = HashSet::new();
    let mut out = Vec::new();
    if let Some(Item::List(bundle)) = parsed.front() {
        if let Some(Item::Bytes(b)) = bundle.front() {
            if let Ok(h) = <[u8; 32]>::try_from(b.as_slice()) {
                if seen.insert(h) {
                    if let Ok(Some(edn)) = store.get_lock_script(&h) {
                        if let Ok(sub_parsed) = serialize::parse(edn.clone()) {
                            for sub in sub_parsed.iter() {
                                scan_preimage_refs_in_item(sub, store, &mut seen, &mut out, 1);
                            }
                        }
                        out.push((h, edn));
                    }
                }
            }
        }
        for el in bundle.iter() {
            scan_preimage_refs_in_item(el, store, &mut seen, &mut out, 0);
        }
    }
    out
}

/// Validates and stores content-addressed `LockScript` preimages received over P2P (`SHA-256(edn) == h`).
/// Returns `Err(())` if any entry is malformed, oversized, or fails its SHA-256 preimage check.
pub fn ingest_verified_wire_preimages(
    store: &GraphStore,
    preimages: &[([u8; 32], String)],
) -> std::result::Result<(), ()> {
    if preimages.is_empty() {
        return Ok(());
    }
    if preimages.len() > 24 {
        return Err(());
    }
    let mut total_bytes = 0usize;
    for (h, edn) in preimages {
        total_bytes = total_bytes.saturating_add(edn.len());
        if edn.is_empty() || total_bytes > 256 * 1024 {
            return Err(());
        }
        let actual: [u8; 32] = Sha256::digest(edn.as_bytes()).into();
        if &actual != h {
            return Err(());
        }
    }
    for (h, edn) in preimages {
        let _ = store.put_lock_script(h, edn);
    }
    Ok(())
}

pub fn is_missing_preimage_store_error(err: &StoreError) -> bool {
    matches!(
        err,
        StoreError::InvalidSignature(msg) if msg.contains("missing LockScript preimage")
    )
}

static KCATS_SCRIPT_WORKER: Lazy<flume::Sender<ScriptJob>> = Lazy::new(|| {
    let (tx, rx) = flume::unbounded::<ScriptJob>();
    for worker_idx in 0..SCRIPT_WORKER_THREADS {
        let rx = rx.clone();
        std::thread::Builder::new()
            .name(format!("kcats-head-verifier-{worker_idx}"))
            .stack_size(16 * 1024 * 1024)
            .spawn(move || {
                let rt = tokio::runtime::Builder::new_current_thread()
                    .enable_all()
                    .build()
                    .expect("failed to build kcats-head-verifier runtime");
                let base_env = Environment::default();
                let auth_prog = serialize::parse("authenticate".to_string())
                    .expect("authenticate word parses");
                let del_by_prog = serialize::parse("delegated-by".to_string())
                    .expect("delegated-by word parses");
                // Precompute the pure-functional dictionary once so `authenticate` inside `Verify`
                // hits zero-clone no-op `unassign` and `Dictionary::ensure_resolved()`.
                let verify_base_env = {
                    let mut func_env = base_env.clone();
                    let func_prog = serialize::parse("functional".to_string())
                        .expect("functional word parses");
                    func_env.program.extend(func_prog);
                    let done = rt.block_on(axiom::eval(func_env));
                    match done.stack.to_list().front().cloned() {
                        Some(Item::Dictionary(mut func_dict)) => {
                            func_dict.resolve();
                            let mut env = base_env.clone();
                            env.dictionary = *func_dict;
                            env
                        }
                        _ => base_env.clone(),
                    }
                };

                while let Ok(job) = rx.recv() {
                    match job {
                        ScriptJob::Verify {
                            script_hash,
                            signing_bytes,
                            script_edn,
                            proof_item,
                            reply,
                        } => {
                            let res = (|| -> graph_store::Result<VerifiedScriptHead> {
                                // Pass `script_edn` as a raw `String` into `authenticate` and record the
                                // entry-ordered runtime trace of every recursive `authenticate` call!
                                let mut env = verify_base_env.clone();
                                env.push(script_hash.to_vec());
                                env.push(script_edn);
                                env.push(proof_item);
                                env.program.extend(auth_prog.clone());

                                let (done, raw_trace) =
                                    axiom::with_bounded_eval_trace(|| rt.block_on(axiom::eval(env)));
                                let top = done.stack.to_list().front().cloned();
                                match top {
                                    Some(Item::Bytes(authed))
                                        if authed.as_slice() == signing_bytes.as_slice() =>
                                    {
                                        let succeeded: Vec<([u8; 32], Vec<u8>)> = raw_trace
                                            .into_iter()
                                            .filter_map(|(h, b_opt)| b_opt.map(|b| (h, b)))
                                            .collect();
                                        let last_hop = succeeded
                                            .iter()
                                            .rposition(|(_, b)| b.as_slice() != signing_bytes.as_slice());
                                        let signer_hash = match last_hop {
                                            None => succeeded
                                                .first()
                                                .map(|(h, _)| *h)
                                                .or(Some(script_hash)),
                                            Some(idx) => succeeded
                                                .get(idx + 1)
                                                .map(|(h, _)| *h)
                                                .or_else(|| succeeded.last().map(|(h, _)| *h)),
                                        };
                                        let mut trace = Vec::with_capacity(succeeded.len().max(1));
                                        if !succeeded.iter().any(|(h, _)| *h == script_hash) {
                                            trace.push(script_hash);
                                        }
                                        for (h, _) in succeeded {
                                            if !trace.contains(&h) {
                                                trace.push(h);
                                            }
                                        }
                                        Ok(VerifiedScriptHead { trace, signer_hash })
                                    }
                                    _ => Err(StoreError::InvalidSignature(
                                        "authenticate script rejected StreamHead".into(),
                                    )),
                                }
                            })();
                            let _ = reply.send(res);
                        }
                        ScriptJob::Sign {
                            auth_script_edn,
                            signer_prog_edn,
                            signing_bytes,
                            compress_preimages,
                            reply,
                        } => {
                            let res = (|| -> graph_store::Result<Vec<u8>> {
                                let static_map = if compress_preimages {
                                    collect_static_preimages_from_keyring(
                                        &auth_script_edn,
                                        &signer_prog_edn,
                                    )
                                } else {
                                    HashMap::new()
                                };
                                let script_parsed = serialize::parse(auth_script_edn)
                                    .map_err(|e| StoreError::Crypto(format!("parse auth_script: {e:?}")))?;
                                let script_item = script_parsed.front().cloned().ok_or_else(|| {
                                    StoreError::Crypto("empty auth_script in keyring".into())
                                })?;
                                let signer_parsed = serialize::parse(signer_prog_edn)
                                    .map_err(|e| StoreError::Crypto(format!("parse signer_prog: {e:?}")))?;
                                let signer_prog = match signer_parsed.front().cloned() {
                                    Some(Item::List(l)) => (*l).clone(),
                                    _ => signer_parsed,
                                };

                                let mut env = base_env.clone();
                                env.push(signing_bytes);
                                env.program.extend(signer_prog);
                                let done = rt.block_on(axiom::eval(env));
                                let proof_item =
                                    done.stack.to_list().front().cloned().ok_or_else(|| {
                                        StoreError::Crypto("signer produced empty stack".into())
                                    })?;
                                if matches!(proof_item, Item::Error(_)) {
                                    return Err(StoreError::Crypto(format!(
                                        "signer error: {}",
                                        proof_item.emit()
                                    )));
                                }
                                let bundle: Item = if compress_preimages {
                                    let compact_script =
                                        compress_item_with_preimages(&script_item, &static_map);
                                    let compact_proof =
                                        compress_item_with_preimages(&proof_item, &static_map);
                                    list!(compact_script, compact_proof).fit()
                                } else {
                                    list!(script_item, proof_item).fit()
                                };
                                Ok(bundle.emit().into_bytes())
                            })();
                            let _ = reply.send(res);
                        }
                        ScriptJob::BuildDelegatedBy {
                            inner_root_hash,
                            reply,
                        } => {
                            let res = (|| -> graph_store::Result<(String, [u8; 32])> {
                                let mut env = base_env.clone();
                                env.push(inner_root_hash.to_vec());
                                env.program.extend(del_by_prog.clone());
                                let done = rt.block_on(axiom::eval(env));
                                let lock_item =
                                    done.stack.to_list().front().cloned().ok_or_else(|| {
                                        StoreError::Crypto("delegated-by produced empty stack".into())
                                    })?;
                                let sh = hash_kcats_item(&lock_item);
                                Ok((lock_item.emit(), sh))
                            })();
                            let _ = reply.send(res);
                        }
                    }
                }
            })
            .expect("failed to spawn kcats-head-verifier thread");
    }
    tx
});

struct KcatsHeadVerifier;

impl HeadVerifier for KcatsHeadVerifier {
    fn verify_script_head(
        &self,
        script_hash: &[u8; 32],
        signing_bytes: &[u8],
        signature_payload: &[u8],
    ) -> graph_store::Result<VerifiedScriptHead> {
        self.verify_script_head_with_preimages(
            script_hash,
            signing_bytes,
            signature_payload,
            &|_| None,
        )
    }

    fn verify_script_head_with_preimages(
        &self,
        script_hash: &[u8; 32],
        signing_bytes: &[u8],
        signature_payload: &[u8],
        lookup_preimage: &dyn Fn(&[u8; 32]) -> Option<String>,
    ) -> graph_store::Result<VerifiedScriptHead> {
        let payload_str = std::str::from_utf8(signature_payload)
            .map_err(|e| StoreError::InvalidSignature(e.to_string()))?;
        let parsed = serialize::parse(payload_str.to_string())
            .map_err(|e| StoreError::InvalidSignature(format!("{e:?}")))?;
        let Some(Item::List(bundle)) = parsed.front() else {
            return Err(StoreError::InvalidSignature(
                "script signature must be [script_or_hash proof-list]".into(),
            ));
        };
        if bundle.len() != 2 {
            return Err(StoreError::InvalidSignature(
                "script signature must have exactly 2 elements [script_or_hash proof-list]".into(),
            ));
        }
        let raw_script = bundle.front().unwrap();
        let raw_proof = bundle.back().unwrap();

        let script_edn = resolve_top_script_edn(raw_script, script_hash, lookup_preimage)?;
        let mut proof_budget = script_edn.len();
        let resolved_proof = expand_item_preimages(raw_proof, lookup_preimage, 0, &mut proof_budget)?;

        let (tx, rx) = mpsc::sync_channel(1);
        KCATS_SCRIPT_WORKER
            .send(ScriptJob::Verify {
                script_hash: *script_hash,
                signing_bytes: signing_bytes.to_vec(),
                script_edn,
                proof_item: resolved_proof,
                reply: tx,
            })
            .map_err(|_| StoreError::Crypto("kcats head verifier worker unavailable".into()))?;
        rx.recv()
            .map_err(|_| StoreError::Crypto("kcats head verifier dropped reply".into()))?
    }
}

/// Constructs `(top_lock_edn, top_script_hash)` = `(inner_root_hash delegated-by)` using `crypto.kcats`.
pub fn build_delegated_by_lock(inner_root_hash: &[u8; 32]) -> graph_store::Result<(String, [u8; 32])> {
    let (tx, rx) = mpsc::sync_channel(1);
    KCATS_SCRIPT_WORKER
        .send(ScriptJob::BuildDelegatedBy {
            inner_root_hash: *inner_root_hash,
            reply: tx,
        })
        .map_err(|_| StoreError::Crypto("kcats script worker unavailable".into()))?;
    rx.recv()
        .map_err(|_| StoreError::Crypto("kcats script worker dropped reply".into()))?
}

pub fn ensure_head_verifier_registered() {
    HEAD_VERIFIER_INIT.call_once(|| {
        set_default_head_verifier(Arc::new(KcatsHeadVerifier));
    });
}

pub fn run_script_signer(
    auth_script_edn: &str,
    signer_prog_edn: &str,
    signing_bytes: &[u8],
) -> graph_store::Result<Vec<u8>> {
    run_script_signer_opts(auth_script_edn, signer_prog_edn, signing_bytes, true)
}

/// Produces a self-contained `[script proof]` bundle with zero `[$preimage ...]` placeholders,
/// suitable for standalone one-shot challenge-response signatures (e.g. QR introductions)
/// before peers have exchanged `lock_scripts` preimages.
pub fn run_script_signer_inline(
    auth_script_edn: &str,
    signer_prog_edn: &str,
    signing_bytes: &[u8],
) -> graph_store::Result<Vec<u8>> {
    run_script_signer_opts(auth_script_edn, signer_prog_edn, signing_bytes, false)
}

fn run_script_signer_opts(
    auth_script_edn: &str,
    signer_prog_edn: &str,
    signing_bytes: &[u8],
    compress_preimages: bool,
) -> graph_store::Result<Vec<u8>> {
    let (tx, rx) = mpsc::sync_channel(1);
    KCATS_SCRIPT_WORKER
        .send(ScriptJob::Sign {
            auth_script_edn: auth_script_edn.to_string(),
            signer_prog_edn: signer_prog_edn.to_string(),
            signing_bytes: signing_bytes.to_vec(),
            compress_preimages,
            reply: tx,
        })
        .map_err(|_| StoreError::Crypto("kcats script signer worker unavailable".into()))?;
    rx.recv()
        .map_err(|_| StoreError::Crypto("kcats script signer dropped reply".into()))?
}

/// Seals unsealed events on `stream_id` using either the Ed25519 keyring or the stored
/// `(auth_script, signer_prog)` quotation for `auth_mode == "script"` streams.
pub fn seal_stream_auto(
    store: &mut GraphStore,
    stream_id: &str,
    timestamp: i64,
) -> Result<Option<StreamHead>, Error> {
    ensure_head_verifier_registered();
    let info = store.stream_info(stream_id).map_err(store_err)?;
    if info.auth_mode == "script" {
        let kr = store
            .get_keyring(stream_id)
            .map_err(store_err)?
            .ok_or_else(|| db_err(format!("no keyring entry for script stream '{stream_id}'")))?;
        let auth_script = kr.auth_script.ok_or_else(|| {
            db_err(format!("no auth_script in keyring for '{stream_id}'"))
        })?;
        let signer_prog = kr.signer_prog.ok_or_else(|| {
            db_err(format!("no signer_prog in keyring for '{stream_id}'"))
        })?;
        let static_preimages = collect_static_preimages_from_keyring(&auth_script, &signer_prog);
        for (h, edn) in &static_preimages {
            store.put_lock_script(h, edn).map_err(store_err)?;
        }
        store
            .seal_chunk_script(stream_id, kr.stream_key.as_ref(), timestamp, |msg| {
                run_script_signer(&auth_script, &signer_prog, msg)
            })
            .map_err(store_err)
    } else {
        store
            .seal_chunk_with_keyring(stream_id, timestamp)
            .map_err(store_err)
    }
}

pub fn db_err(msg: impl AsRef<str>) -> Error {
    Error::create(list!("database"), msg.as_ref(), Option::<Item>::None)
}

pub fn resolve_db_path() -> Result<PathBuf, Error> {
    if let Some(scoped) = current_scoped_db_path() {
        return Ok(scoped);
    }
    if let Ok(env_path) = std::env::var("KCATS_DB") {
        if !env_path.trim().is_empty() {
            return Ok(PathBuf::from(env_path));
        }
    }
    config::PlatformConfig::get()
        .ok()
        .and_then(|c| c.database.as_ref().map(|p| p.as_ref().clone()))
        .ok_or_else(|| db_err("no database path configured (set KCATS_DB or PlatformConfig)"))
}

static CANONICAL_DB_KEYS: Lazy<Mutex<HashMap<PathBuf, PathBuf>>> =
    Lazy::new(|| Mutex::new(HashMap::new()));

pub fn canonical_db_key(path: &Path) -> PathBuf {
    if let Ok(guard) = CANONICAL_DB_KEYS.lock() {
        if let Some(cached) = guard.get(path) {
            return cached.clone();
        }
    }
    match std::fs::canonicalize(path) {
        Ok(canon) => {
            if let Ok(mut guard) = CANONICAL_DB_KEYS.lock() {
                guard.insert(path.to_path_buf(), canon.clone());
            }
            canon
        }
        Err(_) => path.to_path_buf(),
    }
}

pub fn subscribe_db_commits(path: &Path) -> broadcast::Receiver<CommitNotice> {
    let key = canonical_db_key(path);
    let mut guard = DB_COMMIT_BUS.lock().unwrap();
    let tx = guard.entry(key).or_insert_with(|| {
        let (tx, _rx) = broadcast::channel(1024);
        tx
    });
    tx.subscribe()
}

pub fn notify_db_commit(path: &Path, notice: CommitNotice) {
    let key = canonical_db_key(path);
    if let Ok(guard) = DB_COMMIT_BUS.lock() {
        if let Some(tx) = guard.get(&key) {
            let _ = tx.send(notice);
        }
    }
}

static LAST_PANIC_SUMMARY: Lazy<Mutex<Option<String>>> = Lazy::new(|| Mutex::new(None));
static PANIC_RECORDER_INIT: Once = Once::new();

fn ensure_panic_recorder_installed() {
    PANIC_RECORDER_INIT.call_once(|| {
        let prev = std::panic::take_hook();
        std::panic::set_hook(Box::new(move |info| {
            let loc = info
                .location()
                .map(|l| format!("{}:{}:{}", l.file(), l.line(), l.column()))
                .unwrap_or_else(|| "<unknown>".to_string());
            let payload = if let Some(s) = info.payload().downcast_ref::<&str>() {
                (*s).to_string()
            } else if let Some(s) = info.payload().downcast_ref::<String>() {
                s.clone()
            } else {
                "<non-string panic payload>".to_string()
            };
            let thread_name = std::thread::current()
                .name()
                .unwrap_or("<unnamed>")
                .to_string();
            let summary = format!("thread '{thread_name}' panicked at {loc}: {payload}");
            let mut slot = LAST_PANIC_SUMMARY
                .lock()
                .unwrap_or_else(|e| e.into_inner());
            *slot = Some(summary);
            prev(info);
        }));
    });
}

pub fn open_shared_store(path: &Path) -> Result<Arc<Mutex<GraphStore>>, Error> {
    ensure_panic_recorder_installed();
    ensure_head_verifier_registered();
    let key = canonical_db_key(path);
    let mut guard = STORE_CACHE
        .lock()
        .map_err(|_| db_err("database cache lock poisoned"))?;
    if let Some(existing) = guard.get(&key) {
        return Ok(existing.clone());
    }
    if let Some(parent) = path.parent() {
        if !parent.as_os_str().is_empty() {
            let _ = std::fs::create_dir_all(parent);
        }
    }
    let mut store = GraphStore::open(path).map_err(store_err)?;
    let hook_key = key.clone();
    store.set_commit_hook(Arc::new(move |notice: CommitNotice| {
        for sid in &notice.touched_streams {
            notify_local_stream(&hook_key, sid);
        }
        notify_db_commit(&hook_key, notice);
    }));
    let shared = Arc::new(Mutex::new(store));
    guard.insert(key, shared.clone());
    Ok(shared)
}

pub fn subscribe_local_stream(path: &Path, stream_id: &str) -> watch::Receiver<u64> {
    let key = (canonical_db_key(path), stream_id.to_string());
    let mut guard = STREAM_WATCHERS.lock().unwrap();
    let tx = guard.entry(key).or_insert_with(|| {
        let (tx, _rx) = watch::channel(0u64);
        tx
    });
    tx.subscribe()
}

pub fn notify_local_stream(path: &Path, stream_id: &str) {
    let key = (canonical_db_key(path), stream_id.to_string());
    if let Ok(guard) = STREAM_WATCHERS.lock() {
        if let Some(tx) = guard.get(&key) {
            let next = tx.borrow().wrapping_add(1);
            let _ = tx.send(next);
        }
    }
}

/// Locks a shared `GraphStore` mutex, recovering cleanly if a prior holder unwound.
///
/// `GraphStore` holds only a `rusqlite::Connection` (whose `Transaction`/`Savepoint`
/// guards roll back automatically on drop) plus immutable config (`blob_dir`, hooks).
/// Recovering the guard and rolling back any stray non-autocommit SQLite transaction
/// prevents a single background-task panic from permanently bricking the node until force-stop.
pub fn lock_shared_store<'a>(
    shared: &'a Mutex<GraphStore>,
) -> std::sync::MutexGuard<'a, GraphStore> {
    match shared.lock() {
        Ok(guard) => guard,
        Err(poisoned) => {
            let last_panic = LAST_PANIC_SUMMARY
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .clone()
                .unwrap_or_else(|| "<no panic recorded>".to_string());
            eprintln!(
                "[graph_store] WARN: recovering poisoned GraphStore mutex (last panic: {last_panic})"
            );
            let guard = poisoned.into_inner();
            shared.clear_poison();
            if !guard.connection().is_autocommit() {
                let _ = guard.connection().execute_batch("ROLLBACK");
            }
            guard
        }
    }
}

pub(crate) fn with_store<T, F: FnOnce(&mut GraphStore) -> Result<T, Error>>(f: F) -> Result<T, Error> {
    let path = resolve_db_path()?;
    let shared = open_shared_store(&path)?;
    let mut guard = lock_shared_store(&shared);
    f(&mut guard)
}

pub fn store_err(e: StoreError) -> Error {
    db_err(e.to_string())
}

pub fn now_unix() -> i64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_secs() as i64)
        .unwrap_or(0)
}

/// Converts a `kcats::Item` into a `serde_json::Value`.
pub fn item_to_json(item: &Item) -> Result<Value, Error> {
    match item {
        Item::Int(i) => Ok(Value::Number((*i).into())),
        Item::Float(f) => serde_json::Number::from_f64(*f)
            .map(Value::Number)
            .ok_or_else(|| db_err("non-finite float in JSON conversion")),
        Item::String(s) => Ok(Value::String(s.to_string())),
        Item::Char(c) => Ok(Value::String(c.to_string())),
        Item::Word(w) => {
            let s = w.data.as_str();
            if s == "✅" {
                Ok(Value::Bool(true))
            } else {
                Ok(Value::String(s.to_string()))
            }
        }
        Item::Bytes(b) => Ok(Value::Array(
            b.iter().map(|byte| Value::Number((*byte).into())).collect(),
        )),
        Item::List(l) => {
            if l.is_empty() {
                return Ok(Value::Null);
            }
            // If it looks like a list of [key val] pairs (association literal), check if caller meant map
            let mut arr = Vec::with_capacity(l.len());
            for elem in l.iter() {
                arr.push(item_to_json(elem)?);
            }
            Ok(Value::Array(arr))
        }
        Item::Assoc(a) => {
            let mut map = Map::new();
            for (k, v) in a.iter() {
                let key_str = key_item_to_string(k)?;
                map.insert(key_str, item_to_json(v)?);
            }
            Ok(Value::Object(map))
        }
        Item::Set(s) => {
            let mut arr = Vec::with_capacity(s.len());
            for elem in s.iter() {
                arr.push(item_to_json(&Item::derive(elem.clone()))?);
            }
            Ok(Value::Array(arr))
        }
        other => Ok(Value::String(format!("{other:?}"))),
    }
}

/// Converts a `kcats::Item` (Association, list of `[key val]` pairs, or `🔳`) into a JSON Object.
fn item_to_json_object(item: Item) -> Result<Map<String, Value>, Error> {
    if let Item::List(ref l) = item {
        if l.is_empty() {
            return Ok(Map::new());
        }
    }
    let a = assoc::Associative::try_derive(item)?;
    let mut map = Map::new();
    for (k, v) in a.into_iter() {
        let key_str = key_item_to_string(&k)?;
        map.insert(key_str, item_to_json(&v)?);
    }
    Ok(map)
}

pub(crate) fn key_item_to_string(k: &assoc::KeyItem) -> Result<String, Error> {
    match k {
        assoc::KeyItem::String(s) => Ok(s.to_string()),
        assoc::KeyItem::Word(w) => Ok(w.data.to_string()),
        assoc::KeyItem::Int(i) => Ok(i.to_string()),
        other => Err(Error::expected(fit!("string-or-word"), other.clone())),
    }
}

/// Converts a `serde_json::Value` back into a `kcats::Item`.
pub fn json_to_item(val: &Value) -> Result<Item, Error> {
    match val {
        Value::Null => Ok(Item::default()),
        Value::Bool(true) => Ok(fit!("✅")),
        Value::Bool(false) => Ok(Item::default()),
        Value::Number(n) => {
            if let Some(i) = n.as_i64() {
                Ok(Item::Int(i))
            } else if let Some(u) = n.as_u64() {
                Ok(Item::Int(u as i64))
            } else if let Some(f) = n.as_f64() {
                Ok(Item::Float(f))
            } else {
                Ok(Item::default())
            }
        }
        Value::String(s) => Ok(s.clone().fit()),
        Value::Array(arr) => {
            let mut list = coll::List::new();
            for elem in arr {
                list.push_back(json_to_item(elem)?);
            }
            Ok(list.fit())
        }
        Value::Object(map) => {
            let mut a = assoc::AssociationContent::new();
            let is_entity_record = (map.contains_key("id") && map.contains_key("type"))
                || (map.contains_key("source_id") && map.contains_key("relation"));

            if is_entity_record {
                if let Some(Value::Object(props_map)) = map.get("properties") {
                    if let Some(edn_str) = props_map.get("_kcats").and_then(|v| v.as_str()) {
                        if let Ok(mut parsed_list) = serialize::parse(edn_str.to_string()) {
                            if let Some(parsed_item) = parsed_list.pop_front() {
                                let is_raw_value =
                                    map.get("type").and_then(|v| v.as_str()) == Some("Value");
                                if is_raw_value || !is_assoc_like(&parsed_item) {
                                    return Ok(parsed_item);
                                }
                                let parsed_assoc = assoc::Associative::try_derive(parsed_item)?;
                                for (k, v) in parsed_assoc.into_iter() {
                                    a.insert(k, v);
                                }
                                let is_generic_record =
                                    map.get("type").and_then(|v| v.as_str()) == Some("Record");
                                for (k, v) in map {
                                    if k == "properties" {
                                        continue;
                                    }
                                    if k == "name" && v.as_str() == Some("") {
                                        continue;
                                    }
                                    if is_generic_record
                                        && (k == "type"
                                            || (k == "id"
                                                && v.as_str()
                                                    .is_some_and(|s| s.starts_with("ev_"))))
                                    {
                                        continue;
                                    }
                                    let key = assoc::KeyItem::try_derive(k.as_str())
                                        .unwrap_or_else(|_| assoc::KeyItem::String(k.clone()));
                                    if !a.contains_key(&key) {
                                        a.insert(key, json_to_item(v)?);
                                    }
                                }
                                return Ok(std::sync::Arc::new(a).fit());
                            }
                        }
                    }
                    for (pk, pv) in props_map {
                        if pk == "_kcats" {
                            continue;
                        }
                        let key = assoc::KeyItem::try_derive(pk.as_str())
                            .unwrap_or_else(|_| assoc::KeyItem::String(pk.clone()));
                        a.insert(key, json_to_item(pv)?);
                    }
                }
            }

            for (k, v) in map {
                if is_entity_record && k == "properties" && v.is_object() {
                    continue;
                }
                let key = assoc::KeyItem::try_derive(k.as_str())
                    .unwrap_or_else(|_| assoc::KeyItem::String(k.clone()));
                a.insert(key, json_to_item(v)?);
            }
            Ok(std::sync::Arc::new(a).fit())
        }
    }
}

fn is_truthy(item: &Item) -> bool {
    match item {
        Item::List(l) => !l.is_empty(),
        Item::String(s) => !s.is_empty(),
        Item::Bytes(b) => !b.is_empty(),
        _ => true,
    }
}

fn opt_stream_key(item: Item) -> Result<Option<StreamKey>, Error> {
    if !is_truthy(&item) {
        return Ok(None);
    }
    let bytes: Bytes = item.try_fit()?;
    let arr: StreamKey = bytes
        .try_into()
        .map_err(|_| db_err("stream key must be exactly 32 bytes"))?;
    Ok(Some(arr))
}

fn extract_signing_key(key_item: Item) -> Result<SigningKey, Error> {
    let a = assoc::Associative::try_derive(key_item)?;
    let secret_item = a
        .get(&fit!("secret"))
        .ok_or_else(|| Error::expected(fit!("secret"), a.clone()))?;
    let secret_bytes: Bytes = secret_item.try_fit()?;
    let arr: [u8; 32] = secret_bytes
        .try_into()
        .map_err(|_| db_err("signing secret seed must be 32 bytes"))?;
    Ok(SigningKey::from_bytes(&arr))
}

pub(crate) fn assoc_get_str(a: &assoc::Associative, key: &str) -> Result<Option<String>, Error> {
    let k = assoc::KeyItem::try_derive(key)?;
    match a.get(&k) {
        Some(v) => {
            if !is_truthy(&v) {
                Ok(None)
            } else {
                let s: String = v.try_fit()?;
                Ok(Some(s))
            }
        }
        None => Ok(None),
    }
}

// --- Axioms ---

pub const GRAPH_CURSOR_STREAM_KEY: &str = "__graph__";

#[derive(Debug)]
struct AbortOnDrop(tokio::task::JoinHandle<()>);

impl Drop for AbortOnDrop {
    fn drop(&mut self) {
        self.0.abort();
    }
}

/// Reactive SQLite-backed property graph subscription pipe (`graph-watch`).
/// Emits plain row associations (identical to `graph-query`) using incremental `_row_id` delta
/// queries filtered in memory against `CommitNotice` broadcasts.
pub struct GraphWatchOut {
    pub id: u64,
    pub db_path: PathBuf,
    pub cypher: String,
    pub columns: Vec<String>,
    pub cursor: Arc<AtomicU64>,
    pub receiver: flume::Receiver<Item>,
    _feeder: Arc<AbortOnDrop>,
}

impl std::fmt::Debug for GraphWatchOut {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "GraphWatchOut({}, cursor={})",
            self.id,
            self.cursor.load(Ordering::Relaxed)
        )
    }
}

impl super::FutureTake for GraphWatchOut {
    type Item = Item;
    fn take_future<'a>(
        &'a mut self,
    ) -> Pin<Box<dyn std::future::Future<Output = Result<Option<Self::Item>, Error>> + Send + 'a>>
    {
        let rx = self.receiver.clone();
        Box::pin(async move { rx.recv_async().await.map(Some).or_else(|_| Ok(None)) })
    }
}

impl serialize::Display for GraphWatchOut {
    fn representation(&self) -> Item {
        let cols: coll::List = self
            .columns
            .iter()
            .map(|c| {
                assoc::KeyItem::try_derive(c.as_str())
                    .map(Item::derive)
                    .unwrap_or_else(|_| c.clone().fit())
            })
            .collect();
        assoc::Association::derive_iter([
            (fit!("type"), fit!("pipe")),
            (fit!("pipe-type"), fit!("graph-watch")),
            (fit!("id"), Item::Int(self.id as i64)),
            (fit!("cypher"), self.cypher.clone().fit()),
            (fit!("columns"), cols.fit()),
            (
                fit!("cursor"),
                Item::Int(self.cursor.load(Ordering::Relaxed) as i64),
            ),
        ])
        .fit()
    }
}

fn build_compile_config(scope_spec: &Option<super::structural_query::TrustScopeSpec>) -> CompileConfig {
    CompileConfig {
        trust_scope: scope_spec.as_ref().map(|s| TrustScope {
            self_root_address: s.self_root_address.clone(),
            contacts_stream_id: s.contacts_stream_id.clone(),
            extra_contacts_streams: s.extra_contacts_streams.clone(),
            extra_trusted_streams: s.extra_trusted_streams.clone(),
            max_hops: s.max_hops,
        }),
        persona_root: current_scoped_persona_root(),
        ..CompileConfig::default()
    }
}

/// Opens a reactive `GraphWatchOut` pipe against `db_path` for structural `(constraints, returns)`.
/// When `unwrap_single` is true and `returns` projects a single column, yields that column's `Item`
/// directly (useful for single-node internal watchers); otherwise yields row associations like `graph-query`.
pub fn graph_watch_at(
    db_path: &Path,
    constraints_item: Item,
    returns_item: Item,
    unwrap_single: bool,
) -> Result<Arc<GraphWatchOut>, Error> {
    let rt = tokio::runtime::Handle::try_current()
        .map_err(|_| db_err("graph-watch requires an active tokio runtime"))?;
    let compiled = super::structural_query::compile_structural_full(constraints_item, returns_item)?;
    let shared_store = open_shared_store(db_path)?;
    // Subscribe BEFORE reading frontier so zero commits between catch-up and live wait can be missed.
    let mut commit_rx = subscribe_db_commits(db_path);

    let id = NEXT_GRAPH_WATCH_ID.fetch_add(1, Ordering::Relaxed);
    let cursor_atomic = Arc::new(AtomicU64::new(compiled.after_rowid));
    let cursor_feeder = Arc::clone(&cursor_atomic);
    let (tx, rx) = flume::bounded::<Item>(64);

    let compiled_feeder = compiled.clone();
    let store_feeder = Arc::clone(&shared_store);
    let scoped_persona = current_scoped_persona_root();
    let single_alias = if unwrap_single && compiled.return_aliases.len() == 1 {
        Some(compiled.return_aliases[0].clone())
    } else {
        None
    };
    let is_unwrapped = single_alias.is_some();

    let join = rt.spawn(async move {
        let mut cursor = compiled_feeder.after_rowid;
        let mut seen_non_inc: HashSet<String> = HashSet::new();

        loop {
            let mut batch_items: Vec<Item> = Vec::new();
            let frontier_opt: Result<u64, Error> = {
                let store = lock_shared_store(&store_feeder);
                match store.commit_frontier() {
                    Ok(frontier) => {
                        if frontier > cursor {
                            let query_str = if compiled_feeder.is_incremental {
                                super::structural_query::build_delta_cypher(
                                    &compiled_feeder,
                                    cursor,
                                    frontier,
                                )
                            } else {
                                compiled_feeder.cypher.clone()
                            };
                            let mut cfg = build_compile_config(&compiled_feeder.trust_scope);
                            cfg.persona_root = scoped_persona.clone();
                            match gs_execute_cypher(
                                store.connection(),
                                &query_str,
                                &HashMap::new(),
                                cfg,
                            ) {
                                Ok(res) => {
                                    for row in res.rows {
                                        let converted = if let Some(ref alias) = single_alias {
                                            match row.get(alias) {
                                                Some(v) => json_to_item(v),
                                                None => json_to_item(&Value::Object(row)),
                                            }
                                        } else {
                                            json_to_item(&Value::Object(row))
                                        };
                                        if let Ok(item) = converted {
                                            if !compiled_feeder.is_incremental {
                                                let key = item.emit();
                                                if !seen_non_inc.insert(key) {
                                                    continue;
                                                }
                                            }
                                            batch_items.push(item);
                                        }
                                    }
                                    Ok(frontier)
                                }
                                Err(e) => Err(store_err(e)),
                            }
                        } else {
                            Ok(frontier)
                        }
                    }
                    Err(e) => Err(store_err(e)),
                }
            };

            match frontier_opt {
                Ok(frontier) if frontier > cursor => {
                    cursor = frontier;
                    cursor_feeder.store(cursor, Ordering::Relaxed);
                }
                Ok(_) => {}
                Err(_) => return,
            }

            for item in batch_items {
                if tx.send_async(item).await.is_err() {
                    return;
                }
            }

            if tx.is_disconnected() {
                return;
            }

            loop {
                match commit_rx.recv().await {
                    Ok(notice) => {
                        if notice.new_frontier <= cursor {
                            continue;
                        }
                        if compiled_feeder.prefilter.matches(
                            &notice.touched_streams,
                            &notice.touched_node_types,
                            notice.has_tombstone,
                        ) {
                            break;
                        }
                    }
                    Err(broadcast::error::RecvError::Lagged(_)) => {
                        // Overflowed broadcast ring: fall back to direct SQLite frontier check!
                        break;
                    }
                    Err(broadcast::error::RecvError::Closed) => return,
                }
            }
        }
    });

    let columns = if is_unwrapped {
        Vec::new()
    } else {
        compiled.return_aliases
    };

    Ok(Arc::new(GraphWatchOut {
        id,
        db_path: canonical_db_key(db_path),
        cypher: compiled.cypher,
        columns,
        cursor: cursor_atomic,
        receiver: rx,
        _feeder: Arc::new(AbortOnDrop(join)),
    }))
}

/// `graph-watch`: `( constraints_list returns_sized -- graph_watch_pipe )`
pub fn graph_watch(constraints_item: Item, returns_item: Item) -> axiom::ItemResult {
    let db_path = resolve_db_path()?;
    graph_watch_at(&db_path, constraints_item, returns_item, false).map(Item::GraphWatch)
}

/// `graph-frontier`: `( -- max_commit_rowid_int )`
pub fn graph_frontier() -> axiom::ItemResult {
    let frontier = with_store(|store| store.commit_frontier().map_err(store_err))?;
    Ok(Item::Int(frontier as i64))
}

static CURSOR_SWAP_LOCK: Lazy<tokio::sync::Mutex<()>> =
    Lazy::new(|| tokio::sync::Mutex::new(()));

/// `cursor`: `( cursor_name_str [prog] -- old_row_id_int )`
///
/// Atomically reads the persisted integer cursor (`0` if unset), evaluates `[prog]` on top of
/// `[old_row_id]` in a pure `functional` sandbox, persists the resulting non-negative integer ToS,
/// and returns a copy of `old_row_id`. Passing `[]` (`🔳`) leaves the cursor unchanged.
pub fn cursor(name_item: Item, prog_item: Item) -> Sometime<'static, axiom::ItemResult> {
    if matches!(&prog_item, Item::List(l) if l.is_empty()) {
        let res = (|| -> axiom::ItemResult {
            let name: String = name_item.try_fit()?;
            let val = with_store(|store| {
                store
                    .get_cursor(&name, GRAPH_CURSOR_STREAM_KEY)
                    .map_err(store_err)
            })?;
            Ok(Item::Int(val as i64))
        })();
        return Sometime::Now(res);
    }
    Sometime::Future(Box::pin(async move {
        let name: String = name_item.try_fit()?;
        let _guard = CURSOR_SWAP_LOCK.lock().await;
        let old_val = with_store(|store| {
            store
                .get_cursor(&name, GRAPH_CURSOR_STREAM_KEY)
                .map_err(store_err)
        })? as i64;
        let new_item = super::materialize::eval_swap_program(
            Item::Int(old_val),
            prog_item,
            super::materialize::DEFAULT_SNIPPET_MAX_STEPS,
        )
        .await?;
        let new_val: i64 = new_item.try_fit()?;
        if new_val < 0 {
            return Err(db_err("cursor row_id cannot be negative"));
        }
        if new_val != old_val {
            with_store(|store| {
                store
                    .set_cursor(&name, GRAPH_CURSOR_STREAM_KEY, new_val as u64)
                    .map_err(store_err)
            })?;
        }
        Ok(Item::Int(old_val))
    }))
}

/// `graph-query`: `( constraints_list returns_sized -- rows_list )`
///
/// Compiles a homoiconic `kcats` structural query via [`super::structural_query::compile_structural_to_cypher`]
/// and executes it against the active `GraphStore` (expanding `DerivedRelation` macros and
/// `RelationType` inverses automatically).
pub fn graph_query(constraints_item: Item, returns_item: Item) -> axiom::ItemResult {
    let (cypher_str, scope_spec) =
        super::structural_query::compile_structural_with_scope(constraints_item, returns_item)?;
    let cfg = build_compile_config(&scope_spec);
    let res = with_store(|store| {
        gs_execute_cypher(store.connection(), &cypher_str, &HashMap::new(), cfg).map_err(store_err)
    })?;

    let mut out = coll::List::new();
    for row in res.rows {
        out.push_back(json_to_item(&Value::Object(row))?);
    }
    Ok(out.fit())
}

/// `cypher`: `( query_str params_assoc_or_empty -- rows_list )`
pub fn cypher(q_item: Item, params_item: Item) -> axiom::ItemResult {
    let query: String = q_item.try_fit()?;
    let params_map: HashMap<String, Value> = item_to_json_object(params_item)?
        .into_iter()
        .collect();
    let scoped_persona = current_scoped_persona_root();

    let res = with_store(|store| {
        let mut cfg = CompileConfig::default();
        cfg.persona_root = scoped_persona.clone();
        gs_execute_cypher(store.connection(), &query, &params_map, cfg).map_err(store_err)
    })?;

    let mut out = coll::List::new();
    for row in res.rows {
        out.push_back(json_to_item(&Value::Object(row))?);
    }
    Ok(out.fit())
}

/// `cypher-write`: `( stream_id query_str params_assoc_or_empty -- rows_list )`
pub fn cypher_write(stream_item: Item, q_item: Item, params_item: Item) -> axiom::ItemResult {
    let stream_id: String = stream_item.try_fit()?;
    let query: String = q_item.try_fit()?;
    let params_map: HashMap<String, Value> = item_to_json_object(params_item)?
        .into_iter()
        .collect();
    let scoped_persona = current_scoped_persona_root();
    super::p2p::check_writer_root_for_stream(&stream_id)?;

    let res = with_store(|store| {
        if let Some(ref p) = scoped_persona {
            if !store.persona_has_stream(p, &stream_id).map_err(store_err)? {
                return Err(db_err(format!(
                    "cypher-write: stream '{stream_id}' is not accessible to active persona"
                )));
            }
        }
        store
            .execute_cypher_write(&stream_id, &query, &params_map, now_unix())
            .map_err(store_err)
    })?;
    if let Ok(path) = resolve_db_path() {
        notify_local_stream(&path, &stream_id);
    }

    let mut out = coll::List::new();
    for row in res.rows {
        out.push_back(json_to_item(&Value::Object(row))?);
    }
    Ok(out.fit())
}

/// `graph-fts`: `( query_str limit_int -- nodes_list )`
pub fn graph_fts(q_item: Item, limit_item: Item) -> axiom::ItemResult {
    let query: String = q_item.try_fit()?;
    let limit: i64 = limit_item.try_fit()?;
    let scoped_persona = current_scoped_persona_root();
    let ids = with_store(|store| {
        store
            .fts_search_scoped(&query, scoped_persona.as_deref())
            .map_err(store_err)
    })?;

    let mut out = coll::List::new();
    for id in ids.into_iter().take(limit.max(0) as usize) {
        out.push_back(id.fit());
    }
    Ok(out.fit())
}

/// `graph-activate`: `( anchors_list max_depth_int -- activated_list )`
pub fn graph_activate(anchors_item: Item, depth_item: Item) -> axiom::ItemResult {
    let anchors_list: coll::List = anchors_item.try_fit()?;
    let max_depth: i64 = depth_item.try_fit()?;
    let mut anchors = Vec::with_capacity(anchors_list.len());
    for a in anchors_list {
        let s: String = a.try_fit()?;
        anchors.push(s);
    }

    let scoped_persona = current_scoped_persona_root();
    let cfg = ActivationConfig {
        max_depth: max_depth.max(1) as usize,
        persona_root: scoped_persona,
        ..ActivationConfig::default()
    };
    let nodes = with_store(|store| {
        gs_spreading_activation(store.connection(), &anchors, &cfg).map_err(store_err)
    })?;
    let val = serde_json::to_value(nodes).map_err(|e| db_err(e.to_string()))?;
    json_to_item(&val)
}

/// `graph-stream`: `( stream_id pubkey_bytes encrypted_flag -- identity_id )`
pub fn graph_stream(stream_item: Item, pk_item: Item, enc_item: Item) -> axiom::ItemResult {
    let stream_id: String = stream_item.try_fit()?;
    let pk_bytes: Bytes = pk_item.try_fit()?;
    if pk_bytes.is_empty() {
        return Err(db_err("stream pubkey cannot be empty"));
    }
    let pk: &[u8] = &pk_bytes;
    let encrypted = is_truthy(&enc_item);
    let scoped_persona = current_scoped_persona_root();
    super::p2p::check_writer_root_for_stream(&stream_id)?;

    let id = with_store(|store| {
        if scoped_persona.is_some() {
            if let Ok(existing) = store.stream_info(&stream_id) {
                if existing.pubkey.as_slice() != pk {
                    return Err(db_err(format!(
                        "graph-stream: pubkey mismatch for stream '{stream_id}'"
                    )));
                }
            }
        }
        let sid_row = store
            .ensure_stream(&stream_id, pk, "stream", encrypted)
            .map_err(store_err)?;
        if let Some(ref p) = scoped_persona {
            store
                .grant_persona_stream(p, &stream_id)
                .map_err(store_err)?;
        }
        Ok(sid_row)
    })?;
    Ok(Item::Int(id))
}

fn slugify_id_part(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut prev_us = false;
    for ch in text.chars() {
        if ch.is_ascii_alphanumeric() {
            out.push(ch.to_ascii_lowercase());
            prev_us = false;
        } else if !prev_us && !out.is_empty() {
            out.push('_');
            prev_us = true;
        }
    }
    out.trim_matches('_').to_string()
}

fn derive_node_id(node_type: &str, name: &str) -> Result<String, Error> {
    let name_slug = slugify_id_part(name);
    if name_slug.is_empty() {
        return Err(db_err(
            "graph-node requires either an explicit `id` or a non-empty `name`",
        ));
    }
    let type_slug = slugify_id_part(node_type);
    if type_slug.is_empty() {
        Ok(format!("node_{name_slug}"))
    } else {
        Ok(format!("{type_slug}_{name_slug}"))
    }
}

/// `graph-node`: `( stream_id node_assoc -- node_id_str )`
///
/// `node_assoc` keys:
/// - `type` (optional, defaults to `"Concept"`)
/// - `name` (used to deterministically derive `id` as `<type>_<name>` when `id` is omitted)
/// - `id` (optional explicit override)
/// - Any additional top-level keys (e.g. `[year 1949]`, `[birth_year 1903]`) are stored as node
///   properties directly (an explicit `properties` sub-association is also accepted and merged).
pub fn graph_node(stream_item: Item, node_item: Item) -> axiom::ItemResult {
    let stream_id: String = stream_item.try_fit()?;
    let scoped_persona = current_scoped_persona_root();
    super::p2p::check_writer_root_for_stream(&stream_id)?;
    let a = assoc::Associative::try_derive(node_item)?;
    let node_type = assoc_get_str(&a, "type")?.unwrap_or_else(|| "Concept".to_string());
    let name = assoc_get_str(&a, "name")?.unwrap_or_default();
    let node_id = match assoc_get_str(&a, "id")? {
        Some(explicit) => explicit,
        None => derive_node_id(&node_type, &name)?,
    };
    let mut props_map = match a.get(&assoc::KeyItem::try_derive("properties")?) {
        Some(p) => item_to_json_object(p)?,
        None => Map::new(),
    };
    for (k, v) in a.into_iter() {
        let key_str = key_item_to_string(&k)?;
        if matches!(key_str.as_str(), "id" | "type" | "name" | "properties") {
            continue;
        }
        props_map.insert(key_str, item_to_json(&v)?);
    }
    let props_val = Value::Object(props_map);

    with_store(|store| {
        if let Some(ref p) = scoped_persona {
            if !store.persona_has_stream(p, &stream_id).map_err(store_err)? {
                return Err(db_err(format!(
                    "graph-node: stream '{stream_id}' is not accessible to active persona"
                )));
            }
        }
        store
            .append_node_upsert(&stream_id, &node_id, &node_type, &name, &props_val, now_unix())
            .map_err(store_err)
    })?;
    if let Ok(path) = resolve_db_path() {
        notify_local_stream(&path, &stream_id);
    }
    Ok(node_id.fit())
}

/// `graph-edge`: `( stream_id edge_assoc -- [[seq N] [edge_id "..."]] )`
///
/// `edge_assoc` keys: `source` (or `source_id`), `relation`, `target` (or `target_id`),
/// `edge_id` (optional), plus any additional top-level keys (e.g. `[trust 8]`, `[nature "friends"]`)
/// stored directly as edge properties (an explicit `properties` sub-association is also accepted).
pub fn graph_edge(stream_item: Item, edge_item: Item) -> axiom::ItemResult {
    let stream_id: String = stream_item.try_fit()?;
    let scoped_persona = current_scoped_persona_root();
    super::p2p::check_writer_root_for_stream(&stream_id)?;
    let a = assoc::Associative::try_derive(edge_item)?;
    let src = match assoc_get_str(&a, "source")? {
        Some(s) => s,
        None => assoc_get_str(&a, "source_id")?
            .ok_or_else(|| Error::expected(fit!("source"), a.clone()))?,
    };
    let rel = assoc_get_str(&a, "relation")?
        .ok_or_else(|| Error::expected(fit!("relation"), a.clone()))?;
    let dst = match assoc_get_str(&a, "target")? {
        Some(t) => t,
        None => assoc_get_str(&a, "target_id")?
            .ok_or_else(|| Error::expected(fit!("target"), a.clone()))?,
    };
    let edge_id = assoc_get_str(&a, "edge_id")?;
    let mut props_map = match a.get(&fit!("properties")) {
        Some(p) => item_to_json_object(p)?,
        None => Map::new(),
    };
    for (k, v) in a.into_iter() {
        let key_str = key_item_to_string(&k)?;
        if matches!(
            key_str.as_str(),
            "source" | "source_id" | "relation" | "target" | "target_id" | "edge_id" | "properties"
        ) {
            continue;
        }
        props_map.insert(key_str, item_to_json(&v)?);
    }
    let props_val = Value::Object(props_map);

    let (seq, assigned_id) = with_store(|store| {
        if let Some(ref p) = scoped_persona {
            if !store.persona_has_stream(p, &stream_id).map_err(store_err)? {
                return Err(db_err(format!(
                    "graph-edge: stream '{stream_id}' is not accessible to active persona"
                )));
            }
        }
        store
            .append_edge_upsert(
                &stream_id,
                edge_id.as_deref(),
                &src,
                &rel,
                &dst,
                &props_val,
                now_unix(),
            )
            .map_err(store_err)
    })?;
    if let Ok(path) = resolve_db_path() {
        notify_local_stream(&path, &stream_id);
    }

    json_to_item(&serde_json::json!({
        "seq": seq,
        "edge_id": assigned_id,
    }))
}

/// `graph-tombstone`: `( stream_id node_id -- seq )`
pub fn graph_tombstone(stream_item: Item, node_id_item: Item) -> axiom::ItemResult {
    let stream_id: String = stream_item.try_fit()?;
    let node_id: String = node_id_item.try_fit()?;
    let scoped_persona = current_scoped_persona_root();
    super::p2p::check_writer_root_for_stream(&stream_id)?;
    let seq = with_store(|store| {
        if let Some(ref p) = scoped_persona {
            if !store.persona_has_stream(p, &stream_id).map_err(store_err)? {
                return Err(db_err(format!(
                    "graph-tombstone: stream '{stream_id}' is not accessible to active persona"
                )));
            }
        }
        store
            .append_node_tombstone(&stream_id, &node_id, now_unix())
            .map_err(store_err)
    })?;
    if let Ok(path) = resolve_db_path() {
        notify_local_stream(&path, &stream_id);
    }
    Ok(Item::Int(seq as i64))
}

fn is_assoc_like(item: &Item) -> bool {
    match item {
        Item::Assoc(_) => true,
        Item::List(l) => {
            !l.is_empty()
                && l.iter().all(|elem| match elem {
                    Item::List(pair) => {
                        pair.len() == 2
                            && matches!(
                                pair.front(),
                                Some(Item::Word(_) | Item::String(_) | Item::Int(_))
                            )
                    }
                    _ => false,
                })
        }
        _ => false,
    }
}

/// Appends any `kcats` `Item` to `stream_id` in `GraphStore` with optional content deduplication:
/// - Associative items with `(source|source_id, relation, target|target_id)` become `Edge` events.
/// - Other associative items become `Node` events (indexing fields for Cypher / FTS5).
/// - Arbitrary non-associative `kcats` values (e.g. `[foo bar]`, `"hello"`, `42`) become `Value` nodes.
/// - When `skip_unchanged` is true, compares canonical `_kcats` EDN against `current_nodes` / `current_edges`
///   and returns `Ok(None)` without appending if identical.
/// Stores `"_kcats"` canonical EDN so `Out::Stream` round-trips exact `kcats` types losslessly.
pub fn append_kcats_item_to_stream_ext(
    store: &mut GraphStore,
    stream_id: &str,
    item: &Item,
    timestamp: i64,
    skip_unchanged: bool,
) -> Result<Option<u64>, Error> {
    let kcats_edn = item.emit();

    if is_assoc_like(item) {
        let a = assoc::Associative::try_derive(item.clone())?;
        let src_opt = match assoc_get_str(&a, "source")? {
            Some(s) => Some(s),
            None => assoc_get_str(&a, "source_id")?,
        };
        let rel_opt = assoc_get_str(&a, "relation")?;
        let dst_opt = match assoc_get_str(&a, "target")? {
            Some(t) => Some(t),
            None => assoc_get_str(&a, "target_id")?,
        };

        if let (Some(src), Some(rel), Some(dst)) = (src_opt, rel_opt, dst_opt) {
            let mut edge_id = assoc_get_str(&a, "edge_id")?;
            if skip_unchanged && edge_id.is_none() {
                let digest = Sha256::digest(format!("{src}|{rel}|{dst}").as_bytes());
                let b64 = encode_b64(&digest[..16]);
                edge_id = Some(format!("e_{b64}"));
            }
            if skip_unchanged {
                if let Some(ref eid) = edge_id {
                    let prev_edn: Option<String> = store
                        .connection()
                        .query_row(
                            "SELECT json_extract(properties, '$._kcats') FROM current_edges WHERE _stream_id = ?1 AND edge_id = ?2 LIMIT 1",
                            [stream_id, eid.as_str()],
                            |r| r.get(0),
                        )
                        .ok()
                        .flatten();
                    if prev_edn.as_deref() == Some(kcats_edn.as_str()) {
                        return Ok(None);
                    }
                }
            }
            let mut props_map = match a.get(&fit!("properties")) {
                Some(p) => item_to_json_object(p)?,
                None => Map::new(),
            };
            for (k, v) in a.into_iter() {
                let key_str = key_item_to_string(&k)?;
                if matches!(
                    key_str.as_str(),
                    "source"
                        | "source_id"
                        | "relation"
                        | "target"
                        | "target_id"
                        | "edge_id"
                        | "properties"
                ) {
                    continue;
                }
                props_map.insert(key_str, item_to_json(&v)?);
            }
            props_map.insert("_kcats".to_string(), Value::String(kcats_edn));
            let (seq, _) = store
                .append_edge_upsert(
                    stream_id,
                    edge_id.as_deref(),
                    &src,
                    &rel,
                    &dst,
                    &Value::Object(props_map),
                    timestamp,
                )
                .map_err(store_err)?;
            return Ok(Some(seq));
        }

        let node_type = assoc_get_str(&a, "type")?.unwrap_or_else(|| "Record".to_string());
        let name = assoc_get_str(&a, "name")?.unwrap_or_default();
        let (node_id, is_ephemeral_id) = match assoc_get_str(&a, "id")? {
            Some(explicit) => (explicit, false),
            None => {
                if !name.is_empty() {
                    (derive_node_id(&node_type, &name)?, false)
                } else {
                    let next_seq = store.stream_info(stream_id).map_err(store_err)?.next_seq;
                    (format!("ev_{next_seq}"), true)
                }
            }
        };
        if skip_unchanged && !is_ephemeral_id {
            let prev_edn: Option<String> = store
                .connection()
                .query_row(
                    "SELECT json_extract(properties, '$._kcats') FROM current_nodes WHERE _stream_id = ?1 AND id = ?2 LIMIT 1",
                    [stream_id, node_id.as_str()],
                    |r| r.get(0),
                )
                .ok()
                .flatten();
            if prev_edn.as_deref() == Some(kcats_edn.as_str()) {
                return Ok(None);
            }
        }
        let mut props_map = match a.get(&assoc::KeyItem::try_derive("properties")?) {
            Some(p) => item_to_json_object(p)?,
            None => Map::new(),
        };
        for (k, v) in a.into_iter() {
            let key_str = key_item_to_string(&k)?;
            if matches!(key_str.as_str(), "id" | "type" | "name" | "properties") {
                continue;
            }
            props_map.insert(key_str, item_to_json(&v)?);
        }
        props_map.insert("_kcats".to_string(), Value::String(kcats_edn));
        let seq = store
            .append_node_upsert(
                stream_id,
                &node_id,
                &node_type,
                &name,
                &Value::Object(props_map),
                timestamp,
            )
            .map_err(store_err)?;
        return Ok(Some(seq));
    }

    let next_seq = store.stream_info(stream_id).map_err(store_err)?.next_seq;
    let node_id = format!("ev_{next_seq}");
    let props_val = serde_json::json!({ "_kcats": kcats_edn });
    let seq = store
        .append_node_upsert(stream_id, &node_id, "Value", "", &props_val, timestamp)
        .map_err(store_err)?;
    Ok(Some(seq))
}

/// Appends any `kcats` `Item` to `stream_id` in `GraphStore`.
pub fn append_kcats_item_to_stream(
    store: &mut GraphStore,
    stream_id: &str,
    item: &Item,
    timestamp: i64,
) -> Result<u64, Error> {
    let seq = append_kcats_item_to_stream_ext(store, stream_id, item, timestamp, false)?;
    Ok(seq.expect("skip_unchanged=false always appends"))
}

/// Converts a `StreamEvent` back into its `kcats` `Item` representation.
pub fn stream_event_to_kcats_item(ev: &StreamEvent) -> Result<Item, Error> {
    match ev {
        StreamEvent::Node {
            seq,
            op,
            id,
            node_type,
            name,
            properties,
            timestamp,
        } => {
            if *op == EventOp::Tombstone {
                return json_to_item(&serde_json::json!({
                    "op": "tombstone",
                    "id": id,
                    "seq": seq,
                    "timestamp": timestamp,
                }));
            }
            let props_val: Value =
                serde_json::from_str(properties).unwrap_or_else(|_| serde_json::json!({}));
            if let Some(edn_str) = props_val.get("_kcats").and_then(|v| v.as_str()) {
                let mut parsed = serialize::parse(edn_str.to_string())?;
                return Ok(parsed.pop_front().unwrap_or_default());
            }
            json_to_item(&serde_json::json!({
                "id": id,
                "type": node_type,
                "name": name,
                "seq": seq,
                "timestamp": timestamp,
                "properties": props_val,
            }))
        }
        StreamEvent::Edge {
            seq,
            op,
            edge_id,
            source_id,
            relation,
            target_id,
            properties,
            timestamp,
        } => {
            let props_val: Value =
                serde_json::from_str(properties).unwrap_or_else(|_| serde_json::json!({}));
            if *op == EventOp::Upsert {
                if let Some(edn_str) = props_val.get("_kcats").and_then(|v| v.as_str()) {
                    let mut parsed = serialize::parse(edn_str.to_string())?;
                    return Ok(parsed.pop_front().unwrap_or_default());
                }
            }
            json_to_item(&serde_json::json!({
                "op": op.as_str(),
                "edge_id": edge_id,
                "source_id": source_id,
                "relation": relation,
                "target_id": target_id,
                "seq": seq,
                "timestamp": timestamp,
                "properties": props_val,
            }))
        }
    }
}

/// Decodes a canonical 32-byte stream ID from URL-safe unpadded Base64 (43 chars) or hex (64 chars).
pub fn decode_stream_id_32(stream_id: &str) -> Option<[u8; 32]> {
    graph_store::crypto::decode_digest_32(stream_id).ok()
}

/// Encodes a 32-byte stream ID into canonical URL-safe unpadded Base64 (43 chars).
pub fn encode_stream_id_32(bytes: &[u8]) -> String {
    graph_store::encode_b64(bytes)
}

/// Reads the first (`seq == 1`) `kcats` `Item` sealed in `stream_id` (used as stream metadata).
pub fn read_first_stream_item(store: &GraphStore, stream_id: &str) -> Option<Item> {
    let frontier = store.contiguous_readable_seq(stream_id).unwrap_or(0);
    if frontier == 0 {
        return None;
    }
    let evs = store.read_events(stream_id, 0, 1).ok()?;
    let ev = evs.first()?;
    stream_event_to_kcats_item(ev).ok()
}

/// Reads all contiguous readable `kcats` `Item`s from `stream_id` in `store` in strict `seq` order.
pub fn read_stream_items_from_store(store: &GraphStore, stream_id: &str) -> Vec<Item> {
    let frontier = store.contiguous_readable_seq(stream_id).unwrap_or(0);
    if frontier == 0 {
        return Vec::new();
    }
    let Ok(evs) = store.read_events(stream_id, 0, frontier) else {
        return Vec::new();
    };
    evs.iter()
        .filter_map(|ev| stream_event_to_kcats_item(ev).ok())
        .collect()
}

/// Reads all contiguous readable `kcats` `Item`s for `stream_id` from the active local `GraphStore`.
pub fn read_local_stream_items(stream_id: &str) -> Result<Vec<Item>, Error> {
    with_store(|store| Ok(read_stream_items_from_store(store, stream_id)))
}

/// Idempotently loads `graph_node` JSON schema files/directories into the active local `GraphStore`.
pub fn load_schemas_into_local_store(paths: &[PathBuf]) -> Result<usize, Error> {
    with_store(|store| {
        store
            .load_schemas(paths)
            .map(|r| r.streams_loaded)
            .map_err(store_err)
    })
}

/// `stream-seal`: `( stream_id signing_key_assoc stream_key_or_empty -- head_json_str_or_empty )`
pub fn stream_seal(
    stream_item: Item,
    key_item: Item,
    stream_key_item: Item,
) -> axiom::ItemResult {
    let stream_id: String = stream_item.try_fit()?;
    let sk = extract_signing_key(key_item)?;
    let stream_key = opt_stream_key(stream_key_item)?;

    let head_opt = with_store(|store| {
        store
            .seal_chunk(&stream_id, &sk, stream_key.as_ref(), now_unix())
            .map_err(store_err)
    })?;

    match head_opt {
        Some(head) => {
            if let Ok(path) = resolve_db_path() {
                notify_local_stream(&path, &stream_id);
            }
            let s = serde_json::to_string(&head).map_err(|e| db_err(e.to_string()))?;
            Ok(s.fit())
        }
        None => Ok(Item::default()),
    }
}

/// `stream-chunk`: `( stream_id chunk_index stream_key_or_empty -- chunk_json_str )`
pub fn stream_chunk(
    stream_item: Item,
    chunk_idx_item: Item,
    stream_key_item: Item,
) -> axiom::ItemResult {
    let stream_id: String = stream_item.try_fit()?;
    let chunk_idx: i64 = chunk_idx_item.try_fit()?;
    let stream_key = opt_stream_key(stream_key_item)?;

    let chunk = with_store(|store| {
        store
            .reconstruct_chunk(&stream_id, chunk_idx as u64, stream_key.as_ref())
            .map_err(store_err)
    })?;
    let s = serde_json::to_string(&chunk).map_err(|e| db_err(e.to_string()))?;
    Ok(s.fit())
}

/// `stream-ingest`: `( head_json_str chunk_json_str stream_key_or_empty -- ✅ )`
pub fn stream_ingest(
    head_item: Item,
    chunk_item: Item,
    stream_key_item: Item,
) -> axiom::ItemResult {
    let head_str: String = head_item.try_fit()?;
    let chunk_str: String = chunk_item.try_fit()?;
    let stream_key = opt_stream_key(stream_key_item)?;

    let head: StreamHead =
        serde_json::from_str(&head_str).map_err(|e| db_err(e.to_string()))?;
    let chunk: VerifiedChunk =
        serde_json::from_str(&chunk_str).map_err(|e| db_err(e.to_string()))?;

    with_store(|store| {
        store
            .verify_and_accept_head(&head, None)
            .map_err(store_err)?;
        store
            .ingest_verified_chunk(&chunk, stream_key.as_ref())
            .map_err(store_err)
    })?;
    if let Ok(path) = resolve_db_path() {
        notify_local_stream(&path, &chunk.stream_id);
    }
    Ok(fit!("✅"))
}

/// `stream-unlock`: `( stream_id stream_key_bytes -- promoted_chunks_int )`
/// Registers `stream_key` in the local keyring and promotes any buffered `opaque_chunks`
/// into live `nodes`/`edges` (deleting the redundant opaque rows).
pub fn stream_unlock(stream_item: Item, key_item: Item) -> axiom::ItemResult {
    let stream_id: String = stream_item.try_fit()?;
    let key_bytes: Bytes = key_item.try_fit()?;
    let raw: [u8; 32] = key_bytes
        .try_into()
        .map_err(|_| db_err("stream key or secret must be 32 bytes"))?;

    // Accept either a raw `stream_key` OR a `stream_secret` whose derived `stream_id` matches `stream_id`!
    let (derived_id, derived_key) = derive_stream_capability(&raw);
    let stream_key: StreamKey = if derived_id == stream_id {
        derived_key
    } else {
        raw
    };

    let promoted = with_store(|store| {
        store
            .unlock_stream(&stream_id, &stream_key)
            .map_err(store_err)
    })?;
    if let Ok(path) = resolve_db_path() {
        notify_local_stream(&path, &stream_id);
    }
    Ok(Item::Int(promoted as i64))
}

/// `stream-freeze`: `( stream_id final_tree_size root_hash_bytes -- ✅ )`
/// Pins a revoked/superseded stream at `(final_tree_size, root_hash)` so late-joining peers
/// can verify pre-compromise chunks `0..final_tree_size` while rejecting newer attacker heads.
pub fn stream_freeze(
    stream_item: Item,
    tree_size_item: Item,
    root_item: Item,
) -> axiom::ItemResult {
    let stream_id: String = stream_item.try_fit()?;
    let tree_size: i64 = tree_size_item.try_fit()?;
    if tree_size < 0 {
        return Err(db_err("tree_size cannot be negative"));
    }
    let root_bytes: Bytes = root_item.try_fit()?;
    let root_hash: [u8; 32] = root_bytes
        .try_into()
        .map_err(|_| db_err("root_hash must be 32 bytes"))?;

    with_store(|store| {
        store
            .freeze_stream(&stream_id, tree_size as u64, &root_hash, now_unix())
            .map_err(store_err)
    })?;
    Ok(fit!("✅"))
}

/// `identity-status`: `( root_id_bytes_or_hex_or_auth -- status_assoc )`
/// Returns the local cached root identity lifecycle status (`id`, `dead?`, `dead-reason`, `assigned`, `revoked`).
pub fn identity_status(id_item: Item) -> axiom::ItemResult {
    let root_id: [u8; 32] = match id_item {
        Item::Bytes(b) => (*b)
            .try_into()
            .map_err(|_| db_err("root_id must be 32 bytes"))?,
        Item::String(s) => graph_store::decode_digest_32(s.as_str()).map_err(store_err)?,
        other => {
            let a = assoc::Associative::try_derive(other)?;
            if let Some(addr_v) = a
                .get(&fit!("address"))
                .or_else(|| a.get(&fit!("root_address")))
            {
                let s = String::try_derive(addr_v)?;
                graph_store::decode_digest_32(s.trim()).map_err(store_err)?
            } else if let Some(rid_v) = a.get(&fit!("root-id")) {
                let b: Bytes = rid_v.try_fit()?;
                b.try_into()
                    .map_err(|_| db_err("root_id must be 32 bytes"))?
            } else if let Some(sh_v) = a.get(&fit!("script-hash")) {
                let b: Bytes = sh_v.try_fit()?;
                let sh: [u8; 32] = b
                    .try_into()
                    .map_err(|_| db_err("script-hash must be 32 bytes"))?;
                let (_, top_sh) = build_delegated_by_lock(&sh).map_err(store_err)?;
                top_sh
            } else if a.get(&fit!("public")).is_some() {
                let mut pairs = Vec::new();
                for (k, v) in a.clone().into_iter() {
                    if k != fit!("secret") {
                        pairs.push((k, v));
                    }
                }
                if !pairs.iter().any(|(k, _)| k == &fit!("type")) {
                    pairs.push((fit!("type"), fit!("signing-key")));
                }
                let pub_assoc: Item = assoc::Association::derive_iter(pairs).fit();
                let lock_parsed = serialize::parse(format!("[{} ⚓ verify]", pub_assoc.emit()))?;
                let inner_item = lock_parsed
                    .front()
                    .ok_or_else(|| db_err("failed to build p2pk lock"))?;
                let inner_sh = hash_kcats_item(inner_item);
                let (_, top_sh) = build_delegated_by_lock(&inner_sh).map_err(store_err)?;
                top_sh
            } else if let Some(pk_v) = a.get(&fit!("pubkey")) {
                let b: Bytes = pk_v.try_fit()?;
                graph_store::pubkey_digest_32(&b)
            } else {
                return Err(db_err(
                    "identity-status assoc requires [address], [root-id], [script-hash], [public], or [pubkey]",
                ));
            }
        }
    };

    let st = with_store(|store| store.identity_status(&root_id).map_err(store_err))?;
    let assigned: coll::List = st
        .assigned_children
        .into_iter()
        .map(|(h, label)| {
            assoc::Association::derive_iter([
                (fit!("child-hash"), h.to_vec().fit()),
                (fit!("label"), label.fit()),
            ])
            .fit()
        })
        .collect();
    let revoked: coll::List = st
        .revoked_children
        .into_iter()
        .map(|(h, reason)| {
            assoc::Association::derive_iter([
                (fit!("child-hash"), h.to_vec().fit()),
                (fit!("reason"), reason.fit()),
            ])
            .fit()
        })
        .collect();

    let mut entries: Vec<(assoc::KeyItem, Item)> = vec![
        (fit!("id"), graph_store::encode_b64(&st.root_id).fit()),
        (fit!("root-id"), st.root_id.to_vec().fit()),
        (fit!("dead?"), Item::derive(st.is_dead)),
        (fit!("assigned"), assigned.fit()),
        (fit!("revoked"), revoked.fit()),
    ];
    if let Some(reason) = st.dead_reason {
        entries.push((fit!("dead-reason"), reason.fit()));
    }
    Ok(assoc::Association::derive_iter(entries).fit())
}

// --- Hybrid BlobStore Helpers & Axioms ---

pub fn decode_digest_item(item: &Item, label: &str) -> Result<[u8; 32], Error> {
    match item {
        Item::Bytes(b) => b
            .as_slice()
            .try_into()
            .map_err(|_| db_err(format!("{label} must be 32 bytes"))),
        Item::String(s) => graph_store::decode_digest_32(s.as_str()).map_err(store_err),
        other => Err(Error::expected(fit!("bytes-or-digest-str"), other.clone())),
    }
}

pub fn blob_ref_to_item(blob_ref: &BlobRef) -> Item {
    let mut entries: Vec<(assoc::KeyItem, Item)> = vec![
        (fit!("type"), fit!("Blob")),
        (fit!("merkle_root"), encode_b64(&blob_ref.merkle_root).fit()),
        (fit!("byte_size"), Item::Int(blob_ref.byte_size as i64)),
        (fit!("chunk_size"), Item::Int(blob_ref.chunk_size as i64)),
        (fit!("chunk_count"), Item::Int(blob_ref.chunk_count as i64)),
        (fit!("encrypted"), Item::derive(blob_ref.encrypted)),
        (fit!("mime_type"), blob_ref.mime_type.clone().fit()),
    ];
    if let Some(ref sha) = blob_ref.sha256 {
        entries.push((fit!("sha256"), encode_b64(sha).fit()));
    }
    if !blob_ref.filename.is_empty() {
        entries.push((fit!("filename"), blob_ref.filename.clone().fit()));
    }
    if let Some(ref key) = blob_ref.key {
        entries.push((fit!("key"), key.to_vec().fit()));
    }
    assoc::Association::derive_iter(entries).fit()
}

pub fn blob_status_to_item(status: &BlobStatus) -> Item {
    let mut entries: Vec<(assoc::KeyItem, Item)> = vec![
        (fit!("type"), fit!("BlobStatus")),
        (fit!("merkle_root"), encode_b64(&status.merkle_root).fit()),
        (fit!("byte_size"), Item::Int(status.byte_size as i64)),
        (fit!("chunk_size"), Item::Int(status.chunk_size as i64)),
        (fit!("chunk_count"), Item::Int(status.chunk_count as i64)),
        (fit!("present_chunks"), Item::Int(status.present_chunks as i64)),
        (fit!("complete"), Item::derive(status.complete)),
        (fit!("encrypted"), Item::derive(status.encrypted)),
        (fit!("has_key"), Item::derive(status.has_key)),
        (fit!("mime_type"), status.mime_type.clone().fit()),
    ];
    if !status.filename.is_empty() {
        entries.push((fit!("filename"), status.filename.clone().fit()));
    }
    assoc::Association::derive_iter(entries).fit()
}

pub fn blob_ref_from_item(item: &Item) -> Result<BlobRef, Error> {
    let a = assoc::Associative::try_derive(item.clone())?;
    let mut merkle_root: Option<[u8; 32]> = None;
    let mut byte_size: Option<u64> = None;
    let mut chunk_size: u64 = DEFAULT_BLOB_CHUNK_SIZE;
    let mut chunk_count: Option<u64> = None;
    let mut encrypted = false;
    let mut key: Option<StreamKey> = None;
    let mut sha256: Option<[u8; 32]> = None;
    let mut mime_type = "application/octet-stream".to_string();
    let mut filename = String::new();

    for (k, v) in a.into_iter() {
        let key_str = key_item_to_string(&k)?;
        match key_str.as_str() {
            "merkle_root" | "merkle-root" => {
                merkle_root = Some(decode_digest_item(&v, "merkle_root")?);
            }
            "byte_size" | "byte-size" => {
                let n: i64 = v.try_fit()?;
                if n < 0 {
                    return Err(db_err("byte_size cannot be negative"));
                }
                byte_size = Some(n as u64);
            }
            "chunk_size" | "chunk-size" => {
                let n: i64 = v.try_fit()?;
                if n <= 0 {
                    return Err(db_err("chunk_size must be positive"));
                }
                chunk_size = n as u64;
            }
            "chunk_count" | "chunk-count" => {
                if is_truthy(&v) {
                    let n: i64 = v.try_fit()?;
                    if n < 0 {
                        return Err(db_err("chunk_count cannot be negative"));
                    }
                    chunk_count = Some(n as u64);
                }
            }
            "encrypted" => {
                encrypted = is_truthy(&v);
            }
            "key" => {
                if is_truthy(&v) {
                    key = Some(decode_digest_item(&v, "blob key")?);
                }
            }
            "sha256" => {
                if is_truthy(&v) {
                    sha256 = Some(decode_digest_item(&v, "sha256")?);
                }
            }
            "mime_type" | "mime-type" => {
                if is_truthy(&v) {
                    mime_type = v.try_fit()?;
                }
            }
            "filename" => {
                if is_truthy(&v) {
                    filename = v.try_fit()?;
                }
            }
            _ => {}
        }
    }

    let merkle_root = merkle_root.ok_or_else(|| db_err("blob ref requires [merkle_root]"))?;
    let byte_size = byte_size.ok_or_else(|| db_err("blob ref requires [byte_size]"))?;
    let eff_count = chunk_count.unwrap_or_else(|| expected_chunk_count(byte_size, chunk_size));
    Ok(BlobRef {
        merkle_root,
        byte_size,
        chunk_size,
        chunk_count: eff_count,
        encrypted,
        key,
        sha256,
        mime_type,
        filename,
    })
}

fn parse_blob_put_opts(opts_item: Item) -> Result<BlobPutOpts, Error> {
    let mut opts = BlobPutOpts::default();
    if let Item::List(ref l) = opts_item {
        if l.is_empty() {
            return Ok(opts);
        }
    }
    let a = assoc::Associative::try_derive(opts_item)?;
    for (k, v) in a.into_iter() {
        let key_str = key_item_to_string(&k)?;
        match key_str.as_str() {
            "chunk_size" | "chunk-size" => {
                let n: i64 = v.try_fit()?;
                if n <= 0 {
                    return Err(db_err("chunk_size must be positive"));
                }
                opts.chunk_size = n as u64;
            }
            "encrypted" => {
                opts.encrypted = is_truthy(&v);
            }
            "key" => {
                if is_truthy(&v) {
                    opts.key = Some(decode_digest_item(&v, "blob key")?);
                }
            }
            "mime_type" | "mime-type" => {
                if is_truthy(&v) {
                    opts.mime_type = v.try_fit()?;
                }
            }
            "filename" => {
                if is_truthy(&v) {
                    opts.filename = v.try_fit()?;
                }
            }
            _ => {}
        }
    }
    Ok(opts)
}

/// `blob-put`: `( bytes_or_file_path opts -- blob_ref_assoc )`
pub fn blob_put(source_item: Item, opts_item: Item) -> axiom::ItemResult {
    let opts = parse_blob_put_opts(opts_item)?;
    let blob_ref = match source_item {
        Item::Bytes(b) => with_store(|store| store.put_blob_bytes(&b, opts).map_err(store_err))?,
        Item::String(p) => {
            let path = Path::new(p.as_str());
            if !path.is_file() {
                return Err(db_err(format!(
                    "blob-put file path not found: {p} (use `encode` to put raw text bytes)"
                )));
            }
            with_store(|store| store.put_blob_path(path, opts).map_err(store_err))?
        }
        other => return Err(Error::expected(fit!("bytes-or-file-path"), other)),
    };
    Ok(blob_ref_to_item(&blob_ref))
}

/// `blob-info`: `( blob_ref_or_merkle_root -- status_assoc_or_🔳 )`
pub fn blob_info(target_item: Item) -> axiom::ItemResult {
    let root: [u8; 32] = match target_item {
        Item::Bytes(_) | Item::String(_) => decode_digest_item(&target_item, "merkle_root")?,
        other => blob_ref_from_item(&other)?.merkle_root,
    };
    let status_opt = with_store(|store| store.blob_status(&root).map_err(store_err))?;
    Ok(match status_opt {
        Some(st) => blob_status_to_item(&st),
        None => Item::default(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn lock_shared_store_recovers_after_panic_and_rolls_back_tx() {
        let dir = std::env::temp_dir().join(format!(
            "kcats_poison_recover_{}",
            uuid::Uuid::new_v4()
        ));
        let db_path = dir.join("test.db");
        let shared = open_shared_store(&db_path).expect("open_shared_store");

        // Simulate a thread panicking while holding the mutex mid-BEGIN transaction
        let shared_panic = Arc::clone(&shared);
        let handle = std::thread::spawn(move || {
            let guard = shared_panic.lock().unwrap();
            guard.connection().execute_batch("BEGIN IMMEDIATE").unwrap();
            panic!("simulated panic while holding GraphStore mutex");
        });
        assert!(handle.join().is_err());
        assert!(shared.is_poisoned());

        // lock_shared_store must recover, roll back the open tx, and clear poison
        {
            let guard = lock_shared_store(&shared);
            assert!(guard.connection().is_autocommit());
            let _ = guard.commit_frontier().expect("DB still usable");
        }
        assert!(!shared.is_poisoned());

        let _ = std::fs::remove_dir_all(&dir);
    }
}
