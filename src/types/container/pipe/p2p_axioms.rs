use super::*;

// --- Native `kcats` Pipe Types (`StreamIn`) ---

const ADAPTIVE_BURST_WINDOW_MS: u64 = 50;
const ADAPTIVE_MAX_BATCH_ITEMS: usize = 256;

pub struct StreamIn {
    pub stream_id: String,
    pub peer: Arc<PeerHandle>,
    pub writer_lock: Arc<tokio::sync::Mutex<()>>,
    pub closed: AtomicBool,
    pub metadata: std::sync::Mutex<Option<Item>>,
    pub batch_size: usize,
    pub skip_unchanged: bool,
    pub unsealed_count: AtomicUsize,
    pub last_seal_ms: std::sync::atomic::AtomicU64,
    pub flush_scheduled: AtomicBool,
}

impl std::fmt::Debug for StreamIn {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "StreamIn({})", self.stream_id)
    }
}

impl StreamIn {
    pub fn id_bytes_32(&self) -> Option<[u8; 32]> {
        db::decode_stream_id_32(&self.stream_id)
    }

    pub fn metadata(&self) -> Option<Item> {
        if let Ok(guard) = self.metadata.lock() {
            if guard.is_some() {
                return guard.clone();
            }
        }
        let fetched = self
            .peer
            .store
            .lock()
            .ok()
            .and_then(|s| db::read_first_stream_item(&s, &self.stream_id));
        if let Some(ref m) = fetched {
            if let Ok(mut guard) = self.metadata.lock() {
                *guard = Some(m.clone());
            }
        }
        fetched
    }

    pub fn read_items(&self) -> Vec<Item> {
        self.peer
            .store
            .lock()
            .map(|s| db::read_stream_items_from_store(&s, &self.stream_id))
            .unwrap_or_default()
    }

    /// Flushes any pending unsealed burst items on this stream into a single signed Merkle chunk.
    pub async fn flush_pending_async(self: &Arc<Self>) -> Result<(), Error> {
        let _guard = self.writer_lock.lock().await;
        self.flush_scheduled.store(false, Ordering::Release);
        if self.unsealed_count.load(Ordering::Acquire) == 0 {
            return Ok(());
        }
        let head_opt = {
            let mut store = self
                .peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            let info = store.stream_info(&self.stream_id).map_err(db::store_err)?;
            self.unsealed_count.store(0, Ordering::Release);
            if info.next_seq <= info.sealed_seq {
                None
            } else {
                let h = db::seal_stream_auto(&mut store, &self.stream_id, db::now_unix())?;
                self.last_seal_ms.store(now_unix_ms(), Ordering::Release);
                h
            }
        };
        if let Some(head) = head_opt {
            db::notify_local_stream(&self.peer.db_path, &self.stream_id);
            self.peer.notify_local_head(self.stream_id.clone(), head);
        }
        Ok(())
    }

    /// Appends a batch of truthy `Item`s atomically under `writer_lock` and seals them using
    /// adaptive 50 ms / 256-item burst coalescing (`0 ms` immediate single-chunk seal when idle!).
    pub async fn put_batch(self: &Arc<Self>, items: &[Item]) -> Result<(), Error> {
        if items.is_empty() {
            return Ok(());
        }
        if self.closed.load(Ordering::Acquire) {
            return Err(super::closed_error(false));
        }
        for it in items {
            if matches!(it, Item::Error(_)) {
                return Err(p2p_err("cannot put an Error value into a stream"));
            }
        }
        let truthy_items: Vec<&Item> = items.iter().filter(|it| axiom::is_truthy(it)).collect();
        let has_close = truthy_items.len() != items.len();

        let writer_guard = current_scoped_writer_root();
        let scoped_persona = db::current_scoped_persona_root();
        let _guard = self.writer_lock.lock().await;

        let (head_opt, first_item_opt, did_append, need_timer, prev_seal_ms) = {
            let mut store = self
                .peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            if let Some(ref w) = writer_guard {
                check_writer_root_on_store(&store, &self.stream_id, w)?;
            }
            if let Some(ref p) = scoped_persona {
                if !store
                    .persona_has_stream(p, &self.stream_id)
                    .map_err(db::store_err)?
                {
                    return Err(p2p_err(format!(
                        "stream-put: stream '{}' is not accessible to active persona",
                        self.stream_id
                    )));
                }
            }
            let stream_inf = store.stream_info(&self.stream_id).map_err(db::store_err)?;
            if let Some(frozen_ts) = stream_inf.frozen_tree_size {
                return Err(p2p_err(format!(
                    "stream '{}' is frozen at tree_size {frozen_ts}",
                    self.stream_id
                )));
            }
            let was_empty = stream_inf.next_seq == 0;
            let now = db::now_unix();
            let mut appended_count = 0usize;
            let mut first_appended: Option<Item> = None;
            for &it in &truthy_items {
                let seq_opt = db::append_kcats_item_to_stream_ext(
                    &mut store,
                    &self.stream_id,
                    it,
                    now,
                    self.skip_unchanged,
                )?;
                if seq_opt.is_some() {
                    if was_empty && first_appended.is_none() {
                        first_appended = Some(it.clone());
                    }
                    appended_count += 1;
                }
            }
            if has_close {
                self.closed.store(true, Ordering::Release);
            }
            let prev_ms = self.last_seal_ms.load(Ordering::Acquire);
            if appended_count == 0 && !has_close {
                (None, None, false, false, prev_ms)
            } else {
                let pending = self
                    .unsealed_count
                    .fetch_add(appended_count, Ordering::AcqRel)
                    + appended_count;
                let now_ms = now_unix_ms();
                let should_seal_now = if has_close {
                    true
                } else if self.batch_size > 1 {
                    was_empty || pending >= self.batch_size
                } else {
                    let idle =
                        prev_ms == 0 || now_ms.saturating_sub(prev_ms) >= ADAPTIVE_BURST_WINDOW_MS;
                    was_empty || idle || pending >= ADAPTIVE_MAX_BATCH_ITEMS
                };
                if should_seal_now {
                    self.unsealed_count.store(0, Ordering::Release);
                    self.flush_scheduled.store(false, Ordering::Release);
                    let h = match db::seal_stream_auto(&mut store, &self.stream_id, now) {
                        Ok(h) => h,
                        Err(e) => {
                            let _ = store.discard_unsealed_tail(&self.stream_id);
                            return Err(e);
                        }
                    };
                    self.last_seal_ms.store(now_unix_ms(), Ordering::Release);
                    (h, first_appended, appended_count > 0, false, prev_ms)
                } else {
                    let arm_timer =
                        self.batch_size <= 1 && !self.flush_scheduled.swap(true, Ordering::AcqRel);
                    (None, first_appended, appended_count > 0, arm_timer, prev_ms)
                }
            }
        };

        if let Some(first_it) = first_item_opt {
            if let Ok(mut mg) = self.metadata.lock() {
                if mg.is_none() {
                    *mg = Some(first_it);
                }
            }
        }
        if did_append {
            db::notify_local_stream(&self.peer.db_path, &self.stream_id);
        }
        if let Some(head) = head_opt {
            self.peer
                .notify_local_head(self.stream_id.clone(), head);
        }
        drop(_guard);

        if need_timer {
            let elapsed = now_unix_ms().saturating_sub(prev_seal_ms);
            let sleep_ms = ADAPTIVE_BURST_WINDOW_MS.saturating_sub(elapsed).max(5);
            let flush_pipe = self.clone();
            tokio::spawn(async move {
                tokio::time::sleep(Duration::from_millis(sleep_ms)).await;
                let _ = flush_pipe.flush_pending_async().await;
            });
        }
        Ok(())
    }

    pub fn put(self: &Arc<Self>, item: Item) -> types::Sometime<'static, Result<(), Error>> {
        if self.closed.load(Ordering::Acquire) {
            return types::Sometime::Now(Err(super::closed_error(false)));
        }
        if matches!(item, Item::Error(_)) {
            return types::Sometime::Now(Err(p2p_err("cannot put an Error value into a stream")));
        }
        let this = self.clone();
        types::Sometime::Future(Box::pin(async move { this.put_batch(&[item]).await }))
    }
}

pub fn build_stream_info_assoc(store: &GraphStore, stream_id: &str) -> Result<Item, Error> {
    let info = store.stream_info(stream_id).map_err(db::store_err)?;
    let kr = store
        .get_keyring(stream_id)
        .map_err(db::store_err)?
        .unwrap_or_default();
    let readable_seq = store.contiguous_readable_seq(stream_id).unwrap_or(0);

    let mut entries: Vec<(assoc::KeyItem, Item)> = vec![
        (fit!("id"), info.stream_id.fit()),
        (fit!("pubkey"), info.pubkey.to_vec().fit()),
        (fit!("auth-mode"), info.auth_mode.clone().fit()),
        (fit!("kind"), info.kind.fit()),
        (fit!("encrypted"), Item::derive(info.encrypted)),
        (fit!("next-seq"), Item::Int(info.next_seq as i64)),
        (fit!("sealed-seq"), Item::Int(info.sealed_seq as i64)),
        (fit!("readable-seq"), Item::Int(readable_seq as i64)),
        (fit!("tree-size"), Item::Int(info.tree_size as i64)),
    ];
    if info.auth_mode == "script" {
        entries.push((fit!("script-hash"), info.pubkey.to_vec().fit()));
    }
    if let Some(rid) = info.root_id {
        entries.push((fit!("root-id"), rid.to_vec().fit()));
    }
    if let Some(root) = info.root_hash {
        entries.push((fit!("root-hash"), root.to_vec().fit()));
    }
    if let Some(frozen) = info.frozen_tree_size {
        entries.push((fit!("frozen-tree-size"), Item::Int(frozen as i64)));
    }
    if let Some(key) = kr.stream_key {
        entries.push((fit!("key"), key.to_vec().fit()));
    }
    if let Some(sec) = kr.stream_secret {
        entries.push((fit!("secret"), sec.to_vec().fit()));
    }
    if let Some(meta) = db::read_first_stream_item(store, stream_id) {
        entries.push((fit!("metadata"), meta));
    }
    Ok(assoc::Association::derive_iter(entries).fit())
}

impl crate::serialize::Display for StreamIn {
    fn representation(&self) -> Item {
        let mut props = vec![
            (fit!("type"), fit!("pipe")),
            (fit!("pipe-type"), fit!("stream-in")),
            (fit!("id"), self.stream_id.clone().fit()),
            (fit!("peer-id"), self.peer.peer_id.to_string().fit()),
        ];
        if let Some(meta) = self.metadata() {
            props.push((fit!("metadata"), meta));
        }
        assoc::Association::derive_iter(props).fit()
    }
}

// --- Parsed Stream Spec Helper ---

struct StreamWatchSpec {
    stream_id: String,
    share: bool,
    timeout_ms: u64,
    min_tree_size: u64,
}

fn ensure_stream_from_spec(
    peer: &Arc<PeerHandle>,
    spec_item: Item,
) -> Result<StreamWatchSpec, Error> {
    let scoped_persona = db::current_scoped_persona_root();

    // Shorthand: existing `StreamIn`, bare string `stream_id`, or 32-byte ID already registered in SQLite.
    if let Item::StreamIn(s) = spec_item {
        let store = peer
            .store
            .lock()
            .map_err(|_| p2p_err("store lock poisoned"))?;
        let info = store.stream_info(&s.stream_id).map_err(db::store_err)?;
        if let Some(ref p) = scoped_persona {
            if !store
                .persona_has_stream(p, &info.stream_id)
                .map_err(db::store_err)?
            {
                return Err(p2p_err(format!(
                    "stream '{}' is not accessible to active persona",
                    info.stream_id
                )));
            }
        }
        return Ok(StreamWatchSpec {
            stream_id: info.stream_id,
            share: false,
            timeout_ms: 8000,
            min_tree_size: 1,
        });
    }
    if let Item::Bytes(b) = spec_item {
        let arr: [u8; 32] = (*b)
            .try_into()
            .map_err(|_| p2p_err("stream id bytes must be 32 bytes"))?;
        let sid = super::structural_query::encode_b64_nopad(&arr);
        let store = peer
            .store
            .lock()
            .map_err(|_| p2p_err("store lock poisoned"))?;
        let info = store.stream_info(&sid).map_err(db::store_err)?;
        if let Some(ref p) = scoped_persona {
            if !store
                .persona_has_stream(p, &info.stream_id)
                .map_err(db::store_err)?
            {
                return Err(p2p_err(format!(
                    "stream '{}' is not accessible to active persona",
                    info.stream_id
                )));
            }
        }
        return Ok(StreamWatchSpec {
            stream_id: info.stream_id,
            share: false,
            timeout_ms: 8000,
            min_tree_size: 1,
        });
    }
    if let Item::String(s) = spec_item {
        let store = peer
            .store
            .lock()
            .map_err(|_| p2p_err("store lock poisoned"))?;
        let info = store.stream_info(&s).map_err(db::store_err)?;
        if let Some(ref p) = scoped_persona {
            if !store
                .persona_has_stream(p, &info.stream_id)
                .map_err(db::store_err)?
            {
                return Err(p2p_err(format!(
                    "stream '{}' is not accessible to active persona",
                    info.stream_id
                )));
            }
        }
        return Ok(StreamWatchSpec {
            stream_id: info.stream_id,
            share: false,
            timeout_ms: 8000,
            min_tree_size: 1,
        });
    }

    let a = assoc::Associative::try_derive(spec_item)?;
    let secret_opt: Option<[u8; 32]> = match a.get(&fit!("secret")) {
        Some(v) if axiom::is_truthy(&v) => Some(db::decode_digest_item(&v, "secret")?),
        _ => None,
    };

    let (derived_id, derived_key) = match secret_opt {
        Some(ref sec) => {
            let (id, k) = derive_stream_capability(sec);
            (Some(id), Some(k))
        }
        None => (None, None),
    };

    let stream_id = match a.get(&fit!("id")) {
        Some(Item::Bytes(b)) => {
            let arr: [u8; 32] = (*b)
                .try_into()
                .map_err(|_| p2p_err("stream id must be 32 bytes"))?;
            super::structural_query::encode_b64_nopad(&arr)
        }
        Some(v) if axiom::is_truthy(&v) => {
            let s: String = v.try_fit()?;
            s
        }
        _ => derived_id.ok_or_else(|| p2p_err("stream spec requires [id ...] or [secret ...]"))?,
    };

    let explicit_key: Option<StreamKey> = match a.get(&fit!("key")) {
        Some(v) if axiom::is_truthy(&v) => Some(db::decode_digest_item(&v, "key")?),
        _ => derived_key,
    };

    let explicit_kind: Option<String> = match a.get(&fit!("kind")) {
        Some(v) if axiom::is_truthy(&v) => Some(String::try_derive(v)?),
        _ => None,
    };

    let encrypted = match a.get(&fit!("encrypted")) {
        Some(v) => axiom::is_truthy(&v),
        None => explicit_kind.as_deref() != Some("root"),
    };

    let share = match a.get(&fit!("share")) {
        Some(v) => axiom::is_truthy(&v),
        None => false,
    };

    let timeout_ms = match a.get(&fit!("timeout-ms")) {
        Some(v) if axiom::is_truthy(&v) => {
            let n: i64 = v.try_fit()?;
            n.max(50) as u64
        }
        _ => 8000,
    };

    let min_tree_size = match a.get(&fit!("min-tree-size")) {
        Some(v) if axiom::is_truthy(&v) => {
            let n: i64 = v.try_fit()?;
            n.max(0) as u64
        }
        _ => 1,
    };

    let root_id_opt: Option<[u8; 32]> = match a.get(&fit!("root-id")) {
        Some(v) if axiom::is_truthy(&v) => Some(db::decode_digest_item(&v, "root-id")?),
        _ => None,
    };

    let script_hash_opt: Option<[u8; 32]> = match a.get(&fit!("script-hash")) {
        Some(v) if axiom::is_truthy(&v) => Some(db::decode_digest_item(&v, "script-hash")?),
        _ => match a.get(&fit!("lock")) {
            Some(lock_item) if axiom::is_truthy(&lock_item) => {
                Some(db::hash_kcats_item(&lock_item))
            }
            _ => None,
        },
    };

    let pubkey_opt: Option<Vec<u8>> = match a.get(&fit!("pubkey")) {
        Some(v) if axiom::is_truthy(&v) => match &v {
            Item::Bytes(b) => Some((**b).clone()),
            Item::String(s) => Some(graph_store::decode_b64_or_hex(s.as_str()).map_err(db::store_err)?),
            _ => {
                let ka = assoc::Associative::try_derive(v)?;
                let pb = ka
                    .get(&fit!("public"))
                    .ok_or_else(|| p2p_err("pubkey association missing [public]"))?;
                match pb {
                    Item::Bytes(b) => Some((*b).clone()),
                    Item::String(s) => Some(graph_store::decode_b64_or_hex(s.as_str()).map_err(db::store_err)?),
                    other => Some(Bytes::try_derive(other)?),
                }
            }
        },
        _ => None,
    };

    let (auth_mode, key_opt): (&str, Option<Vec<u8>>) = if let Some(sh) = script_hash_opt {
        ("script", Some(sh.to_vec()))
    } else {
        (RAW_SIG_AUTH_MODE, pubkey_opt)
    };

    {
        let mut store = peer
            .store
            .lock()
            .map_err(|_| p2p_err("store lock poisoned"))?;
        if let Some(ref p) = scoped_persona {
            let already_granted = store
                .persona_has_stream(p, &stream_id)
                .map_err(db::store_err)?;
            if !already_granted {
                if let Ok(existing) = store.stream_info(&stream_id) {
                    if let Some(ref pk) = key_opt {
                        if pk.as_slice() != existing.pubkey.as_slice() {
                            return Err(p2p_err(format!(
                                "stream '{stream_id}' pubkey/script-hash mismatch"
                            )));
                        }
                    } else if !existing.encrypted {
                        return Err(p2p_err(format!(
                            "stream '{stream_id}' requires [pubkey] or [script-hash] capability"
                        )));
                    }
                    let kr = store
                        .get_keyring(&stream_id)
                        .map_err(db::store_err)?
                        .unwrap_or_default();
                    if let Some(ref sec) = secret_opt {
                        let (derived_sid, _) = derive_stream_capability(sec);
                        if derived_sid != stream_id {
                            return Err(p2p_err(format!(
                                "stream '{stream_id}' [secret] does not match [id]"
                            )));
                        }
                        if let Some(ref stored_sec) = kr.stream_secret {
                            if !constant_time_eq_32(sec, stored_sec) {
                                return Err(p2p_err(format!(
                                    "stream '{stream_id}' capability secret mismatch"
                                )));
                            }
                        }
                    }
                    if existing.encrypted {
                        let provided_k = explicit_key.as_ref().ok_or_else(|| {
                            p2p_err(format!(
                                "encrypted stream '{stream_id}' requires [key] or [secret]"
                            ))
                        })?;
                        if let Some(ref stored_k) = kr.stream_key {
                            if !constant_time_eq_32(provided_k, stored_k) {
                                return Err(p2p_err(format!(
                                    "encrypted stream '{stream_id}' capability key mismatch"
                                )));
                            }
                        }
                    }
                }
            }
        }
        let kind = explicit_kind.as_deref().unwrap_or_else(|| {
            if encrypted && explicit_key.is_none() {
                "opaque"
            } else {
                "stream"
            }
        });
        if let Some(ref pk) = key_opt {
            store
                .ensure_stream_with_auth(&stream_id, pk, kind, encrypted, auth_mode, root_id_opt.as_ref())
                .map_err(db::store_err)?;
        } else {
            // Must already exist locally
            store.stream_info(&stream_id).map_err(db::store_err)?;
        }
        if explicit_key.is_some() || secret_opt.is_some() {
            store
                .put_keyring(&stream_id, None, explicit_key.as_ref(), secret_opt.as_ref())
                .map_err(db::store_err)?;
            // If this node previously buffered blind `opaque_chunks`, auto-promote them now!
            if let Some(ref k) = explicit_key {
                let promoted = store.unlock_stream(&stream_id, k).map_err(db::store_err)?;
                if promoted > 0 {
                    db::notify_local_stream(&peer.db_path, &stream_id);
                }
            }
        }
        if let Some(ref p) = scoped_persona {
            store
                .grant_persona_stream(p, &stream_id)
                .map_err(db::store_err)?;
        }
    }

    let _ = encrypted;
    Ok(StreamWatchSpec {
        stream_id,
        share,
        timeout_ms,
        min_tree_size,
    })
}

// --- Public `kcats` Axiom Entrypoints ---

/// `peer-start`: `( config_assoc_or_empty -- peer_assoc )`
pub fn peer_start(cfg_item: Item) -> types::Sometime<'static, axiom::ItemResult> {
    let cfg = match parse_peer_config(cfg_item) {
        Ok(c) => c,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        let handle = spawn_peer_actor(cfg).await?;
        let _ = handle.refresh_addrs().await;
        Ok(handle.to_assoc())
    }))
}

/// `default-peer`: `( -- peer_assoc )`
pub fn default_peer() -> types::Sometime<'static, axiom::ItemResult> {
    types::Sometime::Future(Box::pin(async move {
        let db_path = db::resolve_db_path()?;
        let key = db::canonical_db_key(&db_path);
        let existing_opt = DEFAULT_PEERS
            .lock()
            .ok()
            .and_then(|guard| guard.get(&key).cloned());
        if let Some(existing) = existing_opt {
            let _ = existing.refresh_addrs().await;
            return Ok(existing.to_assoc());
        }
        let cfg = PeerStartConfig {
            listen_addrs: default_dual_stack_listen_addrs(),
            listen_explicit: false,
            bootstrap_addrs: Vec::new(),
            relay_addrs: Vec::new(),
            enable_mdns: true,
            relay_server_mode: RelayServerMode::Auto,
            ephemeral: false,
            db_path: Some(db_path),
            schemas: Vec::new(),
        };
        let handle = spawn_peer_actor(cfg).await?;
        let _ = handle.refresh_addrs().await;
        if let Ok(mut guard) = DEFAULT_PEERS.lock() {
            guard.insert(key, handle.clone());
        }
        Ok(handle.to_assoc())
    }))
}

/// `peer-connect`: `( peer_assoc multiaddr_str -- ✅ )`
pub fn peer_connect(peer_item: Item, addr_item: Item) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, Multiaddr), Error> {
        let handle = lookup_peer_handle(&peer_item)?;
        let addr_str: String = addr_item.try_fit()?;
        let ma: Multiaddr = addr_str
            .parse()
            .map_err(|e| p2p_err(format!("invalid multiaddr '{addr_str}': {e}")))?;
        Ok((handle, ma))
    })();
    let (handle, addr) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };

    types::Sometime::Future(Box::pin(async move {
        let addr = resolve_dns_multiaddr(addr).await?;
        let (tx, rx) = oneshot::channel();
        handle
            .cmd_tx
            .send(PeerCommand::Connect { addr, reply: tx })
            .map_err(|_| p2p_err("peer actor stopped"))?;
        rx.await
            .map_err(|_| p2p_err("peer actor dropped reply"))?
            .map_err(p2p_err)?;
        // Brief yield so Noise/Identify handshake registers Kademlia address immediately
        tokio::time::sleep(Duration::from_millis(60)).await;
        Ok(fit!("✅"))
    }))
}

/// `peer-relay`: `( peer_assoc relay_multiaddr_str -- ✅ )`
pub fn peer_relay(
    peer_item: Item,
    addr_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, Multiaddr), Error> {
        let handle = lookup_peer_handle(&peer_item)?;
        let addr_str: String = addr_item.try_fit()?;
        let ma: Multiaddr = addr_str
            .parse()
            .map_err(|e| p2p_err(format!("invalid relay multiaddr '{addr_str}': {e}")))?;
        Ok((handle, ma))
    })();
    let (handle, addr) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };

    types::Sometime::Future(Box::pin(async move {
        let label_hint = extract_host_label_from_multiaddr(&addr);
        let addr = resolve_dns_multiaddr(addr).await?;
        let (tx, rx) = oneshot::channel();
        handle
            .cmd_tx
            .send(PeerCommand::ListenRelay {
                addr,
                label_hint,
                reply: tx,
            })
            .map_err(|_| p2p_err("peer actor stopped"))?;
        rx.await
            .map_err(|_| p2p_err("peer actor dropped reply"))?
            .map_err(p2p_err)?;
        tokio::time::sleep(Duration::from_millis(80)).await;
        Ok(fit!("✅"))
    }))
}

/// Remove a configured relay multiaddr and drop its active circuit listener / reservation.
pub fn peer_remove_relay(
    peer_item: Item,
    addr_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, String), Error> {
        let handle = lookup_peer_handle(&peer_item)?;
        let addr_str: String = addr_item.try_fit()?;
        Ok((handle, addr_str.trim().to_string()))
    })();
    let (handle, raw_addr) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };

    types::Sometime::Future(Box::pin(async move {
        let resolved_addr = match raw_addr.parse::<Multiaddr>() {
            Ok(ma) => resolve_dns_multiaddr(ma).await.ok(),
            Err(_) => None,
        };
        let (tx, rx) = oneshot::channel();
        handle
            .cmd_tx
            .send(PeerCommand::RemoveRelay {
                raw_addr,
                resolved_addr,
                reply: tx,
            })
            .map_err(|_| p2p_err("peer actor stopped"))?;
        rx.await
            .map_err(|_| p2p_err("peer actor dropped reply"))?
            .map_err(p2p_err)?;
        Ok(fit!("✅"))
    }))
}

/// `peer-peers`: `( peer_assoc -- [peer_id_str ...] )`
pub fn peer_peers(peer_item: Item) -> types::Sometime<'static, axiom::ItemResult> {
    let handle = match lookup_peer_handle(&peer_item) {
        Ok(h) => h,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        let (tx, rx) = oneshot::channel();
        handle
            .cmd_tx
            .send(PeerCommand::GetPeers(tx))
            .map_err(|_| p2p_err("peer actor stopped"))?;
        let peers = rx
            .await
            .map_err(|_| p2p_err("peer actor dropped reply"))?;
        let out: coll::List = peers.into_iter().map(Item::derive).collect();
        Ok(out.fit())
    }))
}

/// Query live runtime networking status (listen addrs, external addrs, connected peers, NAT, relay role, known peers).
pub fn peer_runtime_info(peer_item: Item) -> types::Sometime<'static, Result<PeerRuntimeInfo, Error>> {
    let handle = match lookup_peer_handle(&peer_item) {
        Ok(h) => h,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        let (tx, rx) = oneshot::channel();
        handle
            .cmd_tx
            .send(PeerCommand::GetRuntimeInfo(tx))
            .map_err(|_| p2p_err("peer actor stopped"))?;
        rx.await
            .map_err(|_| p2p_err("peer actor dropped reply"))
    }))
}

/// Notify the peer actor that the OS network changed (e.g., Wi-Fi <-> cellular) so it re-binds listeners and re-dials relays.
pub fn peer_refresh_network(peer_item: Item) -> types::Sometime<'static, axiom::ItemResult> {
    let handle = match lookup_peer_handle(&peer_item) {
        Ok(h) => h,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        let (tx, rx) = oneshot::channel();
        handle
            .cmd_tx
            .send(PeerCommand::RefreshNetwork(tx))
            .map_err(|_| p2p_err("peer actor stopped"))?;
        rx.await
            .map_err(|_| p2p_err("peer actor dropped reply"))?
            .map_err(p2p_err)?;
        Ok(fit!("✅"))
    }))
}

/// Subscribes to event-driven updates of the peer actor's connected peer count.
pub fn peer_subscribe_count(peer_item: Item) -> Result<tokio::sync::watch::Receiver<usize>, Error> {
    let handle = lookup_peer_handle(&peer_item)?;
    Ok(handle.peer_count_rx.clone())
}

/// Updates the peer actor's foreground/power policy immediately so Kademlia, AutoNAT, and timers reconcile.
pub fn peer_update_power_policy(
    peer_item: Item,
    app_foreground: bool,
) -> types::Sometime<'static, axiom::ItemResult> {
    let handle = match lookup_peer_handle(&peer_item) {
        Ok(h) => h,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        handle
            .cmd_tx
            .send(PeerCommand::UpdatePowerPolicy { app_foreground })
            .map_err(|_| p2p_err("peer actor stopped"))?;
        Ok(fit!("✅"))
    }))
}

/// Immediately pushes the latest local `StreamHead` for `stream_id` to any target `PeerId`
/// encoded at the end of `dial_hints` (e.g. QR presenter/scanner direct or `/p2p-circuit` addrs),
/// eliminating rendezvous polling.
pub fn peer_push_head_to_dial_hints(
    peer_item: &Item,
    dial_hints: &[String],
    stream_id: &str,
) {
    let Ok(handle) = lookup_peer_handle(peer_item) else {
        return;
    };
    let mut seen = HashSet::new();
    for hint in dial_hints {
        let Ok(ma) = hint.trim().parse::<Multiaddr>() else {
            continue;
        };
        if let Some((target_pid, _)) = extract_peer_id_from_multiaddr(&ma) {
            if target_pid != handle.peer_id && seen.insert(target_pid) {
                handle.push_head_to_peer(target_pid, stream_id.to_string());
            }
        }
    }
}

/// `dht-put`: `( peer_assoc key_bytes value_bytes -- ✅ )`
pub fn dht_put(
    peer_item: Item,
    key_item: Item,
    val_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, Vec<u8>, Vec<u8>), Error> {
        let handle = lookup_peer_handle(&peer_item)?;
        let key: Bytes = key_item.try_fit()?;
        let val: Bytes = val_item.try_fit()?;
        Ok((handle, key.into(), val.into()))
    })();
    let (handle, key, value) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        let (tx, rx) = oneshot::channel();
        handle
            .cmd_tx
            .send(PeerCommand::PutRecord {
                key,
                value,
                reply: tx,
            })
            .map_err(|_| p2p_err("peer actor stopped"))?;
        let _ = rx.await;
        Ok(fit!("✅"))
    }))
}

/// `dht-get`: `( peer_assoc key_bytes -- value_bytes_or_empty )`
pub fn dht_get(peer_item: Item, key_item: Item) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, Vec<u8>), Error> {
        let handle = lookup_peer_handle(&peer_item)?;
        let key: Bytes = key_item.try_fit()?;
        Ok((handle, key.into()))
    })();
    let (handle, key) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        let (tx, rx) = oneshot::channel();
        handle
            .cmd_tx
            .send(PeerCommand::GetRecord { key, reply: tx })
            .map_err(|_| p2p_err("peer actor stopped"))?;
        match tokio::time::timeout(Duration::from_millis(1200), rx).await {
            Ok(Ok(Some(bytes))) => Ok(bytes.fit()),
            _ => Ok(Item::default()),
        }
    }))
}

/// `peer-stop`: `( peer_assoc -- ✅ )`
pub fn peer_stop(peer_item: Item) -> types::Sometime<'static, axiom::ItemResult> {
    let handle = match lookup_peer_handle(&peer_item) {
        Ok(h) => h,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        // Flush any adaptive burst-coalesced unsealed tails before stopping the swarm actor.
        let flushed_heads: Vec<(String, StreamHead)> = {
            let mut heads = Vec::new();
            if let Ok(mut store) = handle.store.lock() {
                let unsealed_streams: Vec<String> = store
                    .connection()
                    .prepare(
                        "SELECT identifier FROM identities WHERE kind != 'view' AND next_seq > sealed_seq",
                    )
                    .ok()
                    .and_then(|mut st| {
                        st.query_map([], |r| r.get::<_, String>(0))
                            .ok()
                            .map(|rows| rows.filter_map(|r| r.ok()).collect())
                    })
                    .unwrap_or_default();
                let now = db::now_unix();
                for sid in unsealed_streams {
                    if let Ok(Some(h)) = db::seal_stream_auto(&mut store, &sid, now) {
                        heads.push((sid, h));
                    }
                }
            }
            heads
        };
        for (sid, h) in flushed_heads {
            db::notify_local_stream(&handle.db_path, &sid);
            handle.notify_local_head(sid, h);
        }
        let (tx, rx) = oneshot::channel();
        if handle.cmd_tx.send(PeerCommand::Stop(tx)).is_ok() {
            let _ = rx.await;
        }
        if let Ok(mut reg) = PEER_REGISTRY.lock() {
            reg.remove(&handle.handle_id);
        }
        if let Ok(mut defs) = DEFAULT_PEERS.lock() {
            defs.retain(|_, v| v.handle_id != handle.handle_id);
        }
        Ok(fit!("✅"))
    }))
}

/// `stream-create`: `( peer_assoc -- stream_in_pipe )`
/// Zero-ceremony creation of a new encrypted, signed, DHT-shared append-only stream.
pub fn stream_create(peer_item: Item) -> types::Sometime<'static, axiom::ItemResult> {
    stream_open(peer_item, Item::default())
}

/// `stream-open`: `( peer_assoc id_str_or_options_assoc -- stream_in_pipe )`
/// - When passed a `stream_id` string (or `[[id "..."]]` already in local DB/keyring): resumes
///   writing where the previous `kcats` process left off (sealing any unsealed crash tail!).
/// - Otherwise creates a new stream configured by `options_assoc` (`encrypted`, `secret`, `id`,
///   `signing-key`, `share`, `provide`).
pub fn stream_open(
    peer_item: Item,
    opts_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let peer = match lookup_peer_handle(&peer_item) {
        Ok(p) => p,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    let scoped_persona = db::current_scoped_persona_root();
    let writer_guard = current_scoped_writer_root();

    types::Sometime::Future(Box::pin(async move {
        // Case 1: Resume existing stream by bare string ID
        if let Item::String(existing_id) = opts_item {
            let stream_id = *existing_id;
            let wlock = writer_lock_for(&peer.db_path, &stream_id);
            let (tail_head, existing_meta) = {
                let _wg = wlock.lock().await;
                let mut store = peer
                    .store
                    .lock()
                    .map_err(|_| p2p_err("store lock poisoned"))?;
                if let Some(ref w) = writer_guard {
                    check_writer_root_on_store(&store, &stream_id, w)?;
                }
                if let Some(ref p) = scoped_persona {
                    if !store
                        .persona_has_stream(p, &stream_id)
                        .map_err(db::store_err)?
                    {
                        return Err(p2p_err(format!(
                            "stream-open: stream '{stream_id}' is not accessible to active persona"
                        )));
                    }
                }
                let kr = store
                    .get_keyring(&stream_id)
                    .map_err(db::store_err)?
                    .ok_or_else(|| {
                        p2p_err(format!("no keyring entry to write stream '{stream_id}'"))
                    })?;
                if kr.signing_secret.is_none()
                    && (kr.auth_script.is_none() || kr.signer_prog.is_none())
                {
                    return Err(p2p_err(format!(
                        "stream '{stream_id}' is read-only on this node (no signing key or script signer)"
                    )));
                }
                let h = db::seal_stream_auto(&mut store, &stream_id, db::now_unix())?;
                let meta = db::read_first_stream_item(&store, &stream_id);
                let _ = store.set_stream_followed(&stream_id, true, true);
                (h, meta)
            };
            peer.share_stream(stream_id.clone(), true).await?;
            if let Some(h) = tail_head {
                db::notify_local_stream(&peer.db_path, &stream_id);
                peer.notify_local_head(stream_id.clone(), h);
            }
            let pipe = Arc::new(StreamIn {
                stream_id,
                peer,
                writer_lock: wlock,
                closed: AtomicBool::new(false),
                metadata: std::sync::Mutex::new(existing_meta),
                batch_size: 1,
                skip_unchanged: false,
                unsealed_count: AtomicUsize::new(0),
                last_seal_ms: std::sync::atomic::AtomicU64::new(0),
                flush_scheduled: AtomicBool::new(false),
            });
            return Ok(Item::StreamIn(pipe));
        }

        // Parse options association (or empty `🔳` for defaults)
        struct OpenOpts {
            encrypted: bool,
            share: bool,
            provide_dht: bool,
            batch_size: usize,
            skip_unchanged: bool,
            explicit_id: Option<String>,
            secret_opt: Option<[u8; 32]>,
            explicit_sk: Option<[u8; 32]>,
            lock_edn: Option<String>,
            script_hash: Option<[u8; 32]>,
            signer_edn: Option<String>,
            root_id: Option<[u8; 32]>,
            kind: String,
            metadata: Option<Item>,
        }

        let opts = if !axiom::is_truthy(&opts_item) {
            OpenOpts {
                encrypted: true,
                share: true,
                provide_dht: true,
                batch_size: 1,
                skip_unchanged: false,
                explicit_id: None,
                secret_opt: None,
                explicit_sk: None,
                lock_edn: None,
                script_hash: None,
                signer_edn: None,
                root_id: None,
                kind: "stream".to_string(),
                metadata: None,
            }
        } else {
            let a = assoc::Associative::try_derive(opts_item)?;
            let kind = match a.get(&fit!("kind")) {
                Some(v) if axiom::is_truthy(&v) => String::try_derive(v)?,
                _ => "stream".to_string(),
            };
            let enc = a
                .get(&fit!("encrypted"))
                .map(|v| axiom::is_truthy(&v))
                .unwrap_or(kind != "root");
            let sh = a
                .get(&fit!("share"))
                .map(|v| axiom::is_truthy(&v))
                .unwrap_or(true);
            let prov = a
                .get(&fit!("provide"))
                .map(|v| axiom::is_truthy(&v))
                .unwrap_or(sh);
            let batch_size = match a.get(&fit!("batch-size")).or_else(|| a.get(&fit!("batch_size"))) {
                Some(v) if axiom::is_truthy(&v) => {
                    let n: i64 = v.try_fit()?;
                    n.max(1) as usize
                }
                _ => 1,
            };
            let skip_unchanged = a
                .get(&fit!("skip-unchanged"))
                .or_else(|| a.get(&fit!("skip_unchanged")))
                .map(|v| axiom::is_truthy(&v))
                .unwrap_or(false);
            let id_opt = match a.get(&fit!("id")) {
                Some(v) if axiom::is_truthy(&v) => Some(String::try_derive(v)?),
                _ => None,
            };
            let sec_opt: Option<[u8; 32]> = match a.get(&fit!("secret")) {
                Some(v) if axiom::is_truthy(&v) => Some(db::decode_digest_item(&v, "secret")?),
                _ => None,
            };
            let sk_opt: Option<[u8; 32]> = match a.get(&fit!("signing-key")) {
                Some(v) if axiom::is_truthy(&v) => {
                    let ka = assoc::Associative::try_derive(v)?;
                    let sb = ka
                        .get(&fit!("secret"))
                        .ok_or_else(|| p2p_err("signing-key missing [secret]"))?;
                    Some(db::decode_digest_item(&sb, "signing secret")?)
                }
                _ => None,
            };
            let lock_item_opt = a.get(&fit!("lock")).filter(|v| axiom::is_truthy(v));
            let lock_edn = lock_item_opt.as_ref().map(|v| v.emit());
            let script_hash = match a.get(&fit!("script-hash")) {
                Some(v) if axiom::is_truthy(&v) => Some(db::decode_digest_item(&v, "script-hash")?),
                _ => lock_item_opt.as_ref().map(db::hash_kcats_item),
            };
            let signer_edn = a
                .get(&fit!("signer"))
                .filter(|v| axiom::is_truthy(v))
                .map(|v| v.emit());
            let root_id: Option<[u8; 32]> = match a.get(&fit!("root-id")) {
                Some(v) if axiom::is_truthy(&v) => Some(db::decode_digest_item(&v, "root-id")?),
                _ => None,
            };
            let metadata = a.get(&fit!("metadata")).filter(|v| axiom::is_truthy(v));
            OpenOpts {
                encrypted: enc,
                share: sh,
                provide_dht: prov,
                batch_size,
                skip_unchanged,
                explicit_id: id_opt,
                secret_opt: sec_opt,
                explicit_sk: sk_opt,
                lock_edn,
                script_hash,
                signer_edn,
                root_id,
                kind,
                metadata,
            }
        };

        if let (Some(ref w), Some(ref rid)) = (&writer_guard, &opts.root_id) {
            let requested = graph_store::encode_b64(rid);
            if requested != *w {
                return Err(p2p_err(format!(
                    "write blocked: requested root-id '{requested}' does not match active persona '{w}'"
                )));
            }
        }

        // Check if `[id "..."]` or derived `[secret ...]` refers to an already-existing local stream (resume OR in-place signer rotation!)
        let resume_id_opt = opts
            .explicit_id
            .clone()
            .or_else(|| opts.secret_opt.as_ref().map(|s| derive_stream_capability(s).0));
        if let Some(ref existing_id) = resume_id_opt {
            let exists_locally = {
                let store = peer
                    .store
                    .lock()
                    .map_err(|_| p2p_err("store lock poisoned"))?;
                store.stream_info(existing_id).is_ok()
            };
            if exists_locally {
                let wlock = writer_lock_for(&peer.db_path, existing_id);
                let (tail_head, existing_meta) = {
                    let _wg = wlock.lock().await;
                    let mut store = peer
                        .store
                        .lock()
                        .map_err(|_| p2p_err("store lock poisoned"))?;
                    if let Some(ref w) = writer_guard {
                        check_writer_root_on_store(&store, existing_id, w)?;
                    }
                    if let Some(ref p) = scoped_persona {
                        if !store
                            .persona_has_stream(p, existing_id)
                            .map_err(db::store_err)?
                        {
                            let existing = store.stream_info(existing_id).map_err(db::store_err)?;
                            let kr_check = store
                                .get_keyring(existing_id)
                                .map_err(db::store_err)?
                                .unwrap_or_default();
                            if let Some(ref stored_sec) = kr_check.stream_secret {
                                let provided_sec = opts.secret_opt.as_ref().ok_or_else(|| {
                                    p2p_err(format!(
                                        "stream-open: encrypted stream '{existing_id}' requires matching [secret]"
                                    ))
                                })?;
                                if !constant_time_eq_32(provided_sec, stored_sec) {
                                    return Err(p2p_err(format!(
                                        "stream-open: stream '{existing_id}' secret capability mismatch"
                                    )));
                                }
                            } else if existing.encrypted {
                                return Err(p2p_err(format!(
                                    "stream-open: stream '{existing_id}' is not accessible to active persona"
                                )));
                            } else {
                                let matched_pk = opts
                                    .script_hash
                                    .is_some_and(|sh| sh.as_slice() == existing.pubkey.as_slice())
                                    || opts.explicit_sk.is_some_and(|sk| {
                                        SigningKey::from_bytes(&sk).verifying_key().as_bytes()
                                            == existing.pubkey.as_slice()
                                    });
                                if !matched_pk {
                                    return Err(p2p_err(format!(
                                        "stream-open: unencrypted stream '{existing_id}' requires matching key/script-hash"
                                    )));
                                }
                            }
                            store
                                .grant_persona_stream(p, existing_id)
                                .map_err(db::store_err)?;
                        }
                    }
                    // Allow seamless in-place signer rotation (e.g. device_1 revoked -> device_2 takes over!)
                    if opts.lock_edn.is_some() || opts.signer_edn.is_some() {
                        store
                            .put_script_keyring(
                                existing_id,
                                opts.lock_edn.as_deref(),
                                opts.signer_edn.as_deref(),
                            )
                            .map_err(db::store_err)?;
                    }
                    let kr = store
                        .get_keyring(existing_id)
                        .map_err(db::store_err)?
                        .unwrap_or_default();
                    if kr.signing_secret.is_none()
                        && (kr.auth_script.is_none() || kr.signer_prog.is_none())
                    {
                        return Err(p2p_err(format!(
                            "stream '{existing_id}' is read-only on this node (no signing key or script signer)"
                        )));
                    }
                    let h = db::seal_stream_auto(&mut store, existing_id, db::now_unix())?;
                    let meta = db::read_first_stream_item(&store, existing_id);
                    (h, meta)
                };
                if opts.share {
                    if let Ok(store) = peer.store.lock() {
                        let _ = store.set_stream_followed(existing_id, true, opts.provide_dht);
                    }
                    peer.share_stream(existing_id.clone(), opts.provide_dht)
                        .await?;
                }
                if let Some(h) = tail_head {
                    db::notify_local_stream(&peer.db_path, existing_id);
                    peer.notify_local_head(existing_id.clone(), h);
                }
                return Ok(Item::StreamIn(Arc::new(StreamIn {
                    stream_id: existing_id.clone(),
                    peer,
                    writer_lock: wlock,
                    closed: AtomicBool::new(false),
                    metadata: std::sync::Mutex::new(existing_meta),
                    batch_size: opts.batch_size,
                    skip_unchanged: opts.skip_unchanged,
                    unsealed_count: AtomicUsize::new(0),
                    last_seal_ms: std::sync::atomic::AtomicU64::new(0),
                    flush_scheduled: AtomicBool::new(false),
                })));
            }
        }

        // Create brand-new stream (either `auth_mode == "script"` or `auth_mode == "ml-dsa-65"`)
        let secret = opts.secret_opt.unwrap_or_else(generate_stream_secret);
        let (derived_id, derived_key) = derive_stream_capability(&secret);
        let stream_id = opts.explicit_id.unwrap_or(derived_id);
        let stream_key_opt = if opts.encrypted {
            Some(derived_key)
        } else {
            None
        };

        if let (Some(lock_edn), Some(signer_edn)) = (opts.lock_edn, opts.signer_edn) {
            let sh = opts.script_hash.ok_or_else(|| {
                p2p_err("script stream requires [lock ...] or [script-hash ...]")
            })?;
            let store = peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            store
                .ensure_stream_with_auth(
                    &stream_id,
                    &sh,
                    &opts.kind,
                    opts.encrypted,
                    "script",
                    opts.root_id.as_ref(),
                )
                .map_err(db::store_err)?;
            store
                .put_keyring(
                    &stream_id,
                    None,
                    stream_key_opt.as_ref(),
                    if opts.encrypted { Some(&secret) } else { None },
                )
                .map_err(db::store_err)?;
            store
                .put_script_keyring(&stream_id, Some(&lock_edn), Some(&signer_edn))
                .map_err(db::store_err)?;
            if let Some(ref p) = scoped_persona {
                store
                    .grant_persona_stream(p, &stream_id)
                    .map_err(db::store_err)?;
            }
            if let Some(ref w) = writer_guard {
                store
                    .grant_persona_stream(w, &stream_id)
                    .map_err(db::store_err)?;
            } else if let Some(ref rid) = opts.root_id {
                store
                    .grant_persona_stream(&graph_store::encode_b64(rid), &stream_id)
                    .map_err(db::store_err)?;
            }
        } else {
            let sk_bytes = opts
                .explicit_sk
                .unwrap_or_else(|| generate_signing_key().to_bytes());
            let sk = SigningKey::from_bytes(&sk_bytes);
            let pk = sk.verifying_key().to_vec();

            let store = peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            store
                .ensure_stream_with_auth(
                    &stream_id,
                    &pk,
                    &opts.kind,
                    opts.encrypted,
                    RAW_SIG_AUTH_MODE,
                    opts.root_id.as_ref(),
                )
                .map_err(db::store_err)?;
            store
                .put_keyring(
                    &stream_id,
                    Some(&sk_bytes),
                    stream_key_opt.as_ref(),
                    if opts.encrypted { Some(&secret) } else { None },
                )
                .map_err(db::store_err)?;
            if let Some(ref p) = scoped_persona {
                store
                    .grant_persona_stream(p, &stream_id)
                    .map_err(db::store_err)?;
            }
            if let Some(ref w) = writer_guard {
                store
                    .grant_persona_stream(w, &stream_id)
                    .map_err(db::store_err)?;
            } else if let Some(ref rid) = opts.root_id {
                store
                    .grant_persona_stream(&graph_store::encode_b64(rid), &stream_id)
                    .map_err(db::store_err)?;
            }
        }

        let initial_meta = opts.metadata;
        let meta_head = if let Some(ref meta_item) = initial_meta {
            let mut store = peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            let now = db::now_unix();
            db::append_kcats_item_to_stream(&mut store, &stream_id, meta_item, now)?;
            match db::seal_stream_auto(&mut store, &stream_id, now) {
                Ok(h) => h,
                Err(e) => {
                    let _ = store.discard_unsealed_tail(&stream_id);
                    return Err(e);
                }
            }
        } else {
            None
        };

        if opts.share {
            if let Ok(store) = peer.store.lock() {
                let _ = store.set_stream_followed(&stream_id, true, opts.provide_dht);
            }
            peer.share_stream(stream_id.clone(), opts.provide_dht)
                .await?;
        }
        if meta_head.is_some() {
            db::notify_local_stream(&peer.db_path, &stream_id);
        }
        if let Some(h) = meta_head {
            peer.notify_local_head(stream_id.clone(), h);
        }

        let wlock = writer_lock_for(&peer.db_path, &stream_id);
        Ok(Item::StreamIn(Arc::new(StreamIn {
            stream_id,
            peer,
            writer_lock: wlock,
            closed: AtomicBool::new(false),
            metadata: std::sync::Mutex::new(initial_meta),
            batch_size: opts.batch_size,
            skip_unchanged: opts.skip_unchanged,
            unsealed_count: AtomicUsize::new(0),
            last_seal_ms: std::sync::atomic::AtomicU64::new(0),
            flush_scheduled: AtomicBool::new(false),
        })))
    }))
}

/// `stream-info`: `( stream_pipe_or_id_str -- info_assoc )`
/// Returns the stream's metadata & local capability fields (`id`, `pubkey`, `key`, `secret`, `tree-size`, `next-seq`).
pub fn stream_info(target: Item) -> axiom::ItemResult {
    let scoped_persona = db::current_scoped_persona_root();
    match target {
        Item::StreamIn(s) => {
            let (flushed_head, info_res) = {
                let mut store = s
                    .peer
                    .store
                    .lock()
                    .map_err(|_| p2p_err("store lock poisoned"))?;
                if let Some(ref p) = scoped_persona {
                    if !store
                        .persona_has_stream(p, &s.stream_id)
                        .map_err(db::store_err)?
                    {
                        return Err(p2p_err(format!(
                            "stream-info: stream '{}' is not accessible to active persona",
                            s.stream_id
                        )));
                    }
                }
                let fh = if s.batch_size <= 1 && s.unsealed_count.load(Ordering::Acquire) > 0 {
                    s.unsealed_count.store(0, Ordering::Release);
                    s.flush_scheduled.store(false, Ordering::Release);
                    let h = db::seal_stream_auto(&mut store, &s.stream_id, db::now_unix())?;
                    s.last_seal_ms.store(now_unix_ms(), Ordering::Release);
                    h
                } else {
                    None
                };
                (fh, build_stream_info_assoc(&store, &s.stream_id))
            };
            if let Some(h) = flushed_head {
                db::notify_local_stream(&s.peer.db_path, &s.stream_id);
                s.peer.notify_local_head(s.stream_id.clone(), h);
            }
            info_res
        }
        other => {
            let stream_id: String = other.try_fit()?;
            let db_path = db::resolve_db_path()?;
            let shared = db::open_shared_store(&db_path)?;
            let store = shared.lock().map_err(|_| p2p_err("store lock poisoned"))?;
            if let Some(ref p) = scoped_persona {
                if !store
                    .persona_has_stream(p, &stream_id)
                    .map_err(db::store_err)?
                {
                    return Err(p2p_err(format!(
                        "stream-info: stream '{stream_id}' is not accessible to active persona"
                    )));
                }
            }
            build_stream_info_assoc(&store, &stream_id)
        }
    }
}

/// `stream-share`: `( peer_assoc stream_pipe_or_id_str -- ✅ )`
pub fn stream_share(peer_item: Item, target: Item) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, String, Option<Arc<StreamIn>>), Error> {
        let peer = lookup_peer_handle(&peer_item)?;
        let (sid, pipe_opt) = match target {
            Item::StreamIn(s) => (s.stream_id.clone(), Some(s)),
            other => (String::try_derive(other)?, None),
        };
        Ok((peer, sid, pipe_opt))
    })();
    let (peer, stream_id, pipe_opt) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        if let Some(ref s) = pipe_opt {
            if s.batch_size <= 1 {
                s.flush_pending_async().await?;
            }
        }
        peer.share_stream(stream_id, true).await?;
        Ok(fit!("✅"))
    }))
}

/// `stream-sync`: `( peer_assoc stream_spec -- info_assoc )`
/// Discovers providers via Kademlia DHT & connected peers, verifies `StreamHead` + consistency proofs,
/// downloads all missing chunks into SQLite (either decrypted into `nodes`/`edges`, or blind into
/// `opaque_chunks` when `key` is omitted), and returns the stream summary association.
pub fn stream_sync(
    peer_item: Item,
    spec_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, StreamWatchSpec), Error> {
        let peer = lookup_peer_handle(&peer_item)?;
        let spec = ensure_stream_from_spec(&peer, spec_item)?;
        Ok((peer, spec))
    })();
    let (peer, spec) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };

    types::Sometime::Future(Box::pin(async move {
        let mut watch_rx = db::subscribe_local_stream(&peer.db_path, &spec.stream_id);
        let initial_tree_size = peer
            .store
            .lock()
            .map_err(|_| p2p_err("store lock poisoned"))?
            .stream_info(&spec.stream_id)
            .map_err(db::store_err)?
            .tree_size;

        peer.watch_stream(spec.stream_id.clone(), spec.share)
            .await?;

        // If we already had chunks locally, give remote peers a brief window to advertise a newer head.
        if initial_tree_size > 0 {
            peer.query_remote_heads(spec.stream_id.clone());
            tokio::time::sleep(Duration::from_millis(120)).await;
        }

        let deadline = tokio::time::Instant::now() + Duration::from_millis(spec.timeout_ms);
        loop {
            let done = {
                let store = peer
                    .store
                    .lock()
                    .map_err(|_| p2p_err("store lock poisoned"))?;
                let info = store.stream_info(&spec.stream_id).map_err(db::store_err)?;
                let missing = store
                    .missing_chunk_indices(&spec.stream_id)
                    .map_err(db::store_err)?;
                info.tree_size >= spec.min_tree_size && missing.is_empty()
            };
            if done || tokio::time::Instant::now() >= deadline {
                break;
            }
            let remaining = deadline.saturating_duration_since(tokio::time::Instant::now());
            let step_wait = remaining.min(Duration::from_millis(250));
            let _ = tokio::time::timeout(step_wait, watch_rx.changed()).await;
        }

        let (should_unwatch, info_res) = {
            let store = peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            let is_followed = store
                .list_followed_streams()
                .ok()
                .is_some_and(|v| v.iter().any(|(s, _)| s == &spec.stream_id));
            (!is_followed, build_stream_info_assoc(&store, &spec.stream_id))
        };
        if should_unwatch {
            let _ = peer.unwatch_stream(spec.stream_id).await;
        }
        info_res
    }))
}

fn collect_stream_specs_rec(target: Item, out: &mut Vec<Item>) {
    match target {
        Item::Set(set) => {
            for elem in set.iter() {
                collect_stream_specs_rec(Item::derive(elem.clone()), out);
            }
        }
        Item::List(list) if !super::structural_query::is_stream_spec_pair_list(&list) => {
            for elem in list.iter() {
                collect_stream_specs_rec(elem.clone(), out);
            }
        }
        other => out.push(other),
    }
}

/// `stream-follow`: `( peer_assoc target -- ✅ )`
/// Persistently marks one or more streams as followed in SQLite (`followed = 1`, optional
/// `[share ✅]`) and starts background P2P swarming.
pub fn stream_follow(
    peer_item: Item,
    target_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, Vec<StreamWatchSpec>), Error> {
        let peer = lookup_peer_handle(&peer_item)?;
        let mut raw_specs = Vec::new();
        collect_stream_specs_rec(target_item, &mut raw_specs);
        if raw_specs.is_empty() {
            return Err(p2p_err("expected at least one stream"));
        }
        let mut specs = Vec::with_capacity(raw_specs.len());
        for raw in raw_specs {
            specs.push(ensure_stream_from_spec(&peer, raw)?);
        }
        Ok((peer, specs))
    })();
    let (peer, specs) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };

    types::Sometime::Future(Box::pin(async move {
        for spec in specs {
            {
                let store = peer
                    .store
                    .lock()
                    .map_err(|_| p2p_err("store lock poisoned"))?;
                store
                    .set_stream_followed(&spec.stream_id, true, spec.share)
                    .map_err(db::store_err)?;
            }
            peer.watch_stream(spec.stream_id, spec.share).await?;
        }
        Ok(fit!("✅"))
    }))
}

/// `stream-unfollow`: `( peer_assoc target -- ✅ )`
/// Clears persistent follow state in SQLite (`followed = 0`) and stops background P2P
/// syncing for one or more streams.
pub fn stream_unfollow(
    peer_item: Item,
    target_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, Vec<String>), Error> {
        let peer = lookup_peer_handle(&peer_item)?;
        let sids = super::structural_query::extract_stream_ids(&target_item)?;
        Ok((peer, sids))
    })();
    let (peer, sids) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };

    types::Sometime::Future(Box::pin(async move {
        for sid in sids {
            {
                let store = peer
                    .store
                    .lock()
                    .map_err(|_| p2p_err("store lock poisoned"))?;
                store
                    .set_stream_followed(&sid, false, false)
                    .map_err(db::store_err)?;
            }
            peer.unwatch_stream(sid).await?;
        }
        Ok(fit!("✅"))
    }))
}

// --- Hybrid BlobStore P2P Axioms (`blob-share`, `blob-sync`, `blob-get`, `blob-slice`, `blob-file`) ---

fn resolve_blob_ref_for_peer(peer: &PeerHandle, blob_item: Item) -> Result<BlobRef, Error> {
    match blob_item {
        Item::Bytes(_) | Item::String(_) => {
            let root = db::decode_digest_item(&blob_item, "merkle_root")?;
            let store = peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            store
                .blob_ref(&root)
                .map_err(db::store_err)?
                .ok_or_else(|| {
                    p2p_err(format!(
                        "blob manifest {} is not registered locally",
                        graph_store::encode_b64(&root)
                    ))
                })
        }
        other => db::blob_ref_from_item(&other),
    }
}

/// `blob-share`: `( peer_assoc blob_ref -- ✅ )`
pub fn blob_share(
    peer_item: Item,
    blob_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, Hash), Error> {
        let peer = lookup_peer_handle(&peer_item)?;
        let root = match blob_item {
            Item::Bytes(_) | Item::String(_) => db::decode_digest_item(&blob_item, "merkle_root")?,
            other => db::blob_ref_from_item(&other)?.merkle_root,
        };
        Ok((peer, root))
    })();
    let (peer, root) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        peer.share_blob(root).await?;
        Ok(fit!("✅"))
    }))
}

/// `blob-sync`: `( peer_assoc blob_ref -- status_assoc )`
pub fn blob_sync(
    peer_item: Item,
    blob_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, BlobRef), Error> {
        let peer = lookup_peer_handle(&peer_item)?;
        let blob_ref = resolve_blob_ref_for_peer(&peer, blob_item)?;
        Ok((peer, blob_ref))
    })();
    let (peer, blob_ref) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        let _ = peer
            .ensure_blob_chunks(&blob_ref, 0, blob_ref.chunk_count, 8000)
            .await;
        let status = peer
            .store
            .lock()
            .map_err(|_| p2p_err("store lock poisoned"))?
            .blob_status(&blob_ref.merkle_root)
            .map_err(db::store_err)?
            .ok_or_else(|| p2p_err("missing registered blob status"))?;
        Ok(db::blob_status_to_item(&status))
    }))
}

/// `blob-get`: `( peer_assoc blob_ref -- bytes )`
pub fn blob_get(
    peer_item: Item,
    blob_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, BlobRef), Error> {
        let peer = lookup_peer_handle(&peer_item)?;
        let blob_ref = resolve_blob_ref_for_peer(&peer, blob_item)?;
        Ok((peer, blob_ref))
    })();
    let (peer, blob_ref) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        peer.ensure_blob_chunks(&blob_ref, 0, blob_ref.chunk_count, 10_000)
            .await?;
        let bytes = peer
            .store
            .lock()
            .map_err(|_| p2p_err("store lock poisoned"))?
            .read_blob_all(&blob_ref.merkle_root, blob_ref.key.as_ref())
            .map_err(db::store_err)?;
        Ok(bytes.fit())
    }))
}

/// `blob-slice`: `( peer_assoc blob_ref offset_int len_int -- bytes )`
pub fn blob_slice(
    peer_item: Item,
    blob_item: Item,
    offset_item: Item,
    len_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, BlobRef, u64, u64), Error> {
        let peer = lookup_peer_handle(&peer_item)?;
        let blob_ref = resolve_blob_ref_for_peer(&peer, blob_item)?;
        let off_i: i64 = offset_item.try_fit()?;
        let len_i: i64 = len_item.try_fit()?;
        if off_i < 0 || len_i < 0 {
            return Err(p2p_err("blob-slice offset and length must be non-negative"));
        }
        Ok((peer, blob_ref, off_i as u64, len_i as u64))
    })();
    let (peer, blob_ref, offset, len) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        let (start_chunk, end_chunk) =
            blob_chunk_range_for_slice(blob_ref.byte_size, blob_ref.chunk_size, offset, len);
        peer.ensure_blob_chunks(&blob_ref, start_chunk, end_chunk, 10_000)
            .await?;
        let bytes = peer
            .store
            .lock()
            .map_err(|_| p2p_err("store lock poisoned"))?
            .read_blob_slice(&blob_ref.merkle_root, offset, len, blob_ref.key.as_ref())
            .map_err(db::store_err)?;
        Ok(bytes.fit())
    }))
}

/// `blob-file`: `( peer_assoc blob_ref -- read_only_path_string )`
pub fn blob_file(
    peer_item: Item,
    blob_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let res = (|| -> Result<(Arc<PeerHandle>, BlobRef), Error> {
        let peer = lookup_peer_handle(&peer_item)?;
        let blob_ref = resolve_blob_ref_for_peer(&peer, blob_item)?;
        Ok((peer, blob_ref))
    })();
    let (peer, blob_ref) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
        peer.ensure_blob_chunks(&blob_ref, 0, blob_ref.chunk_count, 10_000)
            .await?;
        let path = peer
            .store
            .lock()
            .map_err(|_| p2p_err("store lock poisoned"))?
            .export_blob_file(
                &blob_ref.merkle_root,
                if blob_ref.filename.is_empty() {
                    None
                } else {
                    Some(blob_ref.filename.as_str())
                },
                blob_ref.key.as_ref(),
            )
            .map_err(db::store_err)?;
        Ok(path.to_string_lossy().to_string().fit())
    }))
}

// --- Root Identity Lifecycle Axioms (`root-create`, `root-assign`, `root-revoke`, `root-revoke-self`) ---

struct ChildRef {
    hash: [u8; 32],
    pubkey: Option<Vec<u8>>,
    label: String,
    is_dh: bool,
    child_lock_edn: Option<String>,
    child_inner_lock: Option<([u8; 32], String)>,
    inner_root_lock: Option<([u8; 32], String)>,
    top_lock: Option<([u8; 32], String)>,
    del_proof_edn: Option<String>,
    parent_hash: Option<[u8; 32]>,
}

fn extract_child_ref(item: Item) -> Result<ChildRef, Error> {
    match item {
        Item::Bytes(b) => {
            let h: [u8; 32] = (*b)
                .try_into()
                .map_err(|_| p2p_err("child hash must be 32 bytes"))?;
            Ok(ChildRef {
                hash: h,
                pubkey: None,
                label: String::new(),
                is_dh: false,
                child_lock_edn: None,
                child_inner_lock: None,
                inner_root_lock: None,
                top_lock: None,
                del_proof_edn: None,
                parent_hash: None,
            })
        }
        Item::String(s) => {
            let h = graph_store::decode_digest_32(s.as_str()).map_err(db::store_err)?;
            Ok(ChildRef {
                hash: h,
                pubkey: None,
                label: String::new(),
                is_dh: false,
                child_lock_edn: None,
                child_inner_lock: None,
                inner_root_lock: None,
                top_lock: None,
                del_proof_edn: None,
                parent_hash: None,
            })
        }
        other => {
            let a = assoc::Associative::try_derive(other)?;
            let label = match a.get(&fit!("label")) {
                Some(v) if axiom::is_truthy(&v) => String::try_derive(v).unwrap_or_default(),
                _ => String::new(),
            };
            let type_str = a
                .get(&fit!("type"))
                .and_then(|v| match v {
                    Item::Word(w) => Some(w.data.as_str().to_string()),
                    Item::String(s) => Some(s.to_string()),
                    _ => None,
                })
                .unwrap_or_default();
            let is_dh = type_str == "kem-key"
                || type_str == "dh-key"
                || type_str == "DiffieHellmanKey"
                || label.starts_with("kem-")
                || label.starts_with("dh-")
                || a.get(&fit!("algorithm"))
                    .and_then(|v| String::try_derive(v).ok())
                    .as_deref()
                    .is_some_and(|alg| alg.contains("kem") || alg == "x25519");

            let pk_opt: Option<Vec<u8>> = a
                .get(&fit!("pubkey"))
                .or_else(|| a.get(&fit!("public")))
                .and_then(|v| match v {
                    Item::Bytes(b) => Some((*b).clone()),
                    Item::String(s) => graph_store::decode_b64_or_hex(s.as_str()).ok(),
                    other => Bytes::try_derive(other).ok(),
                })
                .filter(|b| !b.is_empty());

            let child_lock_edn = a.get(&fit!("child-lock")).map(|v| v.emit()).or_else(|| {
                if !is_dh && a.get(&fit!("child-hash")).is_none() {
                    if let Some(ref pk) = pk_opt {
                        let mut pairs = Vec::new();
                        for (k, v) in a.clone().into_iter() {
                            if k != fit!("secret") && k != fit!("label") {
                                pairs.push((k, v));
                            }
                        }
                        if !pairs.iter().any(|(k, _)| k == &fit!("public")) {
                            pairs.push((fit!("public"), pk.clone().fit()));
                        }
                        if !pairs.iter().any(|(k, _)| k == &fit!("type")) {
                            pairs.push((fit!("type"), fit!("signing-key")));
                        }
                        let pub_assoc: Item = assoc::Association::derive_iter(pairs).fit();
                        return Some(format!("[{} ⚓ verify]", pub_assoc.emit()));
                    }
                }
                None
            });

            let inner_root_lock = match (a.get(&fit!("inner-root-hash")), a.get(&fit!("inner-root-lock"))) {
                (Some(hv), Some(lv)) => {
                    if let Ok(b) = Bytes::try_derive(hv) {
                        if let Ok(arr) = (*b).try_into() {
                            Some((arr, lv.emit()))
                        } else {
                            None
                        }
                    } else {
                        None
                    }
                }
                _ => None,
            };

            let top_lock = match (a.get(&fit!("root-id")), a.get(&fit!("lock"))) {
                (Some(hv), Some(lv)) => {
                    if let Ok(b) = Bytes::try_derive(hv) {
                        if let Ok(arr) = (*b).try_into() {
                            Some((arr, lv.emit()))
                        } else {
                            None
                        }
                    } else {
                        None
                    }
                }
                _ => None,
            };

            let child_inner_lock =
                match (a.get(&fit!("child-inner-hash")), a.get(&fit!("child-inner-lock"))) {
                    (Some(hv), Some(lv)) if axiom::is_truthy(&hv) && axiom::is_truthy(&lv) => {
                        Bytes::try_derive(hv)
                            .ok()
                            .and_then(|b| (*b).try_into().ok())
                            .map(|arr| (arr, lv.emit()))
                    }
                    _ => None,
                };

            let del_proof_edn = a.get(&fit!("del-proof")).map(|v| v.emit());

            let parent_hash: Option<[u8; 32]> = match a.get(&fit!("parent-hash")) {
                Some(v) if axiom::is_truthy(&v) => match v {
                    Item::Bytes(b) => Some(
                        (*b).clone()
                            .try_into()
                            .map_err(|_| p2p_err("parent-hash must be 32 bytes"))?,
                    ),
                    Item::String(s) => {
                        Some(graph_store::decode_digest_32(s.as_str()).map_err(db::store_err)?)
                    }
                    _ => return Err(p2p_err("parent-hash must be 32-byte bytes or base64 string")),
                },
                _ => None,
            };

            let h: [u8; 32] = if let Some(v) = a.get(&fit!("child-hash")) {
                let b: Bytes = v.try_fit()?;
                b.try_into()
                    .map_err(|_| p2p_err("child-hash must be 32 bytes"))?
            } else if let Some(v) = a.get(&fit!("key_hash")).or_else(|| a.get(&fit!("key-hash"))) {
                db::decode_digest_item(&v, "key_hash")?
            } else if !is_dh {
                if let Some(ref c_edn) = child_lock_edn {
                    db::hash_kcats_item(&c_edn.clone().fit())
                } else if let Some(v) = a.get(&fit!("script-hash")) {
                    let b: Bytes = v.try_fit()?;
                    b.try_into()
                        .map_err(|_| p2p_err("script-hash must be 32 bytes"))?
                } else if let Some(ref pk) = pk_opt {
                    graph_store::pubkey_digest_32(pk)
                } else {
                    return Err(p2p_err(
                        "child reference must be 32-byte hash, base64 string, or auth/key assoc",
                    ));
                }
            } else if let Some(ref pk) = pk_opt {
                graph_store::pubkey_digest_32(pk)
            } else {
                return Err(p2p_err(
                    "child reference must be 32-byte hash, base64 string, or auth/key assoc",
                ));
            };

            Ok(ChildRef {
                hash: h,
                pubkey: pk_opt,
                label,
                is_dh,
                child_lock_edn,
                child_inner_lock,
                inner_root_lock,
                top_lock,
                del_proof_edn,
                parent_hash,
            })
        }
    }
}

fn ensure_lock_script_node(
    store: &mut GraphStore,
    root_stream_id: &str,
    owner_node_id: &str,
    script_hash: &[u8; 32],
    script_edn: &str,
    role: &str,
    now: i64,
) -> Result<String, Error> {
    let sh_b64 = graph_store::encode_b64(script_hash);
    let node_id = format!("script_{sh_b64}");
    store
        .put_lock_script(script_hash, script_edn)
        .map_err(db::store_err)?;
    if store
        .get_live_node(root_stream_id, &node_id)
        .map_err(db::store_err)?
        .is_none()
    {
        store
            .append_node_upsert(
                root_stream_id,
                &node_id,
                "LockScript",
                &sh_b64[..12],
                &serde_json::json!({
                    "script_hash": sh_b64,
                    "script_edn": script_edn,
                    "role": role,
                }),
                now,
            )
            .map_err(db::store_err)?;
        store
            .append_edge_upsert(
                root_stream_id,
                None,
                owner_node_id,
                "uses_script",
                &node_id,
                &serde_json::json!({ "role": role }),
                now,
            )
            .map_err(db::store_err)?;
    }
    Ok(node_id)
}

fn active_root_stream_signer(
    store: &GraphStore,
    stream_id: &str,
) -> Result<([u8; 32], Vec<[u8; 32]>, Option<[u8; 32]>), Error> {
    let info = store.stream_info(stream_id).map_err(db::store_err)?;
    let root_hash_32 = graph_store::pubkey_digest_32(&info.pubkey);
    let kr = store
        .get_keyring(stream_id)
        .map_err(db::store_err)?
        .ok_or_else(|| p2p_err(format!("no local keyring entry for '{stream_id}'")))?;
    let (Some(ref auth_edn), Some(ref signer_edn)) = (kr.auth_script, kr.signer_prog) else {
        return Ok((root_hash_32, vec![root_hash_32], Some(root_hash_32)));
    };
    db::ensure_head_verifier_registered();
    for (h, edn) in db::collect_static_preimages_from_keyring(auth_edn, signer_edn) {
        let _ = store.put_lock_script(&h, &edn);
    }
    let probe = b"subverse-revoke-auth-probe";
    let sig_payload = db::run_script_signer(auth_edn, signer_edn, probe).map_err(db::store_err)?;
    let verifier = graph_store::default_head_verifier()
        .ok_or_else(|| p2p_err("no script HeadVerifier registered"))?;
    let verified = verifier
        .verify_script_head_with_preimages(&root_hash_32, probe, &sig_payload, &|h| {
            store.get_lock_script(h).ok().flatten()
        })
        .map_err(db::store_err)?;
    Ok((root_hash_32, verified.trace, verified.signer_hash))
}

fn ensure_subverse_identity_node(
    store: &mut GraphStore,
    root_stream_id: &str,
    now: i64,
) -> Result<String, Error> {
    let ident_node_id = format!("subverse_{root_stream_id}");
    if store
        .get_live_node(root_stream_id, &ident_node_id)
        .map_err(db::store_err)?
        .is_none()
    {
        let short = &root_stream_id[..root_stream_id.len().min(12)];
        store
            .append_node_upsert(
                root_stream_id,
                &ident_node_id,
                "SubverseIdentity",
                short,
                &serde_json::json!({
                    "address": root_stream_id,
                    "status": "active",
                }),
                now,
            )
            .map_err(db::store_err)?;
    }
    Ok(ident_node_id)
}

/// `root-create`: `( peer_assoc root_key_or_auth -- root_stream_in_pipe )`
/// Creates or resumes a public identity stream (`kind = "root"`, `auth_mode = "script"`),
/// locked by the top-level delegation script `T = inner_root_hash delegated-by` (`stream_id = b64(hash(T))`).
/// Accepts either a cold Ed25519 keypair, an inner root auth bundle (`threshold-auth` / `p2pk-auth`),
/// or a delegated leaf auth bundle (`delegate-auth`) so day-to-day contact updates do not require the cold vault key!
pub fn root_create(
    peer_item: Item,
    root_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let scoped_persona = db::current_scoped_persona_root();
    let writer_guard = current_scoped_writer_root();
    #[allow(clippy::type_complexity)]
    let parsed = (|| -> Result<
        (
            Arc<PeerHandle>,
            String,
            [u8; 32],
            String,
            String,
            Vec<([u8; 32], String)>,
        ),
        Error,
    > {
        let peer = lookup_peer_handle(&peer_item)?;
        let a = assoc::Associative::try_derive(root_item)?;
        let mut preimages: Vec<([u8; 32], String)> = Vec::new();

        let (lock_edn, script_hash, signer_edn) = if let (Some(lock), Some(signer)) =
            (a.get(&fit!("lock")), a.get(&fit!("signer")))
        {
            if a.get(&fit!("root-id")).is_some() {
                // Already a top-level `delegate-auth` bundle (`script_hash == root_id == hash(T)`)!
                let sh = match a.get(&fit!("script-hash")) {
                    Some(v) if axiom::is_truthy(&v) => {
                        let b: Bytes = v.try_fit()?;
                        b.try_into()
                            .map_err(|_| p2p_err("script-hash must be 32 bytes"))?
                    }
                    _ => db::hash_kcats_item(&lock),
                };
                let l_edn = lock.emit();
                preimages.push((sh, l_edn.clone()));
                if let (Some(ih), Some(il)) =
                    (a.get(&fit!("inner-root-hash")), a.get(&fit!("inner-root-lock")))
                {
                    if let Ok(b) = Bytes::try_derive(ih) {
                        if let Ok(arr) = (*b).try_into() {
                            preimages.push((arr, il.emit()));
                        }
                    }
                }
                if let (Some(ch), Some(cl)) =
                    (a.get(&fit!("child-hash")), a.get(&fit!("child-lock")))
                {
                    if let Ok(b) = Bytes::try_derive(ch) {
                        if let Ok(arr) = (*b).try_into() {
                            preimages.push((arr, cl.emit()));
                        }
                    }
                }
                if let (Some(cih), Some(cil)) =
                    (a.get(&fit!("child-inner-hash")), a.get(&fit!("child-inner-lock")))
                {
                    if let Ok(b) = Bytes::try_derive(cih) {
                        if let Ok(arr) = (*b).try_into() {
                            preimages.push((arr, cil.emit()));
                        }
                    }
                }
                (l_edn, sh, signer.emit())
            } else {
                // Inner root auth bundle (`threshold-auth` or `p2pk-auth`): wrap into `T = H_root delegated-by`!
                let inner_hash = match a.get(&fit!("script-hash")) {
                    Some(v) if axiom::is_truthy(&v) => {
                        let b: Bytes = v.try_fit()?;
                        b.try_into()
                            .map_err(|_| p2p_err("script-hash must be 32 bytes"))?
                    }
                    _ => db::hash_kcats_item(&lock),
                };
                let inner_edn = lock.emit();
                let (top_edn, top_hash) =
                    db::build_delegated_by_lock(&inner_hash).map_err(db::store_err)?;
                let top_signer = format!("[{} ▶️ {} 🔀 pair]", signer.emit(), inner_edn);
                preimages.push((inner_hash, inner_edn));
                preimages.push((top_hash, top_edn.clone()));
                (top_edn, top_hash, top_signer)
            }
        } else if a.get(&fit!("public")).is_some() && a.get(&fit!("secret")).is_some() {
            // Raw cold SLH-DSA / ML-DSA keypair: build inner `p2pk` R and top-level `T = hash(R) delegated-by`!
            let mut pub_pairs = Vec::new();
            let mut full_pairs = Vec::new();
            for (k, v) in a.clone().into_iter() {
                full_pairs.push((k.clone(), v.clone()));
                if k != fit!("secret") {
                    pub_pairs.push((k, v));
                }
            }
            if !pub_pairs.iter().any(|(k, _)| k == &fit!("type")) {
                pub_pairs.push((fit!("type"), fit!("signing-key")));
                full_pairs.push((fit!("type"), fit!("signing-key")));
            }
            let pub_assoc: Item = assoc::Association::derive_iter(pub_pairs).fit();
            let full_key: Item = assoc::Association::derive_iter(full_pairs).fit();
            let inner_str = format!("[{} ⚓ verify]", pub_assoc.emit());
            let inner_parsed = crate::serialize::parse(inner_str)?;
            let inner_item = inner_parsed
                .front()
                .cloned()
                .ok_or_else(|| p2p_err("failed to build p2pk lock"))?;
            let inner_edn = inner_item.emit();
            let inner_hash = db::hash_kcats_item(&inner_item);
            let (top_edn, top_hash) =
                db::build_delegated_by_lock(&inner_hash).map_err(db::store_err)?;
            let top_signer = format!(
                "[{} association 🔀 [sign] 🛡️ ▶️ ••🗑️ 🔀 pair {} 🔀 pair]",
                full_key.emit(),
                inner_edn
            );
            preimages.push((inner_hash, inner_edn));
            preimages.push((top_hash, top_edn.clone()));
            (top_edn, top_hash, top_signer)
        } else {
            return Err(p2p_err(
                "root-create requires an auth bundle [[lock ...] [signer ...]] or signing keypair",
            ));
        };

        let stream_id = graph_store::encode_b64(&script_hash);
        if let Some(ref w) = writer_guard {
            if stream_id != *w {
                return Err(p2p_err(format!(
                    "write blocked: cannot create root '{stream_id}' while acting as '{w}'"
                )));
            }
        }
        Ok((peer, stream_id, script_hash, lock_edn, signer_edn, preimages))
    })();

    let (peer, stream_id, script_hash, lock_edn, signer_edn, preimages) = match parsed {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };

    types::Sometime::Future(Box::pin(async move {
        let wlock = writer_lock_for(&peer.db_path, &stream_id);
        let tail_head = {
            let _wg = wlock.lock().await;
            let mut store = peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            for (h, edn) in &preimages {
                store.put_lock_script(h, edn).map_err(db::store_err)?;
            }
            store
                .ensure_stream_with_auth(
                    &stream_id,
                    &script_hash,
                    "root",
                    false,
                    "script",
                    Some(&script_hash),
                )
                .map_err(db::store_err)?;
            store
                .put_script_keyring(&stream_id, Some(&lock_edn), Some(&signer_edn))
                .map_err(db::store_err)?;
            store
                .grant_persona_stream(&stream_id, &stream_id)
                .map_err(db::store_err)?;
            if let Some(ref p) = scoped_persona {
                store
                    .grant_persona_stream(p, &stream_id)
                    .map_err(db::store_err)?;
            }
            db::seal_stream_auto(&mut store, &stream_id, db::now_unix())?
        };
        peer.share_stream(stream_id.clone(), true).await?;
        if let Some(h) = tail_head {
            db::notify_local_stream(&peer.db_path, &stream_id);
            peer.notify_local_head(stream_id.clone(), h);
        }
        let root_meta = peer
            .store
            .lock()
            .ok()
            .and_then(|s| db::read_first_stream_item(&s, &stream_id));
        Ok(Item::StreamIn(Arc::new(StreamIn {
            stream_id,
            peer,
            writer_lock: wlock,
            closed: AtomicBool::new(false),
            metadata: std::sync::Mutex::new(root_meta),
            batch_size: 1,
            skip_unchanged: false,
            unsealed_count: AtomicUsize::new(0),
            last_seal_ms: std::sync::atomic::AtomicU64::new(0),
            flush_scheduled: AtomicBool::new(false),
        })))
    }))
}

/// `root-assign`: `( root_pipe child_ref -- root_pipe )`
/// Appends & seals schema-conforming `DelegatedKey` or `DiffieHellmanKey` nodes + edges on the root stream.
pub fn root_assign(
    pipe_item: Item,
    child_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let parsed = (|| -> Result<(Arc<StreamIn>, ChildRef), Error> {
        let Item::StreamIn(s) = pipe_item else {
            return Err(p2p_err("root-assign requires a root StreamIn pipe"));
        };
        let cref = extract_child_ref(child_item)?;
        Ok((s, cref))
    })();

    let (s, cref) = match parsed {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };

    types::Sometime::Future(Box::pin(async move {
        let _wg = s.writer_lock.lock().await;
        let head_opt = {
            let mut store = s
                .peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            let now = db::now_unix();
            let ident_node_id = ensure_subverse_identity_node(&mut store, &s.stream_id, now)?;
            let child_b64 = graph_store::encode_b64(&cref.hash);
            let short_b64 = &child_b64[..12];

            if cref.is_dh {
                let dh_id = format!("dh_{child_b64}");
                let eff_label = if cref.label.is_empty() {
                    "kem-ml-kem-1024-p384".to_string()
                } else {
                    cref.label
                };
                let full_pk_b64 = cref
                    .pubkey
                    .as_ref()
                    .map(|b| graph_store::encode_b64(b))
                    .unwrap_or_else(|| child_b64.clone());
                store
                    .append_node_upsert(
                        &s.stream_id,
                        &dh_id,
                        "DiffieHellmanKey",
                        &eff_label,
                        &serde_json::json!({
                            "pubkey": full_pk_b64,
                            "key_hash": child_b64,
                            "algorithm": "ml-kem-1024-p384",
                            "label": eff_label,
                            "status": "active",
                        }),
                        now,
                    )
                    .map_err(db::store_err)?;
                store
                    .append_edge_upsert(
                        &s.stream_id,
                        None,
                        &ident_node_id,
                        "advertises_key",
                        &dh_id,
                        &serde_json::json!({}),
                        now,
                    )
                    .map_err(db::store_err)?;
            } else {
                if let Some((ref top_h, ref top_edn)) = cref.top_lock {
                    ensure_lock_script_node(
                        &mut store,
                        &s.stream_id,
                        &ident_node_id,
                        top_h,
                        top_edn,
                        "top",
                        now,
                    )?;
                }
                if let Some((ref inner_h, ref inner_edn)) = cref.inner_root_lock {
                    ensure_lock_script_node(
                        &mut store,
                        &s.stream_id,
                        &ident_node_id,
                        inner_h,
                        inner_edn,
                        "root",
                        now,
                    )?;
                }

                let dkey_id = format!("dkey_{child_b64}");
                let display_name = if cref.label.is_empty() {
                    short_b64.to_string()
                } else {
                    cref.label.clone()
                };
                let mut props = serde_json::Map::new();
                props.insert("key_hash".into(), serde_json::Value::String(child_b64));
                props.insert("label".into(), serde_json::Value::String(cref.label));
                props.insert("status".into(), serde_json::Value::String("active".into()));
                if let Some(pk) = cref.pubkey {
                    props.insert(
                        "pubkey".into(),
                        serde_json::Value::String(graph_store::encode_b64(&pk)),
                    );
                }
                if let Some(ref dp) = cref.del_proof_edn {
                    props.insert(
                        "delegation_proof".into(),
                        serde_json::Value::String(dp.clone()),
                    );
                }
                if let Some(ref ph) = cref.parent_hash {
                    props.insert(
                        "parent_hash".into(),
                        serde_json::Value::String(graph_store::encode_b64(ph)),
                    );
                }
                store
                    .append_node_upsert(
                        &s.stream_id,
                        &dkey_id,
                        "DelegatedKey",
                        &display_name,
                        &serde_json::Value::Object(props),
                        now,
                    )
                    .map_err(db::store_err)?;
                store
                    .append_edge_upsert(
                        &s.stream_id,
                        None,
                        &ident_node_id,
                        "delegates_to",
                        &dkey_id,
                        &serde_json::json!({}),
                        now,
                    )
                    .map_err(db::store_err)?;

                if let Some(ref child_edn) = cref.child_lock_edn {
                    ensure_lock_script_node(
                        &mut store,
                        &s.stream_id,
                        &dkey_id,
                        &cref.hash,
                        child_edn,
                        "delegate",
                        now,
                    )?;
                }
                if let Some((ref inner_h, ref inner_edn)) = cref.child_inner_lock {
                    ensure_lock_script_node(
                        &mut store,
                        &s.stream_id,
                        &dkey_id,
                        inner_h,
                        inner_edn,
                        "delegate-inner",
                        now,
                    )?;
                }
            }

            match db::seal_stream_auto(&mut store, &s.stream_id, now) {
                Ok(h) => h,
                Err(e) => {
                    let _ = store.discard_unsealed_tail(&s.stream_id);
                    return Err(e);
                }
            }
        };
        db::notify_local_stream(&s.peer.db_path, &s.stream_id);
        if let Some(h) = head_opt {
            s.peer.notify_local_head(s.stream_id.clone(), h);
        }
        drop(_wg);
        Ok(Item::StreamIn(s))
    }))
}

/// `root-revoke`: `( root_pipe child_ref checkpoints_or_empty -- root_pipe )`
/// Appends & seals a schema-conforming `KeyRevocation` node + `revokes` edge on the root stream
/// (optionally pinning pre-compromise `[[[stream "..."] [tree-size N] [root-hash <32B>]] ...]` checkpoints).
pub fn root_revoke(
    pipe_item: Item,
    child_item: Item,
    checkpoints_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let parsed = (|| -> Result<(Arc<StreamIn>, ChildRef, Vec<serde_json::Value>), Error> {
        let Item::StreamIn(s) = pipe_item else {
            return Err(p2p_err("root-revoke requires a root StreamIn pipe"));
        };
        let cref = extract_child_ref(child_item)?;
        let mut cps = Vec::new();
        if axiom::is_truthy(&checkpoints_item) {
            let list = coll::List::try_derive(checkpoints_item)?;
            for elem in list.iter() {
                let ca = assoc::Associative::try_derive(elem.clone())?;
                let sid: String = ca
                    .get(&fit!("stream"))
                    .or_else(|| ca.get(&fit!("id")))
                    .ok_or_else(|| p2p_err("checkpoint missing [stream] or [id]"))?
                    .try_fit()?;
                let ts: i64 = ca
                    .get(&fit!("tree-size"))
                    .ok_or_else(|| p2p_err("checkpoint missing [tree-size]"))?
                    .try_fit()?;
                let rh_b: Bytes = ca
                    .get(&fit!("root-hash"))
                    .ok_or_else(|| p2p_err("checkpoint missing [root-hash]"))?
                    .try_fit()?;
                let rh: [u8; 32] = rh_b
                    .try_into()
                    .map_err(|_| p2p_err("checkpoint root-hash must be 32 bytes"))?;
                cps.push(serde_json::json!({
                    "stream": sid,
                    "tree_size": ts as u64,
                    "root_hash": graph_store::encode_b64(&rh),
                }));
            }
        }
        Ok((s, cref, cps))
    })();

    let (s, cref, cps) = match parsed {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };

    types::Sometime::Future(Box::pin(async move {
        let _wg = s.writer_lock.lock().await;
        let head_opt = {
            let mut store = s
                .peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            let (root_id, trace, signer_hash) =
                active_root_stream_signer(&store, &s.stream_id)?;
            if !store
                .can_signer_revoke(
                    &root_id,
                    &trace,
                    signer_hash.as_ref(),
                    "child",
                    Some(&cref.hash),
                )
                .map_err(db::store_err)?
            {
                return Err(p2p_err(
                    "unauthorized revocation: a delegated key can only revoke itself or keys it delegated to",
                ));
            }
            let now = db::now_unix();
            let ident_node_id = ensure_subverse_identity_node(&mut store, &s.stream_id, now)?;
            let child_b64 = graph_store::encode_b64(&cref.hash);
            let rev_id = format!("rev_{child_b64}");

            // Mark matching live DelegatedKey / DiffieHellmanKey node `status = "revoked"` if present
            let target_node_id = if cref.is_dh {
                format!("dh_{child_b64}")
            } else {
                format!("dkey_{child_b64}")
            };
            for candidate_id in [format!("dkey_{child_b64}"), format!("dh_{child_b64}")] {
                if let Ok(Some(existing)) = store.get_live_node(&s.stream_id, &candidate_id) {
                    if let Ok(mut pv) = serde_json::from_str::<serde_json::Value>(&existing.properties) {
                        if let Some(obj) = pv.as_object_mut() {
                            obj.insert("status".into(), serde_json::Value::String("revoked".into()));
                        }
                        let _ = store.append_node_upsert(
                            &s.stream_id,
                            &candidate_id,
                            &existing.node_type,
                            &existing.name,
                            &pv,
                            now,
                        );
                    }
                }
            }

            let mut map = serde_json::Map::new();
            map.insert(
                "revocation_kind".into(),
                serde_json::Value::String("child".into()),
            );
            map.insert(
                "target_hash".into(),
                serde_json::Value::String(child_b64.clone()),
            );
            if let Some(pk) = cref.pubkey {
                map.insert(
                    "pubkey".into(),
                    serde_json::Value::String(graph_store::encode_b64(&pk)),
                );
            }
            if !cps.is_empty() {
                map.insert("checkpoints".into(), serde_json::Value::Array(cps));
            }
            store
                .append_node_upsert(
                    &s.stream_id,
                    &rev_id,
                    "KeyRevocation",
                    &format!("revoke:{}", &child_b64[..12]),
                    &serde_json::Value::Object(map),
                    now,
                )
                .map_err(db::store_err)?;
            store
                .append_edge_upsert(
                    &s.stream_id,
                    None,
                    &ident_node_id,
                    "part_of",
                    &rev_id,
                    &serde_json::json!({}),
                    now,
                )
                .map_err(db::store_err)?;
            store
                .append_edge_upsert(
                    &s.stream_id,
                    None,
                    &rev_id,
                    "revokes",
                    &target_node_id,
                    &serde_json::json!({}),
                    now,
                )
                .map_err(db::store_err)?;

            match db::seal_stream_auto(&mut store, &s.stream_id, now) {
                Ok(h) => h,
                Err(e) => {
                    let _ = store.discard_unsealed_tail(&s.stream_id);
                    return Err(e);
                }
            }
        };
        db::notify_local_stream(&s.peer.db_path, &s.stream_id);
        if let Some(h) = head_opt {
            s.peer.notify_local_head(s.stream_id.clone(), h);
        }
        drop(_wg);
        Ok(Item::StreamIn(s))
    }))
}

/// `root-revoke-self`: `( root_pipe reason_str_or_empty -- ✅ )`
/// Appends & seals a terminal `KeyRevocation { revocation_kind: "self" }` event, updates
/// `SubverseIdentity.status = "revoked"`, broadcasts the final head, and marks the identity dead.
pub fn root_revoke_self(
    pipe_item: Item,
    reason_item: Item,
) -> types::Sometime<'static, axiom::ItemResult> {
    let parsed = (|| -> Result<(Arc<StreamIn>, String), Error> {
        let Item::StreamIn(s) = pipe_item else {
            return Err(p2p_err("root-revoke-self requires a root StreamIn pipe"));
        };
        let reason = if axiom::is_truthy(&reason_item) {
            String::try_derive(reason_item)?
        } else {
            "self-revoked".to_string()
        };
        Ok((s, reason))
    })();

    let (s, reason) = match parsed {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };

    types::Sometime::Future(Box::pin(async move {
        let _wg = s.writer_lock.lock().await;
        let head_opt = {
            let mut store = s
                .peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            let (root_id, trace, signer_hash) =
                active_root_stream_signer(&store, &s.stream_id)?;
            if !store
                .can_signer_revoke(&root_id, &trace, signer_hash.as_ref(), "self", None)
                .map_err(db::store_err)?
            {
                return Err(p2p_err(
                    "unauthorized self-revocation: a delegated key cannot revoke the root identity",
                ));
            }
            let now = db::now_unix();
            let ident_node_id = ensure_subverse_identity_node(&mut store, &s.stream_id, now)?;
            let short = &s.stream_id[..s.stream_id.len().min(12)];

            store
                .append_node_upsert(
                    &s.stream_id,
                    &ident_node_id,
                    "SubverseIdentity",
                    short,
                    &serde_json::json!({
                        "address": s.stream_id,
                        "status": "revoked",
                        "revoked_reason": reason,
                    }),
                    now,
                )
                .map_err(db::store_err)?;

            let rev_id = format!("rev_self_{}", s.stream_id);
            let props = serde_json::json!({
                "revocation_kind": "self",
                "target_hash": s.stream_id,
                "reason": reason,
            });
            store
                .append_node_upsert(
                    &s.stream_id,
                    &rev_id,
                    "KeyRevocation",
                    "revoke-self",
                    &props,
                    now,
                )
                .map_err(db::store_err)?;
            store
                .append_edge_upsert(
                    &s.stream_id,
                    None,
                    &rev_id,
                    "revokes",
                    &ident_node_id,
                    &serde_json::json!({}),
                    now,
                )
                .map_err(db::store_err)?;

            match db::seal_stream_auto(&mut store, &s.stream_id, now) {
                Ok(h) => h,
                Err(e) => {
                    let _ = store.discard_unsealed_tail(&s.stream_id);
                    return Err(e);
                }
            }
        };
        s.closed.store(true, Ordering::Release);
        db::notify_local_stream(&s.peer.db_path, &s.stream_id);
        if let Some(h) = head_opt {
            s.peer.notify_local_head(s.stream_id.clone(), h);
        }
        Ok(fit!("✅"))
    }))
}

