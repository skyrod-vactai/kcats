use super::*;

pub(super) async fn spawn_peer_actor(cfg: PeerStartConfig) -> Result<Arc<PeerHandle>, Error> {
    let db_path = match cfg.db_path {
        Some(p) => p,
        None => db::resolve_db_path()?,
    };
    let store = db::open_shared_store(&db_path)?;
    if !cfg.schemas.is_empty() {
        let mut guard = db::lock_shared_store(&store);
        guard
            .load_schemas(&cfg.schemas)
            .map_err(|e| p2p_err(format!("failed to load schemas: {e}")))?;
    }

    let id_keys = if cfg.ephemeral {
        identity::Keypair::generate_ed25519()
    } else {
        load_or_create_peer_keypair(&db_path)
    };
    let local_peer_id = id_keys.public().to_peer_id();
    let enable_mdns = cfg.enable_mdns;
    let relay_server_mode = cfg.relay_server_mode;
    let initial_relay_active = relay_server_mode == RelayServerMode::Always;
    let ephemeral = cfg.ephemeral;
    let (init_net, init_pow) = current_platform_snapshots();
    let initial_kad_server = relay_server_mode == RelayServerMode::Always
        || (!ephemeral
            && init_net.online
            && !init_net.metered
            && !init_net.saver
            && is_ac_power(&init_pow));
    let initial_autonat_active =
        !ephemeral && relay_server_mode == RelayServerMode::Auto && initial_kad_server;

    let mut swarm: Swarm<SubverseBehaviour> = libp2p::SwarmBuilder::with_existing_identity(id_keys)
        .with_tokio()
        .with_tcp(
            tcp::Config::default(),
            noise::Config::new,
            yamux::Config::default,
        )
        .map_err(|e| p2p_err(format!("tcp transport init failed: {e}")))?
        .with_quic_config(|mut qcfg| {
            if cfg!(any(target_os = "android", target_os = "ios")) {
                qcfg.keep_alive_interval = Duration::from_secs(30);
                qcfg.max_idle_timeout = 90_000;
            } else {
                qcfg.keep_alive_interval = Duration::from_secs(15);
                qcfg.max_idle_timeout = 45_000;
            }
            qcfg
        })
        .with_relay_client(noise::Config::new, yamux::Config::default)
        .map_err(|e| p2p_err(format!("relay client init failed: {e}")))?
        .with_behaviour(|key, relay_client| {
            let peer_id = key.public().to_peer_id();
            let mut kad_cfg = kad::Config::default();
            kad_cfg.set_protocol_names(vec![SUBVERSE_KAD_PROTOCOL]);
            kad_cfg.set_query_timeout(Duration::from_secs(8));
            let mut kad_store_cfg = MemoryStoreConfig::default();
            kad_store_cfg.max_providers_per_key = 100;
            let mut kad = kad::Behaviour::with_config(
                peer_id,
                MemoryStore::with_config(peer_id, kad_store_cfg),
                kad_cfg,
            );
            kad.set_mode(Some(if initial_kad_server {
                KadMode::Server
            } else {
                KadMode::Client
            }));

            let mdns_opt = if enable_mdns {
                let mut mcfg = mdns::Config::default();
                if cfg!(target_os = "android") {
                    mcfg.query_interval = Duration::from_secs(30 * 60);
                    mcfg.ttl = Duration::from_secs(35 * 60);
                } else {
                    mcfg.query_interval = Duration::from_secs(10 * 60);
                    mcfg.ttl = Duration::from_secs(12 * 60);
                }
                mdns::tokio::Behaviour::new(mcfg, peer_id).ok()
            } else {
                None
            };

            let relay_server_opt = match relay_server_mode {
                RelayServerMode::Never => None,
                RelayServerMode::Always => Some(GatedBehaviour::new(
                    build_relay_server_behaviour(peer_id, true),
                    true,
                    false,
                )),
                RelayServerMode::Auto => Some(GatedBehaviour::new(
                    build_relay_server_behaviour(peer_id, false),
                    initial_relay_active,
                    false,
                )),
            };

            let autonat_opt = if !ephemeral && relay_server_mode == RelayServerMode::Auto {
                Some(GatedBehaviour::new(
                    build_autonat_behaviour(peer_id),
                    initial_autonat_active,
                    true,
                ))
            } else {
                None
            };

            let ping_interval = if cfg!(any(target_os = "android", target_os = "ios")) {
                Duration::from_secs(45)
            } else {
                Duration::from_secs(25)
            };

            let stream_rr = request_response::cbor::Behaviour::new(
                [(
                    SUBVERSE_STREAM_PROTOCOL,
                    ProtocolSupport::Full,
                )],
                request_response::Config::default()
                    .with_request_timeout(Duration::from_secs(15))
                    .with_max_concurrent_streams(256),
            );

            Ok(SubverseBehaviour {
                relay_client,
                relay_server: Toggle::from(relay_server_opt),
                dcutr: dcutr::Behaviour::new(peer_id),
                autonat: Toggle::from(autonat_opt),
                identify: identify::Behaviour::new(
                    identify::Config::new(SUBVERSE_ID_PROTOCOL.to_string(), key.public())
                        .with_interval(Duration::from_secs(15 * 60)),
                ),
                ping: ping::Behaviour::new(
                    ping::Config::new()
                        .with_interval(ping_interval)
                        .with_timeout(Duration::from_secs(10)),
                ),
                kad,
                mdns: Toggle::from(mdns_opt),
                stream_rr,
            })
        })
        .map_err(|e| p2p_err(format!("swarm behaviour init failed: {e}")))?
        .with_swarm_config(|c| {
            // Subscribed sockets sit completely quiet (0 B/s) between PushHeads while unused
            // non-subscription sockets are explicitly closed by our maintenance loop after 30s.
            c.with_idle_connection_timeout(Duration::from_secs(365 * 24 * 3600))
        })
        .build();

    let listen_explicit = cfg.listen_explicit;
    let mut base_listen_addrs = cfg.listen_addrs.clone();
    let mut allow_loopback = ephemeral
        || base_listen_addrs.iter().any(is_loopback_multiaddr)
        || cfg.bootstrap_addrs.iter().any(is_loopback_multiaddr)
        || cfg.relay_addrs.iter().any(is_loopback_multiaddr);
    let mut kad_addrs: HashMap<PeerId, Vec<Multiaddr>> = HashMap::new();
    let mut active_base_listeners: Vec<ListenerId> = Vec::new();
    for addr in &base_listen_addrs {
        match swarm.listen_on(addr.clone()) {
            Ok(lid) => active_base_listeners.push(lid),
            Err(e) => {
                if cfg.listen_explicit {
                    return Err(p2p_err(format!("listen_on({addr}) failed: {e}")));
                }
            }
        }
    }
    if active_base_listeners.is_empty() && !base_listen_addrs.is_empty() {
        return Err(p2p_err("failed to bind any default listen address"));
    }
    let expected_listeners = active_base_listeners.len();

    for boot_raw in &cfg.bootstrap_addrs {
        let boot = match resolve_dns_multiaddr(boot_raw.clone()).await {
            Ok(ma) => ma,
            Err(_) => continue,
        };
        if let Some((pid, base_addr)) = extract_peer_id_from_multiaddr(&boot) {
            if !base_addr.is_empty() {
                add_kad_peer_addr_bounded(&mut swarm, &mut kad_addrs, pid, base_addr, allow_loopback);
            }
        }
        let _ = swarm.dial(boot);
    }

    let mut initial_relay_hubs: HashMap<PeerId, Multiaddr> = HashMap::new();
    let mut initial_relay_labels: HashMap<PeerId, String> = HashMap::new();
    let mut initial_pending_relays: HashSet<Multiaddr> = HashSet::new();
    let mut initial_pending_labels: HashMap<Multiaddr, String> = HashMap::new();
    let mut initial_circuit_listeners: HashMap<PeerId, ListenerId> = HashMap::new();
    for relay_raw in &cfg.relay_addrs {
        let label_hint = extract_host_label_from_multiaddr(relay_raw);
        let relay_ma = match resolve_dns_multiaddr(relay_raw.clone()).await {
            Ok(ma) => ma,
            Err(_) => continue,
        };
        if let Some((pid, base_addr)) = extract_peer_id_from_multiaddr(&relay_ma) {
            if !base_addr.is_empty() {
                add_kad_peer_addr_bounded(
                    &mut swarm,
                    &mut kad_addrs,
                    pid,
                    base_addr.clone(),
                    allow_loopback,
                );
                initial_relay_hubs.insert(pid, base_addr);
                if let Some(lbl) = label_hint {
                    initial_relay_labels.insert(pid, lbl);
                }
            }
            let _ = swarm.dial(relay_ma.clone());
            let circuit = relay_ma.clone().with(Protocol::P2pCircuit);
            if let Ok(lid) = swarm.listen_on(circuit) {
                initial_circuit_listeners.insert(pid, lid);
            }
        } else {
            initial_pending_relays.insert(relay_ma.clone());
            if let Some(lbl) = label_hint {
                initial_pending_labels.insert(relay_ma.clone(), lbl);
            }
            let _ = swarm.dial(relay_ma);
        }
    }

    let (cmd_tx, mut cmd_rx) = mpsc::unbounded_channel::<PeerCommand>();
    let (ready_tx, ready_rx) = oneshot::channel::<Vec<String>>();
    let (peer_count_tx, peer_count_rx) = tokio::sync::watch::channel(0usize);

    let store_actor = store.clone();
    let db_path_actor = db_path.clone();
    let demand_watchers: Arc<Mutex<Vec<flume::Sender<Item>>>> = Arc::new(Mutex::new(Vec::new()));
    let demand_watchers_actor = demand_watchers.clone();

    tokio::spawn(async move {
        let mut tracked: HashMap<String, TrackedStream> = HashMap::new();
        {
            let guard = db::lock_shared_store(&store_actor);
            if let Ok(followed) = guard.list_followed_streams() {
                for (sid, share) in followed {
                    let info_opt = guard.stream_info(&sid).ok();
                    let ts = info_opt.as_ref().map(|i| i.tree_size).unwrap_or(0);
                    let rid = info_opt.and_then(|i| i.root_id);
                    let miss = !guard
                        .missing_chunk_indices(&sid)
                        .unwrap_or_default()
                        .is_empty();
                    let is_writer = store_has_write_key(&guard, &sid);
                    let st = tracked.entry(sid).or_default();
                    st.root_id = st.root_id.or(rid);
                    st.want_sync = true;
                    st.has_local_head = ts > 0;
                    st.has_missing_chunks = miss;
                    st.is_local_writer = is_writer;
                    if share {
                        st.shared = true;
                        st.provide_dht = true;
                    }
                }
            }
        }
        let mut explicit_relay_hubs: HashSet<PeerId> = initial_relay_hubs.keys().copied().collect();
        let mut relay_hubs: HashMap<PeerId, Multiaddr> = initial_relay_hubs;
        let mut relay_peer_labels: HashMap<PeerId, String> = initial_relay_labels;
        let mut pending_relay_addrs: HashSet<Multiaddr> = initial_pending_relays;
        let mut pending_relay_labels: HashMap<Multiaddr, String> = initial_pending_labels;
        let mut manually_removed_relays: HashSet<PeerId> = HashSet::new();
        let mut confirmed_relay_reservations: HashMap<PeerId, tokio::time::Instant> =
            HashMap::new();
        let mut relayed_for_others_clients: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut relayed_active_circuits: HashMap<(PeerId, PeerId), usize> = HashMap::new();
        let mut peer_rtt_ms: HashMap<PeerId, u32> = HashMap::new();
        let mut mdns_peers: HashSet<PeerId> = HashSet::new();
        let mut recent_transfers: HashMap<String, (String, u32, u64, tokio::time::Instant)> =
            HashMap::new();
        let mut pending_head_pushes: HashMap<PeerId, HashMap<String, StreamHead>> = HashMap::new();
        let mut inflight_head_pushes: HashMap<OutboundRequestId, (PeerId, String, StreamHead)> =
            HashMap::new();
        let mut push_dial_cooldowns: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut active_circuit_listeners: HashMap<PeerId, ListenerId> = initial_circuit_listeners;
        let mut connected_endpoints: HashMap<PeerId, Multiaddr> = HashMap::new();
        let mut connected_since: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut pending_relay_cooldowns: HashMap<Multiaddr, (u32, tokio::time::Instant)> =
            HashMap::new();
        let mut kv_records: HashMap<Vec<u8>, Vec<u8>> = HashMap::new();
        let mut pending_get_records: HashMap<Vec<u8>, Vec<PendingKvGet>> = HashMap::new();
        let mut peer_head_queues: HashMap<PeerId, PeerHeadQueue> = HashMap::new();
        let mut inflight_head_batches: HashMap<OutboundRequestId, (PeerId, Vec<GetHeadEntry>)> =
            HashMap::new();
        let mut pre_subscriptions: HashMap<PeerId, VecDeque<PreSubEntry>> = HashMap::new();
        let mut recent_demands: HashMap<String, tokio::time::Instant> = HashMap::new();
        let mut explorer_probe_peers: HashMap<String, PeerId> = HashMap::new();
        #[allow(unused_mut)]
        let mut fanout_cap_override: Option<usize> = None;
        #[allow(unused_mut)]
        let mut max_peers_override: Option<usize> = None;
        #[allow(unused_mut)]
        let mut unused_grace_override: Option<Duration> = None;
        let mut dht_query_streams: HashMap<kad::QueryId, String> = HashMap::new();
        let mut tracked_blobs: HashMap<Hash, TrackedBlob> = HashMap::new();
        let mut shared_blobs: HashMap<Hash, bool> = HashMap::new();
        let mut dht_query_blobs: HashMap<kad::QueryId, Hash> = HashMap::new();
        let mut dial_cooldowns: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut explicit_connect_peers: HashSet<PeerId> = HashSet::new();
        let mut evicted_peers: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut last_peer_full_sync: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut relay_fast_polls: HashMap<PeerId, u8> = HashMap::new();
        let mut last_relay_poll: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut known_listen_addrs: Vec<Multiaddr> = Vec::new();
        let mut confirmed_external_addrs: Vec<Multiaddr> = Vec::new();
        let mut peer_book: HashMap<PeerId, PeerBookEntry> = HashMap::new();
        let mut peer_book_dirty = false;
        let mut last_activity: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut current_nat_status = autonat::NatStatus::Unknown;
        let mut relay_active = initial_relay_active;
        let mut kad_is_server = initial_kad_server;
        let mut autonat_active = initial_autonat_active;
        let mut app_foreground = !cfg!(any(target_os = "android", target_os = "ios"));
        let mut kad_bootstrapped = false;
        let relay_key = relay_rendezvous_record_key();
        let mut last_relay_announce: Option<tokio::time::Instant> = None;
        let mut last_relay_discovery: Option<tokio::time::Instant> = None;
        let mut relay_discovery_backoff_secs: u64 = 60;
        let mut last_kad_walk: Option<tokio::time::Instant> = Some(tokio::time::Instant::now());
        let mut last_policy_eval: Option<tokio::time::Instant> = None;
        let mut last_book_save: Option<tokio::time::Instant> = None;
        let mut last_low_power_relay_dial: Option<tokio::time::Instant> = None;
        let mut low_power_relay_backoff_secs: u64 = 15;
        let mut last_anti_entropy_sweep: Option<tokio::time::Instant> = None;
        let mut ready_tx_opt = Some(ready_tx);
        let maint_sleep = tokio::time::sleep(Duration::from_millis(500));
        tokio::pin!(maint_sleep);

        // Seed PeerBook from persisted cache (if non-ephemeral), including single-float PeerScore
        if !ephemeral {
            let boot_now = tokio::time::Instant::now();
            for entry in load_persisted_peer_book(&db_path_actor) {
                if let Ok(pid) = entry.peer_id.parse::<PeerId>() {
                    if pid == local_peer_id {
                        continue;
                    }
                    let parsed: Vec<Multiaddr> = entry
                        .addrs
                        .iter()
                        .filter_map(|s| s.parse::<Multiaddr>().ok())
                        .collect();
                    let routable =
                        prioritize_and_cap_addrs(parsed, allow_loopback, MAX_BOOK_ADDRS_PER_PEER);
                    for a in &routable {
                        add_kad_peer_addr_bounded(
                            &mut swarm,
                            &mut kad_addrs,
                            pid,
                            a.clone(),
                            allow_loopback,
                        );
                    }
                    let _ = upsert_peer_book(
                        &mut peer_book,
                        pid,
                        routable,
                        Some(entry.is_relay),
                        boot_now,
                        true,
                        allow_loopback,
                    );
                    if entry.score != 0.0 {
                        let e = peer_book.entry(pid).or_insert_with(|| PeerBookEntry {
                            addrs: Vec::new(),
                            is_relay: entry.is_relay,
                            last_seen: boot_now,
                            last_dial_attempt: None,
                            fail_count: 0,
                            net_group: None,
                            score: 0.0,
                            score_updated_unix_ms: 0,
                        });
                        e.score = entry.score;
                        e.score_updated_unix_ms = entry.score_updated_unix_ms;
                    }
                }
            }
        }

        let format_addrs = |addrs: &[Multiaddr], pid: PeerId| -> Vec<String> {
            addrs
                .iter()
                .map(|a| {
                    let mut full = a.clone();
                    if !matches!(full.iter().last(), Some(Protocol::P2p(_))) {
                        full.push(Protocol::P2p(pid));
                    }
                    full.to_string()
                })
                .collect()
        };

        let ready_deadline = tokio::time::sleep(Duration::from_millis(250));
        tokio::pin!(ready_deadline);

        loop {
            tokio::select! {
                _ = &mut ready_deadline, if ready_tx_opt.is_some() => {
                    if let Some(tx) = ready_tx_opt.take() {
                        let _ = tx.send(format_addrs(&known_listen_addrs, local_peer_id));
                    }
                }
                _ = &mut maint_sleep => {
                    let now = tokio::time::Instant::now();
                    let now_ms = now_unix_ms();
                    let head_queue_wait = flush_all_ready_head_queues(
                        &mut swarm,
                        &mut peer_head_queues,
                        &mut inflight_head_batches,
                        now,
                    );
                    let connected: Vec<PeerId> = swarm.connected_peers().copied().collect();

                    // Reconcile volunteer relay, AutoNAT, and Kademlia Server/Client mode on policy changes
                    let (net_snap, pow_snap) = current_platform_snapshots();
                    let low_power_idle = is_low_power_idle(ephemeral, &pow_snap, app_foreground);
                    if last_policy_eval.is_none_or(|t| now.saturating_duration_since(t) >= Duration::from_secs(30)) {
                        last_policy_eval = Some(now);
                        let want_kad_server = relay_server_mode == RelayServerMode::Always
                            || (!ephemeral
                                && net_snap.online
                                && !net_snap.metered
                                && !net_snap.saver
                                && is_ac_power(&pow_snap));
                        if want_kad_server != kad_is_server {
                            kad_is_server = want_kad_server;
                            swarm.behaviour_mut().kad.set_mode(Some(if kad_is_server {
                                KadMode::Server
                            } else {
                                KadMode::Client
                            }));
                        }

                        let want_autonat = !ephemeral
                            && relay_server_mode == RelayServerMode::Auto
                            && want_kad_server;
                        if want_autonat != autonat_active {
                            autonat_active = want_autonat;
                            if let Some(an) = swarm.behaviour_mut().autonat.as_mut() {
                                an.set_enabled(autonat_active);
                            }
                        }

                        let desired_relay = evaluate_volunteer_relay(
                            relay_server_mode,
                            &current_nat_status,
                            &known_listen_addrs,
                            &net_snap,
                            &pow_snap,
                        );
                        if desired_relay != relay_active {
                            relay_active = desired_relay;
                            if let Some(rs) = swarm.behaviour_mut().relay_server.as_mut() {
                                rs.set_enabled(relay_active);
                            }
                            if relay_active {
                                let dedicated = relay_server_mode == RelayServerMode::Always;
                                for a in &known_listen_addrs {
                                    if is_routable_multiaddr(a, allow_loopback)
                                        && (dedicated || is_global_ipv6_multiaddr(a))
                                    {
                                        swarm.add_external_address(a.clone());
                                    }
                                }
                                if !connected.is_empty() {
                                    let _ = swarm.behaviour_mut().kad.start_providing(relay_key.clone());
                                    last_relay_announce = Some(now);
                                }
                            } else {
                                swarm.behaviour_mut().kad.stop_providing(&relay_key);
                                last_relay_announce = None;
                                let drop_clients: Vec<PeerId> = relayed_for_others_clients
                                    .drain()
                                    .map(|(pid, _)| pid)
                                    .filter(|pid| !relay_hubs.contains_key(pid))
                                    .collect();
                                relayed_active_circuits.clear();
                                for pid in drop_clients {
                                    let _ = swarm.disconnect_peer_id(pid);
                                }
                            }
                        }
                    }

                    // Persist peer book only when dirty and at most every 5m
                    if !ephemeral
                        && peer_book_dirty
                        && !peer_book.is_empty()
                        && last_book_save.is_none_or(|t| now.saturating_duration_since(t) >= Duration::from_secs(300))
                    {
                        last_book_save = Some(now);
                        peer_book_dirty = false;
                        save_persisted_peer_book(&db_path_actor, &peer_book);
                    }

                    let mut has_missing_chunks_any = false;
                    let mut has_unsynced_connected = false;
                    let mut unused_socket_wait: Option<Duration> = None;
                    let mut next_dht_wait: Option<Duration> = head_queue_wait;
                    let mut fast_relay_wait: Option<Duration> = None;

                    if connected.is_empty() {
                        for st in tracked.values_mut() {
                            st.retain_active_subscribers(now);
                        }
                        let eff_empty_backoff = if low_power_idle {
                            low_power_relay_backoff_secs.clamp(15, 300)
                        } else {
                            low_power_relay_backoff_secs.clamp(2, 5)
                        };
                        if net_snap.online
                            && (!relay_hubs.is_empty()
                                || !pending_relay_addrs.is_empty()
                                || !peer_book.is_empty())
                            && last_low_power_relay_dial.is_none_or(|t| {
                                now.saturating_duration_since(t) >= Duration::from_secs(eff_empty_backoff)
                            })
                        {
                            last_low_power_relay_dial = Some(now);
                            for (&hub_pid, base_addr) in &relay_hubs {
                                let known = peer_book
                                    .get(&hub_pid)
                                    .map(|e| e.addrs.as_slice())
                                    .unwrap_or(&[]);
                                let dial_addrs = build_dial_addrs_for_peer(
                                    hub_pid,
                                    known,
                                    Some(base_addr),
                                    &known_listen_addrs,
                                    allow_loopback,
                                );
                                dial_cooldowns.insert(hub_pid, now);
                                let _ = dial_peer_ipv6_first(&mut swarm, hub_pid, dial_addrs, false);
                            }
                            for pending in &pending_relay_addrs {
                                let should_dial = match pending_relay_cooldowns.get(pending).copied() {
                                    None => true,
                                    Some((fails, last_try)) => {
                                        let backoff_secs = if low_power_idle {
                                            15u64 << fails.min(5)
                                        } else {
                                            (2u64 << fails.min(2)).min(5)
                                        };
                                        now.saturating_duration_since(last_try) >= Duration::from_secs(backoff_secs)
                                    }
                                };
                                if should_dial {
                                    let prev_fails = pending_relay_cooldowns
                                        .get(pending)
                                        .map(|(f, _)| *f)
                                        .unwrap_or(0);
                                    pending_relay_cooldowns
                                        .insert(pending.clone(), (prev_fails.saturating_add(1), now));
                                    let _ = swarm.dial(pending.clone());
                                }
                            }
                            if !peer_book.is_empty() {
                                let direct_budget: usize = if low_power_idle { 1 } else { 4 };
                                let mut cands: Vec<(PeerId, bool, bool, f64, Vec<Multiaddr>)> = peer_book
                                    .iter()
                                    .filter_map(|(&pid, entry)| {
                                        if pid == local_peer_id || relay_hubs.contains_key(&pid) {
                                            return None;
                                        }
                                        let sc = entry.current_score(now_ms);
                                        if sc <= NEG_SCORE_RECONNECT_BLOCK_THRESHOLD {
                                            return None;
                                        }
                                        let backoff_secs = if low_power_idle {
                                            10u64 << entry.fail_count.min(5)
                                        } else {
                                            (3u64 << entry.fail_count.min(2)).min(8)
                                        };
                                        if entry.last_dial_attempt.is_some_and(|t| {
                                            now.saturating_duration_since(t) < Duration::from_secs(backoff_secs)
                                        }) {
                                            return None;
                                        }
                                        let dial_addrs = build_dial_addrs_for_peer(
                                            pid,
                                            &entry.addrs,
                                            None,
                                            &known_listen_addrs,
                                            allow_loopback,
                                        );
                                        if dial_addrs.is_empty() {
                                            return None;
                                        }
                                        let has_v6 = entry.addrs.iter().any(|a| {
                                            !is_circuit_multiaddr(a) && is_global_ipv6_multiaddr(a)
                                        });
                                        Some((pid, has_v6, entry.is_relay, sc, dial_addrs))
                                    })
                                    .collect();
                                let mut rng = rand::thread_rng();
                                cands.shuffle(&mut rng);
                                cands.sort_by(|a, b| {
                                    (!a.1, !a.2)
                                        .cmp(&(!b.1, !b.2))
                                        .then_with(|| b.3.partial_cmp(&a.3).unwrap_or(std::cmp::Ordering::Equal))
                                });
                                for (pid, _, _, _, dial_addrs) in cands.into_iter().take(direct_budget) {
                                    if let Some(e) = peer_book.get_mut(&pid) {
                                        e.last_dial_attempt = Some(now);
                                    }
                                    dial_cooldowns.insert(pid, now);
                                    let _ = dial_peer_ipv6_first(&mut swarm, pid, dial_addrs, false);
                                }
                            }
                            low_power_relay_backoff_secs = if low_power_idle {
                                (low_power_relay_backoff_secs * 2).min(300)
                            } else {
                                (low_power_relay_backoff_secs.max(2) + 1).min(5)
                            };
                        }
                    } else {
                        // Periodic volunteer relay DHT announcement refresh (every 10m)
                        if relay_active
                            && last_relay_announce
                                .is_none_or(|t| now.saturating_duration_since(t) >= Duration::from_secs(600))
                        {
                            let _ = swarm.behaviour_mut().kad.start_providing(relay_key.clone());
                            last_relay_announce = Some(now);
                        }

                        // Periodic Kademlia random walk (skipped in low_power_idle)
                        if !low_power_idle {
                            let walk_interval = if peer_book.len() < 12 {
                                Duration::from_secs(300)
                            } else {
                                Duration::from_secs(900)
                            };
                            if last_kad_walk.is_none_or(|t| now.saturating_duration_since(t) >= walk_interval)
                            {
                                last_kad_walk = Some(now);
                                swarm.behaviour_mut().kad.get_closest_peers(PeerId::random());
                            }
                        }

                        // Discover volunteer relays via DHT with exponential backoff (skipped in low_power_idle)
                        let target_relays =
                            desired_inbound_relay_slots(&net_snap, &pow_snap, relay_server_mode);
                        if !low_power_idle
                            && relay_hubs.len() < target_relays
                            && last_relay_discovery.is_none_or(|t| {
                                now.saturating_duration_since(t) >= Duration::from_secs(relay_discovery_backoff_secs)
                            })
                        {
                            last_relay_discovery = Some(now);
                            relay_discovery_backoff_secs = match relay_discovery_backoff_secs {
                                0..=60 => 120,
                                61..=120 => 300,
                                _ => 600,
                            };
                            swarm.behaviour_mut().kad.get_providers(relay_key.clone());
                        }

                        // Prune offline-expired stream subscribers (never pruning live connected subscribers!)
                        // and reconcile excess push upstreams down to K = 2.
                        for (sid, st) in tracked.iter_mut() {
                            st.retain_active_subscribers(now);
                            st.rejected_subscribe_peers
                                .retain(|_, ts| now.saturating_duration_since(*ts) < Duration::from_secs(60));
                            prune_excess_upstreams(
                                &mut swarm,
                                sid,
                                st,
                                &peer_rtt_ms,
                                &peer_book,
                                now,
                                false,
                            );
                        }
                        recent_transfers
                            .retain(|_, (_, _, _, ts)| now.saturating_duration_since(*ts) <= RECENT_TRANSFER_WINDOW);
                        let (_, base_max_peers) =
                            compute_peer_budgets(&net_snap, &pow_snap, relay_active, app_foreground);
                        let eff_max_peers = max_peers_override.unwrap_or(base_max_peers);
                        let unused_grace = unused_grace_override.unwrap_or(UNUSED_SOCKET_GRACE);

                        // Disconnect peers that crossed NEG_SCORE_DISCONNECT_THRESHOLD (-1_000_000)
                        let mut disconnected_any = HashSet::new();
                        evicted_peers.retain(|_, until| now < *until);
                        let evict_cooldown = if low_power_idle {
                            MAX_PEERS_EVICT_COOLDOWN_LOW_POWER
                        } else {
                            MAX_PEERS_EVICT_COOLDOWN
                        };
                        for &pid in &connected {
                            if !relay_hubs.contains_key(&pid)
                                && peer_book
                                    .get(&pid)
                                    .is_some_and(|e| e.current_score(now_ms) <= NEG_SCORE_DISCONNECT_THRESHOLD)
                            {
                                disconnected_any.insert(pid);
                                let _ = swarm.disconnect_peer_id(pid);
                            }
                        }

                        // Subscription-driven socket lifecycle: keep sockets with relay roles,
                        // upstream/downstream subscriptions, or active/queued requests; close unused sockets after 30s.
                        let mut protected: HashSet<PeerId> = HashSet::new();
                        for &pid in &connected {
                            if disconnected_any.contains(&pid) {
                                continue;
                            }
                            let has_role = peer_has_any_subscription_or_role(
                                pid,
                                &tracked,
                                &pre_subscriptions,
                                &relay_hubs,
                                &relayed_for_others_clients,
                                &relayed_active_circuits,
                            );
                            let has_work = pending_head_pushes.contains_key(&pid)
                                || peer_head_queues
                                    .get(&pid)
                                    .is_some_and(|q| !q.pending_order.is_empty())
                                || inflight_head_batches.values().any(|(p, _)| *p == pid)
                                || tracked
                                    .values()
                                    .any(|st| st.inflight_chunks.values().any(|r| r.peer == pid))
                                || tracked_blobs
                                    .values()
                                    .any(|tb| tb.inflight_chunks.values().any(|(p, _)| *p == pid));
                            if has_role || has_work {
                                protected.insert(pid);
                            } else {
                                let idle = now.saturating_duration_since(
                                    last_activity.get(&pid).copied().unwrap_or(now),
                                );
                                if idle >= unused_grace {
                                    disconnected_any.insert(pid);
                                    let _ = swarm.disconnect_peer_id(pid);
                                } else {
                                    let rem = unused_grace.saturating_sub(idle);
                                    unused_socket_wait =
                                        Some(unused_socket_wait.map_or(rem, |cur| cur.min(rem)));
                                }
                            }
                        }

                        let remaining_connected =
                            connected.len().saturating_sub(disconnected_any.len());
                        if remaining_connected > eff_max_peers {
                            let mut evictable: Vec<(PeerId, bool, tokio::time::Instant)> = connected
                                .iter()
                                .copied()
                                .filter(|p| !relay_hubs.contains_key(p) && !disconnected_any.contains(p))
                                .map(|p| {
                                    (
                                        p,
                                        protected.contains(&p),
                                        last_activity.get(&p).copied().unwrap_or(now),
                                    )
                                })
                                .collect();
                            // Always evict non-protected sockets before any protected socket!
                            evictable.sort_by_key(|&(_, is_prot, ts)| (is_prot, ts));
                            let excess = remaining_connected.saturating_sub(eff_max_peers);
                            for (pid, _, _) in evictable.into_iter().take(excess) {
                                disconnected_any.insert(pid);
                                evicted_peers.insert(pid, now + evict_cooldown);
                                let _ = swarm.disconnect_peer_id(pid);
                            }
                        }
                        let active_connected: Vec<PeerId> = connected
                            .into_iter()
                            .filter(|p| !disconnected_any.contains(p))
                            .collect();

                        let mut queries_to_send: Vec<(PeerId, String, u64, bool, bool)> = Vec::new();
                        let mut dht_queries: Vec<(String, [u8; 32])> = Vec::new();
                        let mut topup_dials: Vec<PeerId> = Vec::new();
                        let active_dht_streams: HashSet<String> =
                            dht_query_streams.values().cloned().collect();
                        let mut dht_slots_used: usize = dht_query_streams.len();

                        let do_anti_entropy_sweep = !low_power_idle
                            && app_foreground
                            && !active_connected.is_empty()
                            && last_anti_entropy_sweep.is_none_or(|t| {
                                now.saturating_duration_since(t) >= FOREGROUND_ANTI_ENTROPY_INTERVAL
                            });
                        if do_anti_entropy_sweep {
                            last_anti_entropy_sweep = Some(now);
                        }

                        // Order tracked streams so one representative per distinct `root_id`
                        // (preferring streams lacking push upstreams or local heads) claims DHT
                        // query slots first, avoiding thundering-herd Kademlia floods across
                        // dozens of streams hosted by the same peer.
                        let mut ordered_stream_ids: Vec<String> = Vec::with_capacity(tracked.len());
                        {
                            let mut seen_roots: HashSet<[u8; 32]> = HashSet::new();
                            let mut primary_sids: Vec<(bool, bool, String)> = Vec::new();
                            let mut secondary_sids: Vec<(bool, String)> = Vec::new();
                            for (sid, st) in tracked.iter() {
                                let no_up = st.subscribed_upstreams.is_empty();
                                let no_head = !st.has_local_head;
                                let is_rep = match st.root_id {
                                    Some(rid) => seen_roots.insert(rid),
                                    None => true,
                                };
                                if is_rep {
                                    primary_sids.push((!no_up, !no_head, sid.clone()));
                                } else {
                                    secondary_sids.push((!no_up, sid.clone()));
                                }
                            }
                            primary_sids.sort();
                            secondary_sids.sort();
                            ordered_stream_ids.extend(primary_sids.into_iter().map(|(_, _, s)| s));
                            ordered_stream_ids.extend(secondary_sids.into_iter().map(|(_, s)| s));
                        }

                        for stream_id_owned in ordered_stream_ids {
                            let stream_id = &stream_id_owned;
                            let Some(st) = tracked.get_mut(stream_id) else {
                                continue;
                            };
                            if !active_connected.is_empty()
                                && st.shared
                                && st.provide_dht
                                && st.has_local_head
                                && !st.has_missing_chunks
                                && !st.providing_started
                            {
                                let dht_key = RecordKey::new(&derive_dht_key(stream_id));
                                if swarm.behaviour_mut().kad.start_providing(dht_key).is_ok() {
                                    st.providing_started = true;
                                }
                            }

                            if !st.want_sync {
                                continue;
                            }

                            if do_anti_entropy_sweep && st.subscribed_upstreams.is_empty() {
                                st.synced_peers.clear();
                            }

                            // Release any expired GetHeads failure backoffs for retry
                            let mut expired_backoffs = Vec::new();
                            for (&pid, &(_, retry_at)) in &st.head_fail_backoff {
                                if now >= retry_at {
                                    expired_backoffs.push(pid);
                                } else {
                                    let rem = retry_at.saturating_duration_since(now);
                                    next_dht_wait =
                                        Some(next_dht_wait.map_or(rem, |cur| cur.min(rem)));
                                }
                            }
                            for pid in expired_backoffs {
                                st.head_fail_backoff.remove(&pid);
                                st.synced_peers.remove(&pid);
                            }

                            let unsynced: Vec<PeerId> = active_connected
                                .iter()
                                .copied()
                                .filter(|pid| {
                                    !st.synced_peers.contains(pid)
                                        && !st.head_fail_backoff.contains_key(pid)
                                })
                                .collect();
                            if !unsynced.is_empty() {
                                has_unsynced_connected = true;
                            }

                            let local_tree_size = if st.has_local_head {
                                db::lock_shared_store(&store_actor)
                                    .stream_info(stream_id)
                                    .map(|i| i.tree_size)
                                    .unwrap_or(0)
                            } else {
                                0
                            };
                            let has_direct_source = st
                                .subscribed_upstreams
                                .values()
                                .any(|u| u.is_source && !(u.samples > 0 && u.ema_lag_ms >= 800.0));
                            let need_topup = st.subscribed_upstreams.len() < TARGET_PUSH_UPSTREAMS;
                            let want_sub = need_topup || !has_direct_source;
                            for &pid in &unsynced {
                                let probe_sub =
                                    explorer_probe_peers.get(stream_id).copied() == Some(pid);
                                let already_up = st.subscribed_upstreams.contains_key(&pid);
                                queries_to_send.push((
                                    pid,
                                    stream_id.clone(),
                                    local_tree_size,
                                    want_sub || probe_sub || already_up,
                                    st.shared,
                                ));
                            }
                            if do_anti_entropy_sweep && !st.subscribed_upstreams.is_empty() {
                                for &up_pid in st.subscribed_upstreams.keys() {
                                    if active_connected.contains(&up_pid) && !unsynced.contains(&up_pid) {
                                        queries_to_send.push((
                                            up_pid,
                                            stream_id.clone(),
                                            local_tree_size,
                                            true,
                                            st.shared,
                                        ));
                                    }
                                }
                            }

                            // Top up K = 2 push upstreams from PEX/DHT if below target
                            if need_topup && !low_power_idle {
                                let topup_interval = if st.subscribed_upstreams.is_empty() {
                                    match st.dht_backoff_step {
                                        0 => Duration::from_secs(3),
                                        1 => Duration::from_secs(6),
                                        _ => Duration::from_secs(15),
                                    }
                                } else {
                                    Duration::from_secs(15)
                                };
                                let topup_due = st
                                    .last_upstream_topup
                                    .is_none_or(|t| now.saturating_duration_since(t) >= topup_interval);
                                if !topup_due {
                                    let rem = topup_interval.saturating_sub(
                                        now.saturating_duration_since(st.last_upstream_topup.unwrap()),
                                    );
                                    next_dht_wait =
                                        Some(next_dht_wait.map_or(rem, |cur| cur.min(rem)));
                                } else {
                                    st.last_upstream_topup = Some(now);
                                    let needed = TARGET_PUSH_UPSTREAMS
                                        .saturating_sub(st.subscribed_upstreams.len());
                                    let mut added = 0usize;
                                    let mut rotated: Vec<PeerId> = Vec::new();
                                    for &cand in &st.known_swarm_peers {
                                        if added >= needed {
                                            break;
                                        }
                                        let on_cooldown = dial_cooldowns
                                            .get(&cand)
                                            .is_some_and(|t| now.saturating_duration_since(*t) < Duration::from_secs(8))
                                            || evicted_peers
                                                .get(&cand)
                                                .is_some_and(|until| now < *until);
                                        if cand != local_peer_id
                                            && !active_connected.contains(&cand)
                                            && !st.rejected_subscribe_peers.contains_key(&cand)
                                            && !on_cooldown
                                            && !topup_dials.contains(&cand)
                                        {
                                            topup_dials.push(cand);
                                            rotated.push(cand);
                                            added += 1;
                                        }
                                    }
                                    for rpid in rotated {
                                        st.record_swarm_peer(local_peer_id, rpid);
                                    }
                                    next_dht_wait = Some(
                                        next_dht_wait.map_or(topup_interval, |cur| cur.min(topup_interval)),
                                    );
                                }

                                // Never allow cached `known_swarm_peers` (whose IPs or relays may have
                                // changed while offline) to starve Kademlia provider discovery when we
                                // still have zero connected push upstreams!
                                if st.subscribed_upstreams.is_empty()
                                    && !active_connected.is_empty()
                                    && st.has_local_head
                                    && !active_dht_streams.contains(stream_id)
                                {
                                    match st.last_dht_query {
                                        None => {
                                            if dht_slots_used < MAX_CONCURRENT_STREAM_DHT_QUERIES {
                                                dht_slots_used += 1;
                                                st.last_dht_query = Some(now);
                                                st.dht_backoff_step = 0;
                                                dht_queries.push((
                                                    stream_id.clone(),
                                                    derive_dht_key(stream_id),
                                                ));
                                                let wait = dht_backoff_delay(0);
                                                next_dht_wait = Some(
                                                    next_dht_wait.map_or(wait, |cur| cur.min(wait)),
                                                );
                                            } else {
                                                let retry = Duration::from_millis(250);
                                                next_dht_wait = Some(
                                                    next_dht_wait.map_or(retry, |cur| cur.min(retry)),
                                                );
                                            }
                                        }
                                        Some(last_t) => {
                                            let interval = dht_backoff_delay(st.dht_backoff_step);
                                            let elapsed = now.saturating_duration_since(last_t);
                                            if elapsed >= interval {
                                                if dht_slots_used < MAX_CONCURRENT_STREAM_DHT_QUERIES {
                                                    dht_slots_used += 1;
                                                    st.last_dht_query = Some(now);
                                                    st.dht_backoff_step = (st.dht_backoff_step + 1)
                                                        .min((DHT_BACKOFF_SCHEDULE.len() - 1) as u8);
                                                    st.synced_peers.clear();
                                                    for &pid in &active_connected {
                                                        if !unsynced.contains(&pid) {
                                                            queries_to_send.push((
                                                                pid,
                                                                stream_id.clone(),
                                                                local_tree_size,
                                                                true,
                                                                st.shared,
                                                            ));
                                                        }
                                                    }
                                                    dht_queries.push((
                                                        stream_id.clone(),
                                                        derive_dht_key(stream_id),
                                                    ));
                                                    let next_int =
                                                        dht_backoff_delay(st.dht_backoff_step);
                                                    next_dht_wait = Some(
                                                        next_dht_wait
                                                            .map_or(next_int, |cur| cur.min(next_int)),
                                                    );
                                                } else {
                                                    let retry = Duration::from_millis(250);
                                                    next_dht_wait = Some(
                                                        next_dht_wait.map_or(retry, |cur| cur.min(retry)),
                                                    );
                                                }
                                            } else {
                                                let rem = interval.saturating_sub(elapsed);
                                                next_dht_wait = Some(
                                                    next_dht_wait.map_or(rem, |cur| cur.min(rem)),
                                                );
                                            }
                                        }
                                    }
                                }
                            }

                            // Periodic Arrival-Time Explorer Churn (every 10m, skipped on low-power/saver):
                            // probe 1 random candidate from PEX so subscribers migrate toward open slots closer to source.
                            if !low_power_idle
                                && !pow_snap.saver
                                && st.subscribed_upstreams.len() == TARGET_PUSH_UPSTREAMS
                                && !st.known_swarm_peers.is_empty()
                                && st
                                    .last_explorer_probe
                                    .is_none_or(|t| now.saturating_duration_since(t) >= EXPLORER_CHURN_INTERVAL)
                            {
                                st.last_explorer_probe = Some(now);
                                let cands: Vec<PeerId> = st
                                    .known_swarm_peers
                                    .iter()
                                    .copied()
                                    .filter(|p| {
                                        *p != local_peer_id
                                            && !st.subscribed_upstreams.contains_key(p)
                                            && !st.rejected_subscribe_peers.contains_key(p)
                                    })
                                    .collect();
                                if let Some(&probe_pid) = cands.choose(&mut rand::thread_rng()) {
                                    explorer_probe_peers.insert(stream_id.clone(), probe_pid);
                                    if active_connected.contains(&probe_pid) {
                                        queries_to_send.push((
                                            probe_pid,
                                            stream_id.clone(),
                                            local_tree_size,
                                            true,
                                            st.shared,
                                        ));
                                    } else {
                                        st.synced_peers.remove(&probe_pid);
                                        if !topup_dials.contains(&probe_pid) {
                                            topup_dials.push(probe_pid);
                                        }
                                    }
                                }
                            }

                            let any_connected_provider = !st.inflight_chunks.is_empty()
                                || st.peer_chunks.iter().any(|(pid, s)| {
                                    active_connected.contains(pid) && !s.is_empty()
                                });
                            if (!st.has_local_head || (st.has_missing_chunks && !any_connected_provider))
                                && !active_connected.is_empty()
                            {
                                schedule_stream_dht_and_peers(
                                    stream_id,
                                    st,
                                    &active_connected,
                                    &unsynced,
                                    &peer_head_queues,
                                    &inflight_head_batches,
                                    &active_dht_streams,
                                    &mut dht_slots_used,
                                    local_tree_size,
                                    now,
                                    low_power_idle,
                                    &mut queries_to_send,
                                    &mut dht_queries,
                                    &mut next_dht_wait,
                                );
                            }
                        }

                        // Proactively retry pending_head_pushes to offline subscribers once relays are up
                        if !low_power_idle && !active_connected.is_empty() && !pending_head_pushes.is_empty() {
                            let pending_push_targets: Vec<PeerId> = pending_head_pushes
                                .keys()
                                .copied()
                                .filter(|pid| {
                                    !active_connected.contains(pid)
                                        && push_dial_cooldowns.get(pid).is_none_or(|t| {
                                            now.saturating_duration_since(*t) >= Duration::from_secs(15)
                                        })
                                })
                                .take(4)
                                .collect();
                            for target_pid in pending_push_targets {
                                push_dial_cooldowns.insert(target_pid, now);
                                dial_peer_with_relays(
                                    &mut swarm,
                                    target_pid,
                                    &relay_hubs,
                                    &mut kad_addrs,
                                    &peer_book,
                                    &known_listen_addrs,
                                    allow_loopback,
                                );
                            }
                        }

                            for cand_pid in topup_dials {
                                explicit_connect_peers.insert(cand_pid);
                                dial_discovered_provider(
                                    &mut swarm,
                                    cand_pid,
                                    &relay_hubs,
                                    &mut kad_addrs,
                                    &peer_book,
                                    &known_listen_addrs,
                                    allow_loopback,
                                    &mut dial_cooldowns,
                                    &evicted_peers,
                                    eff_max_peers,
                                    now,
                                );
                            }

                        // Relay maintenance: reconnect dropped relay hubs, and do bounded initial Kademlia
                        // peer bootstrap only when zero non-hub peers are known (0 steady-state polling!).
                        let relay_redial_cd = if app_foreground {
                            Duration::from_secs(5)
                        } else {
                            Duration::from_secs(30)
                        };
                        for (&hub_pid, base_addr) in &relay_hubs {
                            if !active_connected.contains(&hub_pid) {
                                if net_snap.online
                                    && !low_power_idle
                                    && dial_cooldowns.get(&hub_pid).is_none_or(|t| {
                                        now.saturating_duration_since(*t) >= relay_redial_cd
                                    })
                                {
                                    let known = peer_book
                                        .get(&hub_pid)
                                        .map(|e| e.addrs.as_slice())
                                        .unwrap_or(&[]);
                                    let dial_addrs = build_dial_addrs_for_peer(
                                        hub_pid,
                                        known,
                                        Some(base_addr),
                                        &known_listen_addrs,
                                        allow_loopback,
                                    );
                                    dial_cooldowns.insert(hub_pid, now);
                                    let _ = dial_peer_ipv6_first(
                                        &mut swarm,
                                        hub_pid,
                                        dial_addrs,
                                        false,
                                    );
                                }
                                continue;
                            }
                            if kad_addrs.len() <= relay_hubs.len() {
                                if let Some(fast_num) = relay_fast_polls.get(&hub_pid).copied() {
                                    if let Some(fast_delay) = relay_fast_poll_delay(fast_num) {
                                        let elapsed = last_relay_poll
                                            .get(&hub_pid)
                                            .map(|t| now.saturating_duration_since(*t));
                                        if elapsed.is_none_or(|e| e >= fast_delay) {
                                            last_relay_poll.insert(hub_pid, now);
                                            let next_num = fast_num.saturating_add(1);
                                            if relay_fast_poll_delay(next_num).is_some() {
                                                relay_fast_polls.insert(hub_pid, next_num);
                                            } else {
                                                relay_fast_polls.remove(&hub_pid);
                                            }
                                            swarm
                                                .behaviour_mut()
                                                .stream_rr
                                                .send_request(&hub_pid, StreamWireRequest::GetPeers);
                                            if let Some(next_d) = relay_fast_poll_delay(next_num) {
                                                fast_relay_wait = Some(
                                                    fast_relay_wait
                                                        .map_or(next_d, |cur| cur.min(next_d)),
                                                );
                                            }
                                        } else {
                                            let rem = fast_delay.saturating_sub(elapsed.unwrap());
                                            fast_relay_wait = Some(
                                                fast_relay_wait.map_or(rem, |cur| cur.min(rem)),
                                            );
                                        }
                                    } else {
                                        relay_fast_polls.remove(&hub_pid);
                                    }
                                }
                            } else {
                                relay_fast_polls.remove(&hub_pid);
                            }
                        }

                        for (sid, key_bytes) in dht_queries {
                            let qid = swarm
                                .behaviour_mut()
                                .kad
                                .get_providers(RecordKey::new(&key_bytes));
                            dht_query_streams.insert(qid, sid);
                        }
                        for (pid, sid, kts, sub, sh) in queries_to_send {
                            queue_get_head_dedup(
                                &mut swarm,
                                &mut peer_head_queues,
                                &mut inflight_head_batches,
                                pid,
                                sid,
                                kts,
                                sub,
                                sh,
                                false,
                            );
                        }
                        let q_wait = flush_all_ready_head_queues(
                            &mut swarm,
                            &mut peer_head_queues,
                            &mut inflight_head_batches,
                            now,
                        );
                        if let Some(qw) = q_wait {
                            next_dht_wait = Some(next_dht_wait.map_or(qw, |cur| cur.min(qw)));
                        }

                        let (chunk_missing, chunk_wait) = schedule_fair_chunk_downloads(
                            &mut swarm,
                            &store_actor,
                            &mut tracked,
                            &pre_subscriptions,
                            local_peer_id,
                            &relay_hubs,
                            &relayed_for_others_clients,
                            &relayed_active_circuits,
                            &mut kad_addrs,
                            &peer_book,
                            &known_listen_addrs,
                            allow_loopback,
                            &peer_rtt_ms,
                            &connected_since,
                            &mut dial_cooldowns,
                            &evicted_peers,
                            eff_max_peers,
                            low_power_idle,
                            now,
                        );
                        if chunk_missing {
                            has_missing_chunks_any = true;
                        }
                        if let Some(cw) = chunk_wait {
                            next_dht_wait = Some(next_dht_wait.map_or(cw, |cur| cur.min(cw)));
                        }
                    }

                    let mut blob_roots: Vec<(Hash, f64)> = tracked_blobs
                        .iter()
                        .filter(|(_, tb)| !tb.wanted_chunks.is_empty())
                        .map(|(&r, tb)| (r, tb.recent_bytes))
                        .collect();
                    blob_roots.sort_by(|a, b| {
                        a.1.partial_cmp(&b.1).unwrap_or(std::cmp::Ordering::Equal)
                    });
                    for (root, _) in blob_roots {
                        let mut trigger_dht = false;
                        if let Some(tb) = tracked_blobs.get_mut(&root) {
                            if swarm.connected_peers().next().is_some()
                                && tb.last_dht_query.is_none_or(|t| now.saturating_duration_since(t) >= Duration::from_secs(2))
                            {
                                tb.last_dht_query = Some(now);
                                trigger_dht = true;
                            }
                            dispatch_blob_batches(&mut swarm, &store_actor, root, tb, &peer_book);
                            if !tb.wanted_chunks.is_empty() {
                                has_missing_chunks_any = true;
                            }
                        }
                        if trigger_dht {
                            let qid = swarm
                                .behaviour_mut()
                                .kad
                                .get_providers(RecordKey::new(&derive_blob_dht_key(&root)));
                            dht_query_blobs.insert(qid, root);
                        }
                    }
                    tracked_blobs.retain(|_, tb| !tb.wanted_chunks.is_empty());

                    let base_delay = compute_next_maint_delay(
                        low_power_idle,
                        has_missing_chunks_any,
                        has_unsynced_connected,
                        false,
                        false,
                        swarm.connected_peers().next().is_none(),
                        net_snap.online,
                        !relay_hubs.is_empty()
                            || !pending_relay_addrs.is_empty()
                            || !peer_book.is_empty(),
                        low_power_relay_backoff_secs,
                    );
                    let mut next_delay = match fast_relay_wait {
                        Some(d) => base_delay.min(d.max(Duration::from_millis(50))),
                        None => base_delay,
                    };
                    if let Some(hqw) = head_queue_wait {
                        next_delay = next_delay.min(hqw.max(Duration::from_millis(20)));
                    }
                    if let Some(uw) = unused_socket_wait {
                        next_delay = next_delay.min(uw.max(Duration::from_millis(50)));
                    }
                    if !low_power_idle {
                        if let Some(d) = next_dht_wait {
                            next_delay = next_delay.min(d.max(Duration::from_millis(50)));
                        }
                    }
                    maint_sleep.as_mut().reset(now + next_delay);
                }
                cmd_opt = cmd_rx.recv() => {
                    let Some(cmd) = cmd_opt else { break; };
                    match cmd {
                        PeerCommand::GetStatus(reply) => {
                            let _ = reply.send((local_peer_id, format_addrs(&known_listen_addrs, local_peer_id)));
                        }
                        PeerCommand::GetRuntimeInfo(reply) => {
                            let now = tokio::time::Instant::now();
                            let (net_snap, pow_snap) = current_platform_snapshots();
                            let nat_status = match &current_nat_status {
                                autonat::NatStatus::Public(_) => "public".to_string(),
                                autonat::NatStatus::Private => "private".to_string(),
                                autonat::NatStatus::Unknown => {
                                    if known_listen_addrs.iter().any(is_global_ipv6_multiaddr) {
                                        "ipv6".to_string()
                                    } else {
                                        "unknown".to_string()
                                    }
                                }
                            };
                            let relay_role = if relay_active {
                                if relay_server_mode == RelayServerMode::Always {
                                    "dedicated".to_string()
                                } else {
                                    "volunteering".to_string()
                                }
                            } else {
                                "client".to_string()
                            };
                            let connected_peers: Vec<String> = swarm
                                .connected_peers()
                                .map(|p| p.to_string())
                                .collect();
                            let mut active_relays_for_us: Vec<ActiveRelayEntry> = relay_hubs
                                .iter()
                                .filter(|(hub_pid, _)| swarm.is_connected(hub_pid))
                                .map(|(&hub_pid, base_addr)| {
                                    let host_label = relay_peer_labels
                                        .get(&hub_pid)
                                        .cloned()
                                        .or_else(|| extract_host_label_from_multiaddr(base_addr))
                                        .unwrap_or_else(|| "Relay".to_string());
                                    let ep = connected_endpoints
                                        .get(&hub_pid)
                                        .unwrap_or(base_addr);
                                    let transport = if is_quic_multiaddr(ep) {
                                        "QUIC".to_string()
                                    } else {
                                        "TCP".to_string()
                                    };
                                    let confirmed = confirmed_relay_reservations.contains_key(&hub_pid)
                                        || active_circuit_listeners.contains_key(&hub_pid);
                                    ActiveRelayEntry {
                                        host_label,
                                        transport,
                                        confirmed,
                                        rtt_ms: peer_rtt_ms.get(&hub_pid).copied(),
                                    }
                                })
                                .collect();
                            active_relays_for_us.sort_by(|a, b| a.host_label.cmp(&b.host_label));
                            let target_relays_for_us = desired_inbound_relay_slots(
                                &net_snap,
                                &pow_snap,
                                relay_server_mode,
                            );
                            let relaying_for_others_peers = relayed_for_others_clients.len();
                            let relaying_for_others_circuits: usize =
                                relayed_active_circuits.values().copied().sum();
                            let relay_pause_reason = if relay_active {
                                None
                            } else {
                                compute_relay_pause_reason(
                                    relay_server_mode,
                                    &net_snap,
                                    &pow_snap,
                                    &current_nat_status,
                                    &known_listen_addrs,
                                )
                            };
                            let provided_count = tracked
                                .values()
                                .filter(|st| st.providing_started)
                                .count()
                                + shared_blobs.values().filter(|&&started| started).count();
                            let lan_peer_count = mdns_peers.len();
                            recent_transfers.retain(|_, (_, _, _, ts)| {
                                now.saturating_duration_since(*ts) <= RECENT_TRANSFER_WINDOW
                            });
                            let mut recent_list: Vec<RecentTransferSample> = recent_transfers
                                .iter()
                                .map(|(key, (direction, chunks, bytes, ts))| {
                                    let target_id = key
                                        .split_once(':')
                                        .map(|(_, rest)| rest.to_string())
                                        .unwrap_or_else(|| key.clone());
                                    RecentTransferSample {
                                        target_id,
                                        direction: direction.clone(),
                                        chunks: *chunks,
                                        bytes: *bytes,
                                        age_ms: now.saturating_duration_since(*ts).as_millis() as u64,
                                    }
                                })
                                .collect();
                            recent_list.sort_by_key(|s| s.age_ms);
                            let _ = reply.send(PeerRuntimeInfo {
                                peer_id: local_peer_id.to_string(),
                                listen_addrs: format_addrs(&known_listen_addrs, local_peer_id),
                                external_addrs: format_addrs(&confirmed_external_addrs, local_peer_id),
                                connected_peers,
                                nat_status,
                                relay_role,
                                known_peer_count: peer_book.len(),
                                active_relays_for_us,
                                target_relays_for_us,
                                relaying_for_others_peers,
                                relaying_for_others_circuits,
                                relay_pause_reason,
                                provided_count,
                                lan_peer_count,
                                recent_transfers: recent_list,
                            });
                        }
                        PeerCommand::GetPeers(reply) => {
                            let peers: Vec<String> = swarm
                                .connected_peers()
                                .map(|p| p.to_string())
                                .collect();
                            let _ = reply.send(peers);
                        }
                        PeerCommand::RefreshNetwork(reply) => {
                            // Drop old base & circuit listeners and stale non-loopback connections so libp2p
                            // re-enumerates OS interfaces cleanly on Wi-Fi <-> cellular transitions.
                            for lid in active_base_listeners.drain(..) {
                                let _ = swarm.remove_listener(lid);
                            }
                            for (_, lid) in active_circuit_listeners.drain() {
                                let _ = swarm.remove_listener(lid);
                            }
                            confirmed_relay_reservations.clear();
                            peer_rtt_ms.clear();
                            relayed_active_circuits.clear();
                            relayed_for_others_clients.clear();
                            known_listen_addrs.clear();
                            let stale_peers: Vec<PeerId> = swarm
                                .connected_peers()
                                .copied()
                                .filter(|pid| {
                                    connected_endpoints
                                        .get(pid)
                                        .is_none_or(|ep| !is_loopback_multiaddr(ep))
                                })
                                .collect();
                            let stale_set: HashSet<PeerId> = stale_peers.iter().copied().collect();
                            for pid in stale_peers {
                                let _ = swarm.disconnect_peer_id(pid);
                            }
                            if !listen_explicit
                                && !ephemeral
                                && cfg!(any(target_os = "android", target_os = "ios"))
                            {
                                base_listen_addrs = resolve_active_route_listen_addrs();
                            }
                            for addr in &base_listen_addrs {
                                if let Ok(lid) = swarm.listen_on(addr.clone()) {
                                    active_base_listeners.push(lid);
                                }
                            }
                            // Force immediate policy, relay, circuit, DHT, and stream head recovery
                            kad_bootstrapped = false;
                            last_relay_announce = None;
                            last_relay_discovery = None;
                            relay_discovery_backoff_secs = 15;
                            last_policy_eval = None;
                            low_power_relay_backoff_secs = 2;
                            last_low_power_relay_dial = None;
                            last_anti_entropy_sweep = None;
                            pending_relay_cooldowns.clear();
                            dial_cooldowns.clear();
                            push_dial_cooldowns.clear();
                            evicted_peers.clear();
                            last_peer_full_sync.clear();
                            for st in tracked.values_mut() {
                                st.providing_started = false;
                                st.reset_recovery_backoff();
                                st.synced_peers.retain(|p| !stale_set.contains(p));
                                st.subscribed_upstreams.retain(|p, _| !stale_set.contains(p));
                            }
                            for started in shared_blobs.values_mut() {
                                *started = false;
                            }
                            for e in peer_book.values_mut() {
                                e.last_dial_attempt = None;
                                e.fail_count = 0;
                            }
                            let (net_snap, _) = current_platform_snapshots();
                            if net_snap.online {
                                let now = tokio::time::Instant::now();
                                let now_ms = now_unix_ms();
                                for (&hub_pid, base_addr) in &relay_hubs {
                                    let known = peer_book
                                        .get(&hub_pid)
                                        .map(|e| e.addrs.as_slice())
                                        .unwrap_or(&[]);
                                    let dial_addrs = build_dial_addrs_for_peer(
                                        hub_pid,
                                        known,
                                        Some(base_addr),
                                        &known_listen_addrs,
                                        allow_loopback,
                                    );
                                    dial_cooldowns.insert(hub_pid, now);
                                    let _ = dial_peer_ipv6_first(
                                        &mut swarm,
                                        hub_pid,
                                        dial_addrs,
                                        true,
                                    );
                                }
                                for pending in &pending_relay_addrs {
                                    pending_relay_cooldowns.insert(pending.clone(), (1, now));
                                    let _ = swarm.dial(pending.clone());
                                }
                                let mut book_cands: Vec<(
                                    PeerId,
                                    bool,
                                    f64,
                                    tokio::time::Instant,
                                    Vec<Multiaddr>,
                                )> = peer_book
                                    .iter()
                                    .filter_map(|(&pid, entry)| {
                                        if pid == local_peer_id || relay_hubs.contains_key(&pid) {
                                            return None;
                                        }
                                        let sc = entry.current_score(now_ms);
                                        if sc <= NEG_SCORE_RECONNECT_BLOCK_THRESHOLD {
                                            return None;
                                        }
                                        let dial_addrs = build_dial_addrs_for_peer(
                                            pid,
                                            &entry.addrs,
                                            None,
                                            &known_listen_addrs,
                                            allow_loopback,
                                        );
                                        if dial_addrs.is_empty() {
                                            None
                                        } else {
                                            let has_direct_v6 = entry.addrs.iter().any(|a| {
                                                !is_circuit_multiaddr(a)
                                                    && is_global_ipv6_multiaddr(a)
                                            });
                                            Some((pid, has_direct_v6, sc, entry.last_seen, dial_addrs))
                                        }
                                    })
                                    .collect();
                                book_cands.sort_by(|a, b| {
                                    b.1.cmp(&a.1)
                                        .then_with(|| {
                                            b.2.partial_cmp(&a.2)
                                                .unwrap_or(std::cmp::Ordering::Equal)
                                        })
                                        .then_with(|| b.3.cmp(&a.3))
                                });
                                for (pid, _, _, _, dial_addrs) in book_cands.into_iter().take(4) {
                                    if let Some(e) = peer_book.get_mut(&pid) {
                                        e.last_dial_attempt = Some(now);
                                    }
                                    dial_cooldowns.insert(pid, now);
                                    let _ = dial_peer_ipv6_first(
                                        &mut swarm,
                                        pid,
                                        dial_addrs,
                                        true,
                                    );
                                }
                            }
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::ZERO);
                            let _ = reply.send(Ok(()));
                        }
                        PeerCommand::UpdatePowerPolicy { app_foreground: fg } => {
                            let became_fg = fg && !app_foreground;
                            app_foreground = fg;
                            if fg {
                                evicted_peers.clear();
                                low_power_relay_backoff_secs = 2;
                                last_low_power_relay_dial = None;
                                pending_relay_cooldowns.clear();
                                dial_cooldowns.clear();
                            }
                            if became_fg {
                                last_peer_full_sync.clear();
                                last_anti_entropy_sweep = None;
                                for e in peer_book.values_mut() {
                                    e.last_dial_attempt = None;
                                }
                                for st in tracked.values_mut() {
                                    if st.want_sync {
                                        st.reset_recovery_backoff();
                                        st.synced_peers.clear();
                                    }
                                }
                            }
                            last_policy_eval = None;
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::ZERO);
                        }
                        PeerCommand::Connect { addr, reply } => {
                            if is_loopback_multiaddr(&addr) {
                                allow_loopback = true;
                            }
                            if let Some((pid, base_addr)) = extract_peer_id_from_multiaddr(&addr) {
                                explicit_connect_peers.insert(pid);
                                dial_cooldowns.insert(pid, tokio::time::Instant::now());
                                if !base_addr.is_empty() {
                                    add_kad_peer_addr_bounded(
                                        &mut swarm,
                                        &mut kad_addrs,
                                        pid,
                                        base_addr,
                                        allow_loopback,
                                    );
                                }
                            }
                            let res = swarm.dial(addr).map_err(|e| e.to_string());
                            let _ = reply.send(res);
                        }
                        PeerCommand::ListenRelay { addr, label_hint, reply } => {
                            if is_loopback_multiaddr(&addr) {
                                allow_loopback = true;
                            }
                            if let Some((pid, base_addr)) = extract_peer_id_from_multiaddr(&addr) {
                                manually_removed_relays.remove(&pid);
                                explicit_relay_hubs.insert(pid);
                                if !base_addr.is_empty() {
                                    add_kad_peer_addr_bounded(
                                        &mut swarm,
                                        &mut kad_addrs,
                                        pid,
                                        base_addr.clone(),
                                        allow_loopback,
                                    );
                                    relay_hubs.insert(pid, base_addr);
                                    if let Some(lbl) = label_hint {
                                        relay_peer_labels.insert(pid, lbl);
                                    }
                                    if swarm.is_connected(&pid) {
                                        demote_duplicate_volunteer_relays(
                                            &mut swarm,
                                            &mut relay_hubs,
                                            &explicit_relay_hubs,
                                            &mut relay_peer_labels,
                                            &mut confirmed_relay_reservations,
                                            &mut active_circuit_listeners,
                                            &connected_endpoints,
                                            &peer_book,
                                            allow_loopback,
                                        );
                                    }
                                }
                                let res = swarm.dial(addr.clone()).map_err(|e| e.to_string());
                                if !active_circuit_listeners.contains_key(&pid) {
                                    let circuit = addr.with(Protocol::P2pCircuit);
                                    if let Ok(lid) = swarm.listen_on(circuit) {
                                        active_circuit_listeners.insert(pid, lid);
                                    }
                                }
                                let _ = reply.send(res);
                            } else if let Some((&hub_pid, base)) = relay_hubs
                                .iter()
                                .find(|(hub_pid, base)| **base == addr && swarm.is_connected(hub_pid))
                            {
                                let base = base.clone();
                                explicit_relay_hubs.insert(hub_pid);
                                if let Some(lbl) = label_hint {
                                    relay_peer_labels.insert(hub_pid, lbl);
                                }
                                if !active_circuit_listeners.contains_key(&hub_pid) {
                                    let mut circuit = base;
                                    if !matches!(circuit.iter().last(), Some(Protocol::P2p(_))) {
                                        circuit.push(Protocol::P2p(hub_pid));
                                    }
                                    circuit.push(Protocol::P2pCircuit);
                                    if let Ok(lid) = swarm.listen_on(circuit) {
                                        active_circuit_listeners.insert(hub_pid, lid);
                                    }
                                }
                                demote_duplicate_volunteer_relays(
                                    &mut swarm,
                                    &mut relay_hubs,
                                    &explicit_relay_hubs,
                                    &mut relay_peer_labels,
                                    &mut confirmed_relay_reservations,
                                    &mut active_circuit_listeners,
                                    &connected_endpoints,
                                    &peer_book,
                                    allow_loopback,
                                );
                                let _ = reply.send(Ok(()));
                            } else {
                                pending_relay_addrs.insert(addr.clone());
                                if let Some(lbl) = label_hint {
                                    pending_relay_labels.insert(addr.clone(), lbl);
                                }
                                pending_relay_cooldowns.remove(&addr);
                                let res = swarm.dial(addr).map_err(|e| e.to_string());
                                let _ = reply.send(res);
                            }
                        }
                        PeerCommand::RemoveRelay { raw_addr, resolved_addr, reply } => {
                            let raw_host = raw_addr
                                .parse::<Multiaddr>()
                                .ok()
                                .and_then(|ma| extract_host_label_from_multiaddr(&ma));
                            let raw_pid = raw_addr
                                .parse::<Multiaddr>()
                                .ok()
                                .and_then(|ma| extract_peer_id_from_multiaddr(&ma).map(|(p, _)| p));
                            let resolved_base = resolved_addr.as_ref().map(|ma| {
                                let mut clean = ma.clone();
                                if matches!(clean.iter().last(), Some(Protocol::P2p(_))) {
                                    clean.pop();
                                }
                                clean
                            });
                            pending_relay_addrs.retain(|a| {
                                let matches_resolved = resolved_base.as_ref().is_some_and(|rb| a == rb);
                                let matches_host = raw_host
                                    .as_deref()
                                    .is_some_and(|h| pending_relay_labels.get(a).map(String::as_str) == Some(h));
                                !(matches_resolved || matches_host)
                            });
                            pending_relay_labels.retain(|a, lbl| {
                                let drop_it = resolved_base.as_ref().is_some_and(|rb| a == rb)
                                    || raw_host.as_deref().is_some_and(|h| lbl == h);
                                !drop_it
                            });
                            pending_relay_cooldowns.retain(|a, _| {
                                !resolved_base.as_ref().is_some_and(|rb| a == rb)
                            });
                            let hubs_to_drop: Vec<PeerId> = relay_hubs
                                .iter()
                                .filter_map(|(&pid, base)| {
                                    let match_pid = raw_pid == Some(pid);
                                    let match_base = resolved_base.as_ref().is_some_and(|rb| base == rb);
                                    let match_lbl = raw_host
                                        .as_deref()
                                        .is_some_and(|h| relay_peer_labels.get(&pid).map(String::as_str) == Some(h));
                                    if match_pid || match_base || match_lbl {
                                        Some(pid)
                                    } else {
                                        None
                                    }
                                })
                                .collect();
                            for pid in hubs_to_drop {
                                manually_removed_relays.insert(pid);
                                explicit_relay_hubs.remove(&pid);
                                relay_hubs.remove(&pid);
                                relay_peer_labels.remove(&pid);
                                confirmed_relay_reservations.remove(&pid);
                                if let Some(lid) = active_circuit_listeners.remove(&pid) {
                                    let _ = swarm.remove_listener(lid);
                                }
                                if !relayed_for_others_clients.contains_key(&pid) {
                                    let _ = swarm.disconnect_peer_id(pid);
                                }
                            }
                            let _ = reply.send(Ok(()));
                        }
                        PeerCommand::PutRecord { key, value, reply } => {
                            kv_records.insert(key.clone(), value.clone());
                            let rec = kad::Record::new(key.clone(), value.clone());
                            let _ = swarm.behaviour_mut().kad.put_record(rec, kad::Quorum::One);
                            let connected: Vec<PeerId> = swarm.connected_peers().copied().collect();
                            for pid in connected {
                                swarm.behaviour_mut().stream_rr.send_request(
                                    &pid,
                                    StreamWireRequest::PutRecord {
                                        key: key.clone(),
                                        value: value.clone(),
                                    },
                                );
                            }
                            let _ = reply.send(());
                        }
                        PeerCommand::GetRecord { key, reply } => {
                            let connected: Vec<PeerId> = swarm.connected_peers().copied().collect();
                            let local_val = kv_records.get(&key).cloned();
                            if connected.is_empty() {
                                let _ = reply.send(local_val);
                            } else {
                                let mut pending_reqs = HashSet::with_capacity(connected.len());
                                for pid in connected {
                                    let rid = swarm.behaviour_mut().stream_rr.send_request(
                                        &pid,
                                        StreamWireRequest::GetRecord { key: key.clone() },
                                    );
                                    pending_reqs.insert(rid);
                                }
                                pending_get_records.entry(key).or_default().push(PendingKvGet {
                                    reply,
                                    pending_reqs,
                                    fallback: local_val,
                                });
                            }
                        }
                        PeerCommand::ShareStream { stream_id, provide_dht, reply } => {
                            let now = tokio::time::Instant::now();
                            let (local_tree_size, stream_root_id, has_missing, local_head, is_writer) = {
                                let g = db::lock_shared_store(&store_actor);
                                let info_opt = g.stream_info(&stream_id).ok();
                                let ts = info_opt.as_ref().map(|i| i.tree_size).unwrap_or(0);
                                let rid = info_opt.and_then(|i| i.root_id);
                                let miss = !g.missing_chunk_indices(&stream_id).unwrap_or_default().is_empty();
                                let lh = g.latest_head(&stream_id).ok().flatten();
                                let iw = store_has_write_key(&g, &stream_id);
                                (ts, rid, miss, lh, iw)
                            };
                            let has_peers = swarm.connected_peers().next().is_some();
                            let (net_s, pow_s) = current_platform_snapshots();
                            let base_f_cap = fanout_cap_override.unwrap_or_else(|| {
                                compute_downstream_fanout_cap(
                                    &net_s,
                                    &pow_s,
                                    relay_server_mode,
                                    relay_active,
                                    app_foreground,
                                )
                            });
                            {
                                let st = tracked.entry(stream_id.clone()).or_default();
                                st.root_id = st.root_id.or(stream_root_id);
                                st.shared = true;
                                st.provide_dht = provide_dht;
                                st.has_local_head = local_tree_size > 0;
                                st.has_missing_chunks = has_missing;
                                st.is_local_writer |= is_writer;
                                let eff_f_cap = if st.is_local_writer {
                                    fanout_cap_override.unwrap_or_else(|| base_f_cap.max(4))
                                } else {
                                    base_f_cap
                                };
                                promote_pre_subscriptions(
                                    &swarm,
                                    &mut pre_subscriptions,
                                    &stream_id,
                                    st,
                                    eff_f_cap,
                                    now,
                                );
                                if provide_dht
                                    && has_peers
                                    && st.has_local_head
                                    && !st.has_missing_chunks
                                    && !st.providing_started
                                {
                                    let dht_key = RecordKey::new(&derive_dht_key(&stream_id));
                                    if swarm.behaviour_mut().kad.start_providing(dht_key).is_ok() {
                                        st.providing_started = true;
                                    }
                                }
                                if let Some(ref head) = local_head {
                                    dispatch_or_queue_head_push(
                                        &mut swarm,
                                        &store_actor,
                                        st,
                                        &stream_id,
                                        head,
                                        None,
                                        eff_f_cap > 0,
                                        local_peer_id,
                                        &relay_hubs,
                                        &mut kad_addrs,
                                        &peer_book,
                                        &known_listen_addrs,
                                        allow_loopback,
                                        &mut pending_head_pushes,
                                        &mut inflight_head_pushes,
                                        &mut push_dial_cooldowns,
                                    );
                                }
                            }
                            let _ = reply.send(Ok(()));
                        }
                        PeerCommand::WatchStream { stream_id, share, reply } => {
                            let (local_tree_size, stream_root_id, has_missing, is_writer, root_provider_peers) = {
                                let g = db::lock_shared_store(&store_actor);
                                let info_opt = g.stream_info(&stream_id).ok();
                                let ts = info_opt.as_ref().map(|i| i.tree_size).unwrap_or(0);
                                let rid = info_opt.and_then(|i| i.root_id);
                                let miss = !g.missing_chunk_indices(&stream_id).unwrap_or_default().is_empty();
                                let iw = store_has_write_key(&g, &stream_id);
                                let mut rpeers = Vec::new();
                                if let Some(rb) = rid {
                                    for (other_sid, other_st) in tracked.iter() {
                                        if other_sid == &stream_id {
                                            continue;
                                        }
                                        let same_root = other_st.root_id == Some(rb)
                                            || g.stream_info(other_sid)
                                                .is_ok_and(|oi| oi.root_id == Some(rb));
                                        if same_root {
                                            for &pid in other_st.subscribed_upstreams.keys() {
                                                if pid != local_peer_id && !rpeers.contains(&pid) {
                                                    rpeers.push(pid);
                                                }
                                            }
                                            for &pid in &other_st.known_swarm_peers {
                                                if pid != local_peer_id && !rpeers.contains(&pid) {
                                                    rpeers.push(pid);
                                                }
                                            }
                                        }
                                    }
                                }
                                (ts, rid, miss, iw, rpeers)
                            };
                            let connected: Vec<PeerId> = swarm.connected_peers().copied().collect();
                            let dht_key = RecordKey::new(&derive_dht_key(&stream_id));
                            let now = tokio::time::Instant::now();
                            let (net_s, pow_s) = current_platform_snapshots();
                            let base_f_cap = fanout_cap_override.unwrap_or_else(|| {
                                compute_downstream_fanout_cap(
                                    &net_s,
                                    &pow_s,
                                    relay_server_mode,
                                    relay_active,
                                    app_foreground,
                                )
                            });
                            let st = tracked.entry(stream_id.clone()).or_default();
                            st.root_id = st.root_id.or(stream_root_id);
                            for &rpid in &root_provider_peers {
                                st.record_swarm_peer(local_peer_id, rpid);
                            }
                            if !root_provider_peers.is_empty()
                                && !root_provider_peers.iter().any(|p| connected.contains(p))
                            {
                                for &rpid in root_provider_peers.iter().take(2) {
                                    dial_peer_with_relays(
                                        &mut swarm,
                                        rpid,
                                        &relay_hubs,
                                        &mut kad_addrs,
                                        &peer_book,
                                        &known_listen_addrs,
                                        allow_loopback,
                                    );
                                }
                            }
                            st.want_sync = true;
                            st.has_local_head = local_tree_size > 0;
                            st.has_missing_chunks = has_missing;
                            st.is_local_writer |= is_writer;
                            if local_tree_size == 0 && !st.is_local_writer {
                                st.providing_started = false;
                            }
                            st.synced_peers.clear();
                            st.head_fail_backoff.clear();
                            st.watch_started_at = Some(now);
                            st.dht_backoff_step = 0;
                            st.last_dht_query = None;
                            st.chunk_retry_backoff.clear();
                            if share {
                                st.shared = true;
                                st.provide_dht = true;
                            }
                            let eff_f_cap = if st.is_local_writer {
                                fanout_cap_override.unwrap_or_else(|| base_f_cap.max(4))
                            } else {
                                base_f_cap
                            };
                            if st.is_local_writer || !st.subscribed_upstreams.is_empty() {
                                promote_pre_subscriptions(
                                    &swarm,
                                    &mut pre_subscriptions,
                                    &stream_id,
                                    st,
                                    eff_f_cap,
                                    now,
                                );
                            }
                            if !connected.is_empty()
                                && st.provide_dht
                                && st.has_local_head
                                && !st.has_missing_chunks
                                && !st.providing_started
                                && swarm.behaviour_mut().kad.start_providing(dht_key).is_ok()
                            {
                                st.providing_started = true;
                            }

                            let has_direct_source = st
                                .subscribed_upstreams
                                .values()
                                .any(|u| u.is_source && !(u.samples > 0 && u.ema_lag_ms >= 800.0));
                            let want_sub =
                                st.subscribed_upstreams.len() < TARGET_PUSH_UPSTREAMS || !has_direct_source;
                            let share_flag = st.shared;
                            for pid in connected {
                                let sub_for_pid =
                                    want_sub || st.subscribed_upstreams.contains_key(&pid);
                                queue_get_head_dedup(
                                    &mut swarm,
                                    &mut peer_head_queues,
                                    &mut inflight_head_batches,
                                    pid,
                                    stream_id.clone(),
                                    local_tree_size,
                                    sub_for_pid,
                                    share_flag,
                                    true,
                                );
                            }
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::from_millis(150));
                            let _ = reply.send(Ok(()));
                        }
                        PeerCommand::UnwatchStream { stream_id, reply } => {
                            explorer_probe_peers.remove(&stream_id);
                            for q in peer_head_queues.values_mut() {
                                if q.pending_map.remove(&stream_id).is_some() {
                                    q.pending_order.retain(|s| s != &stream_id);
                                }
                            }
                            let mut unsub_peers = Vec::new();
                            let remove_entry = if let Some(st) = tracked.get_mut(&stream_id) {
                                st.want_sync = false;
                                st.synced_peers.clear();
                                if !st.is_local_writer {
                                    st.shared = false;
                                    st.provide_dht = false;
                                }
                                unsub_peers.extend(st.subscribed_upstreams.drain().map(|(p, _)| p));
                                !st.shared
                                    && st.subscribers.is_empty()
                                    && st.inflight_chunks.is_empty()
                            } else {
                                false
                            };
                            for pid in unsub_peers {
                                if swarm.is_connected(&pid) {
                                    swarm.behaviour_mut().stream_rr.send_request(
                                        &pid,
                                        StreamWireRequest::Unsubscribe {
                                            stream_ids: vec![stream_id.clone()],
                                        },
                                    );
                                }
                            }
                            if remove_entry {
                                tracked.remove(&stream_id);
                            }
                            let _ = reply.send(());
                        }
                        PeerCommand::NotifyLocalHead { stream_id, head } => {
                            let now = tokio::time::Instant::now();
                            let has_peers = swarm.connected_peers().next().is_some();
                            let (is_writer, is_root_stream, root_related_peers) = {
                                let g = db::lock_shared_store(&store_actor);
                                let mut is_root = false;
                                    let mut related = Vec::new();
                                    if let Ok(info) = g.stream_info(&stream_id) {
                                        if info.kind == "root" {
                                            is_root = true;
                                            let root_bytes = info
                                                .root_id
                                                .or_else(|| db::decode_stream_id_32(&stream_id));
                                            if let Some(rb) = root_bytes {
                                                for (other_sid, other_st) in tracked.iter() {
                                                    if other_sid == &stream_id {
                                                        continue;
                                                    }
                                                    let same_root = g
                                                        .stream_info(other_sid)
                                                        .is_ok_and(|oi| oi.root_id == Some(rb));
                                                    if same_root {
                                                        for (&pid, sub) in &other_st.subscribers {
                                                            if pid != local_peer_id {
                                                                related.push((
                                                                    pid,
                                                                    sub.disconnected_at,
                                                                ));
                                                            }
                                                        }
                                                        for &pid in
                                                            other_st.subscribed_upstreams.keys()
                                                        {
                                                            if pid != local_peer_id {
                                                                related.push((pid, None));
                                                            }
                                                        }
                                                        for &pid in &other_st.synced_peers {
                                                            if pid != local_peer_id {
                                                                related.push((pid, None));
                                                            }
                                                        }
                                                    }
                                                }
                                            }
                                        }
                                    }
                                    (store_has_write_key(&g, &stream_id) || is_root, is_root, related)
                            };
                            let (net_s, pow_s) = current_platform_snapshots();
                            let base_f_cap = fanout_cap_override.unwrap_or_else(|| {
                                compute_downstream_fanout_cap(
                                    &net_s,
                                    &pow_s,
                                    relay_server_mode,
                                    relay_active,
                                    app_foreground,
                                )
                            });
                            let st = tracked.entry(stream_id.clone()).or_default();
                            st.has_local_head = true;
                            st.is_local_writer |= is_writer;
                            if is_root_stream {
                                st.shared = true;
                                for (pid, disc_opt) in root_related_peers {
                                    let is_conn = swarm.is_connected(&pid);
                                    st.subscribers.entry(pid).or_insert_with(|| SubscriberEntry {
                                        subscribed_at: now,
                                        disconnected_at: if is_conn {
                                            None
                                        } else {
                                            disc_opt.or(Some(now))
                                        },
                                        known_tree_size: 0,
                                        shares_stream: false,
                                    });
                                }
                            }
                            let eff_f_cap = if st.is_local_writer {
                                fanout_cap_override.unwrap_or_else(|| base_f_cap.max(4))
                            } else {
                                base_f_cap
                            };
                            promote_pre_subscriptions(
                                &swarm,
                                &mut pre_subscriptions,
                                &stream_id,
                                st,
                                eff_f_cap,
                                now,
                            );
                            if has_peers
                                && st.provide_dht
                                && !st.has_missing_chunks
                                && !st.providing_started
                            {
                                let dht_key = RecordKey::new(&derive_dht_key(&stream_id));
                                if swarm.behaviour_mut().kad.start_providing(dht_key).is_ok() {
                                    st.providing_started = true;
                                }
                            }
                            dispatch_or_queue_head_push(
                                &mut swarm,
                                &store_actor,
                                st,
                                &stream_id,
                                &head,
                                None,
                                eff_f_cap > 0,
                                local_peer_id,
                                &relay_hubs,
                                &mut kad_addrs,
                                &peer_book,
                                &known_listen_addrs,
                                allow_loopback,
                                &mut pending_head_pushes,
                                &mut inflight_head_pushes,
                                &mut push_dial_cooldowns,
                            );
                        }
                        PeerCommand::PushHeadToPeer { target_peer, stream_id } => {
                            if target_peer != local_peer_id {
                                let now = tokio::time::Instant::now();
                                let local_head = db::lock_shared_store(&store_actor)
                                    .latest_head(&stream_id)
                                    .ok()
                                    .flatten();
                                if let Some(head) = local_head {
                                    let st = tracked.entry(stream_id.clone()).or_default();
                                    st.has_local_head = true;
                                    st.shared = true;
                                    st.is_local_writer = true;
                                    let is_conn = swarm.is_connected(&target_peer);
                                    let prev_kts = st
                                        .subscribers
                                        .get(&target_peer)
                                        .map(|s| s.known_tree_size)
                                        .unwrap_or(0);
                                    st.subscribers.insert(
                                        target_peer,
                                        SubscriberEntry {
                                            subscribed_at: now,
                                            disconnected_at: if is_conn { None } else { Some(now) },
                                            known_tree_size: prev_kts,
                                            shares_stream: true,
                                        },
                                    );
                                    if is_conn {
                                        let cproof = if prev_kts > 0 && head.tree_size > prev_kts {
                                            db::lock_shared_store(&store_actor)
                                                .consistency_proof(&stream_id, prev_kts, head.tree_size)
                                                .ok()
                                        } else {
                                            None
                                        };
                                        let from_ts = if cproof.is_some() { prev_kts } else { 0 };
                                        let preimages = {
                                            let g = db::lock_shared_store(&store_actor);
                                            db::collect_head_preimages(&g, &head.signature)
                                        };
                                        let req_id = swarm.behaviour_mut().stream_rr.send_request(
                                            &target_peer,
                                            StreamWireRequest::PushHead {
                                                stream_id: stream_id.clone(),
                                                head: head.clone(),
                                                from_tree_size: from_ts,
                                                consistency_proof: cproof,
                                                peers_sample: Vec::new(),
                                                is_source: true,
                                                preimages,
                                            },
                                        );
                                        inflight_head_pushes
                                            .insert(req_id, (target_peer, stream_id, head));
                                    } else {
                                        pending_head_pushes
                                            .entry(target_peer)
                                            .or_default()
                                            .insert(stream_id, head);
                                        dial_peer_with_relays(
                                            &mut swarm,
                                            target_peer,
                                            &relay_hubs,
                                            &mut kad_addrs,
                                            &peer_book,
                                            &known_listen_addrs,
                                            allow_loopback,
                                        );
                                    }
                                }
                            }
                        }
                        PeerCommand::QueryRemoteHeads { stream_id } => {
                            let connected: Vec<PeerId> = swarm.connected_peers().copied().collect();
                            let dht_key = RecordKey::new(&derive_dht_key(&stream_id));
                            let st = tracked.entry(stream_id.clone()).or_default();
                            st.dht_backoff_step = 0;
                            st.synced_peers.clear();
                            st.head_fail_backoff.clear();
                            if !connected.is_empty() {
                                st.last_dht_query = Some(tokio::time::Instant::now());
                                let qid = swarm.behaviour_mut().kad.get_providers(dht_key);
                                dht_query_streams.insert(qid, stream_id.clone());
                            }
                            let local_tree_size = db::lock_shared_store(&store_actor)
                                .stream_info(&stream_id)
                                .map(|i| i.tree_size)
                                .unwrap_or(0);
                            let want_sub = st.subscribed_upstreams.len() < TARGET_PUSH_UPSTREAMS;
                            let share_flag = st.shared;
                            for pid in connected {
                                let sub_for_pid =
                                    want_sub || st.subscribed_upstreams.contains_key(&pid);
                                queue_get_head_dedup(
                                    &mut swarm,
                                    &mut peer_head_queues,
                                    &mut inflight_head_batches,
                                    pid,
                                    stream_id.clone(),
                                    local_tree_size,
                                    sub_for_pid,
                                    share_flag,
                                    true,
                                );
                            }
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::from_millis(500));
                        }
                        PeerCommand::ShareBlob { merkle_root, reply } => {
                            let started = swarm
                                .behaviour_mut()
                                .kad
                                .start_providing(RecordKey::new(&derive_blob_dht_key(&merkle_root)))
                                .is_ok();
                            shared_blobs.insert(merkle_root, started);
                            let _ = reply.send(Ok(()));
                        }
                        PeerCommand::FetchBlobChunks {
                            merkle_root,
                            chunk_indices,
                            watch_tx,
                        } => {
                            let connected_nonempty = swarm.connected_peers().next().is_some();
                            let tb = tracked_blobs.entry(merkle_root).or_default();
                            let all_connected_queried = connected_nonempty
                                && swarm
                                    .connected_peers()
                                    .all(|pid| tb.queried_empty_peers.contains(pid));
                            if all_connected_queried {
                                tb.queried_empty_peers.clear();
                            }
                            for idx in chunk_indices {
                                if !tb.wanted_chunks.contains(&idx) {
                                    tb.wanted_chunks.push(idx);
                                }
                            }
                            tb.waiters.push(watch_tx);
                            tb.waiters.retain(|w| !w.is_closed());
                            let trigger_dht = connected_nonempty
                                && tb.last_dht_query.is_none_or(|t| {
                                    tokio::time::Instant::now().saturating_duration_since(t) >= Duration::from_secs(2)
                                });
                            if trigger_dht {
                                tb.last_dht_query = Some(tokio::time::Instant::now());
                            }
                            dispatch_blob_batches(&mut swarm, &store_actor, merkle_root, tb, &peer_book);
                            if trigger_dht {
                                let qid = swarm
                                    .behaviour_mut()
                                    .kad
                                    .get_providers(RecordKey::new(&derive_blob_dht_key(&merkle_root)));
                                dht_query_blobs.insert(qid, merkle_root);
                            }
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::from_millis(300));
                        }
                        #[cfg(test)]
                        PeerCommand::SetTestMeshLimits {
                            fanout_cap,
                            max_peers,
                            unused_grace,
                            trigger_explorer_churn,
                            age_live_subscribers_by,
                            age_offline_subscribers_by,
                            reply,
                        } => {
                            let now = tokio::time::Instant::now();
                            if fanout_cap.is_some() {
                                fanout_cap_override = fanout_cap;
                            }
                            if max_peers.is_some() {
                                max_peers_override = max_peers;
                            }
                            if unused_grace.is_some() {
                                unused_grace_override = unused_grace;
                            }
                            if let Some(age) = age_live_subscribers_by {
                                for st in tracked.values_mut() {
                                    for sub in st.subscribers.values_mut() {
                                        if sub.disconnected_at.is_none() {
                                            if let Some(back) = now.checked_sub(age) {
                                                sub.subscribed_at = back;
                                            }
                                        }
                                    }
                                }
                            }
                            if let Some(age) = age_offline_subscribers_by {
                                for st in tracked.values_mut() {
                                    for sub in st.subscribers.values_mut() {
                                        if let Some(disc) = sub.disconnected_at {
                                            if let Some(back) = disc.checked_sub(age) {
                                                sub.disconnected_at = Some(back);
                                            }
                                        }
                                    }
                                }
                            }
                            if trigger_explorer_churn {
                                for st in tracked.values_mut() {
                                    st.last_explorer_probe = None;
                                    st.rejected_subscribe_peers.clear();
                                }
                            }
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::ZERO);
                            let _ = reply.send(());
                        }
                        #[cfg(test)]
                        PeerCommand::DebugInspectStream { stream_id, reply } => {
                            let now = tokio::time::Instant::now();
                            let snap = if let Some(st) = tracked.get_mut(&stream_id) {
                                st.retain_active_subscribers(now);
                                let rb = st.decayed_recent_bytes(now);
                                TestStreamSnapshot {
                                    live_subscribers: st
                                        .subscribers
                                        .iter()
                                        .filter(|(_, s)| s.disconnected_at.is_none())
                                        .map(|(&p, _)| p)
                                        .collect(),
                                    offline_subscribers: st
                                        .subscribers
                                        .iter()
                                        .filter(|(_, s)| s.disconnected_at.is_some())
                                        .map(|(&p, _)| p)
                                        .collect(),
                                    subscribed_upstreams: st
                                        .subscribed_upstreams
                                        .iter()
                                        .map(|(&p, u)| (p, u.ema_lag_ms, u.samples))
                                        .collect(),
                                    known_swarm_peers: st.known_swarm_peers.iter().copied().collect(),
                                    recent_bytes: rb,
                                }
                            } else {
                                TestStreamSnapshot::default()
                            };
                            let _ = reply.send(snap);
                        }
                        PeerCommand::Stop(reply) => {
                            if !ephemeral && peer_book_dirty && !peer_book.is_empty() {
                                save_persisted_peer_book(&db_path_actor, &peer_book);
                            }
                            let _ = reply.send(());
                            break;
                        }
                    }
                }
                event = swarm.select_next_some() => {
                    match event {
                        SwarmEvent::NewListenAddr { address, .. } => {
                            if relay_active
                                && is_routable_multiaddr(&address, allow_loopback)
                                && (relay_server_mode == RelayServerMode::Always
                                    || is_global_ipv6_multiaddr(&address))
                            {
                                swarm.add_external_address(address.clone());
                            }
                            if !known_listen_addrs.contains(&address) {
                                known_listen_addrs.push(address);
                                known_listen_addrs.sort_by_key(addr_priority_tier);
                            }
                            if known_listen_addrs.len() >= expected_listeners.max(1) {
                                if let Some(tx) = ready_tx_opt.take() {
                                    let _ = tx.send(format_addrs(&known_listen_addrs, local_peer_id));
                                }
                            }
                        }
                        SwarmEvent::ExpiredListenAddr { address, .. } => {
                            known_listen_addrs.retain(|a| a != &address);
                        }
                        SwarmEvent::ListenerClosed { listener_id, .. } => {
                            active_base_listeners.retain(|lid| *lid != listener_id);
                            active_circuit_listeners.retain(|_, lid| *lid != listener_id);
                        }
                        SwarmEvent::ExternalAddrConfirmed { address } => {
                            if !confirmed_external_addrs.contains(&address) {
                                confirmed_external_addrs.push(address);
                            }
                        }
                        SwarmEvent::ExternalAddrExpired { address } => {
                            confirmed_external_addrs.retain(|a| a != &address);
                        }
                        SwarmEvent::OutgoingConnectionError { peer_id: Some(pid), error, .. } => {
                            if !matches!(error, DialError::DialPeerConditionFalse(_))
                                && !swarm.is_connected(&pid)
                            {
                                let wrong_peer_id = matches!(error, DialError::WrongPeerId { .. });
                                let is_active_hub = relay_hubs.contains_key(&pid);
                                let remove_dead = if wrong_peer_id {
                                    true
                                } else if let Some(e) = peer_book.get_mut(&pid) {
                                    e.fail_count = e.fail_count.saturating_add(1);
                                    e.last_dial_attempt = Some(tokio::time::Instant::now());
                                    if e.is_relay {
                                        !is_active_hub && e.fail_count >= 8
                                    } else {
                                        e.fail_count >= 6
                                    }
                                } else {
                                    false
                                };
                                if remove_dead {
                                    if peer_book.remove(&pid).is_some() {
                                        peer_book_dirty = true;
                                    }
                                    for st in tracked.values_mut() {
                                        st.known_swarm_peers.retain(|&p| p != pid);
                                    }
                                    let _ = swarm.behaviour_mut().kad.remove_peer(&pid);
                                    kad_addrs.remove(&pid);
                                    if wrong_peer_id {
                                        explicit_relay_hubs.remove(&pid);
                                        relay_hubs.remove(&pid);
                                    }
                                }
                            }
                        }
                        SwarmEvent::ConnectionEstablished { peer_id, endpoint, .. } => {
                            let now = tokio::time::Instant::now();
                            let now_ms = now_unix_ms();
                            let remote_addr = endpoint.get_remote_address().clone();
                            let mut clean_remote = remote_addr.clone();
                            if matches!(clean_remote.iter().last(), Some(Protocol::P2p(_))) {
                                clean_remote.pop();
                            }
                            let (net_snap_c, pow_snap_c) = current_platform_snapshots();
                            let low_power_idle_c =
                                is_low_power_idle(ephemeral, &pow_snap_c, app_foreground);
                            let (_, base_max_peers_c) = compute_peer_budgets(
                                &net_snap_c,
                                &pow_snap_c,
                                relay_active,
                                app_foreground,
                            );
                            let max_peers_c = max_peers_override.unwrap_or(base_max_peers_c);
                            let bulk_cap_c = ((max_peers_c * 3) / 4).max(TARGET_PUSH_UPSTREAMS);
                            let is_hub_conn = pending_relay_addrs.contains(&clean_remote)
                                || relay_hubs.contains_key(&peer_id);
                            let is_priority_peer = is_hub_conn
                                || relayed_for_others_clients.contains_key(&peer_id)
                                || pending_head_pushes.contains_key(&peer_id)
                                || explicit_connect_peers.remove(&peer_id);
                            if !is_hub_conn
                                && peer_book
                                    .get(&peer_id)
                                    .is_some_and(|e| e.current_score(now_ms) <= NEG_SCORE_RECONNECT_BLOCK_THRESHOLD)
                            {
                                let _ = swarm.disconnect_peer_id(peer_id);
                                continue;
                            }
                            if !is_priority_peer {
                                let conn_count_now = swarm.connected_peers().count();
                                let recently_evicted = !ephemeral
                                    && evicted_peers
                                        .get(&peer_id)
                                        .is_some_and(|until| now < *until);
                                let over_total_budget = conn_count_now > max_peers_c;
                                let over_bulk_outbound_budget =
                                    endpoint.is_dialer() && conn_count_now > bulk_cap_c;
                                if recently_evicted || over_total_budget || over_bulk_outbound_budget {
                                    if !over_bulk_outbound_budget {
                                        let cd = if low_power_idle_c {
                                            MAX_PEERS_EVICT_COOLDOWN_LOW_POWER
                                        } else {
                                            MAX_PEERS_EVICT_COOLDOWN
                                        };
                                        evicted_peers.insert(peer_id, now + cd);
                                    }
                                    let _ = swarm.disconnect_peer_id(peer_id);
                                    continue;
                                }
                            }
                            connected_endpoints.insert(peer_id, remote_addr.clone());
                            connected_since.entry(peer_id).or_insert(now);
                            last_activity.insert(peer_id, now);
                            peer_head_queues
                                .entry(peer_id)
                                .or_insert_with(|| PeerHeadQueue::new(now, false));
                            low_power_relay_backoff_secs = 2;
                            last_low_power_relay_dial = None;

                            // Re-activate any existing subscriber entries for this reconnected peer
                            for st in tracked.values_mut() {
                                if let Some(sub) = st.subscribers.get_mut(&peer_id) {
                                    sub.disconnected_at = None;
                                }
                            }

                            let is_known_hub = pending_relay_addrs.remove(&clean_remote);
                            let is_relay_conn = is_known_hub || relay_hubs.contains_key(&peer_id);
                            let had_no_active_relays = confirmed_relay_reservations.is_empty();
                            if is_known_hub {
                                manually_removed_relays.remove(&peer_id);
                                explicit_relay_hubs.insert(peer_id);
                                pending_relay_cooldowns.remove(&clean_remote);
                                relay_hubs.insert(peer_id, clean_remote.clone());
                                if let Some(lbl) = pending_relay_labels.remove(&clean_remote) {
                                    relay_peer_labels.insert(peer_id, lbl);
                                }
                            } else if let Some(existing) = relay_hubs.get(&peer_id) {
                                if !is_circuit_multiaddr(&clean_remote)
                                    && addr_priority_tier(&clean_remote)
                                        < addr_priority_tier(existing)
                                {
                                    relay_hubs.insert(peer_id, clean_remote.clone());
                                }
                            }
                            if is_relay_conn {
                                demote_duplicate_volunteer_relays(
                                    &mut swarm,
                                    &mut relay_hubs,
                                    &explicit_relay_hubs,
                                    &mut relay_peer_labels,
                                    &mut confirmed_relay_reservations,
                                    &mut active_circuit_listeners,
                                    &connected_endpoints,
                                    &peer_book,
                                    allow_loopback,
                                );
                            }
                            let first_mesh_conn = swarm.connected_peers().count() <= 1;
                            if first_mesh_conn || is_relay_conn {
                                for st in tracked.values_mut() {
                                    if is_relay_conn && had_no_active_relays {
                                        st.providing_started = false;
                                    }
                                    if st.want_sync && st.subscribed_upstreams.is_empty() {
                                        st.reset_recovery_backoff();
                                    }
                                }
                                if is_relay_conn && had_no_active_relays {
                                    for started in shared_blobs.values_mut() {
                                        *started = false;
                                    }
                                }
                            }
                            if let Some(pushes) = pending_head_pushes.remove(&peer_id) {
                                for (sid, head) in pushes {
                                    let prev_kts = tracked
                                        .get(&sid)
                                        .and_then(|st| st.subscribers.get(&peer_id))
                                        .map(|s| s.known_tree_size)
                                        .unwrap_or(0);
                                    let cproof = if prev_kts > 0 && head.tree_size > prev_kts {
                                        db::lock_shared_store(&store_actor)
                                            .consistency_proof(&sid, prev_kts, head.tree_size)
                                            .ok()
                                    } else {
                                        None
                                    };
                                    if let Some(st) = tracked.get_mut(&sid) {
                                        if let Some(sub) = st.subscribers.get_mut(&peer_id) {
                                            sub.disconnected_at = None;
                                        }
                                    }
                                    let peers_sample = tracked
                                        .get(&sid)
                                        .map(|st| {
                                            sample_pex_peers(
                                                st,
                                                Some(peer_id),
                                                local_peer_id,
                                                &peer_book,
                                                &kad_addrs,
                                                allow_loopback,
                                            )
                                        })
                                        .unwrap_or_default();
                                    let is_source_push = tracked
                                        .get(&sid)
                                        .is_some_and(|st| st.is_local_writer || (st.shared && !st.want_sync));
                                    let from_ts = if cproof.is_some() { prev_kts } else { 0 };
                                    let preimages = if prev_kts == 0 {
                                        let g = db::lock_shared_store(&store_actor);
                                        db::collect_head_preimages(&g, &head.signature)
                                    } else {
                                        Vec::new()
                                    };
                                    let req_id = swarm.behaviour_mut().stream_rr.send_request(
                                        &peer_id,
                                        StreamWireRequest::PushHead {
                                            stream_id: sid.clone(),
                                            head: head.clone(),
                                            from_tree_size: from_ts,
                                            consistency_proof: cproof,
                                            peers_sample,
                                            is_source: is_source_push,
                                            preimages,
                                        },
                                    );
                                    inflight_head_pushes.insert(req_id, (peer_id, sid, head));
                                }
                            }
                            if (is_known_hub || relay_hubs.contains_key(&peer_id))
                                && !active_circuit_listeners.contains_key(&peer_id)
                            {
                                let mut circuit = relay_hubs
                                    .get(&peer_id)
                                    .cloned()
                                    .unwrap_or_else(|| clean_remote.clone());
                                if !matches!(circuit.iter().last(), Some(Protocol::P2p(_))) {
                                    circuit.push(Protocol::P2p(peer_id));
                                }
                                circuit.push(Protocol::P2pCircuit);
                                if let Ok(lid) = swarm.listen_on(circuit) {
                                    active_circuit_listeners.insert(peer_id, lid);
                                }
                            }
                            if endpoint.is_dialer() {
                                add_kad_peer_addr_bounded(
                                    &mut swarm,
                                    &mut kad_addrs,
                                    peer_id,
                                    remote_addr.clone(),
                                    allow_loopback,
                                );
                                let book_addr = if is_circuit_multiaddr(&remote_addr) {
                                    remote_addr.clone()
                                } else {
                                    clean_remote.clone()
                                };
                                let changed = upsert_peer_book(
                                    &mut peer_book,
                                    peer_id,
                                    std::iter::once(book_addr),
                                    if is_known_hub || relay_hubs.contains_key(&peer_id) {
                                        Some(true)
                                    } else {
                                        None
                                    },
                                    now,
                                    false,
                                    allow_loopback,
                                );
                                peer_book_dirty |= changed;
                            } else if is_known_hub || relay_hubs.contains_key(&peer_id) {
                                let changed = upsert_peer_book(
                                    &mut peer_book,
                                    peer_id,
                                    std::iter::empty(),
                                    Some(true),
                                    now,
                                    false,
                                    allow_loopback,
                                );
                                peer_book_dirty |= changed;
                            }
                            if let Some(e) = peer_book.get_mut(&peer_id) {
                                e.fail_count = 0;
                            }

                            let count = swarm.connected_peers().count();
                            peer_count_tx.send_if_modified(|v| {
                                if *v != count {
                                    *v = count;
                                    true
                                } else {
                                    false
                                }
                            });

                            if !kad_bootstrapped {
                                let _ = swarm.behaviour_mut().kad.bootstrap();
                                kad_bootstrapped = true;
                            }
                            if relay_active && last_relay_announce.is_none() {
                                let _ = swarm.behaviour_mut().kad.start_providing(relay_key.clone());
                                last_relay_announce = Some(now);
                            }

                            if relay_hubs.contains_key(&peer_id) {
                                relay_fast_polls.insert(peer_id, 0);
                                last_relay_poll.insert(peer_id, now);
                                swarm
                                    .behaviour_mut()
                                    .stream_rr
                                    .send_request(&peer_id, StreamWireRequest::GetPeers);
                            }

                            // Queue batched GetHeads (flushed on Identify::Received or 120ms fallback)
                            let full_sync_cooldown = if low_power_idle_c && !ephemeral && !cfg!(test) {
                                Duration::from_secs(60)
                            } else {
                                Duration::ZERO
                            };
                            let do_full_sync = full_sync_cooldown.is_zero()
                                || last_peer_full_sync
                                    .get(&peer_id)
                                    .is_none_or(|t| now.saturating_duration_since(*t) >= full_sync_cooldown);
                            if do_full_sync {
                                last_peer_full_sync.insert(peer_id, now);
                            }
                            let mut to_query = Vec::new();
                            let mut to_provide = Vec::new();
                            for (sid, st) in tracked.iter_mut() {
                                if st.shared
                                    && st.provide_dht
                                    && st.has_local_head
                                    && !st.has_missing_chunks
                                    && !st.providing_started
                                {
                                    to_provide.push(sid.clone());
                                }
                                if st.want_sync {
                                    let probe_sub =
                                        explorer_probe_peers.get(sid).copied() == Some(peer_id);
                                    let already_up = st.subscribed_upstreams.contains_key(&peer_id);
                                    let has_direct_source = st
                                        .subscribed_upstreams
                                        .values()
                                        .any(|u| u.is_source && !(u.samples > 0 && u.ema_lag_ms >= 800.0));
                                    let need_upstreams =
                                        st.subscribed_upstreams.len() < TARGET_PUSH_UPSTREAMS
                                            || !has_direct_source;
                                    let skip_on_cooldown = !do_full_sync
                                        && !need_upstreams
                                        && !probe_sub
                                        && !already_up
                                        && ((st.has_local_head && !st.has_missing_chunks)
                                            || (low_power_idle_c
                                                && !st.has_local_head
                                                && st.last_dht_query.is_some()));
                                    if skip_on_cooldown {
                                        st.synced_peers.insert(peer_id);
                                        continue;
                                    }
                                    if st.last_dht_query.is_none() && !st.has_local_head {
                                        st.watch_started_at = Some(now);
                                    }
                                    let kts = if st.has_local_head {
                                        db::lock_shared_store(&store_actor)
                                            .stream_info(sid)
                                            .map(|i| i.tree_size)
                                            .unwrap_or(0)
                                    } else {
                                        0
                                    };
                                    to_query.push((
                                        sid.clone(),
                                        kts,
                                        need_upstreams || probe_sub || already_up,
                                        st.shared,
                                    ));
                                }
                            }
                            for sid in to_provide {
                                if swarm
                                    .behaviour_mut()
                                    .kad
                                    .start_providing(RecordKey::new(&derive_dht_key(&sid)))
                                    .is_ok()
                                {
                                    if let Some(st) = tracked.get_mut(&sid) {
                                        st.providing_started = true;
                                    }
                                }
                            }
                            let had_queries = !to_query.is_empty();
                            for (sid, kts, sub, sh) in to_query {
                                queue_get_head_dedup(
                                    &mut swarm,
                                    &mut peer_head_queues,
                                    &mut inflight_head_batches,
                                    peer_id,
                                    sid,
                                    kts,
                                    sub,
                                    sh,
                                    false,
                                );
                            }
                            if had_queries {
                                schedule_maint_soon(maint_sleep.as_mut(), Duration::from_millis(130));
                            }
                            let blobs_to_provide: Vec<Hash> = shared_blobs
                                .iter()
                                .filter_map(|(&r, &started)| if !started { Some(r) } else { None })
                                .collect();
                            for root in blobs_to_provide {
                                if swarm
                                    .behaviour_mut()
                                    .kad
                                    .start_providing(RecordKey::new(&derive_blob_dht_key(&root)))
                                    .is_ok()
                                {
                                    shared_blobs.insert(root, true);
                                }
                            }
                            let active_blob_roots: Vec<Hash> = tracked_blobs.keys().copied().collect();
                            for root in active_blob_roots {
                                if let Some(tb) = tracked_blobs.get_mut(&root) {
                                    tb.queried_empty_peers.remove(&peer_id);
                                    dispatch_blob_batches(&mut swarm, &store_actor, root, tb, &peer_book);
                                    if tb.last_dht_query.is_none() {
                                        tb.last_dht_query = Some(now);
                                        let qid = swarm
                                            .behaviour_mut()
                                            .kad
                                            .get_providers(RecordKey::new(&derive_blob_dht_key(&root)));
                                        dht_query_blobs.insert(qid, root);
                                    }
                                }
                            }
                            let unused_g = unused_grace_override.unwrap_or(UNUSED_SOCKET_GRACE);
                            schedule_maint_soon(maint_sleep.as_mut(), unused_g.min(Duration::from_millis(500)));
                        }
                        SwarmEvent::ConnectionClosed { peer_id, num_established: 0, .. } => {
                            let now = tokio::time::Instant::now();
                            connected_endpoints.remove(&peer_id);
                            connected_since.remove(&peer_id);
                            confirmed_relay_reservations.remove(&peer_id);
                            peer_rtt_ms.remove(&peer_id);
                            peer_head_queues.remove(&peer_id);
                            pre_subscriptions.remove(&peer_id);
                            inflight_head_batches.retain(|_, (p, _)| *p != peer_id);
                            let dead_pushes: Vec<OutboundRequestId> = inflight_head_pushes
                                .iter()
                                .filter_map(|(&rid, (p, _, _))| (*p == peer_id).then_some(rid))
                                .collect();
                            for rid in dead_pushes {
                                if let Some((fail_peer, sid, head)) = inflight_head_pushes.remove(&rid) {
                                    let entry = pending_head_pushes.entry(fail_peer).or_default();
                                    if entry.get(&sid).is_none_or(|prev| head.tree_size >= prev.tree_size) {
                                        entry.insert(sid, head);
                                    }
                                }
                            }
                            explorer_probe_peers.retain(|_, p| *p != peer_id);
                            relayed_for_others_clients.remove(&peer_id);
                            relayed_active_circuits.retain(|(s, d), _| *s != peer_id && *d != peer_id);
                            if let Some(lid) = active_circuit_listeners.remove(&peer_id) {
                                let _ = swarm.remove_listener(lid);
                            }
                            known_listen_addrs.retain(|a| !is_circuit_via_peer(a, peer_id));
                            relay_fast_polls.remove(&peer_id);
                            last_relay_poll.remove(&peer_id);
                            let mut lost_upstream = false;
                            for st in tracked.values_mut() {
                                st.synced_peers.remove(&peer_id);
                                st.peer_chunks.remove(&peer_id);
                                st.rejected_subscribe_peers.remove(&peer_id);
                                st.head_fail_backoff.remove(&peer_id);
                                if st.subscribed_upstreams.remove(&peer_id).is_some() {
                                    lost_upstream = true;
                                    st.last_upstream_topup = None;
                                    if st.subscribed_upstreams.is_empty() {
                                        st.dht_backoff_step = 0;
                                        st.last_dht_query = None;
                                    }
                                }
                                if let Some(sub) = st.subscribers.get_mut(&peer_id) {
                                    if sub.disconnected_at.is_none() {
                                        sub.disconnected_at = Some(now);
                                    }
                                }
                                let dead_reqs: Vec<OutboundRequestId> = st
                                    .inflight_chunks
                                    .iter()
                                    .filter_map(|(&rid, r)| if r.peer == peer_id { Some(rid) } else { None })
                                    .collect();
                                for rid in dead_reqs {
                                    let _ = st.release_inflight_chunk_req(&rid);
                                }
                            }
                            for tb in tracked_blobs.values_mut() {
                                tb.queried_empty_peers.remove(&peer_id);
                                let dead_b: Vec<OutboundRequestId> = tb
                                    .inflight_chunks
                                    .iter()
                                    .filter_map(|(&rid, (p, _))| if *p == peer_id { Some(rid) } else { None })
                                    .collect();
                                for rid in dead_b {
                                    if let Some((_, indices)) = tb.inflight_chunks.remove(&rid) {
                                        for idx in indices {
                                            tb.inflight_indices.remove(&idx);
                                        }
                                    }
                                }
                            }
                            let count = swarm.connected_peers().count();
                            peer_count_tx.send_if_modified(|v| {
                                if *v != count {
                                    *v = count;
                                    true
                                } else {
                                    false
                                }
                            });
                            if count == 0 {
                                kad_bootstrapped = false;
                                for st in tracked.values_mut() {
                                    st.providing_started = false;
                                    if st.want_sync {
                                        st.reset_recovery_backoff();
                                    }
                                }
                                for started in shared_blobs.values_mut() {
                                    *started = false;
                                }
                                low_power_relay_backoff_secs = 2;
                                last_low_power_relay_dial = None;
                                schedule_maint_soon(maint_sleep.as_mut(), Duration::from_secs(1));
                            } else if relay_hubs.contains_key(&peer_id) {
                                schedule_maint_soon(maint_sleep.as_mut(), Duration::from_secs(1));
                            } else if lost_upstream {
                                schedule_maint_soon(maint_sleep.as_mut(), Duration::from_millis(150));
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::Identify(identify::Event::Received { peer_id, info })) => {
                            let is_subverse_peer = info.protocol_version == SUBVERSE_ID_PROTOCOL
                                || info.protocols.iter().any(|p| {
                                    p.as_ref() == SUBVERSE_STREAM_PROTOCOL.as_ref()
                                        || p.as_ref() == SUBVERSE_KAD_PROTOCOL.as_ref()
                                });
                            if !is_subverse_peer {
                                peer_head_queues.remove(&peer_id);
                                pre_subscriptions.remove(&peer_id);
                                if peer_book.remove(&peer_id).is_some() {
                                    peer_book_dirty = true;
                                }
                                let _ = swarm.behaviour_mut().kad.remove_peer(&peer_id);
                                kad_addrs.remove(&peer_id);
                                let _ = swarm.disconnect_peer_id(peer_id);
                                continue;
                            }
                            let now = tokio::time::Instant::now();
                            peer_head_queues
                                .entry(peer_id)
                                .or_insert_with(|| PeerHeadQueue::new(now, true))
                                .identify_done = true;
                            flush_peer_head_queue(
                                &mut swarm,
                                peer_id,
                                &mut peer_head_queues,
                                &mut inflight_head_batches,
                                now,
                            );
                            let supports_relay_hop = info
                                .protocols
                                .iter()
                                .any(|p| p.as_ref() == RELAY_HOP_PROTOCOL);
                            replace_kad_peer_addrs(
                                &mut swarm,
                                &mut kad_addrs,
                                peer_id,
                                info.listen_addrs.clone(),
                                allow_loopback,
                            );
                            let addrs_for_book = prioritize_and_cap_addrs(
                                info.listen_addrs,
                                allow_loopback,
                                MAX_BOOK_ADDRS_PER_PEER,
                            );
                            let changed = upsert_peer_book(
                                &mut peer_book,
                                peer_id,
                                addrs_for_book.clone(),
                                Some(supports_relay_hop),
                                now,
                                true,
                                allow_loopback,
                            );
                            peer_book_dirty |= changed;
                            if relay_hubs.contains_key(&peer_id) {
                                demote_duplicate_volunteer_relays(
                                    &mut swarm,
                                    &mut relay_hubs,
                                    &explicit_relay_hubs,
                                    &mut relay_peer_labels,
                                    &mut confirmed_relay_reservations,
                                    &mut active_circuit_listeners,
                                    &connected_endpoints,
                                    &peer_book,
                                    allow_loopback,
                                );
                            }
                            let (net_snap_id, pow_snap_id) = current_platform_snapshots();
                            let target_relays_id = desired_inbound_relay_slots(
                                &net_snap_id,
                                &pow_snap_id,
                                relay_server_mode,
                            );
                            if supports_relay_hop
                                && !manually_removed_relays.contains(&peer_id)
                                && !relay_hubs.contains_key(&peer_id)
                                && relay_hubs.len() < target_relays_id
                            {
                                let existing_groups = collect_occupied_relay_net_groups(
                                    &relay_hubs,
                                    &pending_relay_addrs,
                                    &pending_relay_cooldowns,
                                    &connected_endpoints,
                                    &peer_book,
                                    |pid| swarm.is_connected(pid),
                                );
                                let chosen = addrs_for_book
                                    .iter()
                                    .find(|a| !is_circuit_multiaddr(a) && is_global_ipv6_multiaddr(a))
                                    .or_else(|| {
                                        addrs_for_book.iter().find(|a| {
                                            !is_circuit_multiaddr(a) && is_public_ipv4_multiaddr(a)
                                        })
                                    })
                                    .or_else(|| {
                                        if allow_loopback || existing_groups.is_empty() {
                                            addrs_for_book
                                                .iter()
                                                .find(|a| !is_circuit_multiaddr(a))
                                        } else {
                                            None
                                        }
                                    })
                                    .cloned();
                                if let Some(mut base) = chosen {
                                    if matches!(base.iter().last(), Some(Protocol::P2p(_))) {
                                        base.pop();
                                    }
                                    let candidate_groups = collect_peer_relay_net_groups(
                                        Some(&base),
                                        connected_endpoints.get(&peer_id),
                                        addrs_for_book.iter(),
                                    );
                                    let distinct_ok = allow_loopback
                                        || existing_groups.is_empty()
                                        || candidate_groups.is_disjoint(&existing_groups);
                                    if distinct_ok {
                                        if let Some(lbl) = extract_host_label_from_multiaddr(&base) {
                                            relay_peer_labels.entry(peer_id).or_insert(lbl);
                                        }
                                        relay_hubs.insert(peer_id, base.clone());
                                        if !active_circuit_listeners.contains_key(&peer_id) {
                                            let mut circuit = base;
                                            circuit.push(Protocol::P2p(peer_id));
                                            circuit.push(Protocol::P2pCircuit);
                                            if let Ok(lid) = swarm.listen_on(circuit) {
                                                active_circuit_listeners.insert(peer_id, lid);
                                            }
                                        }
                                    }
                                }
                            }
                            if relay_hubs.contains_key(&peer_id) {
                                for st in tracked.values_mut() {
                                    if st.want_sync && st.subscribed_upstreams.is_empty() {
                                        st.last_upstream_topup = None;
                                    }
                                }
                            }
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::from_millis(50));
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::RelayClient(
                            relay::client::Event::ReservationReqAccepted { relay_peer_id, .. },
                        )) => {
                            confirmed_relay_reservations
                                .insert(relay_peer_id, tokio::time::Instant::now());
                            for st in tracked.values_mut() {
                                if st.want_sync && st.subscribed_upstreams.is_empty() {
                                    st.last_upstream_topup = None;
                                }
                            }
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::from_millis(50));
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::RelayServer(ev)) => {
                            match ev {
                                relay::Event::ReservationReqAccepted { src_peer_id, .. } => {
                                    relayed_for_others_clients
                                        .insert(src_peer_id, tokio::time::Instant::now());
                                }
                                relay::Event::ReservationTimedOut { src_peer_id } => {
                                    relayed_for_others_clients.remove(&src_peer_id);
                                }
                                relay::Event::CircuitReqAccepted { src_peer_id, dst_peer_id } => {
                                    *relayed_active_circuits
                                        .entry((src_peer_id, dst_peer_id))
                                        .or_insert(0) += 1;
                                }
                                relay::Event::CircuitClosed { src_peer_id, dst_peer_id, .. } => {
                                    let key = (src_peer_id, dst_peer_id);
                                    if let Some(cnt) = relayed_active_circuits.get_mut(&key) {
                                        *cnt = cnt.saturating_sub(1);
                                        if *cnt == 0 {
                                            relayed_active_circuits.remove(&key);
                                        }
                                    }
                                }
                                _ => {}
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::Ping(ping::Event {
                            peer,
                            result: Ok(rtt),
                            ..
                        })) => {
                            let ms = rtt.as_millis().min(u32::MAX as u128) as u32;
                            peer_rtt_ms.insert(peer, ms);
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::Autonat(autonat::Event::StatusChanged { new, .. })) => {
                            current_nat_status = new;
                            last_policy_eval = None;
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::ZERO);
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::Mdns(mdns::Event::Expired(list))) => {
                            for (peer_id, _) in list {
                                mdns_peers.remove(&peer_id);
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::Mdns(mdns::Event::Discovered(list))) => {
                            let now = tokio::time::Instant::now();
                            let now_ms = now_unix_ms();
                            let (net_snap_m, pow_snap_m) = current_platform_snapshots();
                            let low_power_idle_m =
                                is_low_power_idle(ephemeral, &pow_snap_m, app_foreground);
                            let (_, base_max_peers_m) = compute_peer_budgets(
                                &net_snap_m,
                                &pow_snap_m,
                                relay_active,
                                app_foreground,
                            );
                            let max_peers_m = max_peers_override.unwrap_or(base_max_peers_m);
                            for (peer_id, addr) in list {
                                mdns_peers.insert(peer_id);
                                add_kad_peer_addr_bounded(
                                    &mut swarm,
                                    &mut kad_addrs,
                                    peer_id,
                                    addr.clone(),
                                    allow_loopback,
                                );
                                let changed = upsert_peer_book(
                                    &mut peer_book,
                                    peer_id,
                                    std::iter::once(addr.clone()),
                                    None,
                                    now,
                                    false,
                                    allow_loopback,
                                );
                                peer_book_dirty |= changed;
                                let conn_now = swarm.connected_peers().count();
                                let bad_score = peer_book
                                    .get(&peer_id)
                                    .is_some_and(|e| e.current_score(now_ms) <= NEG_SCORE_RECONNECT_BLOCK_THRESHOLD);
                                let skip_mdns_dial = swarm.is_connected(&peer_id)
                                    || bad_score
                                    || conn_now >= max_peers_m
                                    || (low_power_idle_m && conn_now > 0)
                                    || evicted_peers
                                        .get(&peer_id)
                                        .is_some_and(|until| now < *until)
                                    || dial_cooldowns.get(&peer_id).is_some_and(|t| {
                                        now.saturating_duration_since(*t) < Duration::from_secs(30)
                                    });
                                if !skip_mdns_dial {
                                    dial_cooldowns.insert(peer_id, now);
                                    let _ = swarm.dial(addr);
                                }
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::Kad(kad::Event::RoutingUpdated { peer, addresses, .. })) => {
                            let now = tokio::time::Instant::now();
                            let changed = upsert_peer_book(
                                &mut peer_book,
                                peer,
                                addresses.iter().cloned(),
                                None,
                                now,
                                false,
                                allow_loopback,
                            );
                            peer_book_dirty |= changed;
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::Kad(kad::Event::OutboundQueryProgressed {
                            id: query_id,
                            result: kad::QueryResult::GetProviders(res),
                            step,
                            ..
                        })) => {
                            let now = tokio::time::Instant::now();
                            let now_ms = now_unix_ms();
                            match res {
                                Ok(kad::GetProvidersOk::FoundProviders { key, providers }) => {
                                    if key == relay_key {
                                        let (net_snap_k, pow_snap_k) = current_platform_snapshots();
                                        let target_relays_k = desired_inbound_relay_slots(
                                            &net_snap_k,
                                            &pow_snap_k,
                                            relay_server_mode,
                                        );
                                        let occupied_groups = collect_occupied_relay_net_groups(
                                            &relay_hubs,
                                            &pending_relay_addrs,
                                            &pending_relay_cooldowns,
                                            &connected_endpoints,
                                            &peer_book,
                                            |pid| swarm.is_connected(pid),
                                        );
                                        for provider in providers {
                                            if provider == local_peer_id {
                                                continue;
                                            }
                                            let changed = upsert_peer_book(
                                                &mut peer_book,
                                                provider,
                                                std::iter::empty(),
                                                Some(true),
                                                now,
                                                false,
                                                allow_loopback,
                                            );
                                            peer_book_dirty |= changed;
                                            let known_same_net_group = !allow_loopback
                                                && !occupied_groups.is_empty()
                                                && peer_book.get(&provider).is_some_and(|entry| {
                                                    let pg = collect_peer_relay_net_groups(
                                                        None,
                                                        None,
                                                        entry.addrs.iter(),
                                                    );
                                                    !pg.is_empty() && !pg.is_disjoint(&occupied_groups)
                                                });
                                            if relay_hubs.len() < target_relays_k
                                                && !known_same_net_group
                                                && !manually_removed_relays.contains(&provider)
                                                && !swarm.is_connected(&provider)
                                                && dial_cooldowns
                                                    .get(&provider)
                                                    .is_none_or(|t| now.saturating_duration_since(*t) >= Duration::from_secs(10))
                                            {
                                                dial_cooldowns.insert(provider, now);
                                                let _ = swarm.dial(provider);
                                            }
                                        }
                                        continue;
                                    }
                                    let target_sid = dht_query_streams.get(&query_id).cloned().or_else(|| {
                                        tracked
                                            .keys()
                                            .find(|sid| RecordKey::new(&derive_dht_key(sid)) == key)
                                            .cloned()
                                    });
                                    if let Some(sid) = target_sid {
                                        let (kts, s_root_id, need_query, has_missing, need_upstreams, share_flag) =
                                            if let Some(st) = tracked.get_mut(&sid) {
                                                for &p in &providers {
                                                    st.record_swarm_peer(local_peer_id, p);
                                                }
                                                let kts = if st.has_local_head {
                                                    db::lock_shared_store(&store_actor)
                                                        .stream_info(&sid)
                                                        .map(|i| i.tree_size)
                                                        .unwrap_or(0)
                                                } else {
                                                    0
                                                };
                                                (
                                                    kts,
                                                    st.root_id,
                                                    st.want_sync,
                                                    st.has_missing_chunks || !st.has_local_head,
                                                    st.subscribed_upstreams.len() < TARGET_PUSH_UPSTREAMS,
                                                    st.shared,
                                                )
                                            } else {
                                                (0, None, false, false, false, false)
                                            };
                                        for &p in &providers {
                                            propagate_root_swarm_peer(
                                                &mut tracked,
                                                local_peer_id,
                                                s_root_id,
                                                p,
                                            );
                                        }
                                        if need_query {
                                            let (net_snap_p, pow_snap_p) =
                                                current_platform_snapshots();
                                            let (_, base_max_p) = compute_peer_budgets(
                                                &net_snap_p,
                                                &pow_snap_p,
                                                relay_active,
                                                app_foreground,
                                            );
                                            let eff_max_p = max_peers_override.unwrap_or(base_max_p);
                                            let bulk_cap = ((eff_max_p * 3) / 4).max(TARGET_PUSH_UPSTREAMS);
                                            let dial_cap = if need_upstreams { eff_max_p } else { bulk_cap };
                                            let mut prov_vec: Vec<PeerId> = providers
                                                .into_iter()
                                                .filter(|&p| {
                                                    p != local_peer_id
                                                        && peer_book
                                                            .get(&p)
                                                            .map(|e| e.current_score(now_ms))
                                                            .unwrap_or(0.0)
                                                            > NEG_SCORE_RECONNECT_BLOCK_THRESHOLD
                                                })
                                                .collect();
                                            prov_vec.shuffle(&mut rand::thread_rng());
                                            let mut new_dials = 0usize;
                                            let max_new_dials = if has_missing { 6 } else if need_upstreams { 2 } else { 0 };
                                            for provider in prov_vec {
                                                if swarm.is_connected(&provider) {
                                                    let (should_query, already_up) =
                                                        tracked.get(&sid).map_or((false, false), |st| {
                                                            (
                                                                !st.synced_peers.contains(&provider),
                                                                st.subscribed_upstreams.contains_key(&provider),
                                                            )
                                                        });
                                                    if should_query {
                                                        queue_get_head_dedup(
                                                            &mut swarm,
                                                            &mut peer_head_queues,
                                                            &mut inflight_head_batches,
                                                            provider,
                                                            sid.clone(),
                                                            kts,
                                                            need_upstreams || already_up,
                                                            share_flag,
                                                            true,
                                                        );
                                                    }
                                                } else if new_dials < max_new_dials {
                                                    dial_discovered_provider(
                                                        &mut swarm,
                                                        provider,
                                                        &relay_hubs,
                                                        &mut kad_addrs,
                                                        &peer_book,
                                                        &known_listen_addrs,
                                                        allow_loopback,
                                                        &mut dial_cooldowns,
                                                        &evicted_peers,
                                                        dial_cap,
                                                        now,
                                                    );
                                                    new_dials += 1;
                                                }
                                            }
                                        }
                                    } else if let Some(broot) = dht_query_blobs.get(&query_id).copied().or_else(|| {
                                        tracked_blobs
                                            .keys()
                                            .find(|r| RecordKey::new(&derive_blob_dht_key(r)) == key)
                                            .copied()
                                    }) {
                                        let (net_snap_b, pow_snap_b) = current_platform_snapshots();
                                        let (_, base_max_b) = compute_peer_budgets(
                                            &net_snap_b,
                                            &pow_snap_b,
                                            relay_active,
                                            app_foreground,
                                        );
                                        let bulk_cap_b =
                                            ((max_peers_override.unwrap_or(base_max_b) * 3) / 4)
                                                .max(TARGET_PUSH_UPSTREAMS);
                                        for provider in providers {
                                            if provider == local_peer_id {
                                                continue;
                                            }
                                            if swarm.is_connected(&provider) {
                                                if let Some(tb) = tracked_blobs.get_mut(&broot) {
                                                    tb.queried_empty_peers.remove(&provider);
                                                    dispatch_blob_batches(
                                                        &mut swarm,
                                                        &store_actor,
                                                        broot,
                                                        tb,
                                                        &peer_book,
                                                    );
                                                }
                                            } else {
                                                dial_discovered_provider(
                                                    &mut swarm,
                                                    provider,
                                                    &relay_hubs,
                                                    &mut kad_addrs,
                                                    &peer_book,
                                                    &known_listen_addrs,
                                                    allow_loopback,
                                                    &mut dial_cooldowns,
                                                    &evicted_peers,
                                                    bulk_cap_b,
                                                    now,
                                                );
                                            }
                                        }
                                    }
                                    if step.last {
                                        if dht_query_streams.remove(&query_id).is_some() {
                                            schedule_maint_soon(
                                                maint_sleep.as_mut(),
                                                Duration::from_millis(50),
                                            );
                                        }
                                        dht_query_blobs.remove(&query_id);
                                    }
                                }
                                Ok(kad::GetProvidersOk::FinishedWithNoAdditionalRecord { .. })
                                | Err(_) => {
                                    if dht_query_streams.remove(&query_id).is_some() {
                                        schedule_maint_soon(
                                            maint_sleep.as_mut(),
                                            Duration::from_millis(50),
                                        );
                                    }
                                    dht_query_blobs.remove(&query_id);
                                }
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::StreamRr(request_response::Event::Message { peer, message })) => {
                            last_activity.insert(peer, tokio::time::Instant::now());
                            match message {
                                request_response::Message::Request { request, channel, .. } => {
                                    if let StreamWireRequest::GetHeads { ref entries } = request {
                                        let has_watchers = demand_watchers_actor
                                            .lock()
                                            .ok()
                                            .is_some_and(|g| g.iter().any(|tx| !tx.is_disconnected()));
                                        if has_watchers {
                                            let now_d = tokio::time::Instant::now();
                                            recent_demands.retain(|_, ts| {
                                                now_d.saturating_duration_since(*ts)
                                                    < Duration::from_secs(2)
                                            });
                                            let mut demanded: Vec<(String, u64, bool)> = Vec::new();
                                            {
                                                let g = db::lock_shared_store(&store_actor);
                                                for req_entry in entries.iter().take(HEAD_BATCH_SIZE * 2) {
                                                    let has_head = tracked
                                                        .get(&req_entry.stream_id)
                                                        .is_some_and(|st| st.has_local_head)
                                                        || g.latest_head(&req_entry.stream_id)
                                                            .ok()
                                                            .flatten()
                                                            .is_some();
                                                    if !has_head {
                                                        record_pre_subscription(
                                                            &mut pre_subscriptions,
                                                            peer,
                                                            &req_entry.stream_id,
                                                            req_entry.known_tree_size,
                                                            req_entry.share,
                                                        );
                                                        if !recent_demands
                                                            .contains_key(&req_entry.stream_id)
                                                        {
                                                            recent_demands.insert(
                                                                req_entry.stream_id.clone(),
                                                                now_d,
                                                            );
                                                            demanded.push((
                                                                req_entry.stream_id.clone(),
                                                                req_entry.known_tree_size,
                                                                req_entry.subscribe,
                                                            ));
                                                        }
                                                    }
                                                }
                                            }
                                            if !demanded.is_empty() {
                                                if let Ok(mut wg) = demand_watchers_actor.lock() {
                                                    wg.retain(|tx| !tx.is_disconnected());
                                                    let pid_str = peer.to_string();
                                                    for (sid, kts, sub) in demanded {
                                                        let ev: Item = assoc::Association::derive_iter([
                                                            (fit!("stream_id"), sid.fit()),
                                                            (fit!("peer_id"), pid_str.clone().fit()),
                                                            (
                                                                fit!("known_tree_size"),
                                                                Item::Int(kts as i64),
                                                            ),
                                                            (fit!("subscribe"), sub.fit()),
                                                        ])
                                                        .fit();
                                                        for tx in wg.iter() {
                                                            let _ = tx.try_send(ev.clone());
                                                        }
                                                    }
                                                }
                                            }
                                        }
                                    }
                                    if handle_inbound_request(
                                        &mut swarm,
                                        &store_actor,
                                        &db_path_actor,
                                        &mut tracked,
                                        &mut pre_subscriptions,
                                        &mut kv_records,
                                        &mut peer_head_queues,
                                        &mut inflight_head_batches,
                                        &mut recent_transfers,
                                        local_peer_id,
                                        &mut peer_book,
                                        &mut peer_book_dirty,
                                        &mut kad_addrs,
                                        relay_server_mode,
                                        relay_active,
                                        app_foreground,
                                        allow_loopback,
                                        fanout_cap_override,
                                        peer,
                                        request,
                                        channel,
                                    ) {
                                        schedule_maint_soon(
                                            maint_sleep.as_mut(),
                                            Duration::from_millis(50),
                                        );
                                    }
                                }
                                request_response::Message::Response { request_id, response } => {
                                    if handle_inbound_response(
                                        &mut swarm,
                                        &store_actor,
                                        &db_path_actor,
                                        &mut tracked,
                                        &mut tracked_blobs,
                                        &mut pre_subscriptions,
                                        &mut explorer_probe_peers,
                                        local_peer_id,
                                        &relay_hubs,
                                        &relayed_for_others_clients,
                                        &relayed_active_circuits,
                                        &mut peer_book,
                                        &mut peer_book_dirty,
                                        &known_listen_addrs,
                                        &mut kad_addrs,
                                        &peer_rtt_ms,
                                        &connected_since,
                                        ephemeral,
                                        relay_server_mode,
                                        relay_active,
                                        app_foreground,
                                        allow_loopback,
                                        fanout_cap_override,
                                        max_peers_override,
                                        &mut kv_records,
                                        &mut pending_get_records,
                                        &mut peer_head_queues,
                                        &mut inflight_head_batches,
                                        &mut dial_cooldowns,
                                        &evicted_peers,
                                        &mut recent_transfers,
                                        &mut pending_head_pushes,
                                        &mut inflight_head_pushes,
                                        &mut push_dial_cooldowns,
                                        peer,
                                        request_id,
                                        response,
                                    ) {
                                        schedule_maint_soon(
                                            maint_sleep.as_mut(),
                                            Duration::from_millis(50),
                                        );
                                    }
                                }
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::StreamRr(request_response::Event::OutboundFailure { peer, request_id, .. })) => {
                            let now = tokio::time::Instant::now();
                            let now_ms = now_unix_ms();
                            if let Some(e) = peer_book.get_mut(&peer) {
                                e.record_timeout(now_ms);
                                peer_book_dirty = true;
                            }
                            let failed_batch = inflight_head_batches.remove(&request_id);
                            if let Some((fail_peer, sid, head)) = inflight_head_pushes.remove(&request_id) {
                                let entry = pending_head_pushes.entry(fail_peer).or_default();
                                if entry.get(&sid).is_none_or(|prev| head.tree_size >= prev.tree_size) {
                                    entry.insert(sid, head);
                                }
                            }
                            flush_peer_head_queue(
                                &mut swarm,
                                peer,
                                &mut peer_head_queues,
                                &mut inflight_head_batches,
                                now,
                            );
                            finish_failed_kv_req(&mut pending_get_records, None, request_id);
                            let mut released_chunks = false;
                            let mut next_retry_delay: Option<Duration> = None;
                            if let Some((_, entries)) = failed_batch {
                                for ge in entries {
                                    if let Some(st) = tracked.get_mut(&ge.stream_id) {
                                        // Never poison synced_peers immediately on OutboundFailure!
                                        // Retry with 2s -> 8s -> 30s backoff up to 3 times.
                                        let prev_fails = st
                                            .head_fail_backoff
                                            .get(&peer)
                                            .map(|(f, _)| *f)
                                            .unwrap_or(0);
                                        let next_fails = prev_fails.saturating_add(1);
                                        if let Some(delay) = head_fail_backoff_delay(next_fails) {
                                            st.head_fail_backoff.insert(peer, (next_fails, now + delay));
                                            next_retry_delay = Some(
                                                next_retry_delay.map_or(delay, |cur| cur.min(delay)),
                                            );
                                        } else {
                                            st.head_fail_backoff.remove(&peer);
                                            st.synced_peers.insert(peer);
                                        }
                                        if !any_inflight_or_queued_head_for_stream(
                                            &ge.stream_id,
                                            &peer_head_queues,
                                            &inflight_head_batches,
                                        ) && st.want_sync
                                            && !st.has_local_head
                                            && st.last_dht_query.is_none()
                                        {
                                            released_chunks = true;
                                        }
                                    }
                                }
                            }
                            for st in tracked.values_mut() {
                                if let Some(req) = st.release_inflight_chunk_req(&request_id) {
                                    for idx in req.indices {
                                        let entry = st.chunk_retry_backoff.entry(idx).or_insert(ChunkRetryState {
                                            failures: 0,
                                            next_retry_at: now,
                                        });
                                        entry.failures = entry.failures.saturating_add(1);
                                        let delay = chunk_retry_backoff_delay(entry.failures);
                                        entry.next_retry_at = now + delay;
                                        next_retry_delay = Some(
                                            next_retry_delay.map_or(delay, |cur| cur.min(delay)),
                                        );
                                    }
                                }
                            }
                            let mut retry_blob_roots: Vec<Hash> = Vec::new();
                            for (&broot, tb) in tracked_blobs.iter_mut() {
                                if let Some((_, indices)) = tb.inflight_chunks.remove(&request_id) {
                                    released_chunks = true;
                                    tb.queried_empty_peers.insert(peer);
                                    for idx in indices {
                                        tb.inflight_indices.remove(&idx);
                                    }
                                    retry_blob_roots.push(broot);
                                }
                            }
                            for broot in retry_blob_roots {
                                if let Some(tb) = tracked_blobs.get_mut(&broot) {
                                    dispatch_blob_batches(
                                        &mut swarm,
                                        &store_actor,
                                        broot,
                                        tb,
                                        &peer_book,
                                    );
                                }
                            }
                            if released_chunks {
                                schedule_maint_soon(
                                    maint_sleep.as_mut(),
                                    Duration::from_millis(500),
                                );
                            } else if let Some(delay) = next_retry_delay {
                                schedule_maint_soon(maint_sleep.as_mut(), delay);
                            }
                        }
                        _ => {}
                    }
                }
            }
        }
    });

    let initial_addrs = ready_rx.await.unwrap_or_default();
    let handle_id = NEXT_PEER_HANDLE_ID.fetch_add(1, Ordering::Relaxed);
    let handle = Arc::new(PeerHandle {
        handle_id,
        peer_id: local_peer_id,
        db_path,
        store,
        cmd_tx,
        listen_addrs: Mutex::new(initial_addrs),
        peer_count_rx,
        demand_watchers,
    });

    if let Ok(mut reg) = PEER_REGISTRY.lock() {
        reg.insert(handle_id, handle.clone());
    }
    Ok(handle)
}

#[allow(clippy::too_many_arguments)]
pub(super) fn handle_inbound_request(
    swarm: &mut Swarm<SubverseBehaviour>,
    store_actor: &Arc<Mutex<GraphStore>>,
    db_path: &PathBuf,
    tracked: &mut HashMap<String, TrackedStream>,
    pre_subscriptions: &mut HashMap<PeerId, VecDeque<PreSubEntry>>,
    kv_records: &mut HashMap<Vec<u8>, Vec<u8>>,
    peer_head_queues: &mut HashMap<PeerId, PeerHeadQueue>,
    inflight_head_batches: &mut HashMap<OutboundRequestId, (PeerId, Vec<GetHeadEntry>)>,
    recent_transfers: &mut HashMap<String, (String, u32, u64, tokio::time::Instant)>,
    local_peer_id: PeerId,
    peer_book: &mut HashMap<PeerId, PeerBookEntry>,
    peer_book_dirty: &mut bool,
    kad_addrs: &mut HashMap<PeerId, Vec<Multiaddr>>,
    relay_server_mode: RelayServerMode,
    relay_active: bool,
    app_foreground: bool,
    allow_loopback: bool,
    fanout_cap_override: Option<usize>,
    peer: PeerId,
    request: StreamWireRequest,
    channel: ResponseChannel<StreamWireResponse>,
) -> bool {
    let mut needs_fast_maint = false;
    let now = tokio::time::Instant::now();
    let (net_snap, pow_snap) = current_platform_snapshots();
    let base_f_cap = fanout_cap_override.unwrap_or_else(|| {
        compute_downstream_fanout_cap(
            &net_snap,
            &pow_snap,
            relay_server_mode,
            relay_active,
            app_foreground,
        )
    });

    match request {
        StreamWireRequest::GetHeads { entries } => {
            let resp = {
                let guard = db::lock_shared_store(store_actor);
                let mut out_entries = Vec::with_capacity(entries.len().min(HEAD_BATCH_SIZE * 2));
                for req_entry in entries.into_iter().take(HEAD_BATCH_SIZE * 2) {
                    let head_opt = guard.latest_head(&req_entry.stream_id).ok().flatten();
                    let remote_ts = head_opt.as_ref().map(|h| h.tree_size).unwrap_or(0);
                    let store_has_write = store_has_write_key(&guard, &req_entry.stream_id);
                    let is_tracked_source = tracked
                        .get(&req_entry.stream_id)
                        .is_some_and(|st| st.is_local_writer || (st.shared && !st.want_sync));
                    let is_source = store_has_write || is_tracked_source;
                    let hosts_or_follows = is_source
                        || tracked
                            .get(&req_entry.stream_id)
                            .is_some_and(|st| st.shared || st.want_sync)
                        || head_opt.is_some();
                    let can_push_downstream = is_source
                        || tracked.get(&req_entry.stream_id).is_some_and(|st| {
                            st.shared
                                && !st.subscribed_upstreams.is_empty()
                                && !st.subscribed_upstreams.contains_key(&peer)
                        });

                    let subscribed = if !req_entry.subscribe {
                        if req_entry.share && hosts_or_follows {
                            tracked
                                .entry(req_entry.stream_id.clone())
                                .or_default()
                                .record_swarm_peer(local_peer_id, peer);
                        }
                        false
                    } else if !can_push_downstream {
                        if req_entry.share && hosts_or_follows {
                            tracked
                                .entry(req_entry.stream_id.clone())
                                .or_default()
                                .record_swarm_peer(local_peer_id, peer);
                        }
                        let is_own_upstream = tracked
                            .get(&req_entry.stream_id)
                            .is_some_and(|st| st.subscribed_upstreams.contains_key(&peer));
                        let waiting_for_upstream = tracked
                            .get(&req_entry.stream_id)
                            .is_some_and(|st| st.shared && st.subscribed_upstreams.is_empty());
                        if base_f_cap > 0
                            && !is_own_upstream
                            && (!hosts_or_follows || waiting_for_upstream)
                        {
                            record_pre_subscription(
                                pre_subscriptions,
                                peer,
                                &req_entry.stream_id,
                                req_entry.known_tree_size,
                                req_entry.share,
                            );
                        }
                        false
                    } else {
                        let st = tracked.entry(req_entry.stream_id.clone()).or_default();
                        st.is_local_writer |= store_has_write;
                        st.retain_active_subscribers(now);
                        if req_entry.share {
                            st.record_swarm_peer(local_peer_id, peer);
                        }
                        let eff_f_cap = if is_source {
                            fanout_cap_override.unwrap_or_else(|| base_f_cap.max(4))
                        } else {
                            base_f_cap
                        };
                        let live_other_subs = st
                            .subscribers
                            .iter()
                            .filter(|(&p, s)| p != peer && s.disconnected_at.is_none())
                            .count();
                        if st.subscribers.contains_key(&peer) || live_other_subs < eff_f_cap {
                            let adv_ts = if remote_ts > 0 {
                                remote_ts
                            } else {
                                req_entry.known_tree_size
                            };
                            st.subscribers.insert(
                                peer,
                                SubscriberEntry {
                                    subscribed_at: now,
                                    disconnected_at: None,
                                    known_tree_size: adv_ts,
                                    shares_stream: req_entry.share,
                                },
                            );
                            true
                        } else {
                            false
                        }
                    };

                    let (up_to_date, out_head, have_chunks, cproof) =
                        if req_entry.known_tree_size > 0 && remote_ts == req_entry.known_tree_size {
                            (true, None, Vec::new(), None)
                        } else if remote_ts == 0 && req_entry.known_tree_size == 0 {
                            (true, None, Vec::new(), None)
                        } else {
                            let hc = if remote_ts > 0 {
                                guard
                                    .have_chunk_indices(&req_entry.stream_id)
                                    .unwrap_or_default()
                            } else {
                                Vec::new()
                            };
                            let cp = if let Some(ref h) = head_opt {
                                if req_entry.known_tree_size > 0
                                    && h.tree_size > req_entry.known_tree_size
                                {
                                    guard
                                        .consistency_proof(
                                            &req_entry.stream_id,
                                            req_entry.known_tree_size,
                                            h.tree_size,
                                        )
                                        .ok()
                                } else {
                                    None
                                }
                            } else {
                                None
                            };
                            (false, head_opt, hc, cp)
                        };

                    let peers = tracked
                        .get(&req_entry.stream_id)
                        .map(|st| {
                            sample_pex_peers(
                                st,
                                Some(peer),
                                local_peer_id,
                                peer_book,
                                kad_addrs,
                                allow_loopback,
                            )
                        })
                        .unwrap_or_default();

                    let preimages = match out_head {
                        Some(ref h) => db::collect_head_preimages(&guard, &h.signature),
                        None => Vec::new(),
                    };

                    out_entries.push(HeadEntry {
                        stream_id: req_entry.stream_id,
                        up_to_date,
                        head: out_head,
                        have_chunks,
                        consistency_proof: cproof,
                        subscribed,
                        peers,
                        is_source,
                        preimages,
                    });
                }
                StreamWireResponse::Heads {
                    entries: out_entries,
                }
            };
            let _ = swarm.behaviour_mut().stream_rr.send_response(channel, resp);
        }
        StreamWireRequest::GetChunks {
            stream_id,
            chunk_indices,
        } => {
            if let Some(st) = tracked.get_mut(&stream_id) {
                st.retain_active_subscribers(now);
            }
            let is_accepted_sub = tracked
                .get(&stream_id)
                .is_some_and(|st| st.subscribers.contains_key(&peer));
            if !is_accepted_sub {
                let is_writer = tracked
                    .get(&stream_id)
                    .is_some_and(|st| st.is_local_writer)
                    || {
                        let g = db::lock_shared_store(store_actor);
                        store_has_write_key(&g, &stream_id)
                    };
                let eff_f_cap = if is_writer {
                    fanout_cap_override.unwrap_or_else(|| base_f_cap.max(4))
                } else {
                    base_f_cap
                };
                let live_subs = tracked
                    .get(&stream_id)
                    .map(|st| {
                        st.subscribers
                            .values()
                            .filter(|s| s.disconnected_at.is_none())
                            .count()
                    })
                    .unwrap_or(0);
                if eff_f_cap == 0 || live_subs >= eff_f_cap {
                    let peers = tracked
                        .get(&stream_id)
                        .map(|st| {
                            sample_pex_peers(
                                st,
                                Some(peer),
                                local_peer_id,
                                peer_book,
                                kad_addrs,
                                allow_loopback,
                            )
                        })
                        .unwrap_or_default();
                    let _ = swarm.behaviour_mut().stream_rr.send_response(
                        channel,
                        StreamWireResponse::Busy { stream_id, peers },
                    );
                    return false;
                }
            }

            let resp = {
                let guard = db::lock_shared_store(store_actor);
                let is_root = guard
                    .stream_info(&stream_id)
                    .map(|i| i.kind == "root")
                    .unwrap_or(false);
                let mut chunks = Vec::new();
                let mut hist_sizes = HashSet::new();
                let mut historical_heads = Vec::new();
                let mut accumulated_wire_bytes: usize = 0;
                for idx in chunk_indices.into_iter().take(32) {
                    if let Ok(c) = guard.reconstruct_chunk(&stream_id, idx, None) {
                        let c_len = c.wire_bytes.len();
                        if !chunks.is_empty()
                            && accumulated_wire_bytes.saturating_add(c_len)
                                > MAX_CHUNKS_RESPONSE_WIRE_BYTES
                        {
                            break;
                        }
                        if is_root && hist_sizes.insert(idx + 1) {
                            if let Ok(Some(h)) = guard.head_at_tree_size(&stream_id, idx + 1) {
                                historical_heads.push(h);
                            }
                        }
                        if hist_sizes.insert(c.tree_size) {
                            if let Ok(Some(h)) = guard.head_at_tree_size(&stream_id, c.tree_size) {
                                historical_heads.push(h);
                            }
                        }
                        accumulated_wire_bytes = accumulated_wire_bytes.saturating_add(c_len);
                        chunks.push(c);
                    }
                }
                if !chunks.is_empty() {
                    let total_bytes: u64 = chunks.iter().map(|c| c.wire_bytes.len() as u64).sum();
                    record_recent_transfer(
                        recent_transfers,
                        stream_id.clone(),
                        "up",
                        chunks.len() as u32,
                        total_bytes,
                    );
                }
                let mut preimage_map: HashMap<[u8; 32], String> = HashMap::new();
                for hh in &historical_heads {
                    for (h, edn) in db::collect_head_preimages(&guard, &hh.signature) {
                        preimage_map.entry(h).or_insert(edn);
                        if preimage_map.len() >= 24 {
                            break;
                        }
                    }
                }
                StreamWireResponse::Chunks {
                    stream_id,
                    chunks,
                    historical_heads,
                    preimages: preimage_map.into_iter().collect(),
                }
            };
            let _ = swarm.behaviour_mut().stream_rr.send_response(channel, resp);
        }
        StreamWireRequest::GetBlobChunks {
            merkle_root,
            chunk_indices,
        } => {
            let resp = {
                let guard = db::lock_shared_store(store_actor);
                let mut chunks = Vec::new();
                let mut accumulated_wire_bytes: usize = 0;
                for idx in chunk_indices.into_iter().take(16) {
                    if let Ok(c) = guard.reconstruct_blob_chunk(&merkle_root, idx) {
                        let c_len = c.wire_bytes.len();
                        if !chunks.is_empty()
                            && accumulated_wire_bytes.saturating_add(c_len)
                                > MAX_CHUNKS_RESPONSE_WIRE_BYTES
                        {
                            break;
                        }
                        accumulated_wire_bytes = accumulated_wire_bytes.saturating_add(c_len);
                        chunks.push(c);
                    }
                }
                if !chunks.is_empty() {
                    let total_bytes: u64 = chunks.iter().map(|c| c.wire_bytes.len() as u64).sum();
                    record_recent_transfer(
                        recent_transfers,
                        format!("blob:{}", graph_store::encode_b64(&merkle_root)),
                        "up",
                        chunks.len() as u32,
                        total_bytes,
                    );
                }
                StreamWireResponse::BlobChunks {
                    merkle_root,
                    chunks,
                }
            };
            let _ = swarm.behaviour_mut().stream_rr.send_response(channel, resp);
        }
        StreamWireRequest::PushHead {
            stream_id,
            head,
            from_tree_size,
            consistency_proof,
            peers_sample,
            is_source,
            preimages,
        } => {
            let _ = swarm
                .behaviour_mut()
                .stream_rr
                .send_response(channel, StreamWireResponse::Ack);

            let want_it = tracked
                .get(&stream_id)
                .map(|st| st.want_sync)
                .unwrap_or(false);
            if !want_it {
                return false;
            }

            let mut bad_head_auth = false;
            let mut missing_preimage_fetch = false;
            let (prev_ts, new_ts, missing) = {
                let mut guard = db::lock_shared_store(store_actor);
                if db::ingest_verified_wire_preimages(&guard, &preimages).is_err() {
                    bad_head_auth = true;
                }
                let prev_ts = guard
                    .stream_info(&stream_id)
                    .map(|i| i.tree_size)
                    .unwrap_or(0);
                let local_head = guard.latest_head(&stream_id).ok().flatten();
                let same_head = local_head.as_ref().is_some_and(|lh| {
                    lh.tree_size == head.tree_size
                        && lh.root_hash == head.root_hash
                        && lh.signature == head.signature
                });
                let proof_base_matches = !bad_head_auth
                    && (prev_ts == 0
                        || head.tree_size <= prev_ts
                        || (consistency_proof.is_some()
                            && (from_tree_size == 0 || from_tree_size == prev_ts)));
                if !same_head && proof_base_matches {
                    let eff_proof = if prev_ts > 0 && head.tree_size > prev_ts {
                        consistency_proof.as_deref()
                    } else {
                        None
                    };
                    if let Err(e) = guard.verify_and_accept_head(&head, eff_proof) {
                        if db::is_missing_preimage_store_error(&e) {
                            missing_preimage_fetch = true;
                        } else {
                            let is_bad = match e {
                                StoreError::InvalidSignature(_) => true,
                                StoreError::ForkDetected { .. } => {
                                    prev_ts == 0
                                        || head.tree_size <= prev_ts
                                        || (from_tree_size > 0 && from_tree_size == prev_ts)
                                }
                                _ => false,
                            };
                            if is_bad {
                                bad_head_auth = true;
                            }
                        }
                    }
                }
                let new_ts = guard
                    .stream_info(&stream_id)
                    .map(|i| i.tree_size)
                    .unwrap_or(0);
                let miss = guard.missing_chunk_indices(&stream_id).unwrap_or_default();
                (prev_ts, new_ts, miss)
            };

            if bad_head_auth {
                let now_ms = now_unix_ms();
                let e = peer_book.entry(peer).or_insert_with(|| PeerBookEntry {
                    addrs: Vec::new(),
                    is_relay: false,
                    last_seen: now,
                    last_dial_attempt: None,
                    fail_count: 0,
                    net_group: None,
                    score: 0.0,
                    score_updated_unix_ms: 0,
                });
                let new_sc = e.record_bad_auth_bytes(1024, now_ms);
                *peer_book_dirty = true;
                if new_sc <= NEG_SCORE_DISCONNECT_THRESHOLD {
                    let _ = swarm.disconnect_peer_id(peer);
                }
                return false;
            }

            let mut need_head_catchup = false;
            let mut sub_flag = false;
            let mut share_flag = false;
            let mut pushed_root_id: Option<[u8; 32]> = None;
            if let Some(st) = tracked.get_mut(&stream_id) {
                pushed_root_id = st.root_id;
                ingest_pex_peers(
                    swarm,
                    st,
                    &peers_sample,
                    local_peer_id,
                    peer_book,
                    peer_book_dirty,
                    kad_addrs,
                    allow_loopback,
                    now,
                );
                st.record_swarm_peer(local_peer_id, peer);
                let pushed_fresh = head.tree_size > prev_ts && new_ts > prev_ts;
                let missing_direct_source = is_source
                    && !st
                        .subscribed_upstreams
                        .values()
                        .any(|u| u.is_source && !(u.samples > 0 && u.ema_lag_ms >= 800.0));
                if let Some(u) = st.subscribed_upstreams.get_mut(&peer) {
                    u.is_source |= is_source;
                } else if st.subscribed_upstreams.len() < TARGET_PUSH_UPSTREAMS
                    || pushed_fresh
                    || missing_direct_source
                {
                    st.subscribed_upstreams.insert(
                        peer,
                        UpstreamMetrics {
                            ema_lag_ms: 0.0,
                            samples: 0,
                            last_pushed_tree_size: 0,
                            subscribed_at: now,
                            is_source,
                        },
                    );
                    if st.shared {
                        promote_pre_subscriptions(
                            swarm,
                            pre_subscriptions,
                            &stream_id,
                            st,
                            base_f_cap,
                            now,
                        );
                    }
                    let already_queued_for_peer = peer_head_queues
                        .get(&peer)
                        .is_some_and(|q| q.pending_map.contains_key(&stream_id))
                        || inflight_head_batches.values().any(|(p, entries)| {
                            *p == peer && entries.iter().any(|e| e.stream_id == stream_id)
                        });
                    if (pushed_fresh || is_source) && !already_queued_for_peer {
                        need_head_catchup = true;
                        sub_flag = true;
                        share_flag = st.shared;
                    }
                }

                // Arrival-time measurement across active upstreams
                match st.first_head_arrival {
                    None => {
                        st.first_head_arrival = Some((head.tree_size, peer, now));
                        if let Some(u) = st.subscribed_upstreams.get_mut(&peer) {
                            u.ema_lag_ms = if u.samples == 0 {
                                0.0
                            } else {
                                0.7 * u.ema_lag_ms
                            };
                            u.samples = u.samples.saturating_add(1);
                            u.last_pushed_tree_size = head.tree_size;
                        }
                    }
                    Some((prev_first_ts, first_peer, first_at)) => {
                        if head.tree_size > prev_first_ts {
                            for u in st.subscribed_upstreams.values_mut() {
                                if u.subscribed_at <= first_at
                                    && u.last_pushed_tree_size < prev_first_ts
                                {
                                    u.ema_lag_ms = if u.samples == 0 {
                                        1000.0
                                    } else {
                                        0.7 * u.ema_lag_ms + 0.3 * 1000.0
                                    };
                                    u.samples = u.samples.saturating_add(1);
                                }
                            }
                            st.first_head_arrival = Some((head.tree_size, peer, now));
                            if let Some(u) = st.subscribed_upstreams.get_mut(&peer) {
                                u.ema_lag_ms = if u.samples == 0 {
                                    0.0
                                } else {
                                    0.7 * u.ema_lag_ms
                                };
                                u.samples = u.samples.saturating_add(1);
                                u.last_pushed_tree_size = head.tree_size;
                            }
                        } else if head.tree_size == prev_first_ts && peer != first_peer {
                            let lag_ms = now.saturating_duration_since(first_at).as_secs_f64() * 1000.0;
                            if let Some(u) = st.subscribed_upstreams.get_mut(&peer) {
                                u.ema_lag_ms = if u.samples == 0 {
                                    lag_ms
                                } else {
                                    0.7 * u.ema_lag_ms + 0.3 * lag_ms
                                };
                                u.samples = u.samples.saturating_add(1);
                                u.last_pushed_tree_size = head.tree_size;
                            }
                        }
                    }
                }
                if st.subscribed_upstreams.len() > TARGET_PUSH_UPSTREAMS {
                    needs_fast_maint = true;
                }

                st.has_local_head = new_ts > 0;
                st.has_missing_chunks = !missing.is_empty();
                if new_ts >= head.tree_size {
                    let have_set = st.peer_chunks.entry(peer).or_default();
                    for &idx in &missing {
                        if idx < head.tree_size {
                            have_set.insert(idx);
                        }
                    }
                    if !missing.is_empty() {
                        if st.inflight_chunks.is_empty() {
                            let batch: Vec<u64> = missing
                                .iter()
                                .copied()
                                .filter(|idx| {
                                    *idx < head.tree_size
                                        && !st.inflight_indices.contains_key(idx)
                                        && !st
                                            .chunk_retry_backoff
                                            .get(idx)
                                            .is_some_and(|r| now < r.next_retry_at)
                                })
                                .take(4)
                                .collect();
                            if !batch.is_empty() {
                                for &idx in &batch {
                                    *st.inflight_indices.entry(idx).or_insert(0) += 1;
                                }
                                let est_bytes = (batch.len() as u64) * 16 * 1024;
                                let req_id = swarm.behaviour_mut().stream_rr.send_request(
                                    &peer,
                                    StreamWireRequest::GetChunks {
                                        stream_id: stream_id.clone(),
                                        chunk_indices: batch.clone(),
                                    },
                                );
                                st.inflight_chunks.insert(
                                    req_id,
                                    InflightChunkReq {
                                        peer,
                                        indices: batch,
                                        sent_at: now,
                                        hedged: false,
                                        est_bytes,
                                    },
                                );
                            }
                        }
                        needs_fast_maint = true;
                    }
                } else {
                    need_head_catchup = true;
                    sub_flag = st.subscribed_upstreams.len() < TARGET_PUSH_UPSTREAMS
                        || st.subscribed_upstreams.contains_key(&peer);
                    share_flag = st.shared;
                }
            }
            if pushed_root_id.is_some() {
                propagate_root_swarm_peer(tracked, local_peer_id, pushed_root_id, peer);
            }
            if new_ts != prev_ts {
                record_recent_transfer(recent_transfers, stream_id.clone(), "down", 0, 0);
                db::notify_local_stream(db_path, &stream_id);
            }

            if need_head_catchup || missing_preimage_fetch {
                let query_ts = if missing_preimage_fetch { 0 } else { new_ts };
                queue_get_head_dedup(
                    swarm,
                    peer_head_queues,
                    inflight_head_batches,
                    peer,
                    stream_id,
                    query_ts,
                    sub_flag,
                    share_flag,
                    true,
                );
                needs_fast_maint = true;
            }
        }
        StreamWireRequest::Unsubscribe { stream_ids } => {
            let _ = swarm
                .behaviour_mut()
                .stream_rr
                .send_response(channel, StreamWireResponse::Ack);
            for sid in stream_ids {
                if let Some(st) = tracked.get_mut(&sid) {
                    st.subscribers.remove(&peer);
                }
                if let Some(q) = pre_subscriptions.get_mut(&peer) {
                    q.retain(|e| e.stream_id != sid);
                }
            }
            if pre_subscriptions.get(&peer).is_some_and(|q| q.is_empty()) {
                pre_subscriptions.remove(&peer);
            }
            needs_fast_maint = true;
        }
        StreamWireRequest::GetPeers => {
            let mut peers: Vec<String> = swarm
                .connected_peers()
                .filter(|&&p| p != peer)
                .map(|p| p.to_string())
                .collect();
            if peers.len() > MAX_GET_PEERS_SAMPLE {
                let mut rng = rand::thread_rng();
                peers.shuffle(&mut rng);
                peers.truncate(MAX_GET_PEERS_SAMPLE);
            }
            let _ = swarm
                .behaviour_mut()
                .stream_rr
                .send_response(channel, StreamWireResponse::Peers { peers });
        }
        StreamWireRequest::PutRecord { key, value } => {
            kv_records.insert(key, value);
            let _ = swarm
                .behaviour_mut()
                .stream_rr
                .send_response(channel, StreamWireResponse::Ack);
        }
        StreamWireRequest::GetRecord { key } => {
            let value = kv_records.get(&key).cloned();
            let _ = swarm
                .behaviour_mut()
                .stream_rr
                .send_response(channel, StreamWireResponse::Record { key, value });
        }
    }
    needs_fast_maint
}

#[allow(clippy::too_many_arguments)]
pub(super) fn handle_inbound_response(
    swarm: &mut Swarm<SubverseBehaviour>,
    store_actor: &Arc<Mutex<GraphStore>>,
    db_path: &PathBuf,
    tracked: &mut HashMap<String, TrackedStream>,
    tracked_blobs: &mut HashMap<Hash, TrackedBlob>,
    pre_subscriptions: &mut HashMap<PeerId, VecDeque<PreSubEntry>>,
    explorer_probe_peers: &mut HashMap<String, PeerId>,
    local_peer_id: PeerId,
    relay_hubs: &HashMap<PeerId, Multiaddr>,
    relayed_for_others_clients: &HashMap<PeerId, tokio::time::Instant>,
    relayed_active_circuits: &HashMap<(PeerId, PeerId), usize>,
    peer_book: &mut HashMap<PeerId, PeerBookEntry>,
    peer_book_dirty: &mut bool,
    known_listen_addrs: &[Multiaddr],
    kad_addrs: &mut HashMap<PeerId, Vec<Multiaddr>>,
    peer_rtt_ms: &HashMap<PeerId, u32>,
    connected_since: &HashMap<PeerId, tokio::time::Instant>,
    ephemeral: bool,
    relay_server_mode: RelayServerMode,
    relay_active: bool,
    app_foreground: bool,
    allow_loopback: bool,
    fanout_cap_override: Option<usize>,
    max_peers_override: Option<usize>,
    kv_records: &mut HashMap<Vec<u8>, Vec<u8>>,
    pending_get_records: &mut HashMap<Vec<u8>, Vec<PendingKvGet>>,
    peer_head_queues: &mut HashMap<PeerId, PeerHeadQueue>,
    inflight_head_batches: &mut HashMap<OutboundRequestId, (PeerId, Vec<GetHeadEntry>)>,
    dial_cooldowns: &mut HashMap<PeerId, tokio::time::Instant>,
    evicted_peers: &HashMap<PeerId, tokio::time::Instant>,
    recent_transfers: &mut HashMap<String, (String, u32, u64, tokio::time::Instant)>,
    pending_head_pushes: &mut HashMap<PeerId, HashMap<String, StreamHead>>,
    inflight_head_pushes: &mut HashMap<OutboundRequestId, (PeerId, String, StreamHead)>,
    push_dial_cooldowns: &mut HashMap<PeerId, tokio::time::Instant>,
    peer: PeerId,
    request_id: OutboundRequestId,
    response: StreamWireResponse,
) -> bool {
    let mut needs_fast_maint = false;
    let now = tokio::time::Instant::now();
    let now_ms = now_unix_ms();
    let (net_snap, pow_snap) = current_platform_snapshots();
    let low_power_idle = is_low_power_idle(ephemeral, &pow_snap, app_foreground);
    let (_, base_max_peers) = compute_peer_budgets(&net_snap, &pow_snap, relay_active, app_foreground);
    let eff_max_peers = max_peers_override.unwrap_or(base_max_peers);
    let base_f_cap = fanout_cap_override.unwrap_or_else(|| {
        compute_downstream_fanout_cap(
            &net_snap,
            &pow_snap,
            relay_server_mode,
            relay_active,
            app_foreground,
        )
    });

    match response {
        StreamWireResponse::Heads { entries } => {
            let sent_entries = inflight_head_batches
                .remove(&request_id)
                .map(|(_, v)| v)
                .unwrap_or_default();
            flush_peer_head_queue(
                swarm,
                peer,
                peer_head_queues,
                inflight_head_batches,
                now,
            );
            let sent_map: HashMap<String, GetHeadEntry> = sent_entries
                .into_iter()
                .map(|e| (e.stream_id.clone(), e))
                .collect();

            let mut any_missing_to_schedule = false;
            let mut followup_head_queries: Vec<(String, u64, bool, bool)> = Vec::new();
            let mut bad_auth_penalty_bytes: usize = 0;

            for entry in entries {
                let HeadEntry {
                    stream_id,
                    up_to_date,
                    head,
                    have_chunks,
                    consistency_proof,
                    subscribed,
                    peers,
                    is_source,
                    preimages,
                } = entry;
                if !tracked.contains_key(&stream_id) && !sent_map.contains_key(&stream_id) {
                    continue;
                }
                let sent_req = sent_map.get(&stream_id);
                let sent_known_ts = sent_req.map(|r| r.known_tree_size);
                let asked_subscribe = sent_req.is_some_and(|r| r.subscribe);

                let st = tracked.entry(stream_id.clone()).or_default();
                st.synced_peers.insert(peer);
                st.head_fail_backoff.remove(&peer);
                ingest_pex_peers(
                    swarm,
                    st,
                    &peers,
                    local_peer_id,
                    peer_book,
                    peer_book_dirty,
                    kad_addrs,
                    allow_loopback,
                    now,
                );

                if subscribed {
                    st.rejected_subscribe_peers.remove(&peer);
                    if explorer_probe_peers.get(&stream_id).copied() == Some(peer) {
                        explorer_probe_peers.remove(&stream_id);
                    }
                    let u = st
                        .subscribed_upstreams
                        .entry(peer)
                        .or_insert(UpstreamMetrics {
                            ema_lag_ms: 0.0,
                            samples: 0,
                            last_pushed_tree_size: 0,
                            subscribed_at: now,
                            is_source,
                        });
                    u.is_source |= is_source;
                    if st.shared {
                        promote_pre_subscriptions(
                            swarm,
                            pre_subscriptions,
                            &stream_id,
                            st,
                            base_f_cap,
                            now,
                        );
                    }
                    if st.subscribed_upstreams.len() > TARGET_PUSH_UPSTREAMS {
                        needs_fast_maint = true;
                    }
                } else {
                    st.subscribed_upstreams.remove(&peer);
                    if asked_subscribe {
                        st.rejected_subscribe_peers.insert(peer, now);
                        if explorer_probe_peers.get(&stream_id).copied() == Some(peer) {
                            explorer_probe_peers.remove(&stream_id);
                        }
                        if st.subscribed_upstreams.len() < TARGET_PUSH_UPSTREAMS {
                            needs_fast_maint = true;
                        }
                    }
                }

                let (prev_ts, new_ts, missing) = {
                    let mut guard = db::lock_shared_store(store_actor);
                    let preimage_ok = db::ingest_verified_wire_preimages(&guard, &preimages).is_ok();
                    if !preimage_ok {
                        bad_auth_penalty_bytes = bad_auth_penalty_bytes.saturating_add(1024);
                    }
                    let prev_ts = guard
                        .stream_info(&stream_id)
                        .map(|i| i.tree_size)
                        .unwrap_or(0);
                    if !up_to_date && preimage_ok {
                        if let Some(ref remote_head) = head {
                            let local_head = guard.latest_head(&stream_id).ok().flatten();
                            let same_head = local_head.as_ref().is_some_and(|lh| {
                                lh.tree_size == remote_head.tree_size
                                    && lh.root_hash == remote_head.root_hash
                                    && lh.signature == remote_head.signature
                            });
                            let proof_base_matches = prev_ts == 0
                                || remote_head.tree_size <= prev_ts
                                || sent_known_ts == Some(prev_ts);
                            if !same_head && proof_base_matches {
                                let eff_proof = if prev_ts > 0 && remote_head.tree_size > prev_ts {
                                    consistency_proof.as_deref()
                                } else {
                                    None
                                };
                                if let Err(e) = guard.verify_and_accept_head(remote_head, eff_proof)
                                {
                                    let is_bad = match e {
                                        StoreError::InvalidSignature(_) => true,
                                        StoreError::ForkDetected { .. } => {
                                            prev_ts == 0
                                                || remote_head.tree_size <= prev_ts
                                                || (consistency_proof.is_some()
                                                    && sent_known_ts == Some(prev_ts))
                                        }
                                        StoreError::InvalidConsistencyProof { .. } => {
                                            consistency_proof.is_some()
                                                && sent_known_ts == Some(prev_ts)
                                        }
                                        _ => false,
                                    };
                                    if is_bad {
                                        bad_auth_penalty_bytes =
                                            bad_auth_penalty_bytes.saturating_add(1024);
                                    }
                                }
                            }
                        }
                    }
                    let new_ts = guard
                        .stream_info(&stream_id)
                        .map(|i| i.tree_size)
                        .unwrap_or(0);
                    let miss = guard.missing_chunk_indices(&stream_id).unwrap_or_default();
                    (prev_ts, new_ts, miss)
                };

                let mut propagate_rid: Option<[u8; 32]> = None;
                if up_to_date {
                    if new_ts > 0 {
                        st.record_swarm_peer(local_peer_id, peer);
                        propagate_rid = st.root_id;
                        let have_set = st.peer_chunks.entry(peer).or_default();
                        for &idx in &missing {
                            if idx < new_ts {
                                have_set.insert(idx);
                            }
                        }
                    }
                } else {
                    let have_set: HashSet<u64> = have_chunks.into_iter().collect();
                    if !have_set.is_empty() || head.is_some() {
                        st.record_swarm_peer(local_peer_id, peer);
                        propagate_rid = st.root_id;
                    }
                    st.peer_chunks.insert(peer, have_set);
                }

                st.has_local_head = new_ts > 0;
                st.has_missing_chunks = !missing.is_empty();
                if new_ts > prev_ts {
                    st.dht_backoff_step = 0;
                    st.chunk_retry_backoff.clear();
                    for (&up_pid, u) in st.subscribed_upstreams.iter_mut() {
                        if up_pid != peer
                            && now.saturating_duration_since(u.subscribed_at) >= HEDGE_MIN_DELAY
                            && u.last_pushed_tree_size < new_ts
                        {
                            u.ema_lag_ms = if u.samples == 0 {
                                1000.0
                            } else {
                                0.7 * u.ema_lag_ms + 0.3 * 1000.0
                            };
                            u.samples = u.samples.saturating_add(1);
                            u.last_pushed_tree_size = new_ts;
                        }
                    }
                    st.first_head_arrival = Some((new_ts, peer, now));
                    if let Some(u) = st.subscribed_upstreams.get_mut(&peer) {
                        u.ema_lag_ms = if u.samples == 0 {
                            0.0
                        } else {
                            0.7 * u.ema_lag_ms
                        };
                        u.samples = u.samples.saturating_add(1);
                        u.last_pushed_tree_size = new_ts;
                    } else if !asked_subscribe && !st.rejected_subscribe_peers.contains_key(&peer) {
                        followup_head_queries.push((stream_id.clone(), new_ts, true, st.shared));
                    }
                    if st.subscribed_upstreams.len() > TARGET_PUSH_UPSTREAMS {
                        needs_fast_maint = true;
                    }
                }
                let has_eligible = missing.iter().any(|idx| {
                    !st.chunk_retry_backoff
                        .get(idx)
                        .is_some_and(|r| now < r.next_retry_at)
                });
                if has_eligible {
                    any_missing_to_schedule = true;
                    needs_fast_maint = true;
                }
                if !st.has_local_head
                    && st.last_dht_query.is_none()
                    && !any_inflight_or_queued_head_for_stream(
                        &stream_id,
                        peer_head_queues,
                        inflight_head_batches,
                    )
                {
                    needs_fast_maint = true;
                }
                if new_ts != prev_ts {
                    record_recent_transfer(recent_transfers, stream_id.clone(), "down", 0, 0);
                    db::notify_local_stream(db_path, &stream_id);
                }
                if let Some(ref remote_head) = head {
                    if new_ts > 0
                        && remote_head.tree_size > new_ts
                        && sent_known_ts != Some(new_ts)
                    {
                        followup_head_queries.push((
                            stream_id,
                            new_ts,
                            st.subscribed_upstreams.len() < TARGET_PUSH_UPSTREAMS
                                || st.subscribed_upstreams.contains_key(&peer),
                            st.shared,
                        ));
                    }
                }
                if propagate_rid.is_some() {
                    propagate_root_swarm_peer(tracked, local_peer_id, propagate_rid, peer);
                }
            }

            if bad_auth_penalty_bytes > 0 {
                let e = peer_book.entry(peer).or_insert_with(|| PeerBookEntry {
                    addrs: Vec::new(),
                    is_relay: false,
                    last_seen: now,
                    last_dial_attempt: None,
                    fail_count: 0,
                    net_group: None,
                    score: 0.0,
                    score_updated_unix_ms: 0,
                });
                let new_sc = e.record_bad_auth_bytes(bad_auth_penalty_bytes, now_ms);
                *peer_book_dirty = true;
                if new_sc <= NEG_SCORE_DISCONNECT_THRESHOLD {
                    let _ = swarm.disconnect_peer_id(peer);
                    return true;
                }
            }

            for (sid, kts, sub, sh) in followup_head_queries {
                queue_get_head_dedup(
                    swarm,
                    peer_head_queues,
                    inflight_head_batches,
                    peer,
                    sid,
                    kts,
                    sub,
                    sh,
                    true,
                );
            }

            if any_missing_to_schedule {
                let _ = schedule_fair_chunk_downloads(
                    swarm,
                    store_actor,
                    tracked,
                    pre_subscriptions,
                    local_peer_id,
                    relay_hubs,
                    relayed_for_others_clients,
                    relayed_active_circuits,
                    kad_addrs,
                    peer_book,
                    known_listen_addrs,
                    allow_loopback,
                    peer_rtt_ms,
                    connected_since,
                    dial_cooldowns,
                    evicted_peers,
                    eff_max_peers,
                    low_power_idle,
                    now,
                );
            }
        }
        StreamWireResponse::Chunks {
            stream_id,
            chunks,
            historical_heads,
            preimages,
        } => {
            let requested_indices = if let Some(st) = tracked.get_mut(&stream_id) {
                st.release_inflight_chunk_req(&request_id)
                    .map(|r| r.indices)
                    .unwrap_or_default()
            } else {
                Vec::new()
            };

            let (
                new_ts,
                latest_head_to_forward,
                remaining_missing,
                ingested_indices,
                failed_chunks,
                good_bytes,
                bad_auth_bytes,
            ) = {
                let mut guard = db::lock_shared_store(store_actor);
                let mut bad_bytes: usize = 0;
                if db::ingest_verified_wire_preimages(&guard, &preimages).is_err() {
                    bad_bytes = bad_bytes.saturating_add(1024);
                }
                let is_root = guard
                    .stream_info(&stream_id)
                    .map(|i| i.kind == "root")
                    .unwrap_or(false);
                let needed_proof_sizes: HashSet<u64> =
                    chunks.iter().map(|c| c.tree_size).collect();
                let pre_chunks_ts = guard
                    .stream_info(&stream_id)
                    .map(|i| i.tree_size)
                    .unwrap_or(0);
                for h in &historical_heads {
                    if (is_root || needed_proof_sizes.contains(&h.tree_size))
                        && (pre_chunks_ts == 0 || h.tree_size <= pre_chunks_ts)
                    {
                        if let Err(e) = guard.verify_and_accept_head(h, None) {
                            if matches!(
                                e,
                                StoreError::InvalidSignature(_) | StoreError::ForkDetected { .. }
                            ) {
                                bad_bytes = bad_bytes.saturating_add(1024);
                            }
                        }
                    }
                }
                let mut ingested = Vec::new();
                let mut failed = Vec::new();
                let mut good: usize = 0;
                for chunk in &chunks {
                    let already_had = guard
                        .have_chunk_indices(&stream_id)
                        .ok()
                        .is_some_and(|v| v.contains(&chunk.chunk_index));
                    let had_known_head = guard
                        .has_verified_root_at_tree_size(&stream_id, chunk.tree_size)
                        .unwrap_or(false);
                    match guard.ingest_verified_chunk(chunk, None) {
                        Ok(()) => {
                            ingested.push(chunk.chunk_index);
                            if !already_had {
                                good = good.saturating_add(chunk.wire_bytes.len());
                            }
                        }
                        Err(e) => {
                            if is_bad_auth_store_error(&e, had_known_head) {
                                bad_bytes = bad_bytes.saturating_add(chunk.wire_bytes.len().max(1024));
                            }
                            failed.push((chunk.chunk_index, e.to_string()));
                        }
                    }
                }
                let new_ts = guard
                    .stream_info(&stream_id)
                    .map(|i| i.tree_size)
                    .unwrap_or(0);
                let latest = guard.latest_head(&stream_id).ok().flatten();
                let miss = guard.missing_chunk_indices(&stream_id).unwrap_or_default();
                (new_ts, latest, miss, ingested, failed, good, bad_bytes)
            };

            if good_bytes > 0 || bad_auth_bytes > 0 {
                let e = peer_book.entry(peer).or_insert_with(|| PeerBookEntry {
                    addrs: Vec::new(),
                    is_relay: false,
                    last_seen: now,
                    last_dial_attempt: None,
                    fail_count: 0,
                    net_group: None,
                    score: 0.0,
                    score_updated_unix_ms: 0,
                });
                if good_bytes > 0 {
                    e.record_good_bytes(good_bytes, now_ms);
                }
                if bad_auth_bytes > 0 {
                    let new_sc = e.record_bad_auth_bytes(bad_auth_bytes, now_ms);
                    if new_sc <= NEG_SCORE_DISCONNECT_THRESHOLD {
                        let _ = swarm.disconnect_peer_id(peer);
                    }
                }
                *peer_book_dirty = true;
            }

            let total_ingested_wire_bytes: usize = chunks
                .iter()
                .filter(|c| ingested_indices.contains(&c.chunk_index))
                .map(|c| c.wire_bytes.len())
                .sum();
            if !ingested_indices.is_empty() {
                record_recent_transfer(
                    recent_transfers,
                    stream_id.clone(),
                    "down",
                    ingested_indices.len() as u32,
                    total_ingested_wire_bytes as u64,
                );
                db::notify_local_stream(db_path, &stream_id);
            }

            let ahead_chunk_indices: HashSet<u64> = chunks
                .iter()
                .filter(|c| c.tree_size > new_ts)
                .map(|c| c.chunk_index)
                .collect();
            let mut need_fresh_head_from_peer: Option<(bool, bool)> = None;

            if let Some(st) = tracked.get_mut(&stream_id) {
                if total_ingested_wire_bytes > 0 {
                    st.add_recent_bytes(total_ingested_wire_bytes, now);
                }
                for &idx in &ingested_indices {
                    st.chunk_retry_backoff.remove(&idx);
                }
                for (idx, err_msg) in &failed_chunks {
                    if ahead_chunk_indices.contains(idx) {
                        need_fresh_head_from_peer = Some((
                            st.subscribed_upstreams.len() < TARGET_PUSH_UPSTREAMS,
                            st.shared,
                        ));
                        continue;
                    }
                    let entry = st.chunk_retry_backoff.entry(*idx).or_insert(ChunkRetryState {
                        failures: 0,
                        next_retry_at: now,
                    });
                    entry.failures = entry.failures.saturating_add(1);
                    let delay = chunk_retry_backoff_delay(entry.failures);
                    entry.next_retry_at = now + delay;
                    if entry.failures == 1 {
                        eprintln!(
                            "⚠️ p2p: failed to ingest chunk {idx} of stream '{stream_id}' from {peer}: {err_msg} (backing off {}s)",
                            delay.as_secs()
                        );
                    }
                }
                let returned_indices: HashSet<u64> =
                    chunks.iter().map(|c| c.chunk_index).collect();
                let prefix_truncated_after = if !chunks.is_empty() {
                    let last_ret = requested_indices
                        .iter()
                        .rposition(|idx| returned_indices.contains(idx));
                    match last_ret {
                        Some(pos)
                            if pos + 1 < requested_indices.len()
                                && requested_indices[..=pos]
                                    .iter()
                                    .all(|idx| returned_indices.contains(idx)) =>
                        {
                            Some(pos)
                        }
                        _ => None,
                    }
                } else {
                    None
                };
                let remaining_set: HashSet<u64> = remaining_missing.iter().copied().collect();
                for (pos, &req_idx) in requested_indices.iter().enumerate() {
                    if prefix_truncated_after.is_some_and(|cut| pos > cut) {
                        continue;
                    }
                    if remaining_set.contains(&req_idx) && !returned_indices.contains(&req_idx) {
                        if let Some(peer_set) = st.peer_chunks.get_mut(&peer) {
                            peer_set.remove(&req_idx);
                        }
                        let entry = st.chunk_retry_backoff.entry(req_idx).or_insert(ChunkRetryState {
                            failures: 0,
                            next_retry_at: now,
                        });
                        entry.failures = entry.failures.saturating_add(1);
                        entry.next_retry_at = now + chunk_retry_backoff_delay(entry.failures);
                    }
                }

                st.has_local_head = new_ts > 0;
                st.has_missing_chunks = !remaining_missing.is_empty();
                if !ingested_indices.is_empty() {
                    st.dht_backoff_step = 0;
                }
                let any_eligible_remaining = remaining_missing.iter().any(|idx| {
                    !st.chunk_retry_backoff
                        .get(idx)
                        .is_some_and(|r| now < r.next_retry_at)
                });
                needs_fast_maint = any_eligible_remaining && !ingested_indices.is_empty();
                if st.shared
                    && st.provide_dht
                    && st.has_local_head
                    && !st.has_missing_chunks
                    && !st.providing_started
                {
                    let dht_key = RecordKey::new(&derive_dht_key(&stream_id));
                    if swarm.behaviour_mut().kad.start_providing(dht_key).is_ok() {
                        st.providing_started = true;
                    }
                }
                if st.shared && !st.has_missing_chunks {
                    if let Some(head) = latest_head_to_forward {
                        dispatch_or_queue_head_push(
                            swarm,
                            store_actor,
                            st,
                            &stream_id,
                            &head,
                            Some(peer),
                            false,
                            local_peer_id,
                            relay_hubs,
                            kad_addrs,
                            peer_book,
                            known_listen_addrs,
                            allow_loopback,
                            pending_head_pushes,
                            inflight_head_pushes,
                            push_dial_cooldowns,
                        );
                    }
                }
            }

            if let Some((want_sub, share_flag)) = need_fresh_head_from_peer {
                queue_get_head_dedup(
                    swarm,
                    peer_head_queues,
                    inflight_head_batches,
                    peer,
                    stream_id.clone(),
                    new_ts,
                    want_sub,
                    share_flag,
                    true,
                );
                needs_fast_maint = true;
            }

            if !ingested_indices.is_empty() {
                let _ = schedule_fair_chunk_downloads(
                    swarm,
                    store_actor,
                    tracked,
                    pre_subscriptions,
                    local_peer_id,
                    relay_hubs,
                    relayed_for_others_clients,
                    relayed_active_circuits,
                    kad_addrs,
                    peer_book,
                    known_listen_addrs,
                    allow_loopback,
                    peer_rtt_ms,
                    connected_since,
                    dial_cooldowns,
                    evicted_peers,
                    eff_max_peers,
                    low_power_idle,
                    now,
                );
            }
        }
        StreamWireResponse::Busy { stream_id, peers } => {
            if let Some(st) = tracked.get_mut(&stream_id) {
                let _ = st.release_inflight_chunk_req(&request_id);
                st.peer_chunks.remove(&peer);
                st.rejected_subscribe_peers.insert(peer, now);
                ingest_pex_peers(
                    swarm,
                    st,
                    &peers,
                    local_peer_id,
                    peer_book,
                    peer_book_dirty,
                    kad_addrs,
                    allow_loopback,
                    now,
                );
            }
            let _ = schedule_fair_chunk_downloads(
                swarm,
                store_actor,
                tracked,
                pre_subscriptions,
                local_peer_id,
                relay_hubs,
                relayed_for_others_clients,
                relayed_active_circuits,
                kad_addrs,
                peer_book,
                known_listen_addrs,
                allow_loopback,
                peer_rtt_ms,
                connected_since,
                dial_cooldowns,
                evicted_peers,
                eff_max_peers,
                low_power_idle,
                now,
            );
            needs_fast_maint = true;
        }
        StreamWireResponse::BlobChunks {
            merkle_root,
            chunks,
        } => {
            if let Some(tb) = tracked_blobs.get_mut(&merkle_root) {
                if let Some((_, indices)) = tb.inflight_chunks.remove(&request_id) {
                    for idx in indices {
                        tb.inflight_indices.remove(&idx);
                    }
                }
                if chunks.is_empty() {
                    tb.queried_empty_peers.insert(peer);
                } else {
                    let mut ingested_any = false;
                    let mut ingested_bytes: usize = 0;
                    let mut bad_bytes: usize = 0;
                    {
                        let guard = db::lock_shared_store(store_actor);
                        for c in &chunks {
                            match guard.ingest_blob_chunk(c) {
                                Ok(newly_inserted) => {
                                    ingested_any = true;
                                    if newly_inserted {
                                        ingested_bytes =
                                            ingested_bytes.saturating_add(c.wire_bytes.len());
                                    }
                                }
                                Err(e) => {
                                    if is_bad_auth_store_error(&e, true) {
                                        bad_bytes = bad_bytes.saturating_add(c.wire_bytes.len().max(1024));
                                    }
                                }
                            }
                        }
                    }
                    if ingested_bytes > 0 || bad_bytes > 0 {
                        let e = peer_book.entry(peer).or_insert_with(|| PeerBookEntry {
                            addrs: Vec::new(),
                            is_relay: false,
                            last_seen: now,
                            last_dial_attempt: None,
                            fail_count: 0,
                            net_group: None,
                            score: 0.0,
                            score_updated_unix_ms: 0,
                        });
                        if ingested_bytes > 0 {
                            e.record_good_bytes(ingested_bytes, now_ms);
                        }
                        if bad_bytes > 0 {
                            let new_sc = e.record_bad_auth_bytes(bad_bytes, now_ms);
                            if new_sc <= NEG_SCORE_DISCONNECT_THRESHOLD {
                                let _ = swarm.disconnect_peer_id(peer);
                            }
                        }
                        *peer_book_dirty = true;
                    }
                    if ingested_any {
                        let wire_total: usize = chunks.iter().map(|c| c.wire_bytes.len()).sum();
                        tb.add_recent_bytes(wire_total, now);
                        record_recent_transfer(
                            recent_transfers,
                            format!("blob:{}", graph_store::encode_b64(&merkle_root)),
                            "down",
                            chunks.len() as u32,
                            wire_total as u64,
                        );
                        tb.version = tb.version.wrapping_add(1);
                        tb.waiters.retain(|tx| tx.send(tb.version).is_ok());
                    }
                }
                dispatch_blob_batches(swarm, store_actor, merkle_root, tb, peer_book);
                if !tb.wanted_chunks.is_empty() {
                    needs_fast_maint = true;
                }
            }
        }
        StreamWireResponse::Peers { peers } => {
            if let Some(hub_base) = relay_hubs.get(&peer) {
                let mut shuffled = peers;
                let mut rng = rand::thread_rng();
                shuffled.shuffle(&mut rng);
                for p_str in shuffled {
                    let Ok(other_pid) = p_str.parse::<PeerId>() else {
                        continue;
                    };
                    if other_pid == local_peer_id || other_pid == peer {
                        continue;
                    }
                    let mut circuit = hub_base.clone();
                    circuit.push(Protocol::P2p(peer));
                    circuit.push(Protocol::P2pCircuit);
                    circuit.push(Protocol::P2p(other_pid));
                    add_kad_peer_addr_bounded(
                        swarm,
                        kad_addrs,
                        other_pid,
                        circuit,
                        allow_loopback,
                    );
                }
            }
        }
        StreamWireResponse::Record { key, value } => {
            if let Some(val) = value {
                kv_records.insert(key.clone(), val.clone());
                if let Some(waiters) = pending_get_records.remove(&key) {
                    for w in waiters {
                        let _ = w.reply.send(Some(val.clone()));
                    }
                }
            } else {
                finish_failed_kv_req(pending_get_records, Some(&key), request_id);
            }
        }
        StreamWireResponse::Ack => {
            if let Some((ack_peer, sid, ack_head)) = inflight_head_pushes.remove(&request_id) {
                if let Some(st) = tracked.get_mut(&sid) {
                    if let Some(sub) = st.subscribers.get_mut(&ack_peer) {
                        sub.known_tree_size = sub.known_tree_size.max(ack_head.tree_size);
                        sub.disconnected_at = None;
                    }
                }
            }
            if inflight_head_batches.remove(&request_id).is_some() {
                flush_peer_head_queue(swarm, peer, peer_head_queues, inflight_head_batches, now);
            }
            for st in tracked.values_mut() {
                let _ = st.release_inflight_chunk_req(&request_id);
            }
            for tb in tracked_blobs.values_mut() {
                if let Some((_, indices)) = tb.inflight_chunks.remove(&request_id) {
                    for idx in indices {
                        tb.inflight_indices.remove(&idx);
                    }
                }
            }
        }
        StreamWireResponse::Error(_) => {
            if let Some((req_peer, sent_entries)) = inflight_head_batches.remove(&request_id) {
                flush_peer_head_queue(swarm, req_peer, peer_head_queues, inflight_head_batches, now);
                for ge in sent_entries {
                    tracked
                        .entry(ge.stream_id)
                        .or_default()
                        .synced_peers
                        .insert(req_peer);
                }
            }
            for st in tracked.values_mut() {
                let _ = st.release_inflight_chunk_req(&request_id);
            }
            for tb in tracked_blobs.values_mut() {
                if let Some((_, indices)) = tb.inflight_chunks.remove(&request_id) {
                    for idx in indices {
                        tb.inflight_indices.remove(&idx);
                    }
                }
            }
        }
    }
    needs_fast_maint
}

#[allow(clippy::too_many_arguments)]
fn demote_duplicate_volunteer_relays(
    swarm: &mut libp2p::Swarm<SubverseBehaviour>,
    relay_hubs: &mut HashMap<PeerId, Multiaddr>,
    explicit_relay_hubs: &HashSet<PeerId>,
    relay_peer_labels: &mut HashMap<PeerId, String>,
    confirmed_relay_reservations: &mut HashMap<PeerId, tokio::time::Instant>,
    active_circuit_listeners: &mut HashMap<PeerId, ListenerId>,
    connected_endpoints: &HashMap<PeerId, Multiaddr>,
    peer_book: &HashMap<PeerId, PeerBookEntry>,
    allow_loopback: bool,
) {
    let evict = find_duplicate_volunteer_relays(
        relay_hubs,
        explicit_relay_hubs,
        connected_endpoints,
        peer_book,
        confirmed_relay_reservations,
        allow_loopback,
        |pid| swarm.is_connected(pid),
    );
    for pid in evict {
        relay_hubs.remove(&pid);
        relay_peer_labels.remove(&pid);
        confirmed_relay_reservations.remove(&pid);
        if let Some(lid) = active_circuit_listeners.remove(&pid) {
            let _ = swarm.remove_listener(lid);
        }
    }
}

