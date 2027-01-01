use super::*;
use std::future::IntoFuture;

#[test]
fn volunteer_relay_policy_enforces_ac_unmetered_and_reachability() {
    let public_v6: Vec<Multiaddr> = vec!["/ip6/2001:db8:1:1::100/tcp/41017".parse().unwrap()];
    let local_v6: Vec<Multiaddr> = vec![
        "/ip6/::1/tcp/41017".parse().unwrap(),
        "/ip6/fe80::1/tcp/41017".parse().unwrap(),
        "/ip6/fd00::1/tcp/41017".parse().unwrap(),
    ];
    let unmetered = NetworkSnapshot {
        online: true,
        metered: false,
        saver: false,
        kind: Some("wifi".to_string()),
    };
    let metered = NetworkSnapshot {
        online: true,
        metered: true,
        saver: false,
        kind: Some("cellular".to_string()),
    };
    let ac_desktop = PowerSnapshot {
        source: "ac".to_string(),
        level: None,
        charging: false,
        saver: false,
    };
    let phone_charging = PowerSnapshot {
        source: "ac".to_string(),
        level: Some(45),
        charging: true,
        saver: false,
    };
    let phone_battery = PowerSnapshot {
        source: "battery".to_string(),
        level: Some(95),
        charging: false,
        saver: false,
    };

    // Eligible: global IPv6 + unmetered + AC/charging
    assert!(evaluate_volunteer_relay(
        RelayServerMode::Auto,
        &autonat::NatStatus::Unknown,
        &public_v6,
        &unmetered,
        &ac_desktop
    ));
    assert!(evaluate_volunteer_relay(
        RelayServerMode::Auto,
        &autonat::NatStatus::Unknown,
        &public_v6,
        &unmetered,
        &phone_charging
    ));
    // Not eligible on battery (even at 95%)
    assert!(!evaluate_volunteer_relay(
        RelayServerMode::Auto,
        &autonat::NatStatus::Unknown,
        &public_v6,
        &unmetered,
        &phone_battery
    ));
    // Not eligible on metered cellular
    assert!(!evaluate_volunteer_relay(
        RelayServerMode::Auto,
        &autonat::NatStatus::Unknown,
        &public_v6,
        &metered,
        &phone_charging
    ));
    // Not eligible if only link-local / ULA / loopback IPv6 and AutoNAT Unknown
    assert!(!evaluate_volunteer_relay(
        RelayServerMode::Auto,
        &autonat::NatStatus::Unknown,
        &local_v6,
        &unmetered,
        &ac_desktop
    ));
    // Eligible if AutoNAT confirms Public even without global IPv6
    assert!(evaluate_volunteer_relay(
        RelayServerMode::Auto,
        &autonat::NatStatus::Public("/ip4/1.2.3.4/tcp/41017".parse().unwrap()),
        &local_v6,
        &unmetered,
        &ac_desktop
    ));
    // Explicit Always / Never overrides
    assert!(evaluate_volunteer_relay(
        RelayServerMode::Always,
        &autonat::NatStatus::Private,
        &local_v6,
        &metered,
        &phone_battery
    ));
    assert!(!evaluate_volunteer_relay(
        RelayServerMode::Never,
        &autonat::NatStatus::Public("/ip4/1.2.3.4/tcp/41017".parse().unwrap()),
        &public_v6,
        &unmetered,
        &ac_desktop
    ));
}

#[test]
fn peer_refresh_network_rebinds_and_updates_runtime_info() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let listen_list: coll::List =
            vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()].into_iter().collect();
        let cfg = assoc::Association::derive_iter([
            (fit!("listen"), listen_list.fit()),
            (fit!("mdns"), false.fit()),
            (fit!("db"), ":memory:".to_string().fit()),
        ])
        .fit();
        let peer = peer_start(cfg).into_future().await.expect("peer_start");
        let info1 = peer_runtime_info(peer.clone())
            .into_future()
            .await
            .expect("info1");
        assert!(!info1.listen_addrs.is_empty());
        assert_eq!(info1.relay_role, "client");

        let _ = peer_refresh_network(peer.clone())
            .into_future()
            .await
            .expect("refresh");
        tokio::time::sleep(Duration::from_millis(250)).await;

        let info2 = peer_runtime_info(peer.clone())
            .into_future()
            .await
            .expect("info2");
        assert!(!info2.listen_addrs.is_empty());
        assert_ne!(
            info1.listen_addrs, info2.listen_addrs,
            "ephemeral port should rebind after RefreshNetwork"
        );
    });
}

#[test]
fn sparse_mesh_discovers_peers_and_relay_role() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let mk_peer = |relay_always: bool| {
            let listen_list: coll::List =
                vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()].into_iter().collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("relay-server"), relay_always.fit()),
                (fit!("db"), ":memory:".to_string().fit()),
            ])
            .fit()
        };

        let hub = peer_start(mk_peer(true)).into_future().await.expect("hub");
        let hub_info = peer_runtime_info(hub.clone()).into_future().await.expect("hub_info");
        assert_eq!(hub_info.relay_role, "dedicated");
        let hub_addr = hub_info.listen_addrs[0].clone();

        let mut clients = Vec::new();
        for _ in 0..4 {
            let c = peer_start(mk_peer(false)).into_future().await.expect("client");
            let _ = peer_relay(c.clone(), hub_addr.clone().fit()).into_future().await.expect("relay");
            clients.push(c);
        }

        tokio::time::sleep(Duration::from_millis(1500)).await;

        let c0_info = peer_runtime_info(clients[0].clone())
            .into_future()
            .await
            .expect("c0_info");
        assert!(
            c0_info.known_peer_count >= 1,
            "peer_book should track discovered peers, got {}",
            c0_info.known_peer_count
        );
        assert!(
            !c0_info.connected_peers.is_empty(),
            "client should be connected to hub/peers"
        );
    });
}

#[test]
fn kad_address_hygiene_filters_unroutable_and_caps_per_peer() {
    let bad_ll: Multiaddr = "/ip6/fe80::94cd:20ff:fe14:5953/tcp/41017".parse().unwrap();
    let bad_site: Multiaddr = "/ip6/fec0::dcc2:dcab:8a8a:50b1/udp/53037/quic-v1".parse().unwrap();
    let bad_emu: Multiaddr = "/ip4/10.0.2.15/tcp/43283".parse().unwrap();
    let loopback: Multiaddr = "/ip4/127.0.0.1/tcp/41017".parse().unwrap();
    let lan: Multiaddr = "/ip4/192.168.1.207/tcp/41017".parse().unwrap();
    let global_v6: Multiaddr = "/ip6/2001:db8:1:1::100/tcp/41017".parse().unwrap();
    let circuit: Multiaddr = "/ip6/2001:db8:1:1::100/tcp/41017/p2p/12D3KooWSzbmPza1j2VhuQr6MoehRN6HcZv2mT7SMzjFJD8gyE51/p2p-circuit".parse().unwrap();

    assert!(!is_routable_multiaddr(&bad_ll, false));
    assert!(!is_routable_multiaddr(&bad_site, false));
    assert!(!is_routable_multiaddr(&bad_emu, false));
    assert!(!is_routable_multiaddr(&loopback, false));
    assert!(is_routable_multiaddr(&loopback, true));
    assert!(is_routable_multiaddr(&lan, false));
    assert!(is_routable_multiaddr(&global_v6, false));
    assert!(is_routable_multiaddr(&circuit, false));

    let mut inputs = vec![bad_ll, bad_site, bad_emu, loopback, circuit.clone(), lan.clone(), global_v6.clone()];
    for port in 41018u16..41030u16 {
        inputs.push(format!("/ip4/192.168.1.207/tcp/{port}").parse().unwrap());
    }
    let capped = prioritize_and_cap_addrs(inputs, false, MAX_KAD_ADDRS_PER_PEER);
    assert_eq!(capped.len(), MAX_KAD_ADDRS_PER_PEER);
    assert_eq!(capped[0], global_v6);
    assert_eq!(capped[1], lan);
    assert!(
        capped.contains(&circuit),
        "reserved circuit budget must preserve /p2p-circuit fallback alongside direct addrs"
    );
}

#[test]
fn quic_preferred_within_tier_and_roaming_addrs_retained() {
    let tcp_v6: Multiaddr = "/ip6/2001:db8:1:1::100/tcp/41017".parse().unwrap();
    let quic_v6: Multiaddr = "/ip6/2001:db8:1:1::100/udp/41017/quic-v1".parse().unwrap();
    let tcp_lan: Multiaddr = "/ip4/192.168.1.20/tcp/41017".parse().unwrap();
    let quic_lan: Multiaddr = "/ip4/192.168.1.20/udp/41017/quic-v1".parse().unwrap();
    let pid = PeerId::random();

    let ranked = prioritize_and_cap_addrs(
        vec![tcp_v6.clone(), quic_v6.clone(), tcp_lan.clone(), quic_lan.clone()],
        false,
        MAX_KAD_ADDRS_PER_PEER,
    );
    assert_eq!(ranked[0], quic_v6);
    assert_eq!(ranked[1], tcp_v6);
    assert_eq!(ranked[2], quic_lan);
    assert_eq!(ranked[3], tcp_lan);

    let dialed = build_dial_addrs_for_peer(
        pid,
        &[tcp_v6.clone(), quic_v6.clone()],
        None,
        &[],
        false,
    );
    assert!(is_quic_multiaddr(&dialed[0]));

    let mut book: HashMap<PeerId, PeerBookEntry> = HashMap::new();
    let now = tokio::time::Instant::now();
    let _ = upsert_peer_book(&mut book, pid, vec![quic_lan.clone()], None, now, true, false);
    let _ = upsert_peer_book(&mut book, pid, vec![quic_v6.clone()], None, now, true, false);
    let retained = &book.get(&pid).unwrap().addrs;
    assert!(retained.contains(&quic_v6));
    assert!(retained.contains(&quic_lan), "prior roaming address must be retained");
}

#[test]
fn power_aware_budgets_and_idle_delays_quiet_down_on_battery_background() {
    let wifi = NetworkSnapshot {
        online: true,
        metered: false,
        saver: false,
        kind: Some("wifi".to_string()),
    };
    let bat = PowerSnapshot {
        source: "battery".to_string(),
        level: Some(80),
        charging: false,
        saver: false,
    };
    let ac = PowerSnapshot {
        source: "ac".to_string(),
        level: Some(80),
        charging: true,
        saver: false,
    };

    assert_eq!(compute_peer_budgets(&wifi, &bat, false, false), (0, 6));
    assert_eq!(compute_peer_budgets(&wifi, &bat, false, true), (0, 24));
    assert_eq!(compute_peer_budgets(&wifi, &ac, false, false), (0, 64));
    assert_eq!(compute_peer_budgets(&wifi, &ac, true, false), (0, 128));
    let metered = NetworkSnapshot {
        online: true,
        metered: true,
        saver: false,
        kind: Some("cellular".to_string()),
    };
    assert_eq!(compute_peer_budgets(&metered, &ac, false, true), (0, 12));
    assert_eq!(
        compute_downstream_fanout_cap(&wifi, &ac, RelayServerMode::Always, true, true),
        32
    );
    assert_eq!(
        compute_downstream_fanout_cap(&wifi, &ac, RelayServerMode::Never, false, true),
        16
    );
    assert_eq!(
        compute_downstream_fanout_cap(&wifi, &bat, RelayServerMode::Never, false, true),
        4
    );
    assert_eq!(
        compute_downstream_fanout_cap(&metered, &ac, RelayServerMode::Never, false, true),
        0
    );
    assert_eq!(
        compute_downstream_fanout_cap(&wifi, &bat, RelayServerMode::Never, false, false),
        0
    );
    assert_eq!(
        desired_inbound_relay_slots(&wifi, &ac, RelayServerMode::Auto),
        3
    );
    assert_eq!(
        desired_inbound_relay_slots(&wifi, &bat, RelayServerMode::Auto),
        2
    );
    assert_eq!(
        desired_inbound_relay_slots(&wifi, &ac, RelayServerMode::Always),
        0
    );
    assert!(is_low_power_idle(false, &bat, false));
    assert!(!is_low_power_idle(false, &bat, true));
    assert!(!is_low_power_idle(false, &ac, false));

    assert_eq!(
        compute_next_maint_delay(true, false, false, false, false, false, true, true, 15),
        Duration::from_secs(600)
    );
    assert_eq!(
        compute_next_maint_delay(true, true, false, false, false, false, true, true, 15),
        Duration::from_millis(500)
    );
    assert_eq!(
        compute_next_maint_delay(true, false, false, false, false, true, true, true, 60),
        Duration::from_secs(60)
    );
    assert_eq!(
        compute_next_maint_delay(false, false, false, false, false, true, true, true, 15),
        Duration::from_secs(5),
        "foreground empty-mesh retry must stay fast (2..5s) rather than falling through to 30s"
    );
}

#[test]
fn peer_subscribe_count_tracks_connections_event_driven() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let mk_peer = || {
            let listen_list: coll::List =
                vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()].into_iter().collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("db"), ":memory:".to_string().fit()),
            ])
            .fit()
        };

        let p1 = peer_start(mk_peer()).into_future().await.expect("p1");
        let p2 = peer_start(mk_peer()).into_future().await.expect("p2");
        let mut count_rx = peer_subscribe_count(p1.clone()).expect("subscribe");
        assert_eq!(*count_rx.borrow(), 0);

        let p2_info = peer_runtime_info(p2.clone()).into_future().await.expect("p2_info");
        let addr = p2_info.listen_addrs[0].clone();
        let _ = peer_connect(p1.clone(), addr.fit()).into_future().await.expect("connect");

        tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                if *count_rx.borrow() >= 1 {
                    break;
                }
                count_rx.changed().await.expect("watch open");
            }
        })
        .await
        .expect("peer_subscribe_count should observe connection without polling");
    });
}

#[test]
fn gated_autonat_and_relay_toggle_across_connection_close_does_not_panic() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let build_test_swarm = |initial_enabled: bool| -> Swarm<SubverseBehaviour> {
            let id_keys = identity::Keypair::generate_ed25519();
            libp2p::SwarmBuilder::with_existing_identity(id_keys)
                .with_tokio()
                .with_tcp(
                    tcp::Config::default(),
                    noise::Config::new,
                    yamux::Config::default,
                )
                .expect("tcp")
                .with_relay_client(noise::Config::new, yamux::Config::default)
                .expect("relay client")
                .with_behaviour(|key, relay_client| {
                    let pid = key.public().to_peer_id();
                    let mut kad = kad::Behaviour::new(pid, MemoryStore::new(pid));
                    kad.set_mode(Some(KadMode::Client));
                    let stream_rr = request_response::cbor::Behaviour::new(
                        [(
                            SUBVERSE_STREAM_PROTOCOL,
                            ProtocolSupport::Full,
                        )],
                        request_response::Config::default()
                            .with_request_timeout(Duration::from_secs(15)),
                    );
                    Ok(SubverseBehaviour {
                        relay_client,
                        relay_server: Toggle::from(Some(GatedBehaviour::new(
                            build_relay_server_behaviour(pid, false),
                            initial_enabled,
                            false,
                        ))),
                        dcutr: dcutr::Behaviour::new(pid),
                        autonat: Toggle::from(Some(GatedBehaviour::new(
                            build_autonat_behaviour(pid),
                            initial_enabled,
                            true,
                        ))),
                        identify: identify::Behaviour::new(identify::Config::new(
                            "/subverse/id/1.0.0".to_string(),
                            key.public(),
                        )),
                        ping: ping::Behaviour::new(ping::Config::new()),
                        kad,
                        mdns: Toggle::from(None),
                        stream_rr,
                    })
                })
                .expect("behaviour")
                .build()
        };

        let mut swarm_a = build_test_swarm(false);
        let mut swarm_b = build_test_swarm(false);
        let peer_a = *swarm_a.local_peer_id();
        let peer_b = *swarm_b.local_peer_id();

        swarm_a
            .listen_on("/ip4/127.0.0.1/tcp/0".parse().unwrap())
            .expect("listen_on");

        let addr_a = tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                if let SwarmEvent::NewListenAddr { address, .. } = swarm_a.select_next_some().await
                {
                    break address;
                }
            }
        })
        .await
        .expect("listen addr");

        swarm_b.dial(addr_a).expect("dial");

        let (mut a_connected, mut b_connected) = (false, false);
        tokio::time::timeout(Duration::from_secs(5), async {
            while !a_connected || !b_connected {
                tokio::select! {
                    ev = swarm_a.select_next_some() => {
                        if let SwarmEvent::ConnectionEstablished { peer_id, .. } = ev {
                            if peer_id == peer_b {
                                a_connected = true;
                            }
                        }
                    }
                    ev = swarm_b.select_next_some() => {
                        if let SwarmEvent::ConnectionEstablished { peer_id, .. } = ev {
                            if peer_id == peer_a {
                                b_connected = true;
                            }
                        }
                    }
                }
            }
        })
        .await
        .expect("establish connection");

        async fn pump_both(
            sa: &mut Swarm<SubverseBehaviour>,
            sb: &mut Swarm<SubverseBehaviour>,
        ) {
            let deadline = tokio::time::sleep(Duration::from_millis(50));
            tokio::pin!(deadline);
            loop {
                tokio::select! {
                    _ = &mut deadline => break,
                    _ = sa.select_next_some() => {}
                    _ = sb.select_next_some() => {}
                }
            }
        }

        for enabled in [true, false, true] {
            if let Some(an) = swarm_a.behaviour_mut().autonat.as_mut() {
                an.set_enabled(enabled);
            }
            if let Some(rs) = swarm_a.behaviour_mut().relay_server.as_mut() {
                rs.set_enabled(enabled);
            }
            pump_both(&mut swarm_a, &mut swarm_b).await;
        }

        let _ = swarm_b.disconnect_peer_id(peer_a);

        let closed_seen = tokio::time::timeout(Duration::from_secs(5), async {
            loop {
                tokio::select! {
                    ev = swarm_a.select_next_some() => {
                        if let SwarmEvent::ConnectionClosed { peer_id, num_established: 0, .. } = ev {
                            if peer_id == peer_b {
                                return true;
                            }
                        }
                    }
                    _ = swarm_b.select_next_some() => {}
                }
            }
        })
        .await
        .expect("swarm_a should receive ConnectionClosed without panicking");

        assert!(closed_seen);
    });
}

#[test]
fn gated_autonat_disabled_does_not_fire_probe_timers() {
    struct FlagWake(AtomicBool);
    impl std::task::Wake for FlagWake {
        fn wake(self: Arc<Self>) {
            self.0.store(true, Ordering::SeqCst);
        }
    }

    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let pid = PeerId::random();
        let cfg = autonat::Config {
            boot_delay: Duration::from_millis(10),
            retry_interval: Duration::from_millis(10),
            ..Default::default()
        };
        let mut gated = GatedBehaviour::new(autonat::Behaviour::new(pid, cfg), false, true);

        let flag = Arc::new(FlagWake(AtomicBool::new(false)));
        let waker = std::task::Waker::from(flag.clone());
        let mut cx = Context::from_waker(&waker);

        assert!(matches!(gated.poll(&mut cx), Poll::Pending));
        tokio::time::sleep(Duration::from_millis(50)).await;
        assert!(
            !flag.0.load(Ordering::SeqCst),
            "disabled GatedBehaviour<autonat::Behaviour> must not wake task on timer"
        );

        gated.set_enabled(true);
        assert!(
            flag.0.load(Ordering::SeqCst),
            "enabling GatedBehaviour should wake the registered waker"
        );

        let got_ready = tokio::time::timeout(Duration::from_secs(2), async {
            std::future::poll_fn(|cx| match gated.poll(cx) {
                Poll::Ready(_) => Poll::Ready(true),
                Poll::Pending => Poll::Pending,
            })
            .await
        })
        .await
        .expect("enabled autonat should promptly produce probe event");
        assert!(got_ready);
    });
}

#[test]
fn ipv6_first_priority_peer_book_merge_and_dial_ordering() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let pid = PeerId::random();
        let hub = PeerId::random();
        let now = tokio::time::Instant::now();

        let global_v6: Multiaddr = "/ip6/2001:db8:2:2::1/udp/46121/quic-v1".parse().unwrap();
        let pub_v4: Multiaddr = "/ip4/8.8.8.8/tcp/41017".parse().unwrap();
        let cgnat_v4: Multiaddr = "/ip4/100.64.10.5/udp/38471/quic-v1".parse().unwrap();
        let off_lan_v4: Multiaddr = "/ip4/10.47.55.84/udp/38471/quic-v1".parse().unwrap();
        let same_lan_v4: Multiaddr = "/ip4/192.168.2.200/tcp/41017".parse().unwrap();
        let v6_circuit: Multiaddr = format!("/ip6/2001:db8:1:1::100/tcp/41017/p2p/{hub}/p2p-circuit")
            .parse()
            .unwrap();
        let pub_v4_circuit: Multiaddr = format!("/ip4/1.1.1.1/tcp/41017/p2p/{hub}/p2p-circuit")
            .parse()
            .unwrap();
        let lan_circuit: Multiaddr = format!("/ip4/192.168.2.147/tcp/41017/p2p/{hub}/p2p-circuit")
            .parse()
            .unwrap();

        assert_eq!(addr_priority_tier(&global_v6), 0);
        assert_eq!(addr_priority_tier(&pub_v4), 1);
        assert_eq!(addr_priority_tier(&cgnat_v4), 2);
        assert_eq!(addr_priority_tier(&off_lan_v4), 2);
        assert_eq!(addr_priority_tier(&same_lan_v4), 2);
        assert_eq!(addr_priority_tier(&v6_circuit), 3);
        assert_eq!(addr_priority_tier(&pub_v4_circuit), 4);
        assert_eq!(addr_priority_tier(&lan_circuit), 5);

        // CGNAT/private arrives first, then lower-tier slots fill, then global_v6 arrives later:
        // merge must never evict global_v6 and must sort global_v6 to addrs[0].
        let mut book: HashMap<PeerId, PeerBookEntry> = HashMap::new();
        assert!(upsert_peer_book(
            &mut book,
            pid,
            [cgnat_v4.clone(), off_lan_v4.clone()],
            None,
            now,
            false,
            false,
        ));
        for port in 40001u16..40008u16 {
            let extra: Multiaddr = format!("/ip4/10.47.55.84/tcp/{port}").parse().unwrap();
            upsert_peer_book(&mut book, pid, [extra], None, now, false, false);
        }
        assert!(upsert_peer_book(
            &mut book,
            pid,
            [global_v6.clone(), v6_circuit.clone()],
            None,
            now,
            false,
            false,
        ));
        let stored = &book[&pid].addrs;
        assert_eq!(stored.len(), MAX_BOOK_ADDRS_PER_PEER);
        assert_eq!(stored[0], global_v6);
        assert!(stored.contains(&v6_circuit) || stored.iter().filter(|a| !is_circuit_multiaddr(a)).count() == MAX_BOOK_ADDRS_PER_PEER);

        // Dial ordering: Direct Global IPv6 -> Same-subnet LAN -> Direct Public IPv4 -> Global IPv6 Circuit -> Public IPv4 Circuit -> Off-subnet Private / CGNAT / Private Circuit
        let local_listen: Vec<Multiaddr> = vec![
            "/ip6/2001:db8:3:3::1/tcp/37227".parse().unwrap(),
            "/ip4/192.168.2.147/tcp/37227".parse().unwrap(),
        ];
        let dial_list = build_dial_addrs_for_peer(
            pid,
            &[
                off_lan_v4.clone(),
                cgnat_v4.clone(),
                lan_circuit.clone(),
                pub_v4_circuit.clone(),
                v6_circuit.clone(),
                pub_v4.clone(),
                same_lan_v4.clone(),
                global_v6.clone(),
            ],
            None,
            &local_listen,
            false,
        );
        let p2p_suffixed = |ma: &Multiaddr| ma.clone().with_p2p(pid).unwrap();
        assert_eq!(
            dial_list,
            vec![
                p2p_suffixed(&global_v6),
                p2p_suffixed(&same_lan_v4),
                p2p_suffixed(&v6_circuit),
                p2p_suffixed(&pub_v4),
                p2p_suffixed(&pub_v4_circuit),
                p2p_suffixed(&lan_circuit),
                p2p_suffixed(&off_lan_v4),
                p2p_suffixed(&cgnat_v4),
            ]
        );
    });
}

#[test]
fn dns_selection_prefers_global_ipv6_over_ipv4() {
    use std::net::{Ipv4Addr, Ipv6Addr, SocketAddr};

    let pub_v4 = SocketAddr::from((Ipv4Addr::new(177, 10, 20, 30), 41017));
    let priv_v4 = SocketAddr::from((Ipv4Addr::new(192, 168, 15, 10), 41017));
    let cgnat_v4 = SocketAddr::from((Ipv4Addr::new(100, 64, 1, 2), 41017));
    let global_v6 = SocketAddr::from((Ipv6Addr::new(0x2804, 0x14c, 0x87d0, 0x51b5, 0, 0, 0, 0x100), 41017));
    let ula_v6 = SocketAddr::from((Ipv6Addr::new(0xfd00, 0, 0, 0, 0, 0, 0, 1), 41017));
    let lo_v6 = SocketAddr::from((Ipv6Addr::LOCALHOST, 41017));

    assert_eq!(
        select_preferred_socket_addr(&[priv_v4, pub_v4, ula_v6, global_v6]),
        Some(global_v6)
    );
    assert_eq!(
        select_preferred_socket_addr(&[cgnat_v4, priv_v4, pub_v4]),
        Some(pub_v4)
    );
    assert_eq!(
        select_preferred_socket_addr(&[lo_v6, ula_v6, pub_v4]),
        Some(ula_v6)
    );
    assert_eq!(select_preferred_socket_addr(&[priv_v4]), Some(priv_v4));
    assert_eq!(select_preferred_socket_addr(&[]), None);
}

#[test]
fn relay_circuit_re_reserved_after_refresh_network_and_reconnect() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let relay_listen: coll::List =
            vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()].into_iter().collect();
        let relay_cfg = assoc::Association::derive_iter([
            (fit!("listen"), relay_listen.fit()),
            (fit!("relay-server"), "always".to_string().fit()),
            (fit!("mdns"), false.fit()),
            (fit!("db"), ":memory:".to_string().fit()),
        ])
        .fit();
        let relay = peer_start(relay_cfg).into_future().await.expect("relay start");
        let relay_info = peer_runtime_info(relay.clone())
            .into_future()
            .await
            .expect("relay info");
        let relay_full: Multiaddr = relay_info.listen_addrs[0].parse().expect("relay ma");
        let (_, relay_base) = extract_peer_id_from_multiaddr(&relay_full).expect("relay base");

        let client_listen: coll::List =
            vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()].into_iter().collect();
        let client_cfg = assoc::Association::derive_iter([
            (fit!("listen"), client_listen.fit()),
            (fit!("relay-server"), "never".to_string().fit()),
            (fit!("mdns"), false.fit()),
            (fit!("db"), ":memory:".to_string().fit()),
        ])
        .fit();
        let client = peer_start(client_cfg).into_future().await.expect("client start");

        let _ = peer_relay(client.clone(), relay_base.to_string().fit())
            .into_future()
            .await
            .expect("peer_relay");

        tokio::time::timeout(Duration::from_secs(5), async {
            loop {
                let info = peer_runtime_info(client.clone())
                    .into_future()
                    .await
                    .expect("client info");
                if info.listen_addrs.iter().any(|a| a.contains("/p2p-circuit")) {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(50)).await;
            }
        })
        .await
        .expect("client should reserve initial relay circuit");

        // RefreshNetwork clears active_circuit_listeners & known_listen_addrs and dials
        // relay_hubs with PeerCondition::Always even after pending_relay_addrs is empty.
        let _ = peer_refresh_network(client.clone())
            .into_future()
            .await
            .expect("peer_refresh_network");

        tokio::time::timeout(Duration::from_secs(5), async {
            loop {
                let info = peer_runtime_info(client.clone())
                    .into_future()
                    .await
                    .expect("client info after refresh");
                if info.listen_addrs.iter().any(|a| a.contains("/p2p-circuit")) {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(50)).await;
            }
        })
        .await
        .expect("client should re-reserve relay circuit after RefreshNetwork");

        let _ = peer_stop(client).into_future().await;
        let _ = peer_stop(relay).into_future().await;
    });
}

#[test]
fn persona_root_scoping_anti_confused_deputy_and_writer_guard() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let tmp_dir = std::env::temp_dir().join(format!(
            "kcats_persona_scope_test_{}_{}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        std::fs::create_dir_all(&tmp_dir).unwrap();
        let db_path = tmp_dir.join("test.db");

        let listen: coll::List =
            vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()].into_iter().collect();
        let peer_cfg = assoc::Association::derive_iter([
            (fit!("listen"), listen.fit()),
            (fit!("relay-server"), "never".to_string().fit()),
            (fit!("mdns"), false.fit()),
            (fit!("db"), db_path.to_string_lossy().to_string().fit()),
        ])
        .fit();
        let peer = db::with_scoped_db_path(
            db_path.clone(),
            peer_start(peer_cfg).into_future(),
        )
        .await
        .expect("peer_start");

        let root_a_bytes = [0x11u8; 32];
        let root_b_bytes = [0x22u8; 32];
        let persona_a = graph_store::encode_b64(&root_a_bytes);
        let persona_b = graph_store::encode_b64(&root_b_bytes);

        let sec_a = [0xAAu8; 32];
        let open_opts_a = assoc::Association::derive_iter([
            (fit!("secret"), sec_a.to_vec().fit()),
            (fit!("root-id"), root_a_bytes.to_vec().fit()),
            (fit!("encrypted"), true.fit()),
            (fit!("share"), false.fit()),
        ])
        .fit();
        let pipe_a = db::with_scoped_db_path(
            db_path.clone(),
            db::with_scoped_persona_root(
                Some(persona_a.clone()),
                with_scoped_writer_root(
                    Some(persona_a.clone()),
                    stream_open(peer.clone(), open_opts_a).into_future(),
                ),
            ),
        )
        .await
        .expect("stream_open persona A");
        let Item::StreamIn(ref pipe_a_in) = pipe_a else {
            panic!("expected StreamIn for A");
        };
        let sid_a = pipe_a_in.stream_id.clone();

        let sec_b = [0xBBu8; 32];
        let open_opts_b = assoc::Association::derive_iter([
            (fit!("secret"), sec_b.to_vec().fit()),
            (fit!("root-id"), root_b_bytes.to_vec().fit()),
            (fit!("encrypted"), true.fit()),
            (fit!("share"), false.fit()),
        ])
        .fit();
        let pipe_b = db::with_scoped_db_path(
            db_path.clone(),
            db::with_scoped_persona_root(
                Some(persona_b.clone()),
                with_scoped_writer_root(
                    Some(persona_b.clone()),
                    stream_open(peer.clone(), open_opts_b).into_future(),
                ),
            ),
        )
        .await
        .expect("stream_open persona B");
        let Item::StreamIn(ref pipe_b_in) = pipe_b else {
            panic!("expected StreamIn for B");
        };
        let sid_b = pipe_b_in.stream_id.clone();

        // Write Persona A secret node and Persona B node into their own streams
        db::with_scoped_db_path(
            db_path.clone(),
            db::with_scoped_persona_root(
                Some(persona_a.clone()),
                with_scoped_writer_root(Some(persona_a.clone()), async {
                    let note_a = assoc::Association::derive_iter([
                        (fit!("type"), fit!("Secret")),
                        (fit!("id"), fit!("secret_a_1")),
                        (fit!("name"), fit!("AlphaSecretName")),
                    ])
                    .fit();
                    db::graph_node(sid_a.clone().fit(), note_a).expect("graph_node A");
                }),
            ),
        )
        .await;

        db::with_scoped_db_path(
            db_path.clone(),
            db::with_scoped_persona_root(
                Some(persona_b.clone()),
                with_scoped_writer_root(Some(persona_b.clone()), async {
                    let note_b = assoc::Association::derive_iter([
                        (fit!("type"), fit!("PublicNote")),
                        (fit!("id"), fit!("note_b_1")),
                        (fit!("name"), fit!("BetaNoteName")),
                    ])
                    .fit();
                    db::graph_node(sid_b.clone().fit(), note_b).expect("graph_node B");
                }),
            ),
        )
        .await;

        // 1) Scoping checks: under Persona B, graph-query, cypher, graph-fts, and graph-activate
        // must NOT return Persona A's node, whereas None (unscoped) sees both.
        db::with_scoped_db_path(
            db_path.clone(),
            db::with_scoped_persona_root(Some(persona_b.clone()), async {
                let cy = db::cypher(
                    "MATCH (n:Secret) RETURN n.id AS id".to_string().fit(),
                    coll::List::new().fit(),
                )
                .expect("cypher scoped B");
                assert!(
                    !axiom::is_truthy(&cy),
                    "Persona B cypher must not see Persona A Secret node: {cy:?}"
                );

                let q_pattern = crate::serialize::parse("[[n? Secret]]".to_string())
                    .unwrap()
                    .pop_front()
                    .unwrap();
                let q_ret = crate::serialize::parse("[n?.id]".to_string())
                    .unwrap()
                    .pop_front()
                    .unwrap();
                let gq = db::graph_query(q_pattern.clone(), q_ret.clone())
                    .expect("graph_query B");
                assert!(
                    !axiom::is_truthy(&gq),
                    "graph-query must hide secret_a_1 under Persona B: {gq:?}"
                );

                let gw = db::graph_watch_at(&db_path, q_pattern, q_ret, true)
                    .expect("graph_watch_at B");
                // Trigger a new Secret commit in Persona A's stream while B is watching
                {
                    let peer_h = lookup_peer_handle(&peer).unwrap();
                    let mut st = peer_h.store.lock().unwrap();
                    let _ = st.append_node_upsert(
                        &sid_a,
                        "secret_a_2",
                        "Secret",
                        "AlphaSecretTwo",
                        &serde_json::json!({}),
                        db::now_unix(),
                    );
                }
                db::notify_local_stream(&db_path, &sid_a);
                let gw_recv = tokio::time::timeout(
                    Duration::from_millis(180),
                    gw.receiver.recv_async(),
                )
                .await;
                assert!(
                    gw_recv.is_err(),
                    "graph_watch under Persona B must not receive Persona A's Secret node: {gw_recv:?}"
                );

                let fts = db::graph_fts("AlphaSecretName".to_string().fit(), Item::Int(10))
                    .expect("fts B");
                let Item::List(fts_list) = fts else {
                    panic!("expected list from graph_fts");
                };
                assert!(fts_list.is_empty(), "graph-fts must hide AlphaSecretName from B");

                let act = db::graph_activate(
                    vec!["secret_a_1".to_string().fit()]
                        .into_iter()
                        .collect::<coll::List>()
                        .fit(),
                    Item::Int(2),
                )
                .expect("activate B");
                let Item::List(act_list) = act else {
                    panic!("expected list from graph_activate");
                };
                assert!(act_list.is_empty(), "graph-activate must not see secret_a_1 from B");
            }),
        )
        .await;

        db::with_scoped_db_path(
            db_path.clone(),
            db::with_scoped_persona_root(None, async {
                let cy = db::cypher(
                    "MATCH (n:Secret) RETURN n.id AS id".to_string().fit(),
                    coll::List::new().fit(),
                )
                .expect("cypher unscoped");
                let Item::List(l) = cy else {
                    panic!("expected list");
                };
                assert_eq!(l.len(), 2, "unscoped query must see Secret nodes");
            }),
        )
        .await;

        // 2) Anti-confused-deputy: Persona B cannot access Persona A's stream via bare id,
        // bare stream-info, or wrong key, without corrupting Persona A's keyring.
        let info_a_orig = db::with_scoped_db_path(
            db_path.clone(),
            db::with_scoped_persona_root(Some(persona_a.clone()), async {
                stream_info(sid_a.clone().fit()).expect("stream_info A")
            }),
        )
        .await;
        let orig_entries = assoc::Associative::try_derive(info_a_orig).unwrap();
        let key_a_item = orig_entries.get(&fit!("key")).expect("stream A key");
        let pk_a_item = orig_entries.get(&fit!("pubkey")).expect("stream A pubkey");

        db::with_scoped_db_path(
            db_path.clone(),
            db::with_scoped_persona_root(Some(persona_b.clone()), async {
                assert!(
                    stream_info(sid_a.clone().fit()).is_err(),
                    "stream_info with bare sid_a under Persona B must fail"
                );
                assert!(
                    stream_follow(peer.clone(), sid_a.clone().fit()).into_future().await.is_err(),
                    "stream_follow with bare sid_a under Persona B must fail"
                );
                let bad_spec = assoc::Association::derive_iter([
                    (fit!("id"), sid_a.clone().fit()),
                    (fit!("pubkey"), pk_a_item.clone()),
                    (fit!("key"), [0x99u8; 32].to_vec().fit()),
                    (fit!("share"), false.fit()),
                ])
                .fit();
                assert!(
                    stream_follow(peer.clone(), bad_spec).into_future().await.is_err(),
                    "stream_follow with wrong [key] must fail"
                );
            }),
        )
        .await;

        // Persona A's original key must still match in DB!
        let info_a_after = db::with_scoped_db_path(
            db_path.clone(),
            db::with_scoped_persona_root(Some(persona_a.clone()), async {
                stream_info(sid_a.clone().fit()).expect("stream_info A after failed attack")
            }),
        )
        .await;
        let after_entries = assoc::Associative::try_derive(info_a_after).unwrap();
        assert_eq!(after_entries.get(&fit!("key")), Some(key_a_item.clone()));

        // Passing valid [pubkey] + [key] grants Persona B capability to follow stream A.
        let good_spec = assoc::Association::derive_iter([
            (fit!("id"), sid_a.clone().fit()),
            (fit!("pubkey"), pk_a_item),
            (fit!("key"), key_a_item),
            (fit!("share"), false.fit()),
        ])
        .fit();
        db::with_scoped_db_path(
            db_path.clone(),
            db::with_scoped_persona_root(Some(persona_b.clone()), async {
                stream_follow(peer.clone(), good_spec)
                    .into_future()
                    .await
                    .expect("stream_follow with valid [key] must succeed");
                let info_b = stream_info(sid_a.clone().fit())
                    .expect("stream_info succeeds after capability grant");
                assert!(axiom::is_truthy(&info_b));
            }),
        )
        .await;

        // 3) Writer guard: Persona B cannot put/close or open Persona A's stream.
        db::with_scoped_db_path(
            db_path.clone(),
            db::with_scoped_persona_root(
                Some(persona_b.clone()),
                with_scoped_writer_root(Some(persona_b.clone()), async {
                    assert!(
                        pipe_a_in
                            .put("forbidden payload".to_string().fit())
                            .into_future()
                            .await
                            .is_err(),
                        "TASK_WRITER_ROOT = persona B must block StreamIn::put on persona A's stream"
                    );
                    assert!(
                        pipe_a_in
                            .put(coll::List::new().fit())
                            .into_future()
                            .await
                            .is_err(),
                        "TASK_WRITER_ROOT = persona B must block closing persona A's stream"
                    );
                    assert!(
                        stream_open(peer.clone(), sid_a.clone().fit())
                            .into_future()
                            .await
                            .is_err(),
                        "TASK_WRITER_ROOT = persona B must block stream_open on persona A's stream"
                    );
                    pipe_b_in
                        .put("allowed payload".to_string().fit())
                        .into_future()
                        .await
                        .expect("writer guard must allow Persona B's own stream");
                }),
            ),
        )
        .await;

        let _ = peer_stop(peer).into_future().await;
        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}

#[test]
fn persistent_peer_keypair_and_stale_relay_eviction() {
    let tmp_dir = std::env::temp_dir()
        .join(format!("kcats_p2p_key_evict_{}", uuid::Uuid::new_v4()));
    std::fs::create_dir_all(&tmp_dir).unwrap();
    let db_path = tmp_dir.join("node.db");

    // 1. Non-ephemeral nodes persist and reload the exact same PeerId across restarts.
    let kp1 = load_or_create_peer_keypair(&db_path);
    let kp2 = load_or_create_peer_keypair(&db_path);
    assert_eq!(
        kp1.public().to_peer_id(),
        kp2.public().to_peer_id(),
        "persisted peer keypair should yield stable PeerId across restarts"
    );

    // 2. save_persisted_peer_book skips entries with fail_count >= 4.
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let now = tokio::time::Instant::now();
        let mut book: HashMap<PeerId, PeerBookEntry> = HashMap::new();
        let good_pid = identity::Keypair::generate_ed25519().public().to_peer_id();
        let bad_pid = identity::Keypair::generate_ed25519().public().to_peer_id();
        let addr: Multiaddr = "/ip6/2001:db8:1:1::100/tcp/41017".parse().unwrap();
        upsert_peer_book(&mut book, good_pid, [addr.clone()], Some(true), now, false, false);
        upsert_peer_book(&mut book, bad_pid, [addr.clone()], Some(true), now, false, false);
        book.get_mut(&bad_pid).unwrap().fail_count = 4;

        save_persisted_peer_book(&db_path, &book);
        let loaded = load_persisted_peer_book(&db_path);
        assert_eq!(loaded.len(), 1);
        assert_eq!(loaded[0].peer_id, good_pid.to_string());

        // 3. When book is full of relay entries, upsert_peer_book still evicts the worst relay.
        book.clear();
        let worst_pid = identity::Keypair::generate_ed25519().public().to_peer_id();
        upsert_peer_book(&mut book, worst_pid, [addr.clone()], Some(true), now, false, false);
        book.get_mut(&worst_pid).unwrap().fail_count = 7;
        for _ in 1..MAX_PEER_BOOK_ENTRIES {
            let p = identity::Keypair::generate_ed25519().public().to_peer_id();
            upsert_peer_book(&mut book, p, [addr.clone()], Some(true), now, false, false);
        }
        assert_eq!(book.len(), MAX_PEER_BOOK_ENTRIES);
        let fresh_pid = identity::Keypair::generate_ed25519().public().to_peer_id();
        upsert_peer_book(&mut book, fresh_pid, [addr], Some(true), now, false, false);
        assert_eq!(book.len(), MAX_PEER_BOOK_ENTRIES);
        assert!(!book.contains_key(&worst_pid), "failing relay must be evicted when book is full");
        assert!(book.contains_key(&fresh_pid));
    });

    let _ = std::fs::remove_dir_all(&tmp_dir);
}

#[test]
fn dht_backoff_schedule_follows_15s_1m_5m_20m_1h() {
    assert_eq!(dht_backoff_delay(0), Duration::from_secs(15));
    assert_eq!(dht_backoff_delay(1), Duration::from_secs(60));
    assert_eq!(dht_backoff_delay(2), Duration::from_secs(300));
    assert_eq!(dht_backoff_delay(3), Duration::from_secs(1200));
    assert_eq!(dht_backoff_delay(4), Duration::from_secs(3600));
    assert_eq!(dht_backoff_delay(5), Duration::from_secs(3600));
}

#[test]
fn chunk_retry_backoff_progression_and_misregistered_root_stream_backoff() {
    assert_eq!(chunk_retry_backoff_delay(1), Duration::from_secs(2));
    assert_eq!(chunk_retry_backoff_delay(2), Duration::from_secs(4));
    assert_eq!(chunk_retry_backoff_delay(3), Duration::from_secs(8));
    assert_eq!(chunk_retry_backoff_delay(4), Duration::from_secs(16));
    assert_eq!(chunk_retry_backoff_delay(8), Duration::from_secs(256));
    assert_eq!(chunk_retry_backoff_delay(9), Duration::from_secs(300));
    assert_eq!(chunk_retry_backoff_delay(20), Duration::from_secs(300));

    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let build_test_swarm = || -> Swarm<SubverseBehaviour> {
            let id_keys = identity::Keypair::generate_ed25519();
            libp2p::SwarmBuilder::with_existing_identity(id_keys)
                .with_tokio()
                .with_tcp(
                    tcp::Config::default(),
                    noise::Config::new,
                    yamux::Config::default,
                )
                .expect("tcp")
                .with_relay_client(noise::Config::new, yamux::Config::default)
                .expect("relay client")
                .with_behaviour(|key, relay_client| {
                    let pid = key.public().to_peer_id();
                    let mut kad = kad::Behaviour::new(pid, MemoryStore::new(pid));
                    kad.set_mode(Some(KadMode::Client));
                    let stream_rr = request_response::cbor::Behaviour::new(
                        [(
                            SUBVERSE_STREAM_PROTOCOL,
                            ProtocolSupport::Full,
                        )],
                        request_response::Config::default()
                            .with_request_timeout(Duration::from_secs(15)),
                    );
                    Ok(SubverseBehaviour {
                        relay_client,
                        relay_server: Toggle::from(None),
                        dcutr: dcutr::Behaviour::new(pid),
                        autonat: Toggle::from(None),
                        identify: identify::Behaviour::new(identify::Config::new(
                            "/subverse/id/1.0.0".to_string(),
                            key.public(),
                        )),
                        ping: ping::Behaviour::new(ping::Config::new()),
                        kad,
                        mdns: Toggle::from(None),
                        stream_rr,
                    })
                })
                .expect("behaviour")
                .with_swarm_config(|c| c.with_idle_connection_timeout(Duration::from_secs(60)))
                .build()
        };

        let mut swarm_a = build_test_swarm();
        let mut swarm_b = build_test_swarm();
        let peer_a = *swarm_a.local_peer_id();
        let peer_b = *swarm_b.local_peer_id();

        let tmp_dir = std::env::temp_dir()
            .join(format!("kcats_p2p_chunk_backoff_{}", uuid::Uuid::new_v4()));
        std::fs::create_dir_all(&tmp_dir).unwrap();
        let db_a_path = tmp_dir.join("a.db");
        let db_b_path = tmp_dir.join("b.db");

        let store_a = Arc::new(Mutex::new(GraphStore::open(&db_a_path).unwrap()));
        let store_b = Arc::new(Mutex::new(GraphStore::open(&db_b_path).unwrap()));

        let kp = generate_signing_key();
        let pk_bytes = kp.verifying_key().to_vec();
        let sid = "snippet_stream_misregistered_as_root".to_string();

        {
            let mut ga = store_a.lock().unwrap();
            ga.create_stream(&sid, &pk_bytes, "stream", false).unwrap();
            ga.append_node_upsert(
                &sid,
                "snip_1",
                "Snippet",
                "profile",
                &serde_json::json!({"code": "1 2 +"}),
                100,
            )
            .unwrap();
            ga.seal_chunk(&sid, &kp, None, 101).unwrap();
        }
        {
            // Mis-register on peer B with `kind = "root"` (reproducing backup blind-follow bug)
            let gb = store_b.lock().unwrap();
            gb.create_stream(&sid, &pk_bytes, "root", false).unwrap();
        }

        swarm_a
            .listen_on("/ip4/127.0.0.1/tcp/0".parse().unwrap())
            .unwrap();
        let addr_a = tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                if let SwarmEvent::NewListenAddr { address, .. } =
                    swarm_a.select_next_some().await
                {
                    break address;
                }
            }
        })
        .await
        .unwrap();
        swarm_b.dial(addr_a).unwrap();

        let (mut a_conn, mut b_conn) = (false, false);
        tokio::time::timeout(Duration::from_secs(5), async {
            while !a_conn || !b_conn {
                tokio::select! {
                    ev = swarm_a.select_next_some() => {
                        if let SwarmEvent::ConnectionEstablished { peer_id, .. } = ev {
                            if peer_id == peer_b { a_conn = true; }
                        }
                    }
                    ev = swarm_b.select_next_some() => {
                        if let SwarmEvent::ConnectionEstablished { peer_id, .. } = ev {
                            if peer_id == peer_a { b_conn = true; }
                        }
                    }
                }
            }
        })
        .await
        .unwrap();

        let mut tracked_a: HashMap<String, TrackedStream> = HashMap::new();
        tracked_a.entry(sid.clone()).or_default().shared = true;
        let mut tracked_b: HashMap<String, TrackedStream> = HashMap::new();
        tracked_b.entry(sid.clone()).or_default().want_sync = true;
        let mut tracked_blobs_b: HashMap<Hash, TrackedBlob> = HashMap::new();
        let mut pre_subs_a = HashMap::new();
        let mut pre_subs_b = HashMap::new();
        let mut explorer_b = HashMap::new();
        let mut kv_a = HashMap::new();
        let mut kv_b = HashMap::new();
        let mut pending_kv_b = HashMap::new();
        let mut head_q_a = HashMap::new();
        let mut head_q_b = HashMap::new();
        let mut inflight_heads_a = HashMap::new();
        let mut inflight_heads_b = HashMap::new();
        let mut recent_a = HashMap::new();
        let mut recent_b = HashMap::new();
        let mut pending_pushes_b = HashMap::new();
        let mut inflight_pushes_b = HashMap::new();
        let mut push_cd_b = HashMap::new();
        let mut kad_addrs_a = HashMap::new();
        let mut kad_addrs_b = HashMap::new();
        let mut dial_cd_b = HashMap::new();
        let relay_hubs_b = HashMap::new();
        let relayed_clients_b = HashMap::new();
        let relayed_circuits_b = HashMap::new();
        let peer_rtt_b = HashMap::new();
        let conn_since_b = HashMap::new();
        let mut peer_book_a = HashMap::new();
        let mut dirty_a = false;
        let mut peer_book_b = HashMap::new();
        let mut dirty_b = false;

        queue_get_head_dedup(
            &mut swarm_b,
            &mut head_q_b,
            &mut inflight_heads_b,
            peer_a,
            sid.clone(),
            0,
            true,
            false,
            true,
        );

        let mut get_chunks_count = 0usize;
        let mut last_chunks_needs_fast = true;
        let pump_until = tokio::time::sleep(Duration::from_millis(350));
        tokio::pin!(pump_until);
        loop {
            tokio::select! {
                _ = &mut pump_until => break,
                ev = swarm_a.select_next_some() => {
                    match ev {
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::StreamRr(
                            request_response::Event::Message {
                                peer,
                                message: request_response::Message::Request { request, channel, .. },
                            },
                        )) => {
                            if matches!(request, StreamWireRequest::GetChunks { .. }) {
                                get_chunks_count += 1;
                            }
                            let _ = handle_inbound_request(
                                &mut swarm_a,
                                &store_a,
                                &db_a_path,
                                &mut tracked_a,
                                &mut pre_subs_a,
                                &mut kv_a,
                                &mut head_q_a,
                                &mut inflight_heads_a,
                                &mut recent_a,
                                peer_a,
                                &mut peer_book_a,
                                &mut dirty_a,
                                &mut kad_addrs_a,
                                RelayServerMode::Never,
                                false,
                                true,
                                true,
                                None,
                                peer,
                                request,
                                channel,
                            );
                        }
                        _ => {}
                    }
                }
                ev = swarm_b.select_next_some() => {
                    match ev {
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::StreamRr(
                            request_response::Event::Message {
                                peer,
                                message: request_response::Message::Response { request_id, response },
                            },
                        )) => {
                            let is_chunks = matches!(response, StreamWireResponse::Chunks { .. });
                            let needs_fast = handle_inbound_response(
                                &mut swarm_b,
                                &store_b,
                                &db_b_path,
                                &mut tracked_b,
                                &mut tracked_blobs_b,
                                &mut pre_subs_b,
                                &mut explorer_b,
                                peer_b,
                                &relay_hubs_b,
                                &relayed_clients_b,
                                &relayed_circuits_b,
                                &mut peer_book_b,
                                &mut dirty_b,
                                &[],
                                &mut kad_addrs_b,
                                &peer_rtt_b,
                                &conn_since_b,
                                false,
                                RelayServerMode::Never,
                                false,
                                true,
                                true,
                                None,
                                None,
                                &mut kv_b,
                                &mut pending_kv_b,
                                &mut head_q_b,
                                &mut inflight_heads_b,
                                &mut dial_cd_b,
                                &HashMap::new(),
                                &mut recent_b,
                                &mut pending_pushes_b,
                                &mut inflight_pushes_b,
                                &mut push_cd_b,
                                peer,
                                request_id,
                                response,
                            );
                            if is_chunks {
                                last_chunks_needs_fast = needs_fast;
                            }
                        }
                        _ => {}
                    }
                }
            }
        }

        assert_eq!(
            get_chunks_count, 1,
            "failed chunk ingestion must back off instead of retrying GetChunks in a tight loop"
        );
        assert!(
            !last_chunks_needs_fast,
            "StreamWireResponse::Chunks with 0 ingested chunks must not schedule fast maint"
        );
        assert_eq!(
            peer_book_b
                .get(&peer_a)
                .map(|e| e.current_score(now_unix_ms()))
                .unwrap_or(0.0),
            0.0,
            "local schema/kind mismatch must NOT penalize remote peer score as bad auth"
        );
        let st_b = tracked_b.get(&sid).expect("tracked_b entry");
        assert_eq!(st_b.chunk_retry_backoff.get(&0).map(|r| r.failures), Some(1));
        assert!(st_b.has_missing_chunks);

        // Fix stream kind on peer B, clear backoff (as WatchStream does), and verify recovery.
        {
            let gb = store_b.lock().unwrap();
            gb.connection()
                .execute(
                    "UPDATE identities SET kind = 'stream' WHERE identifier = ?1",
                    [&sid],
                )
                .unwrap();
        }
        tracked_b.get_mut(&sid).unwrap().chunk_retry_backoff.clear();
        tracked_b.get_mut(&sid).unwrap().synced_peers.clear();
        queue_get_head_dedup(
            &mut swarm_b,
            &mut head_q_b,
            &mut inflight_heads_b,
            peer_a,
            sid.clone(),
            0,
            true,
            false,
            true,
        );

        tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                let done = store_b
                    .lock()
                    .unwrap()
                    .missing_chunk_indices(&sid)
                    .unwrap()
                    .is_empty();
                if done {
                    break;
                }
                tokio::select! {
                    ev = swarm_a.select_next_some() => {
                        if let SwarmEvent::Behaviour(SubverseBehaviourEvent::StreamRr(
                            request_response::Event::Message {
                                peer,
                                message: request_response::Message::Request { request, channel, .. },
                            },
                        )) = ev {
                            let _ = handle_inbound_request(
                                &mut swarm_a,
                                &store_a,
                                &db_a_path,
                                &mut tracked_a,
                                &mut pre_subs_a,
                                &mut kv_a,
                                &mut head_q_a,
                                &mut inflight_heads_a,
                                &mut recent_a,
                                peer_a,
                                &mut peer_book_a,
                                &mut dirty_a,
                                &mut kad_addrs_a,
                                RelayServerMode::Never,
                                false,
                                true,
                                true,
                                None,
                                peer,
                                request,
                                channel,
                            );
                        }
                    }
                    ev = swarm_b.select_next_some() => {
                        if let SwarmEvent::Behaviour(SubverseBehaviourEvent::StreamRr(
                            request_response::Event::Message {
                                peer,
                                message: request_response::Message::Response { request_id, response },
                            },
                        )) = ev {
                            let _ = handle_inbound_response(
                                &mut swarm_b,
                                &store_b,
                                &db_b_path,
                                &mut tracked_b,
                                &mut tracked_blobs_b,
                                &mut pre_subs_b,
                                &mut explorer_b,
                                peer_b,
                                &relay_hubs_b,
                                &relayed_clients_b,
                                &relayed_circuits_b,
                                &mut peer_book_b,
                                &mut dirty_b,
                                &[],
                                &mut kad_addrs_b,
                                &peer_rtt_b,
                                &conn_since_b,
                                false,
                                RelayServerMode::Never,
                                false,
                                true,
                                true,
                                None,
                                None,
                                &mut kv_b,
                                &mut pending_kv_b,
                                &mut head_q_b,
                                &mut inflight_heads_b,
                                &mut dial_cd_b,
                                &HashMap::new(),
                                &mut recent_b,
                                &mut pending_pushes_b,
                                &mut inflight_pushes_b,
                                &mut push_cd_b,
                                peer,
                                request_id,
                                response,
                            );
                        }
                    }
                }
            }
        })
        .await
        .expect("fixing kind = 'stream' should recover chunk ingestion cleanly");

        assert!(tracked_b[&sid].chunk_retry_backoff.is_empty());
        assert!(!tracked_b[&sid].has_missing_chunks);
        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}

#[test]
fn ttl_subscriber_receives_push_head_after_disconnect() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let tmp_dir = std::env::temp_dir().join(format!(
            "kcats_ttl_sub_{}",
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        std::fs::create_dir_all(&tmp_dir).unwrap();
        let mk_peer = |name: &str, relay_always: bool| {
            let db_path = tmp_dir.join(format!("{name}.db"));
            let listen_list: coll::List =
                vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()].into_iter().collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("relay-server"), relay_always.fit()),
                (fit!("db"), db_path.to_string_lossy().to_string().fit()),
            ])
            .fit()
        };
        let hub = peer_start(mk_peer("hub", true)).into_future().await.expect("hub");
        let hub_info = peer_runtime_info(hub.clone()).into_future().await.expect("hub_info");
        let hub_addr = hub_info.listen_addrs[0].clone();

        let p1 = peer_start(mk_peer("p1", false)).into_future().await.expect("p1");
        let p2 = peer_start(mk_peer("p2", false)).into_future().await.expect("p2");
        let _ = peer_relay(p1.clone(), hub_addr.clone().fit()).into_future().await.expect("r1");
        let _ = peer_relay(p2.clone(), hub_addr.clone().fit()).into_future().await.expect("r2");
        tokio::time::sleep(Duration::from_millis(400)).await;

        let p1_info = peer_runtime_info(p1.clone()).into_future().await.expect("p1_info");
        assert_eq!(p1_info.active_relays_for_us.len(), 1);
        assert!(p1_info.active_relays_for_us[0].confirmed);
        let p2_info = peer_runtime_info(p2.clone()).into_future().await.expect("p2_info");
        let _ = peer_connect(p1.clone(), p2_info.listen_addrs[0].clone().fit())
            .into_future()
            .await
            .expect("connect");

        let secret = generate_stream_secret();
        let (sid, _key) = derive_stream_capability(&secret);
        let sk = generate_signing_key();
        let pk_bytes = sk.verifying_key().to_bytes();
        let p1_handle = lookup_peer_handle(&p1).unwrap();
        let p2_handle = lookup_peer_handle(&p2).unwrap();
        let head1 = {
            let mut g = p1_handle.store.lock().unwrap();
            g.create_stream(&sid, &pk_bytes, "stream", false).unwrap();
            g.append_node_upsert(&sid, "m1", "Note", "chat", &serde_json::json!({"t": "first"}), 100)
                .unwrap();
            let _ = g.seal_chunk(&sid, &sk, None, 101).unwrap();
            g.latest_head(&sid).unwrap().unwrap()
        };
        {
            let g = p2_handle.store.lock().unwrap();
            g.create_stream(&sid, &pk_bytes, "stream", false).unwrap();
        }
        let (tx, rx) = oneshot::channel();
        p1_handle
            .cmd_tx
            .send(PeerCommand::ShareStream {
                stream_id: sid.clone(),
                provide_dht: false,
                reply: tx,
            })
            .unwrap();
        rx.await.unwrap().unwrap();
        let (tx2, rx2) = oneshot::channel();
        p2_handle
            .cmd_tx
            .send(PeerCommand::WatchStream {
                stream_id: sid.clone(),
                share: false,
                reply: tx2,
            })
            .unwrap();
        rx2.await.unwrap().unwrap();
        tokio::time::sleep(Duration::from_millis(350)).await;
        assert_eq!(
            p2_handle.store.lock().unwrap().stream_info(&sid).unwrap().tree_size,
            head1.tree_size
        );

        // Force-refresh p2 network (drops sockets & changes port); reconnect p2 to hub and verify wake-up push!
        let _ = peer_refresh_network(p2.clone()).into_future().await.unwrap();
        tokio::time::sleep(Duration::from_millis(200)).await;
        let _ = peer_relay(p2.clone(), hub_addr.clone().fit()).into_future().await.unwrap();
        tokio::time::sleep(Duration::from_millis(350)).await;

        let head2 = {
            let mut g = p1_handle.store.lock().unwrap();
            g.append_node_upsert(&sid, "m2", "Note", "chat", &serde_json::json!({"t": "second"}), 200)
                .unwrap();
            let _ = g.seal_chunk(&sid, &sk, None, 201).unwrap();
            g.latest_head(&sid).unwrap().unwrap()
        };
        p1_handle
            .cmd_tx
            .send(PeerCommand::NotifyLocalHead {
                stream_id: sid.clone(),
                head: head2.clone(),
            })
            .unwrap();

        let mut synced = false;
        for _ in 0..40 {
            if p2_handle
                .store
                .lock()
                .unwrap()
                .stream_info(&sid)
                .is_ok_and(|i| i.tree_size == head2.tree_size)
            {
                synced = true;
                break;
            }
            tokio::time::sleep(Duration::from_millis(100)).await;
        }
        assert!(synced, "TTL subscriber should be woken by PushHead after disconnect via relay");

        let p1_after = peer_runtime_info(p1.clone()).into_future().await.expect("p1_after");
        assert!(
            p1_after.recent_transfers.iter().any(|t| t.target_id == sid),
            "expected recent_transfers to record {sid}, got {:?}",
            p1_after.recent_transfers
        );
        let hub_after = peer_runtime_info(hub.clone()).into_future().await.expect("hub_after");
        assert!(
            hub_after.relaying_for_others_peers >= 1,
            "expected hub to track relaying_for_others_peers >= 1, got {}",
            hub_after.relaying_for_others_peers
        );
        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}

#[test]
fn stream_sync_unwatches_non_followed_probe_streams_after_completion() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let tmp_dir = std::env::temp_dir().join(format!(
            "kcats_unwatch_probe_{}",
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        std::fs::create_dir_all(&tmp_dir).unwrap();
        let mk_peer = |name: &str| {
            let db_path = tmp_dir.join(format!("{name}.db"));
            let listen_list: coll::List =
                vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()].into_iter().collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("db"), db_path.to_string_lossy().to_string().fit()),
            ])
            .fit()
        };

        let p1 = peer_start(mk_peer("p1")).into_future().await.expect("p1");
        let p2 = peer_start(mk_peer("p2")).into_future().await.expect("p2");
        let p2_info = peer_runtime_info(p2.clone()).into_future().await.expect("p2_info");
        let p2_addr = p2_info.listen_addrs[0].clone();
        let _ = peer_connect(p1.clone(), p2_addr.fit()).into_future().await.expect("connect");

        let sk = generate_signing_key();
        let pk = sk.verifying_key().to_bytes();
        let probe_sid = format!("probe_nonexistent_{}", rand::random::<u64>());
        let spec = assoc::Association::derive_iter([
            (fit!("id"), probe_sid.clone().fit()),
            (fit!("pubkey"), pk.to_vec().fit()),
            (fit!("encrypted"), false.fit()),
            (fit!("timeout-ms"), Item::Int(120)),
        ])
        .fit();
        let _ = stream_sync(p1.clone(), spec).into_future().await.expect("stream_sync");

        // Now publish data on p2 for that probe stream AFTER stream_sync returned:
        // since p1 did NOT persistently follow `probe_sid`, p1 must have unwatched it and NOT
        // continue polling/syncing it in the background.
        let p2_handle = lookup_peer_handle(&p2).unwrap();
        {
            let mut g = p2_handle.store.lock().unwrap();
            g.create_stream(&probe_sid, &pk, "stream", false).unwrap();
            g.append_node_upsert(&probe_sid, "n1", "Note", "probe", &serde_json::json!({}), 100)
                .unwrap();
            let _ = g.seal_chunk(&probe_sid, &sk, None, 101).unwrap();
        }
        p2_handle.share_stream(probe_sid.clone(), false).await.unwrap();
        tokio::time::sleep(Duration::from_millis(350)).await;

        let p1_handle = lookup_peer_handle(&p1).unwrap();
        let ts = p1_handle
            .store
            .lock()
            .unwrap()
            .stream_info(&probe_sid)
            .map(|i| i.tree_size)
            .unwrap_or(0);
        assert_eq!(ts, 0, "unfollowed stream_sync probe must be unwatched after returning");
        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}

#[test]
fn resolve_active_route_listen_addrs_returns_non_empty_valid_multiaddrs() {
    let addrs = resolve_active_route_listen_addrs();
    assert!(!addrs.is_empty());
    assert!(addrs.iter().all(|a| !is_loopback_multiaddr(a)));
}

#[test]
fn non_root_sync_skips_unused_historical_heads_while_root_preserves_them() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let tmp_dir = std::env::temp_dir().join(format!(
            "kcats_hist_heads_{}",
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        std::fs::create_dir_all(&tmp_dir).unwrap();
        let mk_peer = |name: &str| {
            let db_path = tmp_dir.join(format!("{name}.db"));
            let listen_list: coll::List =
                vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()]
                    .into_iter()
                    .collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("db"), db_path.to_string_lossy().to_string().fit()),
            ])
            .fit()
        };
        let p1 = peer_start(mk_peer("p1")).into_future().await.expect("p1");
        let p2 = peer_start(mk_peer("p2")).into_future().await.expect("p2");
        let p2_info = peer_runtime_info(p2.clone())
            .into_future()
            .await
            .expect("p2_info");
        let _ = peer_connect(p1.clone(), p2_info.listen_addrs[0].clone().fit())
            .into_future()
            .await
            .expect("connect");

        let p1_handle = lookup_peer_handle(&p1).unwrap();
        let p2_handle = lookup_peer_handle(&p2).unwrap();

        // 1. Regular non-root stream with 5 sealed chunks -> only latest head (tree_size=5) should be verified/stored on p2.
        let secret_s = generate_stream_secret();
        let (sid_stream, _) = derive_stream_capability(&secret_s);
        let sk_s = generate_signing_key();
        let pk_s = sk_s.verifying_key().to_bytes();
        {
            let mut g = p1_handle.store.lock().unwrap();
            g.create_stream(&sid_stream, &pk_s, "stream", false).unwrap();
            for i in 1..=5u64 {
                g.append_node_upsert(
                    &sid_stream,
                    &format!("n{i}"),
                    "Note",
                    "chat",
                    &serde_json::json!({"i": i}),
                    100 + i as i64,
                )
                .unwrap();
                let _ = g.seal_chunk(&sid_stream, &sk_s, None, 100 + i as i64).unwrap();
            }
        }
        {
            let g = p2_handle.store.lock().unwrap();
            g.create_stream(&sid_stream, &pk_s, "stream", false).unwrap();
        }

        // 2. Root stream with 3 sealed chunks -> all 3 historical heads should be sent & verified on p2.
        let sk_r = generate_signing_key();
        let pk_r = sk_r.verifying_key().to_bytes();
        let pk_r_hex: String = pk_r.iter().map(|b| format!("{b:02x}")).collect();
        let sid_root = format!("root:{pk_r_hex}");
        {
            let mut g = p1_handle.store.lock().unwrap();
            g.create_stream(&sid_root, &pk_r, "root", false).unwrap();
            for i in 1..=3u64 {
                g.append_node_upsert(
                    &sid_root,
                    &format!("r{i}"),
                    "Person",
                    "root",
                    &serde_json::json!({"display_name": format!("Root {i}")}),
                    200 + i as i64,
                )
                .unwrap();
                let _ = g.seal_chunk(&sid_root, &sk_r, None, 200 + i as i64).unwrap();
            }
        }
        {
            let g = p2_handle.store.lock().unwrap();
            g.create_stream(&sid_root, &pk_r, "root", false).unwrap();
        }

        for sid in [&sid_stream, &sid_root] {
            let (tx, rx) = oneshot::channel();
            p1_handle
                .cmd_tx
                .send(PeerCommand::ShareStream {
                    stream_id: sid.clone(),
                    provide_dht: false,
                    reply: tx,
                })
                .unwrap();
            rx.await.unwrap().unwrap();
            let (tx2, rx2) = oneshot::channel();
            p2_handle
                .cmd_tx
                .send(PeerCommand::WatchStream {
                    stream_id: sid.clone(),
                    share: false,
                    reply: tx2,
                })
                .unwrap();
            rx2.await.unwrap().unwrap();
        }

        let mut synced = false;
        for _ in 0..50 {
            let ok = {
                let g = p2_handle.store.lock().unwrap();
                let s_ok = g.stream_info(&sid_stream).is_ok_and(|i| i.tree_size == 5)
                    && g.missing_chunk_indices(&sid_stream)
                        .is_ok_and(|m| m.is_empty());
                let r_ok = g.stream_info(&sid_root).is_ok_and(|i| i.tree_size == 3)
                    && g.missing_chunk_indices(&sid_root)
                        .is_ok_and(|m| m.is_empty());
                s_ok && r_ok
            };
            if ok {
                synced = true;
                break;
            }
            tokio::time::sleep(Duration::from_millis(100)).await;
        }
        assert!(synced, "both regular and root streams should sync completely");

        {
            let g = p2_handle.store.lock().unwrap();
            let stream_head_count: i64 = g
                .connection()
                .query_row(
                    "SELECT count(*) FROM stream_heads sh JOIN identities i ON i.id = sh.identity_id WHERE i.identifier = ?1",
                    [&sid_stream],
                    |r| r.get(0),
                )
                .unwrap();
            assert_eq!(
                stream_head_count, 1,
                "non-root stream must only verify/store the latest head needed for chunk proofs, not per-chunk historical heads"
            );
            let root_head_count: i64 = g
                .connection()
                .query_row(
                    "SELECT count(*) FROM stream_heads sh JOIN identities i ON i.id = sh.identity_id WHERE i.identifier = ?1",
                    [&sid_root],
                    |r| r.get(0),
                )
                .unwrap();
            assert_eq!(
                root_head_count, 3,
                "root stream must preserve per-chunk historical heads for governance/revocation attribution"
            );
        }

        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}

#[test]
fn downstream_fanout_cap_pex_mesh_explorer_churn_and_unused_socket_close() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let tmp_dir = std::env::temp_dir().join(format!(
            "kcats_fanout_pex_{}",
            uuid::Uuid::new_v4()
        ));
        std::fs::create_dir_all(&tmp_dir).unwrap();
        let mk_peer = |name: &str| {
            let db_path = tmp_dir.join(format!("{name}.db"));
            let listen_list: coll::List =
                vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()]
                    .into_iter()
                    .collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("relay-server"), "never".to_string().fit()),
                (fit!("db"), db_path.to_string_lossy().to_string().fit()),
            ])
            .fit()
        };

        let writer = peer_start(mk_peer("writer")).into_future().await.unwrap();
        let writer_h = lookup_peer_handle(&writer).unwrap();
        let writer_addr = peer_runtime_info(writer.clone())
            .into_future()
            .await
            .unwrap()
            .listen_addrs[0]
            .clone();

        // Cap writer to F = 2 direct subscribers and 400ms unused-socket grace
        let (tx, rx) = oneshot::channel();
        writer_h
            .cmd_tx
            .send(PeerCommand::SetTestMeshLimits {
                fanout_cap: Some(2),
                max_peers: None,
                unused_grace: Some(Duration::from_millis(400)),
                trigger_explorer_churn: false,
                age_live_subscribers_by: None,
                age_offline_subscribers_by: None,
                reply: tx,
            })
            .unwrap();
        rx.await.unwrap();

        let secret = generate_stream_secret();
        let (sid, _) = derive_stream_capability(&secret);
        let sk = generate_signing_key();
        let pk = sk.verifying_key().to_bytes();
        {
            let mut g = writer_h.store.lock().unwrap();
            g.create_stream(&sid, &pk, "stream", false).unwrap();
            g.put_keyring(&sid, Some(&sk.to_bytes()), None, None).unwrap();
            g.append_node_upsert(&sid, "m1", "Note", "n1", &serde_json::json!({"v": 1}), 100)
                .unwrap();
            let _ = g.seal_chunk(&sid, &sk, None, 101).unwrap();
        }
        writer_h.share_stream(sid.clone(), true).await.unwrap();

        // Start 5 re-seeding followers; connect B0, B1 first so they fill F = 2 on writer,
        // then connect B2, B3, B4 which get subscribed: false + PEX pointing to B0/B1!
        let mut followers = Vec::new();
        let mut follower_handles = Vec::new();
        for i in 0..5 {
            let f = peer_start(mk_peer(&format!("f{i}"))).into_future().await.unwrap();
            let fh = lookup_peer_handle(&f).unwrap();
            {
                let g = fh.store.lock().unwrap();
                g.create_stream(&sid, &pk, "stream", false).unwrap();
            }
            let _ = peer_connect(f.clone(), writer_addr.clone().fit())
                .into_future()
                .await
                .unwrap();
            fh.watch_stream(sid.clone(), true).await.unwrap();
            if i == 1 {
                tokio::time::sleep(Duration::from_millis(250)).await;
            }
            followers.push(f);
            follower_handles.push(fh);
        }

        // Wait for all 5 followers to sync chunk 1 and form multi-hop PEX subscriptions
        tokio::time::timeout(Duration::from_secs(6), async {
            loop {
                let all_at_1 = follower_handles.iter().all(|fh| {
                    let g = fh.store.lock().unwrap();
                    g.stream_info(&sid).is_ok_and(|inf| inf.tree_size == 1)
                        && g.missing_chunk_indices(&sid).is_ok_and(|m| m.is_empty())
                });
                let all_have_upstream = {
                    let mut ok = true;
                    for fh in &follower_handles {
                        let (tx, rx) = oneshot::channel();
                        fh.cmd_tx
                            .send(PeerCommand::DebugInspectStream {
                                stream_id: sid.clone(),
                                reply: tx,
                            })
                            .unwrap();
                        let snap = rx.await.unwrap();
                        if snap.subscribed_upstreams.is_empty() {
                            ok = false;
                            break;
                        }
                    }
                    ok
                };
                if all_at_1 && all_have_upstream {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(100)).await;
            }
        })
        .await
        .expect("all 5 followers should sync chunk 1 and obtain push upstreams via PEX");

        // Writer must enforce F = 2 direct subscribers and close unused sockets to the rejected 3!
        let (tx_snap, rx_snap) = oneshot::channel();
        writer_h
            .cmd_tx
            .send(PeerCommand::DebugInspectStream {
                stream_id: sid.clone(),
                reply: tx_snap,
            })
            .unwrap();
        let w_snap = rx_snap.await.unwrap();
        assert_eq!(
            w_snap.live_subscribers.len(),
            2,
            "writer with F = 2 must accept at most 2 direct subscribers, got {:?}",
            w_snap.live_subscribers
        );

        tokio::time::timeout(Duration::from_secs(4), async {
            loop {
                let w_info = peer_runtime_info(writer.clone()).into_future().await.unwrap();
                if w_info.connected_peers.len() == 2 {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(100)).await;
            }
        })
        .await
        .expect("writer should close unused non-subscriber sockets after unused_grace");

        // Now publish chunk 2 on writer and verify pure multi-hop PushHead reaches all 5 followers!
        let head2 = {
            let mut g = writer_h.store.lock().unwrap();
            g.append_node_upsert(&sid, "m2", "Note", "n2", &serde_json::json!({"v": 2}), 200)
                .unwrap();
            let _ = g.seal_chunk(&sid, &sk, None, 201).unwrap();
            g.latest_head(&sid).unwrap().unwrap()
        };
        writer_h.notify_local_head(sid.clone(), head2);

        tokio::time::timeout(Duration::from_secs(5), async {
            loop {
                let all_at_2 = follower_handles.iter().all(|fh| {
                    let g = fh.store.lock().unwrap();
                    g.stream_info(&sid).is_ok_and(|inf| inf.tree_size == 2)
                        && g.missing_chunk_indices(&sid).is_ok_and(|m| m.is_empty())
                });
                if all_at_2 {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(80)).await;
            }
        })
        .await
        .expect("live PushHead chunk 2 should propagate through F=2 mesh to all 5 followers");

        // Open a 3rd slot on writer (`fanout_cap = Some(3)`), trigger explorer churn on follower 4
        // (which was 2nd-hop), publish chunk 3, and verify explorer churn settles back to <= 2 upstreams!
        let (tx_lim, rx_lim) = oneshot::channel();
        writer_h
            .cmd_tx
            .send(PeerCommand::SetTestMeshLimits {
                fanout_cap: Some(3),
                max_peers: None,
                unused_grace: None,
                trigger_explorer_churn: false,
                age_live_subscribers_by: None,
                age_offline_subscribers_by: None,
                reply: tx_lim,
            })
            .unwrap();
        rx_lim.await.unwrap();

        let f4_h = &follower_handles[4];
        let (tx_ch, rx_ch) = oneshot::channel();
        f4_h.cmd_tx
            .send(PeerCommand::SetTestMeshLimits {
                fanout_cap: None,
                max_peers: None,
                unused_grace: None,
                trigger_explorer_churn: true,
                age_live_subscribers_by: None,
                age_offline_subscribers_by: None,
                reply: tx_ch,
            })
            .unwrap();
        rx_ch.await.unwrap();
        tokio::time::sleep(Duration::from_millis(300)).await;

        let head3 = {
            let mut g = writer_h.store.lock().unwrap();
            g.append_node_upsert(&sid, "m3", "Note", "n3", &serde_json::json!({"v": 3}), 300)
                .unwrap();
            let _ = g.seal_chunk(&sid, &sk, None, 301).unwrap();
            g.latest_head(&sid).unwrap().unwrap()
        };
        writer_h.notify_local_head(sid.clone(), head3);

        tokio::time::timeout(Duration::from_secs(4), async {
            loop {
                let g_ok = {
                    let g = f4_h.store.lock().unwrap();
                    g.stream_info(&sid).is_ok_and(|inf| inf.tree_size == 3)
                        && g.missing_chunk_indices(&sid).is_ok_and(|m| m.is_empty())
                };
                let (tx_s, rx_s) = oneshot::channel();
                f4_h.cmd_tx
                    .send(PeerCommand::DebugInspectStream {
                        stream_id: sid.clone(),
                        reply: tx_s,
                    })
                    .unwrap();
                let snap = rx_s.await.unwrap();
                if g_ok && snap.subscribed_upstreams.len() <= TARGET_PUSH_UPSTREAMS {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(100)).await;
            }
        })
        .await
        .expect("explorer churn should prune slowest upstream back to K=2");

        for f in followers {
            let _ = peer_stop(f).into_future().await;
        }
        let _ = peer_stop(writer).into_future().await;
        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}

#[test]
fn sparse_stream_fair_queueing_preempts_bulk_catchup_and_protects_25pct_socket_headroom() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let tmp_dir = std::env::temp_dir().join(format!(
            "kcats_fq_sparse_{}",
            uuid::Uuid::new_v4()
        ));
        std::fs::create_dir_all(&tmp_dir).unwrap();
        let mk_peer = |name: &str| {
            let db_path = tmp_dir.join(format!("{name}.db"));
            let listen_list: coll::List =
                vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()]
                    .into_iter()
                    .collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("relay-server"), "never".to_string().fit()),
                (fit!("db"), db_path.to_string_lossy().to_string().fit()),
            ])
            .fit()
        };

        // Receiver with max_peers = 8 -> 75% bulk helper ceiling = 6 sockets, leaving 25% (2 sockets) free!
        let receiver = peer_start(mk_peer("receiver")).into_future().await.unwrap();
        let recv_h = lookup_peer_handle(&receiver).unwrap();
        let (tx_lim, rx_lim) = oneshot::channel();
        recv_h
            .cmd_tx
            .send(PeerCommand::SetTestMeshLimits {
                fanout_cap: None,
                max_peers: Some(8),
                unused_grace: None,
                trigger_explorer_churn: false,
                age_live_subscribers_by: None,
                age_offline_subscribers_by: None,
                reply: tx_lim,
            })
            .unwrap();
        rx_lim.await.unwrap();

        // Chat / DM peer hosting both a caught-up live stream (`N -> N+1`) and a brand-new `0 -> 1` stream
        let chat_peer = peer_start(mk_peer("chat_peer")).into_future().await.unwrap();
        let chat_h = lookup_peer_handle(&chat_peer).unwrap();
        let chat_addr = peer_runtime_info(chat_peer.clone())
            .into_future()
            .await
            .unwrap()
            .listen_addrs[0]
            .clone();

        let sk_chat = generate_signing_key();
        let pk_chat = sk_chat.verifying_key().to_bytes();
        let chat_sid = "live_chat_stream_caught_up".to_string();
        {
            let mut g = chat_h.store.lock().unwrap();
            g.create_stream(&chat_sid, &pk_chat, "stream", false).unwrap();
            g.put_keyring(&chat_sid, Some(&sk_chat.to_bytes()), None, None).unwrap();
            g.append_node_upsert(&chat_sid, "c1", "Note", "hello", &serde_json::json!({"seq": 1}), 100)
                .unwrap();
            let _ = g.seal_chunk(&chat_sid, &sk_chat, None, 101).unwrap();
        }
        chat_h.share_stream(chat_sid.clone(), false).await.unwrap();

        {
            let g = recv_h.store.lock().unwrap();
            g.create_stream(&chat_sid, &pk_chat, "stream", false).unwrap();
        }
        let _ = peer_connect(receiver.clone(), chat_addr.fit()).into_future().await.unwrap();
        recv_h.watch_stream(chat_sid.clone(), false).await.unwrap();

        tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                if recv_h
                    .store
                    .lock()
                    .unwrap()
                    .stream_info(&chat_sid)
                    .is_ok_and(|i| i.tree_size == 1)
                {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(50)).await;
            }
        })
        .await
        .expect("initial chat stream should sync chunk 0");

        // Build a 40-chunk (~800 KB) bulk catchup stream hosted across 8 providers (`p0..p7`)
        let sk_bulk = generate_signing_key();
        let pk_bulk = sk_bulk.verifying_key().to_bytes();
        let bulk_sid = "bulk_dataset_stream".to_string();
        let payload_blob = "X".repeat(20 * 1024);

        let mut bulk_peers = Vec::new();
        let mut bulk_addrs = Vec::new();
        for i in 0..8 {
            let bp = peer_start(mk_peer(&format!("bulk_{i}"))).into_future().await.unwrap();
            let bph = lookup_peer_handle(&bp).unwrap();
            let addr = peer_runtime_info(bp.clone())
                .into_future()
                .await
                .unwrap()
                .listen_addrs[0]
                .clone();
            bulk_addrs.push(addr);
            bulk_peers.push((bp, bph));
        }
        // Populate all 40 chunks in p0, then clone verified chunks + head into p1..p7
        let (bulk_head, verified_chunks) = {
            let mut g0 = bulk_peers[0].1.store.lock().unwrap();
            g0.create_stream(&bulk_sid, &pk_bulk, "stream", false).unwrap();
            for c in 0..40u64 {
                g0.append_node_upsert(
                    &bulk_sid,
                    &format!("b_{c}"),
                    "Note",
                    "bulk",
                    &serde_json::json!({"data": payload_blob}),
                    1000 + c as i64,
                )
                .unwrap();
                let _ = g0.seal_chunk(&bulk_sid, &sk_bulk, None, 1000 + c as i64).unwrap();
            }
            let h = g0.latest_head(&bulk_sid).unwrap().unwrap();
            let vcs: Vec<VerifiedChunk> = (0..40u64)
                .map(|idx| g0.reconstruct_chunk(&bulk_sid, idx, None).unwrap())
                .collect();
            (h, vcs)
        };
        bulk_peers[0].1.share_stream(bulk_sid.clone(), true).await.unwrap();
        for i in 1..8 {
            {
                let mut gi = bulk_peers[i].1.store.lock().unwrap();
                gi.create_stream(&bulk_sid, &pk_bulk, "stream", false).unwrap();
                gi.verify_and_accept_head(&bulk_head, None).unwrap();
                for vc in &verified_chunks {
                    gi.ingest_verified_chunk(vc, None).unwrap();
                }
            }
            bulk_peers[i].1.share_stream(bulk_sid.clone(), true).await.unwrap();
            // Connect p0 to p1..p7 so p0's PEX advertises all 7 other providers!
            let _ = peer_connect(bulk_peers[0].0.clone(), bulk_addrs[i].clone().fit())
                .into_future()
                .await
                .unwrap();
        }
        tokio::time::sleep(Duration::from_millis(200)).await;

        // Connect receiver ONLY to p0 and start watching bulk_sid!
        {
            let g = recv_h.store.lock().unwrap();
            g.create_stream(&bulk_sid, &pk_bulk, "stream", false).unwrap();
        }
        let _ = peer_connect(receiver.clone(), bulk_addrs[0].clone().fit())
            .into_future()
            .await
            .unwrap();
        recv_h.watch_stream(bulk_sid.clone(), false).await.unwrap();

        // Wait until bulk_sid has started transferring (recent_bytes > 0), then immediately publish:
        // (1) N -> N+1 live message on `chat_sid`, and
        // (2) 0 -> 1 brand-new message on `new_dm_sid`!
        tokio::time::timeout(Duration::from_secs(4), async {
            loop {
                let (tx_s, rx_s) = oneshot::channel();
                recv_h
                    .cmd_tx
                    .send(PeerCommand::DebugInspectStream {
                        stream_id: bulk_sid.clone(),
                        reply: tx_s,
                    })
                    .unwrap();
                let snap = rx_s.await.unwrap();
                if snap.recent_bytes > 0.0 {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(15)).await;
            }
        })
        .await
        .expect("bulk stream should accumulate recent_bytes > 0");

        let sk_new = generate_signing_key();
        let pk_new = sk_new.verifying_key().to_bytes();
        let new_dm_sid = "brand_new_0_to_1_dm_stream".to_string();
        {
            let mut g = chat_h.store.lock().unwrap();
            g.create_stream(&new_dm_sid, &pk_new, "stream", false).unwrap();
            g.put_keyring(&new_dm_sid, Some(&sk_new.to_bytes()), None, None).unwrap();
            g.append_node_upsert(&new_dm_sid, "dm0", "Note", "urgent", &serde_json::json!({"seq": 0}), 200)
                .unwrap();
            let _ = g.seal_chunk(&new_dm_sid, &sk_new, None, 201).unwrap();
        }
        chat_h.share_stream(new_dm_sid.clone(), false).await.unwrap();
        {
            let g = recv_h.store.lock().unwrap();
            g.create_stream(&new_dm_sid, &pk_new, "stream", false).unwrap();
        }
        recv_h.watch_stream(new_dm_sid.clone(), false).await.unwrap();

        let chat_head2 = {
            let mut g = chat_h.store.lock().unwrap();
            g.append_node_upsert(&chat_sid, "c2", "Note", "hello2", &serde_json::json!({"seq": 2}), 202)
                .unwrap();
            let _ = g.seal_chunk(&chat_sid, &sk_chat, None, 203).unwrap();
            g.latest_head(&chat_sid).unwrap().unwrap()
        };
        chat_h.notify_local_head(chat_sid.clone(), chat_head2);

        let t_sparse = tokio::time::Instant::now();
        tokio::time::timeout(Duration::from_secs(2), async {
            loop {
                let g = recv_h.store.lock().unwrap();
                let chat_ok = g.stream_info(&chat_sid).is_ok_and(|i| i.tree_size == 2)
                    && g.missing_chunk_indices(&chat_sid).is_ok_and(|m| m.is_empty());
                let dm_ok = g.stream_info(&new_dm_sid).is_ok_and(|i| i.tree_size == 1)
                    && g.missing_chunk_indices(&new_dm_sid).is_ok_and(|m| m.is_empty());
                drop(g);
                if chat_ok && dm_ok {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(20)).await;
            }
        })
        .await
        .expect("both N->N+1 live stream and 0->1 brand-new stream must sync promptly without crowding out");
        assert!(
            t_sparse.elapsed() < Duration::from_millis(1200),
            "sparse streams took too long during bulk catchup: {:?}",
            t_sparse.elapsed()
        );

        // Wait for bulk catchup to complete too, verifying socket count never exceeds 75% bulk cap
        // (<= 6 sockets total, leaving 25% of max_peers=8 open and keeping chat_peer connected!).
        let mut max_observed_sockets = 0usize;
        tokio::time::timeout(Duration::from_secs(6), async {
            loop {
                let r_info = peer_runtime_info(receiver.clone()).into_future().await.unwrap();
                max_observed_sockets = max_observed_sockets.max(r_info.connected_peers.len());
                assert!(
                    r_info.connected_peers.contains(&chat_h.peer_id.to_string()),
                    "subscribe: true chat_peer must NEVER be evicted by bulk catchup helpers"
                );
                let bulk_done = {
                    let g = recv_h.store.lock().unwrap();
                    g.stream_info(&bulk_sid).is_ok_and(|i| i.tree_size == 40)
                        && g.missing_chunk_indices(&bulk_sid).is_ok_and(|m| m.is_empty())
                };
                if bulk_done {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(60)).await;
            }
        })
        .await
        .expect("bulk stream should finish syncing all 40 chunks");

        assert!(
            max_observed_sockets <= 6,
            "bulk catchup helpers must stop at 75% of max_peers=8 (6 sockets), observed {}",
            max_observed_sockets
        );

        for (bp, _) in bulk_peers {
            let _ = peer_stop(bp).into_future().await;
        }
        let _ = peer_stop(chat_peer).into_future().await;
        let _ = peer_stop(receiver).into_future().await;
        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}

#[test]
fn batched_300_streams_connect_sync_and_live_subscription_never_expires_past_2h() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let tmp_dir = std::env::temp_dir().join(format!(
            "kcats_300_batch_{}",
            uuid::Uuid::new_v4()
        ));
        std::fs::create_dir_all(&tmp_dir).unwrap();
        let mk_peer = |name: &str| {
            let db_path = tmp_dir.join(format!("{name}.db"));
            let listen_list: coll::List =
                vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()]
                    .into_iter()
                    .collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("relay-server"), "never".to_string().fit()),
                (fit!("db"), db_path.to_string_lossy().to_string().fit()),
            ])
            .fit()
        };

        let pub_peer = peer_start(mk_peer("pub")).into_future().await.unwrap();
        let sub_peer = peer_start(mk_peer("sub")).into_future().await.unwrap();
        let pub_h = lookup_peer_handle(&pub_peer).unwrap();
        let sub_h = lookup_peer_handle(&sub_peer).unwrap();

        let sk = generate_signing_key();
        let pk = sk.verifying_key().to_bytes();
        let mut sids = Vec::with_capacity(300);
        {
            let mut gp = pub_h.store.lock().unwrap();
            let gs = sub_h.store.lock().unwrap();
            for i in 0..300usize {
                let sid = format!("shard_stream_{i:03}");
                gp.create_stream(&sid, &pk, "stream", false).unwrap();
                gp.put_keyring(&sid, Some(&sk.to_bytes()), None, None).unwrap();
                gp.append_node_upsert(
                    &sid,
                    &format!("n_{i}"),
                    "Note",
                    "shard",
                    &serde_json::json!({"i": i}),
                    100,
                )
                .unwrap();
                let _ = gp.seal_chunk(&sid, &sk, None, 101).unwrap();
                gs.create_stream(&sid, &pk, "stream", false).unwrap();
                sids.push(sid);
            }
        }
        for sid in &sids {
            pub_h.share_stream(sid.clone(), false).await.unwrap();
            sub_h.watch_stream(sid.clone(), false).await.unwrap();
        }

        // Connect AFTER all 300 streams are watched (reproducing Emitt's 290-stream connect burst!)
        let pub_addr = peer_runtime_info(pub_peer.clone())
            .into_future()
            .await
            .unwrap()
            .listen_addrs[0]
            .clone();
        let _ = peer_connect(sub_peer.clone(), pub_addr.fit())
            .into_future()
            .await
            .unwrap();

        tokio::time::timeout(Duration::from_secs(10), async {
            loop {
                let synced_count = {
                    let gs = sub_h.store.lock().unwrap();
                    sids.iter()
                        .filter(|sid| {
                            gs.stream_info(sid).is_ok_and(|i| i.tree_size == 1)
                                && gs.missing_chunk_indices(sid).is_ok_and(|m| m.is_empty())
                        })
                        .count()
                };
                if synced_count == 300 {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(80)).await;
            }
        })
        .await
        .expect("all 300 streams must sync cleanly on connect via batched GetHeads without overflowing concurrent streams");

        // Age live subscriptions on pub_peer by 3 hours (> 2h OFFLINE_SUBSCRIBER_TTL) while socket remains open:
        // live connected subscribers MUST NEVER expire!
        let (tx_age, rx_age) = oneshot::channel();
        pub_h
            .cmd_tx
            .send(PeerCommand::SetTestMeshLimits {
                fanout_cap: None,
                max_peers: None,
                unused_grace: None,
                trigger_explorer_churn: false,
                age_live_subscribers_by: Some(Duration::from_secs(3 * 3600)),
                age_offline_subscribers_by: None,
                reply: tx_age,
            })
            .unwrap();
        rx_age.await.unwrap();
        tokio::time::sleep(Duration::from_millis(150)).await;

        let target_sid = sids[299].clone();
        let (tx_snap, rx_snap) = oneshot::channel();
        pub_h
            .cmd_tx
            .send(PeerCommand::DebugInspectStream {
                stream_id: target_sid.clone(),
                reply: tx_snap,
            })
            .unwrap();
        let snap_live = rx_snap.await.unwrap();
        assert_eq!(
            snap_live.live_subscribers,
            vec![sub_h.peer_id],
            "live connected subscriber must NOT be pruned after 3 hours"
        );

        // Publish seq 1 (tree_size = 2) on stream #299 and confirm immediate push delivery!
        let head2 = {
            let mut gp = pub_h.store.lock().unwrap();
            gp.append_node_upsert(
                &target_sid,
                "after_3h",
                "Note",
                "late_msg",
                &serde_json::json!({"ok": true}),
                500,
            )
            .unwrap();
            let _ = gp.seal_chunk(&target_sid, &sk, None, 501).unwrap();
            gp.latest_head(&target_sid).unwrap().unwrap()
        };
        pub_h.notify_local_head(target_sid.clone(), head2);

        tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                let gs = sub_h.store.lock().unwrap();
                if gs.stream_info(&target_sid).is_ok_and(|i| i.tree_size == 2)
                    && gs.missing_chunk_indices(&target_sid).is_ok_and(|m| m.is_empty())
                {
                    break;
                }
                drop(gs);
                tokio::time::sleep(Duration::from_millis(40)).await;
            }
        })
        .await
        .expect("live subscriber aged 3h must still receive PushHead immediately");

        // Now stop sub_peer (disconnecting socket -> disconnected_at = Some(now)), age offline subscriber by 3h,
        // and verify offline TTL cleanup prunes it cleanly!
        let _ = peer_stop(sub_peer).into_future().await;
        tokio::time::sleep(Duration::from_millis(150)).await;
        let (tx_off, rx_off) = oneshot::channel();
        pub_h
            .cmd_tx
            .send(PeerCommand::SetTestMeshLimits {
                fanout_cap: None,
                max_peers: None,
                unused_grace: None,
                trigger_explorer_churn: false,
                age_live_subscribers_by: None,
                age_offline_subscribers_by: Some(Duration::from_secs(3 * 3600)),
                reply: tx_off,
            })
            .unwrap();
        rx_off.await.unwrap();
        let (tx_snap2, rx_snap2) = oneshot::channel();
        pub_h
            .cmd_tx
            .send(PeerCommand::DebugInspectStream {
                stream_id: target_sid,
                reply: tx_snap2,
            })
            .unwrap();
        let snap_off = rx_snap2.await.unwrap();
        assert!(
            snap_off.live_subscribers.is_empty() && snap_off.offline_subscribers.is_empty(),
            "disconnected subscriber must be pruned once disconnected_at exceeds OFFLINE_SUBSCRIBER_TTL (2h)"
        );

        let _ = peer_stop(pub_peer).into_future().await;
        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}

#[test]
fn single_float_peer_score_decay_bad_auth_penalty_probation_and_400ms_hedged_failover() {
    // 1. Positive hyperbolic 1/t heavy tail: 1 GB good provider stays > 10 MB after 24h offline
    // and > 350 KB even after 30 days offline (never decaying to 0), outranking a 10 KB fluke!
    let one_gb = 1_000_000_000.0;
    let after_24h = decay_peer_score(one_gb, 86_400.0);
    let after_30d = decay_peer_score(one_gb, 30.0 * 86_400.0);
    let ten_kb_after_24h = decay_peer_score(10_000.0, 86_400.0);
    assert!(
        after_24h > 10_000_000.0 && after_30d > 350_000.0 && after_24h > ten_kb_after_24h * 100.0,
        "1/t heavy tail should remember long-term 1 GB peer after 24h/30d offline, got 24h={after_24h}, 30d={after_30d}"
    );

    // 2. Negative 30m half-life exponential decay + snap-to-zero at > -1.0
    let neg_start = -102_400.0;
    let after_30m = decay_peer_score(neg_start, 1800.0);
    assert!((after_30m - (-51_200.0)).abs() < 1.0);
    assert_eq!(
        decay_peer_score(-0.95, 1.0),
        0.0,
        "negative scores > -1.0 must snap cleanly to 0.0"
    );

    // 3. 50x bad-auth penalty & disconnect threshold
    let mut entry = PeerBookEntry {
        addrs: Vec::new(),
        is_relay: false,
        last_seen: tokio::time::Instant::now(),
        last_dial_attempt: None,
        fail_count: 0,
        net_group: None,
        score: 0.0,
        score_updated_unix_ms: 0,
    };
    entry.record_good_bytes(10_000, 1_000);
    assert_eq!(entry.current_score(1_000), 10_000.0);
    let after_bad = entry.record_bad_auth_bytes(2_000, 1_000);
    assert_eq!(
        after_bad,
        10_000.0 - 50.0 * 2_000.0,
        "bad-auth chunk must subtract 50x bad bytes"
    );
    assert_eq!(chunk_window_for_score(-50_000.0, 1_000_000.0), 1);
    assert_eq!(chunk_window_for_score(0.0, 1_000_000.0), 4);
    assert_eq!(chunk_window_for_score(1_000_000.0, 1_000_000.0), 32);

    let mut rng = rand::thread_rng();
    assert!(!peer_probation_allow(NEG_SCORE_DISCONNECT_THRESHOLD, &mut rng));
    assert!(peer_probation_allow(0.0, &mut rng));
    let mut allowed_at_50k = 0usize;
    for _ in 0..400 {
        if peer_probation_allow(-50_000.0, &mut rng) {
            allowed_at_50k += 1;
        }
    }
    assert!(
        allowed_at_50k > 130 && allowed_at_50k < 270,
        "at score = -50_000 probation probability should be ~50%, got {allowed_at_50k}/400"
    );

    // 4. Live 400ms hedged tail GetChunks failover when primary upstream stalls on GetChunks,
    // PLUS bad-auth chunk corruption penalty & disconnect below -1_000_000!
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let build_raw_swarm = || -> Swarm<SubverseBehaviour> {
            let id_keys = identity::Keypair::generate_ed25519();
            libp2p::SwarmBuilder::with_existing_identity(id_keys)
                .with_tokio()
                .with_tcp(
                    tcp::Config::default(),
                    noise::Config::new,
                    yamux::Config::default,
                )
                .unwrap()
                .with_relay_client(noise::Config::new, yamux::Config::default)
                .unwrap()
                .with_behaviour(|key, relay_client| {
                    let pid = key.public().to_peer_id();
                    let mut kad = kad::Behaviour::new(pid, MemoryStore::new(pid));
                    kad.set_mode(Some(KadMode::Client));
                    let stream_rr = request_response::cbor::Behaviour::new(
                        [(SUBVERSE_STREAM_PROTOCOL, ProtocolSupport::Full)],
                        request_response::Config::default()
                            .with_request_timeout(Duration::from_secs(15)),
                    );
                    Ok(SubverseBehaviour {
                        relay_client,
                        relay_server: Toggle::from(None),
                        dcutr: dcutr::Behaviour::new(pid),
                        autonat: Toggle::from(None),
                        identify: identify::Behaviour::new(identify::Config::new(
                            SUBVERSE_ID_PROTOCOL.to_string(),
                            key.public(),
                        )),
                        ping: ping::Behaviour::new(ping::Config::new()),
                        kad,
                        mdns: Toggle::from(None),
                        stream_rr,
                    })
                })
                .unwrap()
                .with_swarm_config(|c| c.with_idle_connection_timeout(Duration::from_secs(60)))
                .build()
        };

        let tmp_dir = std::env::temp_dir().join(format!(
            "kcats_hedge_badauth_{}",
            uuid::Uuid::new_v4()
        ));
        std::fs::create_dir_all(&tmp_dir).unwrap();
        let mk_peer = |name: &str| {
            let db_path = tmp_dir.join(format!("{name}.db"));
            let listen_list: coll::List =
                vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()]
                    .into_iter()
                    .collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("relay-server"), "never".to_string().fit()),
                (fit!("db"), db_path.to_string_lossy().to_string().fit()),
            ])
            .fit()
        };

        let good_up = peer_start(mk_peer("good_up")).into_future().await.unwrap();
        let recv_peer = peer_start(mk_peer("recv")).into_future().await.unwrap();
        let good_h = lookup_peer_handle(&good_up).unwrap();
        let recv_h = lookup_peer_handle(&recv_peer).unwrap();

        let mut stalled_swarm = build_raw_swarm();
        let stalled_pid = *stalled_swarm.local_peer_id();
        stalled_swarm
            .listen_on("/ip4/127.0.0.1/tcp/0".parse().unwrap())
            .unwrap();
        let stalled_addr = loop {
            if let SwarmEvent::NewListenAddr { address, .. } =
                stalled_swarm.select_next_some().await
            {
                break format!("{address}/p2p/{stalled_pid}");
            }
        };

        let sk = generate_signing_key();
        let pk = sk.verifying_key().to_bytes();
        let sid = "hedged_tail_stream".to_string();
        let (head1, chunk0) = {
            let mut g = good_h.store.lock().unwrap();
            g.create_stream(&sid, &pk, "stream", false).unwrap();
            g.put_keyring(&sid, Some(&sk.to_bytes()), None, None).unwrap();
            g.append_node_upsert(&sid, "h1", "Note", "msg1", &serde_json::json!({"n": 1}), 100)
                .unwrap();
            let _ = g.seal_chunk(&sid, &sk, None, 101).unwrap();
            (
                g.latest_head(&sid).unwrap().unwrap(),
                g.reconstruct_chunk(&sid, 0, None).unwrap(),
            )
        };
        good_h.share_stream(sid.clone(), false).await.unwrap();
        {
            let g = recv_h.store.lock().unwrap();
            g.create_stream(&sid, &pk, "stream", false).unwrap();
        }

        let good_addr = peer_runtime_info(good_up.clone())
            .into_future()
            .await
            .unwrap()
            .listen_addrs[0]
            .clone();
        let _ = peer_connect(recv_peer.clone(), good_addr.fit())
            .into_future()
            .await
            .unwrap();
        let _ = peer_connect(recv_peer.clone(), stalled_addr.fit())
            .into_future()
            .await
            .unwrap();
        recv_h.watch_stream(sid.clone(), false).await.unwrap();

        // Pump stalled_swarm so it answers initial GetHeads with subscribed: true + chunk 0
        let t_init = tokio::time::sleep(Duration::from_millis(450));
        tokio::pin!(t_init);
        loop {
            tokio::select! {
                _ = &mut t_init => break,
                ev = stalled_swarm.select_next_some() => {
                    if let SwarmEvent::Behaviour(SubverseBehaviourEvent::StreamRr(
                        request_response::Event::Message {
                            message: request_response::Message::Request { request, channel, .. },
                            ..
                        },
                    )) = ev {
                        match request {
                            StreamWireRequest::GetHeads { entries } => {
                                let out = entries
                                    .into_iter()
                                    .map(|e| HeadEntry {
                                        stream_id: e.stream_id,
                                        up_to_date: false,
                                        head: Some(head1.clone()),
                                        have_chunks: vec![0],
                                        consistency_proof: None,
                                        subscribed: true,
                                        peers: Vec::new(),
                                        is_source: false,
                                        preimages: Vec::new(),
                                    })
                                    .collect();
                                let _ = stalled_swarm
                                    .behaviour_mut()
                                    .stream_rr
                                    .send_response(channel, StreamWireResponse::Heads { entries: out });
                            }
                            StreamWireRequest::GetChunks { stream_id, .. } => {
                                let _ = stalled_swarm.behaviour_mut().stream_rr.send_response(
                                    channel,
                                    StreamWireResponse::Chunks {
                                        stream_id,
                                        chunks: vec![chunk0.clone()],
                                        historical_heads: Vec::new(),
                                        preimages: Vec::new(),
                                    },
                                );
                            }
                            _ => {}
                        }
                    }
                }
            }
        }
        assert_eq!(
            recv_h.store.lock().unwrap().stream_info(&sid).unwrap().tree_size,
            1
        );

        // Now create chunk 1 in good_up's store WITHOUT calling good_h.notify_local_head yet,
        // and have `stalled_swarm` send `PushHead(head2, cproof)` first and then DROP/STALL `GetChunks`!
        // Receiver must hedge `GetChunks` to its 2nd upstream (`good_up`) after ~400ms (well under 3s, vs 15s timeout)!
        let (head2, cproof_1_to_2, mut corrupt_chunk1) = {
            let mut g = good_h.store.lock().unwrap();
            g.append_node_upsert(&sid, "h2", "Note", "msg2", &serde_json::json!({"n": 2}), 200)
                .unwrap();
            let _ = g.seal_chunk(&sid, &sk, None, 201).unwrap();
            let h2 = g.latest_head(&sid).unwrap().unwrap();
            let cp = g.consistency_proof(&sid, 1, 2).unwrap();
            let c1 = g.reconstruct_chunk(&sid, 1, None).unwrap();
            (h2, cp, c1)
        };

        let t_push = tokio::time::Instant::now();
        stalled_swarm.behaviour_mut().stream_rr.send_request(
            &recv_h.peer_id,
            StreamWireRequest::PushHead {
                stream_id: sid.clone(),
                head: head2,
                from_tree_size: 1,
                consistency_proof: Some(cproof_1_to_2),
                peers_sample: Vec::new(),
                is_source: false,
                preimages: Vec::new(),
            },
        );

        let mut stalled_saw_get_chunks = false;
        let mut held_channels = Vec::new();
        tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                let done = {
                    let g = recv_h.store.lock().unwrap();
                    g.stream_info(&sid).is_ok_and(|i| i.tree_size == 2)
                        && g.missing_chunk_indices(&sid).is_ok_and(|m| m.is_empty())
                };
                if done {
                    break;
                }
                tokio::select! {
                    ev = stalled_swarm.select_next_some() => {
                        if let SwarmEvent::Behaviour(SubverseBehaviourEvent::StreamRr(
                            request_response::Event::Message {
                                message: request_response::Message::Request { request, channel, .. },
                                ..
                            },
                        )) = ev {
                            if matches!(request, StreamWireRequest::GetChunks { .. }) {
                                stalled_saw_get_chunks = true;
                                // Hold channel open without replying to simulate stalled TCP peer!
                                held_channels.push(channel);
                            }
                        }
                    }
                    _ = tokio::time::sleep(Duration::from_millis(30)) => {}
                }
            }
        })
        .await
        .expect("400ms hedged GetChunks should fetch chunk 1 from 2nd upstream well before 15s timeout");
        assert!(stalled_saw_get_chunks, "primary pushing upstream should receive initial GetChunks");
        assert!(
            t_push.elapsed() >= Duration::from_millis(350)
                && t_push.elapsed() < Duration::from_secs(2),
            "hedged failover should complete around ~400-900ms, took {:?}",
            t_push.elapsed()
        );

        // Finally, have `stalled_swarm` send a forged/corrupted 25 KB chunk on a 3rd update to cross -1_000_000
        // (`50 * 25_000 = -1_250_000`) and verify `recv_peer` immediately disconnects `stalled_swarm`!
        let (head3, cproof_2_to_3) = {
            let mut g = good_h.store.lock().unwrap();
            g.append_node_upsert(&sid, "h3", "Note", "msg3", &serde_json::json!({"n": 3}), 300)
                .unwrap();
            let _ = g.seal_chunk(&sid, &sk, None, 301).unwrap();
            (
                g.latest_head(&sid).unwrap().unwrap(),
                g.consistency_proof(&sid, 2, 3).unwrap(),
            )
        };
        corrupt_chunk1.chunk_index = 2;
        corrupt_chunk1.tree_size = 3;
        corrupt_chunk1.wire_bytes = vec![0xEEu8; 25_000];

        stalled_swarm.behaviour_mut().stream_rr.send_request(
            &recv_h.peer_id,
            StreamWireRequest::PushHead {
                stream_id: sid.clone(),
                head: head3,
                from_tree_size: 2,
                consistency_proof: Some(cproof_2_to_3),
                peers_sample: Vec::new(),
                is_source: false,
                preimages: Vec::new(),
            },
        );

        let disconnected = tokio::time::timeout(Duration::from_secs(4), async {
            loop {
                if let SwarmEvent::Behaviour(SubverseBehaviourEvent::StreamRr(
                    request_response::Event::Message {
                        message: request_response::Message::Request { request, channel, .. },
                        ..
                    },
                )) = stalled_swarm.select_next_some().await
                {
                    if let StreamWireRequest::GetChunks { stream_id, .. } = request {
                        let _ = stalled_swarm.behaviour_mut().stream_rr.send_response(
                            channel,
                            StreamWireResponse::Chunks {
                                stream_id,
                                chunks: vec![corrupt_chunk1.clone()],
                                historical_heads: Vec::new(),
                                preimages: Vec::new(),
                            },
                        );
                        break;
                    }
                }
            }
            loop {
                let info = peer_runtime_info(recv_peer.clone()).into_future().await.unwrap();
                if !info.connected_peers.contains(&stalled_pid.to_string()) {
                    return true;
                }
                tokio::select! {
                    ev = stalled_swarm.select_next_some() => {
                        if let SwarmEvent::ConnectionClosed { peer_id, num_established: 0, .. } = ev {
                            if peer_id == recv_h.peer_id {
                                return true;
                            }
                        }
                    }
                    _ = tokio::time::sleep(Duration::from_millis(40)) => {}
                }
            }
        })
        .await
        .expect("peer sending 25 KB bad-auth chunk (-1.25M score) must be disconnected immediately");
        assert!(disconnected);

        let _ = peer_stop(good_up).into_future().await;
        let _ = peer_stop(recv_peer).into_future().await;
        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}

#[test]
fn direct_source_preempts_stale_replicas_and_unsubscribed_writer_proactively_pushes() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let tmp_dir = std::env::temp_dir().join(format!(
            "kcats_source_preempt_{}",
            uuid::Uuid::new_v4()
        ));
        std::fs::create_dir_all(&tmp_dir).unwrap();
        let mk_peer = |name: &str| {
            let db_path = tmp_dir.join(format!("{name}.db"));
            let listen_list: coll::List =
                vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()]
                    .into_iter()
                    .collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("relay-server"), "never".to_string().fit()),
                (fit!("db"), db_path.to_string_lossy().to_string().fit()),
            ])
            .fit()
        };

        let writer = peer_start(mk_peer("writer")).into_future().await.unwrap();
        let r1 = peer_start(mk_peer("r1")).into_future().await.unwrap();
        let r2 = peer_start(mk_peer("r2")).into_future().await.unwrap();
        let emitt = peer_start(mk_peer("emitt")).into_future().await.unwrap();

        let writer_h = lookup_peer_handle(&writer).unwrap();
        let r1_h = lookup_peer_handle(&r1).unwrap();
        let r2_h = lookup_peer_handle(&r2).unwrap();
        let emitt_h = lookup_peer_handle(&emitt).unwrap();

        // Short unused_grace (500ms) so any unsubscribed socket closes quickly
        for h in [&writer_h, &r1_h, &r2_h, &emitt_h] {
            let (tx, rx) = oneshot::channel();
            h.cmd_tx
                .send(PeerCommand::SetTestMeshLimits {
                    fanout_cap: None,
                    max_peers: None,
                    unused_grace: Some(Duration::from_millis(500)),
                    trigger_explorer_churn: false,
                    age_live_subscribers_by: None,
                    age_offline_subscribers_by: None,
                    reply: tx,
                })
                .unwrap();
            rx.await.unwrap();
        }

        let secret = generate_stream_secret();
        let (sid, _) = derive_stream_capability(&secret);
        let sk = generate_signing_key();
        let pk = sk.verifying_key().to_bytes();

        let (head1, chunk0) = {
            let mut g = writer_h.store.lock().unwrap();
            g.create_stream(&sid, &pk, "stream", false).unwrap();
            g.put_keyring(&sid, Some(&sk.to_bytes()), None, None).unwrap();
            g.append_node_upsert(&sid, "m1", "Note", "dm1", &serde_json::json!({"t": 1}), 100)
                .unwrap();
            let _ = g.seal_chunk(&sid, &sk, None, 101).unwrap();
            (
                g.latest_head(&sid).unwrap().unwrap(),
                g.reconstruct_chunk(&sid, 0, None).unwrap(),
            )
        };
        writer_h.share_stream(sid.clone(), false).await.unwrap();

        // Seed R1, R2, and Emitt with historical chunk 0 while Writer is NOT connected to R1/R2
        for h in [&r1_h, &r2_h, &emitt_h] {
            let mut g = h.store.lock().unwrap();
            g.create_stream(&sid, &pk, "stream", false).unwrap();
            g.verify_and_accept_head(&head1, None).unwrap();
            g.ingest_verified_chunk(&chunk0, None).unwrap();
        }
        r1_h.watch_stream(sid.clone(), true).await.unwrap();
        r2_h.watch_stream(sid.clone(), true).await.unwrap();
        emitt_h.watch_stream(sid.clone(), false).await.unwrap();

        let r1_addr = peer_runtime_info(r1.clone()).into_future().await.unwrap().listen_addrs[0].clone();
        let r2_addr = peer_runtime_info(r2.clone()).into_future().await.unwrap().listen_addrs[0].clone();
        let emitt_addr = peer_runtime_info(emitt.clone()).into_future().await.unwrap().listen_addrs[0].clone();

        // Connect R1 <-> R2 <-> Emitt while Writer is offline: R1 and R2 must NOT form an orphan upstream cycle!
        let _ = peer_connect(r1.clone(), r2_addr.clone().fit()).into_future().await.unwrap();
        let _ = peer_connect(emitt.clone(), r1_addr.clone().fit()).into_future().await.unwrap();
        let _ = peer_connect(emitt.clone(), r2_addr.clone().fit()).into_future().await.unwrap();
        tokio::time::sleep(Duration::from_millis(300)).await;

        let (tx_e0, rx_e0) = oneshot::channel();
        emitt_h
            .cmd_tx
            .send(PeerCommand::DebugInspectStream {
                stream_id: sid.clone(),
                reply: tx_e0,
            })
            .unwrap();
        let snap_e0 = rx_e0.await.unwrap();
        assert!(
            snap_e0.subscribed_upstreams.is_empty(),
            "orphaned replicas with 0 upstreams must not occupy Emitt's upstream slots: {:?}",
            snap_e0.subscribed_upstreams
        );

        // Now suppose R1 & R2 DID connect to Writer first (so R1 & R2 are valid 1st-hop relays and fill Emitt's K=2),
        // then Writer disconnects from R1 & R2, and later Writer connects directly to Emitt BEFORE writing a new commit!
        let writer_addr = peer_runtime_info(writer.clone()).into_future().await.unwrap().listen_addrs[0].clone();
        let _ = peer_connect(r1.clone(), writer_addr.clone().fit()).into_future().await.unwrap();
        let _ = peer_connect(r2.clone(), writer_addr.clone().fit()).into_future().await.unwrap();
        tokio::time::sleep(Duration::from_millis(250)).await;
        let _ = peer_connect(emitt.clone(), r1_addr.fit()).into_future().await.unwrap();
        let _ = peer_connect(emitt.clone(), r2_addr.fit()).into_future().await.unwrap();

        tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                let (tx_s, rx_s) = oneshot::channel();
                emitt_h
                    .cmd_tx
                    .send(PeerCommand::DebugInspectStream {
                        stream_id: sid.clone(),
                        reply: tx_s,
                    })
                    .unwrap();
                if rx_s.await.unwrap().subscribed_upstreams.len() == 2 {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(60)).await;
            }
        })
        .await
        .expect("Emitt should subscribe to R1 and R2 once R1/R2 have live upstream");

        // Writer goes offline / refreshes network (dropping R1 and R2) and ages out offline subscribers
        let _ = peer_refresh_network(writer.clone()).into_future().await.unwrap();
        let (tx_age, rx_age) = oneshot::channel();
        writer_h
            .cmd_tx
            .send(PeerCommand::SetTestMeshLimits {
                fanout_cap: None,
                max_peers: None,
                unused_grace: None,
                trigger_explorer_churn: false,
                age_live_subscribers_by: None,
                age_offline_subscribers_by: Some(Duration::from_secs(3 * 3600)),
                reply: tx_age,
            })
            .unwrap();
        rx_age.await.unwrap();
        tokio::time::sleep(Duration::from_millis(150)).await;

        // Writer wakes up and connects ONLY to Emitt (still at tree_size = 1 while user types!)
        let _ = peer_connect(writer.clone(), emitt_addr.fit()).into_future().await.unwrap();

        // Wait > unused_grace (750ms > 500ms) to prove Emitt subscribed to Writer (`is_source: true`),
        // pruned one non-source replica back to K = 2, and kept the Writer <-> Emitt socket alive!
        tokio::time::sleep(Duration::from_millis(750)).await;

        let (tx_e1, rx_e1) = oneshot::channel();
        emitt_h
            .cmd_tx
            .send(PeerCommand::DebugInspectStream {
                stream_id: sid.clone(),
                reply: tx_e1,
            })
            .unwrap();
        let snap_e1 = rx_e1.await.unwrap();
        assert!(
            snap_e1.subscribed_upstreams.iter().any(|(p, _, _)| *p == writer_h.peer_id),
            "Emitt must retain direct is_source writer over non-source replicas: {:?}",
            snap_e1.subscribed_upstreams
        );
        assert!(
            snap_e1.subscribed_upstreams.len() <= TARGET_PUSH_UPSTREAMS,
            "Emitt must prune back to K=2 upstreams while retaining writer: {:?}",
            snap_e1.subscribed_upstreams
        );

        // User hits Send on msg 2 and then msg 3 -> both must arrive on Emitt immediately (<2s), zero 10m stall!
        for seq in 2..=3u64 {
            let head_next = {
                let mut g = writer_h.store.lock().unwrap();
                g.append_node_upsert(
                    &sid,
                    &format!("m{seq}"),
                    "Note",
                    "dm",
                    &serde_json::json!({"t": seq}),
                    100 + seq as i64,
                )
                .unwrap();
                let _ = g.seal_chunk(&sid, &sk, None, 101 + seq as i64).unwrap();
                g.latest_head(&sid).unwrap().unwrap()
            };
            writer_h.notify_local_head(sid.clone(), head_next);

            tokio::time::timeout(Duration::from_secs(2), async {
                loop {
                    let ok = {
                        let g = emitt_h.store.lock().unwrap();
                        g.stream_info(&sid).is_ok_and(|i| i.tree_size == seq)
                            && g.missing_chunk_indices(&sid).is_ok_and(|m| m.is_empty())
                    };
                    if ok {
                        break;
                    }
                    tokio::time::sleep(Duration::from_millis(40)).await;
                }
            })
            .await
            .unwrap_or_else(|_| panic!("msg {seq} should push instantaneously from writer to Emitt"));
        }

        // Part 2: Verify proactive fallback PushHead when a local writer initially has 0 subscribers
        // (e.g. brand-new DM stream or expired subscriber list while socket to Emitt is already open).
        let secret2 = generate_stream_secret();
        let (sid2, _) = derive_stream_capability(&secret2);
        let sk2 = generate_signing_key();
        let pk2 = sk2.verifying_key().to_bytes();
        {
            let g_e = emitt_h.store.lock().unwrap();
            g_e.create_stream(&sid2, &pk2, "stream", false).unwrap();
            let g_w = writer_h.store.lock().unwrap();
            g_w.create_stream(&sid2, &pk2, "stream", false).unwrap();
            g_w.put_keyring(&sid2, Some(&sk2.to_bytes()), None, None).unwrap();
        }
        // Emitt watches sid2 BEFORE writer shares it (writer rejects initial subscribe or has 0 subscribers)
        emitt_h.watch_stream(sid2.clone(), false).await.unwrap();
        tokio::time::sleep(Duration::from_millis(120)).await;
        // Clear any pre-subscriptions on writer to simulate expired/lost subscriber table on writer
        {
            let (tx_clr, rx_clr) = oneshot::channel();
            writer_h
                .cmd_tx
                .send(PeerCommand::SetTestMeshLimits {
                    fanout_cap: None,
                    max_peers: None,
                    unused_grace: None,
                    trigger_explorer_churn: false,
                    age_live_subscribers_by: None,
                    age_offline_subscribers_by: Some(Duration::from_secs(3 * 3600)),
                    reply: tx_clr,
                })
                .unwrap();
            rx_clr.await.unwrap();
        }
        let head2_1 = {
            let mut g_w = writer_h.store.lock().unwrap();
            g_w.append_node_upsert(&sid2, "u1", "Note", "dm", &serde_json::json!({"n": 1}), 500)
                .unwrap();
            let _ = g_w.seal_chunk(&sid2, &sk2, None, 501).unwrap();
            g_w.latest_head(&sid2).unwrap().unwrap()
        };
        writer_h.notify_local_head(sid2.clone(), head2_1);

        tokio::time::timeout(Duration::from_secs(2), async {
            loop {
                let ok = {
                    let g = emitt_h.store.lock().unwrap();
                    g.stream_info(&sid2).is_ok_and(|i| i.tree_size == 1)
                        && g.missing_chunk_indices(&sid2).is_ok_and(|m| m.is_empty())
                };
                if ok {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(40)).await;
            }
        })
        .await
        .expect("proactive fallback PushHead should deliver chunk 1 even with 0 registered subscribers");

        let _ = peer_stop(writer).into_future().await;
        let _ = peer_stop(r1).into_future().await;
        let _ = peer_stop(r2).into_future().await;
        let _ = peer_stop(emitt).into_future().await;
        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}

#[test]
fn dial_addrs_deduplicate_p2p_suffix_preserve_circuits_and_demote_warp_tunnels() {
    let target = PeerId::random();
    let hub = PeerId::random();

    let bare_v6: Multiaddr = "/ip6/2001:4860:4860::8888/tcp/41022".parse().unwrap();
    let with_p2p_v6: Multiaddr = format!("/ip6/2001:4860:4860::8888/tcp/41022/p2p/{target}")
        .parse()
        .unwrap();
    let circuit_addr: Multiaddr =
        format!("/ip6/2001:4860:4860::8888/tcp/41017/p2p/{hub}/p2p-circuit/p2p/{target}")
            .parse()
            .unwrap();

    // 1. Bare and `/p2p/<target>` multiaddrs deduplicate to a single entry instead of consuming 2 slots.
    let deduped = prioritize_and_cap_addrs(
        vec![bare_v6.clone(), with_p2p_v6.clone()],
        false,
        MAX_BOOK_ADDRS_PER_PEER,
    );
    assert_eq!(deduped.len(), 1);

    // 2. Even when 10 direct interfaces exist, `/p2p-circuit` is reserved and never evicted from the cap-8 book.
    let mut bloated: Vec<Multiaddr> = (0..10)
        .map(|i| {
            format!("/ip6/2001:4860:4860::{:x}/tcp/{}", i + 1, 41020 + i)
                .parse()
                .unwrap()
        })
        .collect();
    bloated.push(circuit_addr.clone());
    let capped = prioritize_and_cap_addrs(bloated.clone(), false, MAX_BOOK_ADDRS_PER_PEER);
    assert_eq!(capped.len(), MAX_BOOK_ADDRS_PER_PEER);
    assert!(
        capped.iter().any(is_circuit_multiaddr),
        "prioritize_and_cap_addrs must preserve at least one /p2p-circuit fallback: {capped:?}"
    );

    // 3. Happy-Eyeballs interleaving places the primary `/p2p-circuit` candidate at slot 3 (index 2)
    // alongside the top 2 direct candidates so blackholed direct ports fall back immediately.
    let dial_order = build_dial_addrs_for_peer(target, &bloated, None, &[], false);
    assert!(dial_order.len() >= 4);
    assert!(!is_circuit_multiaddr(&dial_order[0]));
    assert!(!is_circuit_multiaddr(&dial_order[1]));
    assert!(
        is_circuit_multiaddr(&dial_order[2]),
        "slot 3 (index 2) must be the primary /p2p-circuit candidate: {dial_order:?}"
    );

    // 4. Outbound-only Cloudflare WARP client IPv6 (`2606:4700:110::/48`) is not treated as inbound
    // Global IPv6 and is demoted behind `/p2p-circuit`.
    let warp_quic: Multiaddr = "/ip6/2606:4700:110:8c69:1b1e:1b8f:2acf:82eb/udp/46140/quic-v1"
        .parse()
        .unwrap();
    let warp_tcp: Multiaddr = "/ip6/2606:4700:110:8c69:1b1e:1b8f:2acf:82eb/tcp/41083"
        .parse()
        .unwrap();
    assert!(!is_global_ipv6_multiaddr(&warp_quic));
    let warp_dial = build_dial_addrs_for_peer(
        target,
        &[warp_quic, warp_tcp, circuit_addr],
        None,
        &[],
        false,
    );
    assert!(
        is_circuit_multiaddr(&warp_dial[0]),
        "/p2p-circuit must be dialed ahead of outbound-only WARP IPv6: {warp_dial:?}"
    );
}

#[test]
fn stalled_direct_dials_fall_back_immediately_to_relay_circuit_without_10s_timeout() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let tmp_dir = std::env::temp_dir().join(format!(
            "kcats_happy_eyeballs_relay_{}",
            uuid::Uuid::new_v4()
        ));
        std::fs::create_dir_all(&tmp_dir).unwrap();

        // Two TCP blackholes that accept TCP connections and stall forever without speaking Noise
        // (would block all 2 slots for 10s under the old concurrency=2 direct-before-circuit order).
        let bh1 = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let bh2 = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let bh1_port = bh1.local_addr().unwrap().port();
        let bh2_port = bh2.local_addr().unwrap().port();
        let _bh_task = tokio::spawn(async move {
            let mut held = Vec::new();
            loop {
                tokio::select! {
                    Ok((s, _)) = bh1.accept() => held.push(s),
                    Ok((s, _)) = bh2.accept() => held.push(s),
                    else => break,
                }
            }
        });

        let relay_db = tmp_dir.join("relay.db");
        let relay_listen: coll::List = vec![
            "/ip4/127.0.0.1/tcp/0".to_string().fit(),
            "/ip4/127.0.0.1/udp/0/quic-v1".to_string().fit(),
        ]
        .into_iter()
        .collect();
        let relay_peer = peer_start(
            assoc::Association::derive_iter([
                (fit!("listen"), relay_listen.fit()),
                (fit!("relay-server"), true.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("db"), relay_db.to_string_lossy().to_string().fit()),
            ])
            .fit(),
        )
        .into_future()
        .await
        .unwrap();
        let relay_h = lookup_peer_handle(&relay_peer).unwrap();
        let relay_addrs = relay_h.refresh_addrs().await;
        let relay_full = relay_addrs
            .iter()
            .find(|a| a.contains("/quic-v1"))
            .unwrap_or(&relay_addrs[0])
            .clone();
        let relay_full = if relay_full.contains("/p2p/") {
            relay_full
        } else {
            format!("{relay_full}/p2p/{}", relay_h.peer_id)
        };

        let mk_client = |name: &str| {
            let db_path = tmp_dir.join(format!("{name}.db"));
            let listen_list: coll::List = vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()]
                .into_iter()
                .collect();
            let relays_list: coll::List = vec![relay_full.clone().fit()].into_iter().collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("relay"), relays_list.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("relay-server"), "never".to_string().fit()),
                (fit!("db"), db_path.to_string_lossy().to_string().fit()),
            ])
            .fit()
        };

        let bridge = peer_start(mk_client("bridge")).into_future().await.unwrap();
        let phone = peer_start(mk_client("phone")).into_future().await.unwrap();
        let bridge_h = lookup_peer_handle(&bridge).unwrap();

        // Wait briefly for relay circuit reservation to establish on bridge.
        tokio::time::sleep(Duration::from_millis(400)).await;

        let circuit_to_bridge = format!("{relay_full}/p2p-circuit/p2p/{}", bridge_h.peer_id);
        let stalled_1: Multiaddr = format!("/ip4/127.0.0.1/tcp/{bh1_port}").parse().unwrap();
        let stalled_2: Multiaddr = format!("/ip4/127.0.0.1/tcp/{bh2_port}").parse().unwrap();
        let circuit_ma: Multiaddr = circuit_to_bridge.parse().unwrap();

        let ordered = build_dial_addrs_for_peer(
            bridge_h.peer_id,
            &[stalled_1, stalled_2, circuit_ma],
            None,
            &["/ip4/127.0.0.1/tcp/55555".parse().unwrap()],
            true,
        );
        assert!(is_circuit_multiaddr(&ordered[2]));

        // Dialing bridge via the Happy-Eyeballs address set must succeed well under the 10s blackhole timeout!
        let start = tokio::time::Instant::now();
        for cand in ordered.iter().take(3) {
            let _ = peer_connect(phone.clone(), cand.to_string().fit())
                .into_future()
                .await;
        }
        tokio::time::timeout(Duration::from_secs(4), async {
            loop {
                let peers_item = peer_peers(phone.clone()).into_future().await.unwrap();
                let list = coll::List::try_derive(peers_item).unwrap();
                let connected_ids: Vec<String> =
                    list.into_iter().filter_map(|x| x.try_fit().ok()).collect();
                if connected_ids.iter().any(|p| p == &bridge_h.peer_id.to_string()) {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(40)).await;
            }
        })
        .await
        .expect("phone must connect via /p2p-circuit without waiting 10s for stalled direct TCP dials");
        assert!(
            start.elapsed() < Duration::from_secs(4),
            "relay fallback took {:?} (expected < 4s)",
            start.elapsed()
        );

        let _ = peer_stop(phone).into_future().await;
        let _ = peer_stop(bridge).into_future().await;
        let _ = peer_stop(relay_peer).into_future().await;
        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}

#[test]
fn relay_net_groups_deduplicate_same_host_volunteers_across_pending_dual_stack_and_slaac() {
    let now = tokio::time::Instant::now();
    let explicit_hub = PeerId::random();
    let sibling_volunteer = PeerId::random();
    let independent_volunteer = PeerId::random();

    let pending_v6: Multiaddr = "/ip6/2001:db8:abcd:51b5::100/tcp/41017".parse().unwrap();
    let sibling_slaac_v6: Multiaddr =
        "/ip6/2001:db8:abcd:51b5:607e:7b31:8e54:2b65/tcp/41021".parse().unwrap();
    let independent_v6: Multiaddr = "/ip6/2001:db8:9999:1::1/udp/41017/quic-v1".parse().unwrap();

    // 1. While explicit relay is pending initial dial (not failed), its /48 IPv6 group is reserved.
    let mut pending_relay_addrs = HashSet::new();
    pending_relay_addrs.insert(pending_v6.clone());
    let pending_cooldowns = HashMap::new();
    let mut relay_hubs = HashMap::new();
    let mut connected_endpoints = HashMap::new();
    let mut peer_book = HashMap::new();

    let occupied_during_dial = collect_occupied_relay_net_groups(
        &relay_hubs,
        &pending_relay_addrs,
        &pending_cooldowns,
        &connected_endpoints,
        &peer_book,
        |_| false,
    );
    let sibling_groups = collect_peer_relay_net_groups(
        Some(&sibling_slaac_v6),
        None,
        std::iter::once(&sibling_slaac_v6),
    );
    assert!(
        !sibling_groups.is_disjoint(&occupied_during_dial),
        "SLAAC sibling daemon on same /48 must collide with pending explicit relay"
    );

    // 2. If explicit relay fails repeatedly (fails > 1), pending reservation releases so sibling can fall back.
    let mut failed_cooldowns = HashMap::new();
    failed_cooldowns.insert(pending_v6.clone(), (2u32, now));
    let occupied_when_down = collect_occupied_relay_net_groups(
        &relay_hubs,
        &pending_relay_addrs,
        &failed_cooldowns,
        &connected_endpoints,
        &peer_book,
        |_| false,
    );
    assert!(occupied_when_down.is_empty());

    // 3. If sibling volunteer connected first (or over dual-stack IPv4 while explicit hub connected over IPv6),
    // once explicit hub is connected, find_duplicate_volunteer_relays demotes the same-host sibling
    // while preserving an independent volunteer on a distinct /48 (even if both advertise private LAN IPs).
    let explicit_v4: Multiaddr = "/ip4/203.0.113.10/tcp/41017".parse().unwrap();
    let shared_docker_lan: Multiaddr = "/ip4/172.17.0.1/tcp/41017".parse().unwrap();
    let shared_home_lan: Multiaddr = "/ip4/192.168.1.10/tcp/41017".parse().unwrap();

    let _ = upsert_peer_book(
        &mut peer_book,
        explicit_hub,
        vec![
            pending_v6.clone(),
            explicit_v4.clone(),
            shared_docker_lan.clone(),
            shared_home_lan.clone(),
        ],
        Some(true),
        now,
        true,
        false,
    );
    let _ = upsert_peer_book(
        &mut peer_book,
        sibling_volunteer,
        vec![sibling_slaac_v6.clone(), shared_docker_lan.clone()],
        Some(true),
        now,
        true,
        false,
    );
    let _ = upsert_peer_book(
        &mut peer_book,
        independent_volunteer,
        vec![
            independent_v6.clone(),
            shared_docker_lan,
            shared_home_lan,
        ],
        Some(true),
        now,
        true,
        false,
    );

    // Explicit hub dialed over IPv4, sibling volunteer dialed over SLAAC IPv6: dual-stack peer_book links them!
    relay_hubs.insert(explicit_hub, explicit_v4.clone());
    relay_hubs.insert(sibling_volunteer, sibling_slaac_v6.clone());
    relay_hubs.insert(independent_volunteer, independent_v6.clone());
    connected_endpoints.insert(explicit_hub, explicit_v4);
    connected_endpoints.insert(sibling_volunteer, sibling_slaac_v6);
    connected_endpoints.insert(independent_volunteer, independent_v6);

    let mut explicit_set = HashSet::new();
    explicit_set.insert(explicit_hub);
    let confirmed = HashMap::new();

    let evicted = find_duplicate_volunteer_relays(
        &relay_hubs,
        &explicit_set,
        &connected_endpoints,
        &peer_book,
        &confirmed,
        false,
        |_| true,
    );
    assert_eq!(
        evicted,
        vec![sibling_volunteer],
        "same-host sibling volunteer must be evicted while independent /48 relay is preserved"
    );
}

#[test]
fn peer_demand_notifies_on_cold_get_heads_and_pushes_when_stream_created() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let tmp_dir = std::env::temp_dir().join(format!(
            "kcats_peer_demand_{}",
            uuid::Uuid::new_v4()
        ));
        std::fs::create_dir_all(&tmp_dir).unwrap();
        let mk_peer = |name: &str| {
            let db_path = tmp_dir.join(format!("{name}.db"));
            let listen_list: coll::List =
                vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()]
                    .into_iter()
                    .collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("mdns"), false.fit()),
                (fit!("relay-server"), "never".to_string().fit()),
                (fit!("db"), db_path.to_string_lossy().to_string().fit()),
            ])
            .fit()
        };

        let bridge = peer_start(mk_peer("bridge")).into_future().await.unwrap();
        let client = peer_start(mk_peer("client")).into_future().await.unwrap();
        let bridge_h = lookup_peer_handle(&bridge).unwrap();
        let client_h = lookup_peer_handle(&client).unwrap();

        let demand_rx = subscribe_peer_demand(&bridge).unwrap();
        let bridge_addrs = bridge_h.refresh_addrs().await;
        let dial_addr = format!("{}/p2p/{}", bridge_addrs[0], bridge_h.peer_id);
        let _ = peer_connect(client.clone(), dial_addr.fit())
            .into_future()
            .await
            .unwrap();

        let sk = graph_store::generate_signing_key();
        let pk = sk.verifying_key().to_bytes();
        let sid = "cold_demanded_quadkey_v1".to_string();

        // Client follows `sid` BEFORE bridge has created it!
        let follow_spec = assoc::Association::derive_iter([
            (fit!("id"), sid.clone().fit()),
            (fit!("pubkey"), pk.to_vec().fit()),
            (fit!("encrypted"), false.fit()),
        ])
        .fit();
        stream_follow(client.clone(), follow_spec)
            .into_future()
            .await
            .unwrap();

        // Bridge receives demand notification for `sid`!
        let ev = tokio::time::timeout(Duration::from_secs(3), demand_rx.recv_async())
            .await
            .expect("bridge should receive peer-demand event on cold GetHeads")
            .unwrap();
        let ev_assoc = assoc::Associative::try_derive(ev).unwrap();
        let demanded_sid: String = ev_assoc.get(&fit!("stream_id")).unwrap().try_fit().unwrap();
        assert_eq!(demanded_sid, sid);

        // Bridge now materializes, seals, and shares `sid` -> pre_subscriptions pushes immediately to client!
        {
            let mut g = bridge_h.store.lock().unwrap();
            g.create_stream(&sid, &pk, "stream", false).unwrap();
            g.put_keyring(&sid, Some(&sk.to_bytes()), None, None)
                .unwrap();
            g.append_node_upsert(
                &sid,
                "tile:2:1:1",
                "MapTile",
                "Tile 2/1/1",
                &serde_json::json!({"z": 2, "x": 1, "y": 1}),
                100,
            )
            .unwrap();
            let _ = g.seal_chunk(&sid, &sk, None, 101).unwrap();
        }
        bridge_h.share_stream(sid.clone(), true).await.unwrap();

        tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                let synced = {
                    let g = db::lock_shared_store(&client_h.store);
                    g.stream_info(&sid).is_ok_and(|i| i.tree_size == 1)
                        && g.missing_chunk_indices(&sid).is_ok_and(|m| m.is_empty())
                };
                if synced {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(30)).await;
            }
        })
        .await
        .expect("client must automatically receive pre-subscribed cold stream once bridge materializes it");

        let _ = peer_stop(bridge).into_future().await;
        let _ = peer_stop(client).into_future().await;
        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}

#[test]
fn reconnect_via_relay_instantly_catches_up_behind_heads_despite_stale_swarm_peers_and_port_rotation() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(async {
        let tmp_dir = std::env::temp_dir().join(format!(
            "kcats_reconnect_behind_head_{}",
            uuid::Uuid::new_v4()
        ));
        std::fs::create_dir_all(&tmp_dir).unwrap();
        let mk_peer = |name: &str, relay_always: bool| {
            let db_path = tmp_dir.join(format!("{name}.db"));
            let listen_list: coll::List =
                vec!["/ip4/127.0.0.1/tcp/0".to_string().fit()]
                    .into_iter()
                    .collect();
            assoc::Association::derive_iter([
                (fit!("listen"), listen_list.fit()),
                (fit!("mdns"), false.fit()),
                (
                    fit!("relay-server"),
                    if relay_always {
                        "always".to_string().fit()
                    } else {
                        "never".to_string().fit()
                    },
                ),
                (fit!("db"), db_path.to_string_lossy().to_string().fit()),
            ])
            .fit()
        };

        let hub1 = peer_start(mk_peer("hub1", true)).into_future().await.unwrap();
        let hub2 = peer_start(mk_peer("hub2", true)).into_future().await.unwrap();
        let hub1_info = peer_runtime_info(hub1.clone()).into_future().await.unwrap();
        let hub2_info = peer_runtime_info(hub2.clone()).into_future().await.unwrap();
        let hub1_addr = hub1_info.listen_addrs[0].clone();
        let hub2_addr = hub2_info.listen_addrs[0].clone();

        let writer = peer_start(mk_peer("writer", false)).into_future().await.unwrap();
        let reader = peer_start(mk_peer("reader", false)).into_future().await.unwrap();
        let writer_h = lookup_peer_handle(&writer).unwrap();
        let reader_h = lookup_peer_handle(&reader).unwrap();

        let _ = peer_relay(writer.clone(), hub1_addr.clone().fit())
            .into_future()
            .await
            .unwrap();
        let _ = peer_relay(reader.clone(), hub1_addr.clone().fit())
            .into_future()
            .await
            .unwrap();

        // Writer opens a stream and publishes chunk #1 (`tree_size = 1`).
        let sk = graph_store::generate_signing_key();
        let pk = sk.verifying_key().to_bytes();
        let sid = "behind_head_catchup_v1".to_string();
        {
            let mut g = writer_h.store.lock().unwrap();
            g.create_stream(&sid, &pk, "stream", false).unwrap();
            g.put_keyring(&sid, Some(&sk.to_bytes()), None, None)
                .unwrap();
            g.append_node_upsert(
                &sid,
                "msg:1",
                "Message",
                "Msg 1",
                &serde_json::json!({"body": "initial"}),
                100,
            )
            .unwrap();
            let _ = g.seal_chunk(&sid, &sk, None, 101).unwrap();
        }
        writer_h.share_stream(sid.clone(), true).await.unwrap();

        // Reader follows `sid` and catches up to `tree_size = 1` (`has_local_head = true`,
        // `known_swarm_peers` populated with writer's initial port / hub1 circuit).
        let follow_spec = assoc::Association::derive_iter([
            (fit!("id"), sid.clone().fit()),
            (fit!("pubkey"), pk.to_vec().fit()),
            (fit!("encrypted"), false.fit()),
        ])
        .fit();
        stream_follow(reader.clone(), follow_spec)
            .into_future()
            .await
            .unwrap();

        tokio::time::timeout(Duration::from_secs(4), async {
            loop {
                let synced = {
                    let g = db::lock_shared_store(&reader_h.store);
                    g.stream_info(&sid).is_ok_and(|i| i.tree_size == 1)
                        && g.missing_chunk_indices(&sid).is_ok_and(|m| m.is_empty())
                };
                if synced {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(30)).await;
            }
        })
        .await
        .expect("initial tree_size=1 sync via hub1 should succeed");

        // Reader goes offline; meanwhile hub1 shuts down, writer rotates its port via
        // `peer_refresh_network`, moves exclusively to `hub2`, and appends 3 new chunks (`tree_size = 4`).
        let _ = peer_remove_relay(reader.clone(), hub1_addr.clone().fit())
            .into_future()
            .await
            .unwrap();
        let _ = peer_refresh_network(reader.clone())
            .into_future()
            .await
            .unwrap();
        let _ = peer_remove_relay(writer.clone(), hub1_addr.fit())
            .into_future()
            .await
            .unwrap();
        let _ = peer_stop(hub1).into_future().await;
        let _ = peer_refresh_network(writer.clone())
            .into_future()
            .await
            .unwrap();
        let _ = peer_relay(writer.clone(), hub2_addr.clone().fit())
            .into_future()
            .await
            .unwrap();
        tokio::time::sleep(Duration::from_millis(200)).await;

        for seq in 2..=4u64 {
            let head = {
                let mut g = writer_h.store.lock().unwrap();
                g.append_node_upsert(
                    &sid,
                    &format!("msg:{seq}"),
                    "Message",
                    &format!("Msg {seq}"),
                    &serde_json::json!({"body": format!("offline-{seq}")}),
                    100 + seq as i64,
                )
                .unwrap();
                g.seal_chunk(&sid, &sk, None, 101 + seq as i64)
                    .unwrap()
                    .expect("sealed head")
            };
            writer_h.notify_local_head(sid.clone(), head);
        }

        // Reader comes back online onto `hub2` (green bars!). Even though reader already had
        // `has_local_head = true` (`tree_size = 1`) and stale `known_swarm_peers` pointing at
        // writer's dead old port/hub1, reader must discover writer on `hub2` and catch up to
        // `tree_size = 4` within seconds!
        let _ = peer_refresh_network(reader.clone())
            .into_future()
            .await
            .unwrap();
        let _ = peer_relay(reader.clone(), hub2_addr.fit())
            .into_future()
            .await
            .unwrap();

        tokio::time::timeout(Duration::from_secs(4), async {
            loop {
                let caught_up = {
                    let g = db::lock_shared_store(&reader_h.store);
                    g.stream_info(&sid).is_ok_and(|i| i.tree_size == 4)
                        && g.missing_chunk_indices(&sid).is_ok_and(|m| m.is_empty())
                };
                if caught_up {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(40)).await;
            }
        })
        .await
        .expect("reader must catch up from tree_size=1 to tree_size=4 within <4s after reconnecting to relay");

        let _ = peer_stop(reader).into_future().await;
        let _ = peer_stop(writer).into_future().await;
        let _ = peer_stop(hub2).into_future().await;
        let _ = std::fs::remove_dir_all(&tmp_dir);
    });
}
