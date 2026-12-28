//! Peer-to-peer stream discovery, NAT traversal, blind durability replication,
//! and native `kcats` `In::Stream` / `Out::Stream` pipes built on `libp2p` and `graph_store`.

use crate::axiom;
use crate::derivation::*;
use crate::serialize::Emit;
use crate::types::container::{self as coll, associative as assoc, error::Error};
use crate::types::{self, Bytes, Item};
use crate::{fit, list};

use super::db;
use super::platform::{NetworkSnapshot, PowerSnapshot};
use crate::config::PlatformConfig;

use futures::StreamExt;
use graph_store::crypto::{
    derive_blob_dht_key, derive_dht_key, derive_stream_capability, generate_signing_key,
    generate_stream_secret, StreamHead, StreamKey,
};
use graph_store::ed25519_dalek::SigningKey;
use graph_store::merkle::Hash;
use graph_store::store::VerifiedChunk;
use graph_store::{blob_chunk_range_for_slice, BlobRef, GraphStore, VerifiedBlobChunk};

use libp2p::core::transport::ListenerId;
use libp2p::core::upgrade::{InboundUpgrade, UpgradeInfo};
use libp2p::core::Endpoint;
use libp2p::kad::store::MemoryStore;
use libp2p::kad::{self, Mode as KadMode, RecordKey};
use libp2p::multiaddr::Protocol;
use libp2p::request_response::{self, OutboundRequestId, ProtocolSupport, ResponseChannel};
use libp2p::swarm::behaviour::toggle::Toggle;
use libp2p::swarm::dial_opts::{DialOpts, PeerCondition};
use libp2p::swarm::handler::{
    ConnectionEvent, FullyNegotiatedInbound, InboundUpgradeSend, ListenUpgradeError,
};
use libp2p::swarm::{
    ConnectionDenied, ConnectionHandler, ConnectionHandlerEvent, ConnectionId, DialError,
    FromSwarm, NetworkBehaviour, Stream, SubstreamProtocol, SwarmEvent, THandler,
    THandlerInEvent, THandlerOutEvent, ToSwarm,
};
use libp2p::{autonat, dcutr, identify, identity, mdns, noise, ping, relay, tcp, yamux};
use libp2p::{Multiaddr, PeerId, StreamProtocol, Swarm};

use once_cell::sync::Lazy;
use rand::seq::SliceRandom;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::{HashMap, HashSet};
use std::net::IpAddr;
use std::num::NonZeroU8;
use std::path::{Path, PathBuf};
use std::pin::Pin;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::task::{Context, Poll, Waker};
use std::time::Duration;
use tokio::sync::{mpsc, oneshot};

tokio::task_local! {
    static TASK_WRITER_ROOT: Option<String>;
}

pub fn current_scoped_writer_root() -> Option<String> {
    TASK_WRITER_ROOT.try_with(|v| v.clone()).ok().flatten()
}

pub async fn with_scoped_writer_root<F: std::future::Future>(
    root_id: Option<String>,
    fut: F,
) -> F::Output {
    TASK_WRITER_ROOT.scope(root_id, fut).await
}

fn constant_time_eq_32(a: &[u8; 32], b: &[u8; 32]) -> bool {
    let mut diff = 0u8;
    for i in 0..32 {
        diff |= a[i] ^ b[i];
    }
    diff == 0
}

pub fn check_writer_root_on_store(
    store: &GraphStore,
    stream_id: &str,
    active_writer_root: &str,
) -> Result<(), Error> {
    if let Ok(info) = store.stream_info(stream_id) {
        if let Some(rid) = info.root_id {
            let owner_b64 = graph_store::encode_b64(&rid);
            if owner_b64 != active_writer_root {
                return Err(p2p_err(format!(
                    "write blocked: stream '{stream_id}' is owned by '{owner_b64}', active persona is '{active_writer_root}'"
                )));
            }
        } else if !store
            .persona_has_stream(active_writer_root, stream_id)
            .map_err(db::store_err)?
        {
            return Err(p2p_err(format!(
                "write blocked: stream '{stream_id}' is not owned by active persona '{active_writer_root}'"
            )));
        }
    }
    Ok(())
}

pub fn check_writer_root_for_stream(stream_id: &str) -> Result<(), Error> {
    let Some(active_w) = current_scoped_writer_root() else {
        return Ok(());
    };
    let Ok(db_path) = db::resolve_db_path() else {
        return Ok(());
    };
    let shared = db::open_shared_store(&db_path)?;
    let store = shared.lock().map_err(|_| p2p_err("store lock poisoned"))?;
    check_writer_root_on_store(&store, stream_id, &active_w)
}

const SUBVERSE_KAD_PROTOCOL: StreamProtocol = StreamProtocol::new("/subverse/kad/1.0.0");
const SUBVERSE_STREAM_PROTOCOL: StreamProtocol = StreamProtocol::new("/subverse/stream/1.0.0");
const SUBVERSE_ID_PROTOCOL: &str = "/subverse/id/1.0.0";
const RELAY_RENDEZVOUS_KEY: &[u8] = b"/subverse/relay/v2";
const RELAY_HOP_PROTOCOL: &str = "/libp2p/circuit/relay/0.2.0/hop";
const MAX_GET_PEERS_SAMPLE: usize = 16;
const MAX_PEER_BOOK_ENTRIES: usize = 512;
const MAX_KAD_ADDRS_PER_PEER: usize = 8;
const MAX_BOOK_ADDRS_PER_PEER: usize = 8;
const EPHEMERAL_PEER_IDLE_TIMEOUT: Duration = Duration::from_secs(600);
const SUBSCRIBER_TTL: Duration = Duration::from_secs(2 * 3600);
const RECENT_TRANSFER_WINDOW: Duration = Duration::from_secs(10);
const MAX_PEERS_EVICT_COOLDOWN: Duration = Duration::from_secs(300);
const MAX_PEERS_EVICT_COOLDOWN_LOW_POWER: Duration = Duration::from_secs(600);
const IDLE_EVICT_COOLDOWN: Duration = Duration::from_secs(300);
const PEER_FULL_SYNC_COOLDOWN_LOW_POWER: Duration = Duration::from_secs(600);
const PEER_FULL_SYNC_COOLDOWN_NORMAL: Duration = Duration::from_secs(120);
const MAX_CHUNKS_RESPONSE_WIRE_BYTES: usize = 2 * 1024 * 1024;

fn relay_rendezvous_record_key() -> RecordKey {
    let digest: [u8; 32] = Sha256::digest(RELAY_RENDEZVOUS_KEY).into();
    RecordKey::new(&digest)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum RelayServerMode {
    Always,
    Never,
    Auto,
}

#[derive(Debug, Clone)]
pub struct ActiveRelayEntry {
    pub host_label: String,
    pub transport: String,
    pub confirmed: bool,
    pub rtt_ms: Option<u32>,
}

#[derive(Debug, Clone)]
pub struct RecentTransferSample {
    pub target_id: String,
    pub direction: String,
    pub chunks: u32,
    pub bytes: u64,
    pub age_ms: u64,
}

#[derive(Debug, Clone)]
pub struct PeerRuntimeInfo {
    pub peer_id: String,
    pub listen_addrs: Vec<String>,
    pub external_addrs: Vec<String>,
    pub connected_peers: Vec<String>,
    pub nat_status: String,
    pub relay_role: String,
    pub known_peer_count: usize,
    pub active_relays_for_us: Vec<ActiveRelayEntry>,
    pub target_relays_for_us: usize,
    pub relaying_for_others_peers: usize,
    pub relaying_for_others_circuits: usize,
    pub relay_pause_reason: Option<String>,
    pub provided_count: usize,
    pub lan_peer_count: usize,
    pub recent_transfers: Vec<RecentTransferSample>,
}

#[derive(Debug, Clone)]
struct PeerBookEntry {
    addrs: Vec<Multiaddr>,
    is_relay: bool,
    last_seen: tokio::time::Instant,
    last_dial_attempt: Option<tokio::time::Instant>,
    fail_count: u32,
    net_group: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
struct PersistedPeerEntry {
    peer_id: String,
    addrs: Vec<String>,
    is_relay: bool,
}

fn multiaddr_ip(ma: &Multiaddr) -> Option<IpAddr> {
    ma.iter().find_map(|p| match p {
        Protocol::Ip4(ip) => Some(IpAddr::V4(ip)),
        Protocol::Ip6(ip) => Some(IpAddr::V6(ip)),
        _ => None,
    })
}

fn is_global_ipv6_multiaddr(ma: &Multiaddr) -> bool {
    match multiaddr_ip(ma) {
        Some(IpAddr::V6(ip)) => {
            !ip.is_loopback()
                && !ip.is_unspecified()
                && !ip.is_multicast()
                && (ip.segments()[0] & 0xe000) == 0x2000
        }
        _ => false,
    }
}

fn multiaddr_net_group(ma: &Multiaddr) -> Option<String> {
    match multiaddr_ip(ma) {
        Some(IpAddr::V4(ip)) => {
            let o = ip.octets();
            Some(format!("v4:{}.{}", o[0], o[1]))
        }
        Some(IpAddr::V6(ip)) => {
            let s = ip.segments();
            Some(format!("v6:{:x}:{:x}:{:x}", s[0], s[1], s[2]))
        }
        None => None,
    }
}

fn is_ac_power(pow: &PowerSnapshot) -> bool {
    !pow.saver && (pow.charging || pow.level.is_none() || pow.source == "ac")
}

fn is_low_power_idle(ephemeral: bool, pow: &PowerSnapshot, app_foreground: bool) -> bool {
    !ephemeral && !is_ac_power(pow) && !app_foreground
}

fn is_circuit_multiaddr(ma: &Multiaddr) -> bool {
    ma.iter().any(|p| matches!(p, Protocol::P2pCircuit))
}

fn is_quic_multiaddr(ma: &Multiaddr) -> bool {
    ma.iter().any(|p| matches!(p, Protocol::QuicV1))
}

fn extract_host_label_from_multiaddr(ma: &Multiaddr) -> Option<String> {
    for p in ma.iter() {
        match p {
            Protocol::Dns(h) | Protocol::Dns4(h) | Protocol::Dns6(h) | Protocol::Dnsaddr(h) => {
                return Some(h.to_string());
            }
            Protocol::Ip4(ip) => return Some(ip.to_string()),
            Protocol::Ip6(ip) => return Some(ip.to_string()),
            _ => {}
        }
    }
    None
}

fn is_loopback_multiaddr(ma: &Multiaddr) -> bool {
    matches!(multiaddr_ip(ma), Some(IpAddr::V4(ip)) if ip.is_loopback())
        || matches!(multiaddr_ip(ma), Some(IpAddr::V6(ip)) if ip.is_loopback())
}

fn is_routable_multiaddr(ma: &Multiaddr, allow_loopback: bool) -> bool {
    let mut saw_ip = false;
    for proto in ma.iter() {
        match proto {
            Protocol::Ip4(ip) => {
                saw_ip = true;
                if ip.is_unspecified() || ip.is_multicast() || ip.is_broadcast() || ip.is_link_local()
                {
                    return false;
                }
                if ip.is_loopback() && !allow_loopback {
                    return false;
                }
                if ip == std::net::Ipv4Addr::new(10, 0, 2, 15) {
                    return false;
                }
            }
            Protocol::Ip6(ip) => {
                saw_ip = true;
                if ip.is_unspecified() || ip.is_multicast() {
                    return false;
                }
                if ip.is_loopback() && !allow_loopback {
                    return false;
                }
                let seg0 = ip.segments()[0];
                // Reject fe80::/10 link-local and fec0::/10 deprecated site-local addresses.
                if (seg0 & 0xffc0) == 0xfe80 || (seg0 & 0xffc0) == 0xfec0 {
                    return false;
                }
            }
            _ => {}
        }
    }
    saw_ip || ma.iter().any(|p| {
        matches!(
            p,
            Protocol::Dns(_) | Protocol::Dns4(_) | Protocol::Dns6(_)
        )
    })
}

fn is_cgnat_ipv4(ip: std::net::Ipv4Addr) -> bool {
    let o = ip.octets();
    o[0] == 100 && (o[1] & 0b1100_0000) == 64
}

fn is_public_ipv4(ip: std::net::Ipv4Addr) -> bool {
    !ip.is_private()
        && !ip.is_loopback()
        && !ip.is_link_local()
        && !ip.is_unspecified()
        && !ip.is_multicast()
        && !ip.is_broadcast()
        && !is_cgnat_ipv4(ip)
}

fn is_public_ipv4_multiaddr(ma: &Multiaddr) -> bool {
    matches!(multiaddr_ip(ma), Some(IpAddr::V4(ip)) if is_public_ipv4(ip))
}

fn is_same_ipv4_subnet(a: std::net::Ipv4Addr, b: std::net::Ipv4Addr) -> bool {
    let is_lan = |ip: std::net::Ipv4Addr| ip.is_private() && !ip.is_loopback() && !is_cgnat_ipv4(ip);
    is_lan(a) && is_lan(b) && a.octets()[..3] == b.octets()[..3]
}

fn is_circuit_via_peer(ma: &Multiaddr, hub_pid: PeerId) -> bool {
    let mut saw_hub = false;
    for proto in ma.iter() {
        match proto {
            Protocol::P2p(p) if p == hub_pid => saw_hub = true,
            Protocol::P2pCircuit if saw_hub => return true,
            _ => {}
        }
    }
    false
}

fn select_preferred_socket_addr(addrs: &[std::net::SocketAddr]) -> Option<std::net::SocketAddr> {
    let rank = |sa: &std::net::SocketAddr| -> u8 {
        match sa {
            std::net::SocketAddr::V6(v6) => {
                let ip = *v6.ip();
                let seg0 = ip.segments()[0];
                if !ip.is_loopback()
                    && !ip.is_unspecified()
                    && !ip.is_multicast()
                    && (seg0 & 0xe000) == 0x2000
                {
                    0
                } else if !ip.is_loopback()
                    && !ip.is_unspecified()
                    && !ip.is_multicast()
                    && (seg0 & 0xffc0) != 0xfe80
                {
                    1
                } else {
                    3
                }
            }
            std::net::SocketAddr::V4(v4) => {
                if is_public_ipv4(*v4.ip()) {
                    2
                } else {
                    4
                }
            }
        }
    };
    addrs.iter().copied().min_by_key(rank)
}

fn addr_priority_tier(ma: &Multiaddr) -> u8 {
    let base = if is_global_ipv6_multiaddr(ma)
        || ma.iter().any(|p| matches!(p, Protocol::Dns6(_)))
    {
        0
    } else if is_public_ipv4_multiaddr(ma)
        || ma.iter().any(|p| matches!(p, Protocol::Dns(_) | Protocol::Dns4(_)))
    {
        1
    } else {
        2
    };
    if is_circuit_multiaddr(ma) {
        base + 3
    } else {
        base
    }
}

fn prioritize_and_cap_addrs(
    addrs: impl IntoIterator<Item = Multiaddr>,
    allow_loopback: bool,
    cap: usize,
) -> Vec<Multiaddr> {
    let mut tiered: [Vec<Multiaddr>; 6] = std::array::from_fn(|_| Vec::new());
    let mut seen: HashSet<Multiaddr> = HashSet::new();
    for ma in addrs {
        if !is_routable_multiaddr(&ma, allow_loopback) {
            continue;
        }
        if seen.insert(ma.clone()) {
            let tier = addr_priority_tier(&ma) as usize;
            tiered[tier].push(ma);
        }
    }
    for bucket in &mut tiered {
        bucket.sort_by_key(|a| !is_quic_multiaddr(a));
    }
    tiered.into_iter().flatten().take(cap).collect()
}

/// Build an ordered dial candidate list for `peer_id`:
/// 0: Direct Global IPv6, 1: Direct Same-Subnet LAN IPv4 (or loopback),
/// 2: Direct Public IPv4, 3: Global IPv6 `/p2p-circuit`, 4: Public IPv4 `/p2p-circuit`,
/// 5: Other direct/circuit (off-subnet private/CGNAT IPv4, ULA, private circuit).
fn build_dial_addrs_for_peer(
    peer_id: PeerId,
    peer_addrs: &[Multiaddr],
    extra_addr: Option<&Multiaddr>,
    local_listen_addrs: &[Multiaddr],
    allow_loopback: bool,
) -> Vec<Multiaddr> {
    let local_lan_v4: Vec<std::net::Ipv4Addr> = local_listen_addrs
        .iter()
        .filter(|a| !is_circuit_multiaddr(a))
        .filter_map(|a| match multiaddr_ip(a) {
            Some(IpAddr::V4(ip)) if ip.is_private() && !ip.is_loopback() && !is_cgnat_ipv4(ip) => {
                Some(ip)
            }
            _ => None,
        })
        .collect();

    let mut buckets: [Vec<Multiaddr>; 6] = std::array::from_fn(|_| Vec::new());
    let mut seen: HashSet<Multiaddr> = HashSet::new();

    for raw in peer_addrs.iter().chain(extra_addr.into_iter()) {
        if !is_routable_multiaddr(raw, allow_loopback) {
            continue;
        }
        let Ok(norm) = raw.clone().with_p2p(peer_id) else {
            continue;
        };
        if !seen.insert(norm.clone()) {
            continue;
        }
        let circuit = is_circuit_multiaddr(&norm);
        let has_dns6 = norm.iter().any(|p| matches!(p, Protocol::Dns6(_)));
        let has_dns4 = norm
            .iter()
            .any(|p| matches!(p, Protocol::Dns(_) | Protocol::Dns4(_)));
        let bucket = if !circuit {
            if is_global_ipv6_multiaddr(&norm) || has_dns6 {
                0
            } else if is_loopback_multiaddr(&norm)
                || matches!(
                    multiaddr_ip(&norm),
                    Some(IpAddr::V4(ip)) if local_lan_v4.iter().any(|&loc| is_same_ipv4_subnet(ip, loc))
                )
            {
                1
            } else if is_public_ipv4_multiaddr(&norm) || has_dns4 {
                2
            } else {
                5
            }
        } else if is_global_ipv6_multiaddr(&norm) || has_dns6 {
            3
        } else if is_public_ipv4_multiaddr(&norm) || has_dns4 {
            4
        } else {
            5
        };
        buckets[bucket].push(norm);
    }

    for bucket in &mut buckets {
        bucket.sort_by_key(|a| !is_quic_multiaddr(a));
    }
    buckets.into_iter().flatten().collect()
}

fn dial_peer_ipv6_first(
    swarm: &mut Swarm<SubverseBehaviour>,
    peer_id: PeerId,
    addrs: Vec<Multiaddr>,
    force: bool,
) -> Result<(), DialError> {
    if addrs.is_empty() {
        return Err(DialError::NoAddresses);
    }
    let cond = if force {
        PeerCondition::Always
    } else {
        PeerCondition::DisconnectedAndNotDialing
    };
    let opts = DialOpts::peer_id(peer_id)
        .condition(cond)
        .addresses(addrs)
        .override_dial_concurrency_factor(NonZeroU8::new(2).unwrap())
        .build();
    swarm.dial(opts)
}

fn replace_kad_peer_addrs(
    swarm: &mut Swarm<SubverseBehaviour>,
    kad_addrs: &mut HashMap<PeerId, Vec<Multiaddr>>,
    peer_id: PeerId,
    raw_addrs: impl IntoIterator<Item = Multiaddr>,
    allow_loopback: bool,
) {
    let normalized = raw_addrs
        .into_iter()
        .filter_map(|a| a.with_p2p(peer_id).ok());
    let prev = kad_addrs.get(&peer_id).cloned().unwrap_or_default();
    let fresh = prioritize_and_cap_addrs(
        normalized.chain(prev.iter().cloned()),
        allow_loopback,
        MAX_KAD_ADDRS_PER_PEER,
    );
    if fresh.is_empty() {
        return;
    }
    for addr in &fresh {
        if !prev.contains(addr) {
            swarm.behaviour_mut().kad.add_address(&peer_id, addr.clone());
        }
    }
    for old in &prev {
        if !fresh.contains(old) {
            swarm.behaviour_mut().kad.remove_address(&peer_id, old);
        }
    }
    kad_addrs.insert(peer_id, fresh);
}

fn add_kad_peer_addr_bounded(
    swarm: &mut Swarm<SubverseBehaviour>,
    kad_addrs: &mut HashMap<PeerId, Vec<Multiaddr>>,
    peer_id: PeerId,
    addr: Multiaddr,
    allow_loopback: bool,
) {
    if !is_routable_multiaddr(&addr, allow_loopback) {
        return;
    }
    let Ok(norm) = addr.with_p2p(peer_id) else {
        return;
    };
    let prev = kad_addrs.get(&peer_id).cloned().unwrap_or_default();
    if prev.contains(&norm) {
        return;
    }
    let fresh = prioritize_and_cap_addrs(
        std::iter::once(norm).chain(prev.iter().cloned()),
        allow_loopback,
        MAX_KAD_ADDRS_PER_PEER,
    );
    if fresh == prev {
        return;
    }
    for addr in &fresh {
        if !prev.contains(addr) {
            swarm.behaviour_mut().kad.add_address(&peer_id, addr.clone());
        }
    }
    for old in &prev {
        if !fresh.contains(old) {
            swarm.behaviour_mut().kad.remove_address(&peer_id, old);
        }
    }
    kad_addrs.insert(peer_id, fresh);
}

#[allow(clippy::too_many_arguments)]
fn dial_discovered_provider(
    swarm: &mut Swarm<SubverseBehaviour>,
    provider: PeerId,
    relay_hubs: &HashMap<PeerId, Multiaddr>,
    kad_addrs: &mut HashMap<PeerId, Vec<Multiaddr>>,
    peer_book: &HashMap<PeerId, PeerBookEntry>,
    known_listen_addrs: &[Multiaddr],
    allow_loopback: bool,
    dial_cooldowns: &mut HashMap<PeerId, tokio::time::Instant>,
    evicted_peers: &HashMap<PeerId, tokio::time::Instant>,
    max_peers: usize,
    now: tokio::time::Instant,
) {
    if !relay_hubs.contains_key(&provider) {
        let connected_count = swarm.connected_peers().count();
        if connected_count >= max_peers {
            return;
        }
        if connected_count > 0
            && evicted_peers
                .get(&provider)
                .is_some_and(|until| now < *until)
        {
            return;
        }
    }
    if dial_cooldowns
        .get(&provider)
        .is_some_and(|t| now.duration_since(*t) < Duration::from_secs(10))
    {
        return;
    }
    let mut candidate_addrs: Vec<Multiaddr> = Vec::new();
    if let Some(entry) = peer_book.get(&provider) {
        candidate_addrs.extend(entry.addrs.iter().cloned());
    }
    if let Some(kaddrs) = kad_addrs.get(&provider) {
        candidate_addrs.extend(kaddrs.iter().cloned());
    }
    for (&hub_pid, hub_base) in relay_hubs {
        if hub_pid == provider || !swarm.is_connected(&hub_pid) {
            continue;
        }
        let mut circuit = hub_base.clone();
        if !matches!(circuit.iter().last(), Some(Protocol::P2p(_))) {
            circuit.push(Protocol::P2p(hub_pid));
        }
        circuit.push(Protocol::P2pCircuit);
        circuit.push(Protocol::P2p(provider));
        add_kad_peer_addr_bounded(
            swarm,
            kad_addrs,
            provider,
            circuit.clone(),
            allow_loopback,
        );
        candidate_addrs.push(circuit);
    }
    let dial_addrs = build_dial_addrs_for_peer(
        provider,
        &candidate_addrs,
        None,
        known_listen_addrs,
        allow_loopback,
    );
    let dialed = if !dial_addrs.is_empty() {
        dial_peer_ipv6_first(swarm, provider, dial_addrs, false).is_ok()
    } else {
        swarm.dial(provider).is_ok()
    };
    if dialed {
        dial_cooldowns.insert(provider, now);
    }
}

fn evaluate_volunteer_relay(
    mode: RelayServerMode,
    nat_status: &autonat::NatStatus,
    listen_addrs: &[Multiaddr],
    net: &NetworkSnapshot,
    pow: &PowerSnapshot,
) -> bool {
    match mode {
        RelayServerMode::Always => true,
        RelayServerMode::Never => false,
        RelayServerMode::Auto => {
            let reachable = matches!(nat_status, autonat::NatStatus::Public(_))
                || (!matches!(nat_status, autonat::NatStatus::Private)
                    && listen_addrs.iter().any(is_global_ipv6_multiaddr));
            let unmetered = net.online && !net.metered && !net.saver;
            reachable && unmetered && is_ac_power(pow)
        }
    }
}

fn desired_inbound_relay_slots(
    net: &NetworkSnapshot,
    pow: &PowerSnapshot,
    mode: RelayServerMode,
) -> usize {
    if mode == RelayServerMode::Always || !net.online {
        0
    } else if net.metered || net.saver || pow.saver || !is_ac_power(pow) {
        2
    } else {
        3
    }
}

fn compute_relay_pause_reason(
    mode: RelayServerMode,
    net: &NetworkSnapshot,
    pow: &PowerSnapshot,
    nat_status: &autonat::NatStatus,
    listen_addrs: &[Multiaddr],
) -> Option<String> {
    if mode == RelayServerMode::Never {
        return Some("Disabled".to_string());
    }
    if evaluate_volunteer_relay(mode, nat_status, listen_addrs, net, pow) {
        return None;
    }
    if !net.online {
        Some("Offline".to_string())
    } else if net.metered || net.saver {
        Some("Paused on metered connection".to_string())
    } else if !is_ac_power(pow) {
        Some("Paused on battery power".to_string())
    } else {
        Some("Paused behind NAT".to_string())
    }
}

fn record_recent_transfer(
    map: &mut HashMap<String, (String, u32, u64, tokio::time::Instant)>,
    target_id: String,
    direction: &str,
    chunks: u32,
    bytes: u64,
) {
    let now = tokio::time::Instant::now();
    map.retain(|_, (_, _, _, ts)| now.duration_since(*ts) <= RECENT_TRANSFER_WINDOW);
    let key = format!("{direction}:{target_id}");
    if let Some((dir, prev_chunks, prev_bytes, ts)) = map.get_mut(&key) {
        if dir == direction && now.duration_since(*ts) <= RECENT_TRANSFER_WINDOW {
            *prev_chunks = prev_chunks.saturating_add(chunks);
            *prev_bytes = prev_bytes.saturating_add(bytes);
            *ts = now;
            return;
        }
    }
    map.insert(key, (direction.to_string(), chunks, bytes, now));
}

fn compute_peer_budgets(
    net: &NetworkSnapshot,
    pow: &PowerSnapshot,
    relay_active: bool,
    app_foreground: bool,
) -> (usize, usize) {
    if !is_ac_power(pow) && !app_foreground {
        (0, 6)
    } else if net.metered || net.saver || pow.saver {
        (0, 8)
    } else if !is_ac_power(pow) {
        (0, 12)
    } else if relay_active {
        (0, 64)
    } else {
        (0, 24)
    }
}

fn relay_fast_poll_delay(poll_num: u8) -> Option<Duration> {
    match poll_num {
        0 => Some(Duration::from_millis(500)),
        1 => Some(Duration::from_secs(1)),
        2 => Some(Duration::from_secs(2)),
        3 => Some(Duration::from_secs(3)),
        4 => Some(Duration::from_secs(5)),
        _ => None,
    }
}

#[allow(clippy::too_many_arguments)]
fn compute_next_maint_delay(
    low_power_idle: bool,
    has_missing_chunks: bool,
    has_unsynced_connected: bool,
    in_relay_fast_window: bool,
    has_fast_dht_retry: bool,
    connected_empty: bool,
    online: bool,
    has_relays: bool,
    relay_retry_secs: u64,
) -> Duration {
    if has_missing_chunks || in_relay_fast_window || has_unsynced_connected {
        Duration::from_millis(500)
    } else if low_power_idle {
        if connected_empty && online && has_relays {
            Duration::from_secs(relay_retry_secs.clamp(15, 300))
        } else {
            Duration::from_secs(600)
        }
    } else if has_fast_dht_retry {
        Duration::from_secs(2)
    } else {
        Duration::from_secs(30)
    }
}

fn build_autonat_behaviour(peer_id: PeerId) -> autonat::Behaviour {
    let cfg = autonat::Config {
        retry_interval: Duration::from_secs(300),
        refresh_interval: Duration::from_secs(30 * 60),
        throttle_server_period: Duration::from_secs(300),
        ..Default::default()
    };
    autonat::Behaviour::new(peer_id, cfg)
}

fn build_relay_server_behaviour(peer_id: PeerId, dedicated: bool) -> relay::Behaviour {
    let mut rcfg = relay::Config::default();
    if dedicated {
        rcfg.max_reservations = 128;
        rcfg.max_circuits = 256;
        rcfg.max_circuit_bytes = 64 * 1024 * 1024;
        rcfg.max_circuit_duration = Duration::from_secs(3600);
    } else {
        rcfg.max_reservations = 16;
        rcfg.max_circuits = 32;
        rcfg.max_circuit_bytes = 16 * 1024 * 1024;
        rcfg.max_circuit_duration = Duration::from_secs(900);
    }
    relay::Behaviour::new(peer_id, rcfg)
}

fn peer_key_path(db_path: &Path) -> Option<PathBuf> {
    let s = db_path.to_string_lossy();
    if s.is_empty() || s == ":memory:" || s.starts_with('{') {
        return None;
    }
    Some(PathBuf::from(format!("{s}.peer_key")))
}

fn load_or_create_peer_keypair(db_path: &Path) -> identity::Keypair {
    if let Some(path) = peer_key_path(db_path) {
        if let Ok(bytes) = std::fs::read(&path) {
            if let Ok(kp) = identity::Keypair::from_protobuf_encoding(&bytes) {
                return kp;
            }
        }
        let kp = identity::Keypair::generate_ed25519();
        if let Ok(encoded) = kp.to_protobuf_encoding() {
            if let Some(parent) = path.parent() {
                let _ = std::fs::create_dir_all(parent);
            }
            if std::fs::write(&path, encoded).is_ok() {
                #[cfg(unix)]
                {
                    use std::os::unix::fs::PermissionsExt;
                    let _ = std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o600));
                }
            }
        }
        return kp;
    }
    identity::Keypair::generate_ed25519()
}

fn peer_cache_path(db_path: &Path) -> Option<PathBuf> {
    let s = db_path.to_string_lossy();
    if s.is_empty() || s == ":memory:" || s.starts_with('{') {
        return None;
    }
    Some(PathBuf::from(format!("{s}.peers.json")))
}

fn load_persisted_peer_book(db_path: &Path) -> Vec<PersistedPeerEntry> {
    let Some(path) = peer_cache_path(db_path) else {
        return Vec::new();
    };
    let Ok(raw) = std::fs::read_to_string(path) else {
        return Vec::new();
    };
    serde_json::from_str(&raw).unwrap_or_default()
}

fn save_persisted_peer_book(db_path: &Path, book: &HashMap<PeerId, PeerBookEntry>) {
    let Some(path) = peer_cache_path(db_path) else {
        return;
    };
    let mut entries: Vec<(&PeerId, &PeerBookEntry)> = book
        .iter()
        .filter(|(_, e)| e.fail_count < 4)
        .collect();
    entries.sort_by(|a, b| b.1.last_seen.cmp(&a.1.last_seen));
    let persisted: Vec<PersistedPeerEntry> = entries
        .into_iter()
        .take(64)
        .filter_map(|(pid, e)| {
            let addrs: Vec<String> = e
                .addrs
                .iter()
                .filter(|a| {
                    !matches!(
                        multiaddr_ip(a),
                        Some(IpAddr::V4(ip)) if ip.is_loopback()
                    ) && !matches!(
                        multiaddr_ip(a),
                        Some(IpAddr::V6(ip)) if ip.is_loopback()
                    )
                })
                .take(MAX_BOOK_ADDRS_PER_PEER)
                .map(|a| a.to_string())
                .collect();
            if addrs.is_empty() {
                None
            } else {
                Some(PersistedPeerEntry {
                    peer_id: pid.to_string(),
                    addrs,
                    is_relay: e.is_relay,
                })
            }
        })
        .collect();
    if let Ok(json) = serde_json::to_string(&persisted) {
        let _ = std::fs::write(path, json);
    }
}

fn upsert_peer_book(
    book: &mut HashMap<PeerId, PeerBookEntry>,
    peer_id: PeerId,
    addrs: impl IntoIterator<Item = Multiaddr>,
    is_relay: Option<bool>,
    now: tokio::time::Instant,
    replace_addrs: bool,
    allow_loopback: bool,
) -> bool {
    let filtered = prioritize_and_cap_addrs(addrs, allow_loopback, MAX_BOOK_ADDRS_PER_PEER);
    if !book.contains_key(&peer_id) && filtered.is_empty() && is_relay != Some(true) {
        return false;
    }

    let mut changed = false;
    if book.len() >= MAX_PEER_BOOK_ENTRIES && !book.contains_key(&peer_id) {
        let victim = book
            .iter()
            .filter(|(_, e)| !e.is_relay)
            .min_by_key(|(_, e)| (std::cmp::Reverse(e.fail_count), e.last_seen))
            .map(|(p, _)| *p)
            .or_else(|| {
                book.iter()
                    .min_by_key(|(_, e)| (std::cmp::Reverse(e.fail_count), e.last_seen))
                    .map(|(p, _)| *p)
            });
        if let Some(oldest) = victim {
            book.remove(&oldest);
            changed = true;
        }
    }
    let is_new = !book.contains_key(&peer_id);
    let entry = book.entry(peer_id).or_insert_with(|| PeerBookEntry {
        addrs: Vec::new(),
        is_relay: false,
        last_seen: now,
        last_dial_attempt: None,
        fail_count: 0,
        net_group: None,
    });
    if is_new {
        changed = true;
    }
    entry.last_seen = now;
    if let Some(r) = is_relay {
        if entry.is_relay != r {
            entry.is_relay = r;
            changed = true;
        }
    }
    if replace_addrs && !filtered.is_empty() {
        let merged = prioritize_and_cap_addrs(
            filtered.into_iter().chain(entry.addrs.iter().cloned()),
            allow_loopback,
            MAX_BOOK_ADDRS_PER_PEER,
        );
        if entry.addrs != merged {
            entry.addrs = merged;
            entry.net_group = entry.addrs.iter().find_map(multiaddr_net_group);
            changed = true;
        }
    } else if !filtered.is_empty() {
        let merged = prioritize_and_cap_addrs(
            filtered.into_iter().chain(entry.addrs.iter().cloned()),
            allow_loopback,
            MAX_BOOK_ADDRS_PER_PEER,
        );
        if entry.addrs != merged {
            entry.addrs = merged;
            entry.net_group = entry.addrs.iter().find_map(multiaddr_net_group);
            changed = true;
        }
    }
    changed
}

fn current_platform_snapshots() -> (NetworkSnapshot, PowerSnapshot) {
    if let Ok(cfg) = PlatformConfig::get() {
        (cfg.state_hub.latest_network(), cfg.state_hub.latest_power())
    } else {
        (
            NetworkSnapshot {
                online: true,
                metered: false,
                saver: false,
                kind: Some("wired".to_string()),
            },
            PowerSnapshot {
                source: "ac".to_string(),
                level: None,
                charging: true,
                saver: false,
            },
        )
    }
}

fn p2p_err(msg: impl AsRef<str>) -> Error {
    Error::create(list!("p2p"), msg.as_ref(), Option::<Item>::None)
}

// --- Wire Protocol (`/subverse/stream/1.0.0`) ---

#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum StreamWireRequest {
    GetHead {
        stream_id: String,
        known_tree_size: u64,
        subscribe: bool,
    },
    GetChunks {
        stream_id: String,
        chunk_indices: Vec<u64>,
    },
    GetBlobChunks {
        merkle_root: Hash,
        chunk_indices: Vec<u64>,
    },
    PushHead {
        stream_id: String,
        head: StreamHead,
        consistency_proof: Option<Vec<Hash>>,
    },
    GetPeers,
    PutRecord {
        key: Vec<u8>,
        value: Vec<u8>,
    },
    GetRecord {
        key: Vec<u8>,
    },
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum StreamWireResponse {
    Head {
        stream_id: String,
        head: Option<StreamHead>,
        have_chunks: Vec<u64>,
        consistency_proof: Option<Vec<Hash>>,
    },
    Chunks {
        stream_id: String,
        chunks: Vec<VerifiedChunk>,
        historical_heads: Vec<StreamHead>,
    },
    BlobChunks {
        merkle_root: Hash,
        chunks: Vec<VerifiedBlobChunk>,
    },
    Peers {
        peers: Vec<String>,
    },
    Record {
        key: Vec<u8>,
        value: Option<Vec<u8>>,
    },
    Ack,
    Error(String),
}

enum GatedInboundUpgrade<U> {
    Enabled(U),
    Disabled,
}

impl<U: InboundUpgradeSend> UpgradeInfo for GatedInboundUpgrade<U> {
    type Info = U::Info;
    type InfoIter = std::vec::IntoIter<U::Info>;

    fn protocol_info(&self) -> Self::InfoIter {
        match self {
            GatedInboundUpgrade::Enabled(u) => u.protocol_info().collect::<Vec<_>>().into_iter(),
            GatedInboundUpgrade::Disabled => Vec::new().into_iter(),
        }
    }
}

impl<U: InboundUpgradeSend> InboundUpgrade<Stream> for GatedInboundUpgrade<U> {
    type Output = U::Output;
    type Error = U::Error;
    type Future = futures::future::Either<
        U::Future,
        futures::future::Pending<Result<U::Output, U::Error>>,
    >;

    fn upgrade_inbound(self, socket: Stream, info: Self::Info) -> Self::Future {
        match self {
            GatedInboundUpgrade::Enabled(u) => {
                futures::future::Either::Left(u.upgrade_inbound(socket, info))
            }
            GatedInboundUpgrade::Disabled => {
                futures::future::Either::Right(futures::future::pending())
            }
        }
    }
}

/// Connection handler wrapper that gates inbound protocol advertisement/negotiation
/// at runtime while preserving inner connection state across enable/disable cycles.
struct GatedConnectionHandler<H> {
    inner: H,
    enabled: Arc<AtomicBool>,
}

impl<H: ConnectionHandler> ConnectionHandler for GatedConnectionHandler<H> {
    type FromBehaviour = H::FromBehaviour;
    type ToBehaviour = H::ToBehaviour;
    type InboundProtocol = GatedInboundUpgrade<H::InboundProtocol>;
    type OutboundProtocol = H::OutboundProtocol;
    type InboundOpenInfo = Option<H::InboundOpenInfo>;
    type OutboundOpenInfo = H::OutboundOpenInfo;

    fn listen_protocol(&self) -> SubstreamProtocol<Self::InboundProtocol, Self::InboundOpenInfo> {
        if self.enabled.load(Ordering::Relaxed) {
            self.inner
                .listen_protocol()
                .map_upgrade(GatedInboundUpgrade::Enabled)
                .map_info(Some)
        } else {
            SubstreamProtocol::new(GatedInboundUpgrade::Disabled, None)
        }
    }

    fn on_behaviour_event(&mut self, event: Self::FromBehaviour) {
        self.inner.on_behaviour_event(event);
    }

    fn connection_keep_alive(&self) -> bool {
        self.inner.connection_keep_alive()
    }

    fn poll(
        &mut self,
        cx: &mut Context<'_>,
    ) -> Poll<
        ConnectionHandlerEvent<Self::OutboundProtocol, Self::OutboundOpenInfo, Self::ToBehaviour>,
    > {
        self.inner.poll(cx)
    }

    fn poll_close(&mut self, cx: &mut Context<'_>) -> Poll<Option<Self::ToBehaviour>> {
        self.inner.poll_close(cx)
    }

    fn on_connection_event(
        &mut self,
        event: ConnectionEvent<
            Self::InboundProtocol,
            Self::OutboundProtocol,
            Self::InboundOpenInfo,
            Self::OutboundOpenInfo,
        >,
    ) {
        match event {
            ConnectionEvent::FullyNegotiatedInbound(FullyNegotiatedInbound {
                protocol,
                info,
            }) => {
                if let Some(inner_info) = info {
                    if self.enabled.load(Ordering::Relaxed) {
                        self.inner
                            .on_connection_event(ConnectionEvent::FullyNegotiatedInbound(
                                FullyNegotiatedInbound {
                                    protocol,
                                    info: inner_info,
                                },
                            ));
                    }
                }
            }
            ConnectionEvent::ListenUpgradeError(ListenUpgradeError { info, error }) => {
                if let Some(inner_info) = info {
                    self.inner
                        .on_connection_event(ConnectionEvent::ListenUpgradeError(
                            ListenUpgradeError {
                                info: inner_info,
                                error,
                            },
                        ));
                }
            }
            ConnectionEvent::FullyNegotiatedOutbound(e) => {
                self.inner
                    .on_connection_event(ConnectionEvent::FullyNegotiatedOutbound(e));
            }
            ConnectionEvent::AddressChange(e) => {
                self.inner
                    .on_connection_event(ConnectionEvent::AddressChange(e));
            }
            ConnectionEvent::DialUpgradeError(e) => {
                self.inner
                    .on_connection_event(ConnectionEvent::DialUpgradeError(e));
            }
            ConnectionEvent::LocalProtocolsChange(e) => {
                self.inner
                    .on_connection_event(ConnectionEvent::LocalProtocolsChange(e));
            }
            ConnectionEvent::RemoteProtocolsChange(e) => {
                self.inner
                    .on_connection_event(ConnectionEvent::RemoteProtocolsChange(e));
            }
            _ => {}
        }
    }
}

/// NetworkBehaviour wrapper that supports runtime enabling/disabling without
/// replacing a `Toggle` instance (keeping inner connection maps synchronized
/// with `Swarm` `FromSwarm::ConnectionEstablished` / `ConnectionClosed` events).
struct GatedBehaviour<B> {
    inner: B,
    enabled: Arc<AtomicBool>,
    gate_poll: bool,
    need_drain: bool,
    drain_until: Option<std::time::Instant>,
    waker: Option<Waker>,
}

impl<B> GatedBehaviour<B> {
    fn new(inner: B, enabled: bool, gate_poll: bool) -> Self {
        Self {
            inner,
            enabled: Arc::new(AtomicBool::new(enabled)),
            gate_poll,
            need_drain: false,
            drain_until: None,
            waker: None,
        }
    }

    fn is_enabled(&self) -> bool {
        self.enabled.load(Ordering::Relaxed)
    }

    fn set_enabled(&mut self, enabled: bool) {
        let prev = self.enabled.swap(enabled, Ordering::Relaxed);
        if prev == enabled {
            return;
        }
        if enabled {
            self.drain_until = None;
            self.need_drain = false;
            if let Some(w) = self.waker.take() {
                w.wake();
            }
        } else if self.gate_poll {
            self.need_drain = true;
            self.drain_until = Some(std::time::Instant::now() + Duration::from_secs(35));
            if let Some(w) = self.waker.take() {
                w.wake();
            }
        }
    }
}

impl<B: NetworkBehaviour> NetworkBehaviour for GatedBehaviour<B> {
    type ConnectionHandler = GatedConnectionHandler<THandler<B>>;
    type ToSwarm = B::ToSwarm;

    fn handle_pending_inbound_connection(
        &mut self,
        connection_id: ConnectionId,
        local_addr: &Multiaddr,
        remote_addr: &Multiaddr,
    ) -> Result<(), ConnectionDenied> {
        self.inner
            .handle_pending_inbound_connection(connection_id, local_addr, remote_addr)
    }

    fn handle_established_inbound_connection(
        &mut self,
        connection_id: ConnectionId,
        peer: PeerId,
        local_addr: &Multiaddr,
        remote_addr: &Multiaddr,
    ) -> Result<THandler<Self>, ConnectionDenied> {
        let handler = self.inner.handle_established_inbound_connection(
            connection_id,
            peer,
            local_addr,
            remote_addr,
        )?;
        Ok(GatedConnectionHandler {
            inner: handler,
            enabled: self.enabled.clone(),
        })
    }

    fn handle_pending_outbound_connection(
        &mut self,
        connection_id: ConnectionId,
        maybe_peer: Option<PeerId>,
        addresses: &[Multiaddr],
        effective_role: Endpoint,
    ) -> Result<Vec<Multiaddr>, ConnectionDenied> {
        self.inner.handle_pending_outbound_connection(
            connection_id,
            maybe_peer,
            addresses,
            effective_role,
        )
    }

    fn handle_established_outbound_connection(
        &mut self,
        connection_id: ConnectionId,
        peer: PeerId,
        addr: &Multiaddr,
        role_override: Endpoint,
    ) -> Result<THandler<Self>, ConnectionDenied> {
        let handler = self.inner.handle_established_outbound_connection(
            connection_id,
            peer,
            addr,
            role_override,
        )?;
        Ok(GatedConnectionHandler {
            inner: handler,
            enabled: self.enabled.clone(),
        })
    }

    fn on_swarm_event(&mut self, event: FromSwarm) {
        let should_drain = self.gate_poll
            && !self.is_enabled()
            && matches!(event, FromSwarm::ConnectionClosed(_) | FromSwarm::DialFailure(_))
            && matches!(self.drain_until, Some(until) if std::time::Instant::now() < until);
        self.inner.on_swarm_event(event);
        if should_drain {
            self.need_drain = true;
        }
    }

    fn on_connection_handler_event(
        &mut self,
        peer_id: PeerId,
        connection_id: ConnectionId,
        event: THandlerOutEvent<Self>,
    ) {
        self.inner
            .on_connection_handler_event(peer_id, connection_id, event);
        if self.gate_poll && !self.is_enabled() {
            self.need_drain = true;
        }
    }

    fn poll(
        &mut self,
        cx: &mut Context<'_>,
    ) -> Poll<ToSwarm<Self::ToSwarm, THandlerInEvent<Self>>> {
        if !self.gate_poll || self.is_enabled() {
            return self.inner.poll(cx);
        }
        if self.need_drain {
            self.need_drain = false;
            let mut noop_cx = Context::from_waker(futures::task::noop_waker_ref());
            if let Poll::Ready(ev) = self.inner.poll(&mut noop_cx) {
                self.need_drain = true;
                return Poll::Ready(ev);
            }
        }
        self.waker = Some(cx.waker().clone());
        Poll::Pending
    }
}

#[derive(NetworkBehaviour)]
struct SubverseBehaviour {
    relay_client: relay::client::Behaviour,
    relay_server: Toggle<GatedBehaviour<relay::Behaviour>>,
    dcutr: dcutr::Behaviour,
    autonat: Toggle<GatedBehaviour<autonat::Behaviour>>,
    identify: identify::Behaviour,
    ping: ping::Behaviour,
    kad: kad::Behaviour<MemoryStore>,
    mdns: Toggle<mdns::tokio::Behaviour>,
    stream_rr: request_response::cbor::Behaviour<StreamWireRequest, StreamWireResponse>,
}

// --- Commands & Peer Actor State ---

enum PeerCommand {
    GetStatus(oneshot::Sender<(PeerId, Vec<String>)>),
    GetRuntimeInfo(oneshot::Sender<PeerRuntimeInfo>),
    GetPeers(oneshot::Sender<Vec<String>>),
    RefreshNetwork(oneshot::Sender<Result<(), String>>),
    UpdatePowerPolicy {
        app_foreground: bool,
    },
    Connect {
        addr: Multiaddr,
        reply: oneshot::Sender<Result<(), String>>,
    },
    ListenRelay {
        addr: Multiaddr,
        label_hint: Option<String>,
        reply: oneshot::Sender<Result<(), String>>,
    },
    RemoveRelay {
        raw_addr: String,
        resolved_addr: Option<Multiaddr>,
        reply: oneshot::Sender<Result<(), String>>,
    },
    PutRecord {
        key: Vec<u8>,
        value: Vec<u8>,
        reply: oneshot::Sender<()>,
    },
    GetRecord {
        key: Vec<u8>,
        reply: oneshot::Sender<Option<Vec<u8>>>,
    },
    ShareStream {
        stream_id: String,
        provide_dht: bool,
        reply: oneshot::Sender<Result<(), String>>,
    },
    WatchStream {
        stream_id: String,
        share: bool,
        reply: oneshot::Sender<Result<(), String>>,
    },
    UnwatchStream {
        stream_id: String,
        reply: oneshot::Sender<()>,
    },
    NotifyLocalHead {
        stream_id: String,
        head: StreamHead,
    },
    QueryRemoteHeads {
        stream_id: String,
    },
    ShareBlob {
        merkle_root: Hash,
        reply: oneshot::Sender<Result<(), String>>,
    },
    FetchBlobChunks {
        merkle_root: Hash,
        chunk_indices: Vec<u64>,
        watch_tx: tokio::sync::watch::Sender<u64>,
    },
    Stop(oneshot::Sender<()>),
}

#[derive(Default)]
struct TrackedBlob {
    wanted_chunks: Vec<u64>,
    inflight_chunks: HashMap<OutboundRequestId, Vec<u64>>,
    inflight_indices: HashSet<u64>,
    queried_empty_peers: HashSet<PeerId>,
    waiters: Vec<tokio::sync::watch::Sender<u64>>,
    version: u64,
    last_dht_query: Option<tokio::time::Instant>,
}

fn dispatch_blob_batches(
    swarm: &mut Swarm<SubverseBehaviour>,
    store_actor: &Arc<Mutex<GraphStore>>,
    merkle_root: Hash,
    tb: &mut TrackedBlob,
) {
    if tb.wanted_chunks.is_empty() {
        return;
    }
    let missing_set: HashSet<u64> = store_actor
        .lock()
        .ok()
        .and_then(|g| g.missing_blob_chunks(&merkle_root).ok())
        .map(|v| v.into_iter().collect())
        .unwrap_or_default();
    tb.wanted_chunks.retain(|idx| missing_set.contains(idx));
    if tb.wanted_chunks.is_empty() {
        tb.version = tb.version.wrapping_add(1);
        tb.waiters.retain(|tx| tx.send(tb.version).is_ok());
        return;
    }

    let connected: Vec<PeerId> = swarm
        .connected_peers()
        .copied()
        .filter(|pid| !tb.queried_empty_peers.contains(pid))
        .collect();
    if connected.is_empty() {
        return;
    }

    let available: Vec<u64> = tb
        .wanted_chunks
        .iter()
        .copied()
        .filter(|idx| !tb.inflight_indices.contains(idx))
        .collect();
    if available.is_empty() {
        return;
    }

    for (peer_slot, batch) in available.chunks(16).take(connected.len()).enumerate() {
        let pid = connected[peer_slot];
        let batch_vec = batch.to_vec();
        for &idx in &batch_vec {
            tb.inflight_indices.insert(idx);
        }
        let req_id = swarm.behaviour_mut().stream_rr.send_request(
            &pid,
            StreamWireRequest::GetBlobChunks {
                merkle_root,
                chunk_indices: batch_vec.clone(),
            },
        );
        tb.inflight_chunks.insert(req_id, batch_vec);
    }
}

const DHT_BACKOFF_SCHEDULE: &[Duration] = &[
    Duration::from_secs(15),
    Duration::from_secs(60),
    Duration::from_secs(5 * 60),
    Duration::from_secs(20 * 60),
    Duration::from_secs(60 * 60),
];

fn dht_backoff_delay(step: u8) -> Duration {
    let idx = (step as usize).min(DHT_BACKOFF_SCHEDULE.len() - 1);
    DHT_BACKOFF_SCHEDULE[idx]
}

fn schedule_stream_dht_and_peers(
    stream_id: &str,
    st: &mut TrackedStream,
    connected: &[PeerId],
    unsynced: &[PeerId],
    inflight_heads: &HashMap<OutboundRequestId, (PeerId, String, u64)>,
    local_tree_size: u64,
    now: tokio::time::Instant,
    low_power_idle: bool,
    queries_to_send: &mut Vec<(PeerId, String, u64)>,
    dht_queries: &mut Vec<(String, [u8; 32])>,
    next_dht_wait: &mut Option<Duration>,
) {
    let skip_dht = low_power_idle && st.last_dht_query.is_some();
    let any_inflight = inflight_heads.values().any(|(_, s, _)| s == stream_id);
    let waiting_direct = st.last_dht_query.is_none()
        && (!unsynced.is_empty() || any_inflight)
        && st
            .watch_started_at
            .is_some_and(|t| now.duration_since(t) < Duration::from_millis(500));
    if waiting_direct {
        let rem = Duration::from_millis(500)
            .saturating_sub(now.duration_since(st.watch_started_at.unwrap()));
        *next_dht_wait = Some(next_dht_wait.map_or(rem, |cur| cur.min(rem)));
    } else if !skip_dht {
        match st.last_dht_query {
            None => {
                st.last_dht_query = Some(now);
                st.dht_backoff_step = 0;
                dht_queries.push((stream_id.to_string(), derive_dht_key(stream_id)));
                let wait = dht_backoff_delay(0);
                *next_dht_wait = Some(next_dht_wait.map_or(wait, |cur| cur.min(wait)));
            }
            Some(last_t) => {
                let interval = dht_backoff_delay(st.dht_backoff_step);
                let elapsed = now.duration_since(last_t);
                if elapsed >= interval {
                    st.last_dht_query = Some(now);
                    st.dht_backoff_step =
                        (st.dht_backoff_step + 1).min((DHT_BACKOFF_SCHEDULE.len() - 1) as u8);
                    st.synced_peers.clear();
                    for &pid in connected {
                        if !unsynced.contains(&pid) {
                            queries_to_send.push((pid, stream_id.to_string(), local_tree_size));
                        }
                    }
                    dht_queries.push((stream_id.to_string(), derive_dht_key(stream_id)));
                    let next_int = dht_backoff_delay(st.dht_backoff_step);
                    *next_dht_wait = Some(next_dht_wait.map_or(next_int, |cur| cur.min(next_int)));
                } else {
                    let rem = interval.saturating_sub(elapsed);
                    *next_dht_wait = Some(next_dht_wait.map_or(rem, |cur| cur.min(rem)));
                }
            }
        }
    }
}

#[derive(Clone, Copy, Debug)]
struct ChunkRetryState {
    failures: u8,
    next_retry_at: tokio::time::Instant,
}

fn chunk_retry_backoff_delay(failures: u8) -> Duration {
    Duration::from_secs((2u64 << failures.saturating_sub(1).min(8)).min(300))
}

#[derive(Default)]
struct TrackedStream {
    shared: bool,
    provide_dht: bool,
    providing_started: bool,
    want_sync: bool,
    subscribers: HashMap<PeerId, tokio::time::Instant>,
    synced_peers: HashSet<PeerId>,
    has_local_head: bool,
    has_missing_chunks: bool,
    last_dht_query: Option<tokio::time::Instant>,
    dht_backoff_step: u8,
    watch_started_at: Option<tokio::time::Instant>,
    peer_chunks: HashMap<PeerId, HashSet<u64>>,
    inflight_chunks: HashMap<OutboundRequestId, (String, Vec<u64>)>,
    inflight_indices: HashSet<u64>,
    chunk_retry_backoff: HashMap<u64, ChunkRetryState>,
}

struct PendingKvGet {
    reply: oneshot::Sender<Option<Vec<u8>>>,
    pending_reqs: HashSet<OutboundRequestId>,
    fallback: Option<Vec<u8>>,
}

fn finish_failed_kv_req(
    pending_get_records: &mut HashMap<Vec<u8>, Vec<PendingKvGet>>,
    key_filter: Option<&[u8]>,
    req_id: OutboundRequestId,
) {
    pending_get_records.retain(|k, waiters| {
        if let Some(target) = key_filter {
            if k.as_slice() != target {
                return true;
            }
        }
        let mut idx = 0;
        while idx < waiters.len() {
            waiters[idx].pending_reqs.remove(&req_id);
            if waiters[idx].pending_reqs.is_empty() {
                let done = waiters.swap_remove(idx);
                let _ = done.reply.send(done.fallback);
            } else {
                idx += 1;
            }
        }
        !waiters.is_empty()
    });
}

#[allow(clippy::too_many_arguments)]
fn dispatch_or_queue_head_push(
    swarm: &mut Swarm<SubverseBehaviour>,
    st: &mut TrackedStream,
    stream_id: &str,
    head: &StreamHead,
    exclude_peer: Option<PeerId>,
    relay_hubs: &HashMap<PeerId, Multiaddr>,
    kad_addrs: &mut HashMap<PeerId, Vec<Multiaddr>>,
    peer_book: &HashMap<PeerId, PeerBookEntry>,
    known_listen_addrs: &[Multiaddr],
    allow_loopback: bool,
    pending_head_pushes: &mut HashMap<PeerId, HashMap<String, StreamHead>>,
    push_dial_cooldowns: &mut HashMap<PeerId, tokio::time::Instant>,
) {
    let now = tokio::time::Instant::now();
    st.subscribers
        .retain(|_, ts| now.duration_since(*ts) <= SUBSCRIBER_TTL);
    let subs: Vec<PeerId> = st.subscribers.keys().copied().collect();
    for sub_pid in subs {
        if Some(sub_pid) == exclude_peer {
            continue;
        }
        if swarm.is_connected(&sub_pid) {
            swarm.behaviour_mut().stream_rr.send_request(
                &sub_pid,
                StreamWireRequest::PushHead {
                    stream_id: stream_id.to_string(),
                    head: head.clone(),
                    consistency_proof: None,
                },
            );
        } else {
            pending_head_pushes
                .entry(sub_pid)
                .or_default()
                .insert(stream_id.to_string(), head.clone());
            let cooled = push_dial_cooldowns
                .get(&sub_pid)
                .is_none_or(|t| now.duration_since(*t) >= Duration::from_secs(2));
            if cooled {
                push_dial_cooldowns.insert(sub_pid, now);
                let mut candidate_addrs: Vec<Multiaddr> = Vec::new();
                if let Some(entry) = peer_book.get(&sub_pid) {
                    candidate_addrs.extend(entry.addrs.iter().cloned());
                }
                if let Some(kaddrs) = kad_addrs.get(&sub_pid) {
                    candidate_addrs.extend(kaddrs.iter().cloned());
                }
                for (&hub_pid, hub_base) in relay_hubs {
                    if hub_pid == sub_pid || !swarm.is_connected(&hub_pid) {
                        continue;
                    }
                    let mut circuit = hub_base.clone();
                    if !matches!(circuit.iter().last(), Some(Protocol::P2p(_))) {
                        circuit.push(Protocol::P2p(hub_pid));
                    }
                    circuit.push(Protocol::P2pCircuit);
                    circuit.push(Protocol::P2p(sub_pid));
                    add_kad_peer_addr_bounded(
                        swarm,
                        kad_addrs,
                        sub_pid,
                        circuit.clone(),
                        allow_loopback,
                    );
                    candidate_addrs.push(circuit);
                }
                let dial_addrs = build_dial_addrs_for_peer(
                    sub_pid,
                    &candidate_addrs,
                    None,
                    known_listen_addrs,
                    allow_loopback,
                );
                if !dial_addrs.is_empty() {
                    let _ = dial_peer_ipv6_first(swarm, sub_pid, dial_addrs, false);
                } else {
                    let _ = swarm.dial(sub_pid);
                }
            }
        }
    }
}

fn send_get_head_dedup(
    swarm: &mut Swarm<SubverseBehaviour>,
    inflight_heads: &mut HashMap<OutboundRequestId, (PeerId, String, u64)>,
    peer_id: PeerId,
    stream_id: String,
    known_tree_size: u64,
) {
    if inflight_heads
        .values()
        .any(|(p, s, _)| *p == peer_id && s == &stream_id)
    {
        return;
    }
    let req_id = swarm.behaviour_mut().stream_rr.send_request(
        &peer_id,
        StreamWireRequest::GetHead {
            stream_id: stream_id.clone(),
            known_tree_size,
            subscribe: true,
        },
    );
    inflight_heads.insert(req_id, (peer_id, stream_id, known_tree_size));
}

pub struct PeerHandle {
    pub handle_id: usize,
    pub peer_id: PeerId,
    pub db_path: PathBuf,
    pub store: Arc<Mutex<GraphStore>>,
    cmd_tx: mpsc::UnboundedSender<PeerCommand>,
    listen_addrs: Mutex<Vec<String>>,
    peer_count_rx: tokio::sync::watch::Receiver<usize>,
}

static NEXT_PEER_HANDLE_ID: AtomicUsize = AtomicUsize::new(1);
static PEER_REGISTRY: Lazy<Mutex<HashMap<usize, Arc<PeerHandle>>>> =
    Lazy::new(|| Mutex::new(HashMap::new()));
static DEFAULT_PEERS: Lazy<Mutex<HashMap<PathBuf, Arc<PeerHandle>>>> =
    Lazy::new(|| Mutex::new(HashMap::new()));
static STREAM_WRITER_LOCKS: Lazy<Mutex<HashMap<(PathBuf, String), Arc<tokio::sync::Mutex<()>>>>> =
    Lazy::new(|| Mutex::new(HashMap::new()));

fn writer_lock_for(db_path: &PathBuf, stream_id: &str) -> Arc<tokio::sync::Mutex<()>> {
    let key = (db::canonical_db_key(db_path), stream_id.to_string());
    let mut guard = STREAM_WRITER_LOCKS.lock().unwrap();
    guard
        .entry(key)
        .or_insert_with(|| Arc::new(tokio::sync::Mutex::new(())))
        .clone()
}

impl PeerHandle {
    pub async fn refresh_addrs(&self) -> Vec<String> {
        let (tx, rx) = oneshot::channel();
        if self.cmd_tx.send(PeerCommand::GetStatus(tx)).is_ok() {
            if let Ok((_, addrs)) = rx.await {
                if let Ok(mut g) = self.listen_addrs.lock() {
                    *g = addrs.clone();
                }
                return addrs;
            }
        }
        self.listen_addrs
            .lock()
            .map(|g| g.clone())
            .unwrap_or_default()
    }

    pub fn to_assoc(&self) -> Item {
        let addrs: coll::List = self
            .listen_addrs
            .lock()
            .map(|g| g.iter().cloned().map(Item::derive).collect())
            .unwrap_or_default();
        assoc::Association::derive_iter([
            (fit!("type"), fit!("peer")),
            (fit!("handle-id"), Item::Int(self.handle_id as i64)),
            (fit!("peer-id"), self.peer_id.to_string().fit()),
            (fit!("addrs"), Item::derive(addrs)),
            (
                fit!("db"),
                self.db_path.to_string_lossy().to_string().fit(),
            ),
        ])
        .fit()
    }

    pub async fn share_stream(&self, stream_id: String, provide_dht: bool) -> Result<(), Error> {
        let (tx, rx) = oneshot::channel();
        self.cmd_tx
            .send(PeerCommand::ShareStream {
                stream_id,
                provide_dht,
                reply: tx,
            })
            .map_err(|_| p2p_err("peer actor stopped"))?;
        rx.await
            .map_err(|_| p2p_err("peer actor dropped reply"))?
            .map_err(p2p_err)
    }

    pub async fn watch_stream(&self, stream_id: String, share: bool) -> Result<(), Error> {
        let (tx, rx) = oneshot::channel();
        self.cmd_tx
            .send(PeerCommand::WatchStream {
                stream_id,
                share,
                reply: tx,
            })
            .map_err(|_| p2p_err("peer actor stopped"))?;
        rx.await
            .map_err(|_| p2p_err("peer actor dropped reply"))?
            .map_err(p2p_err)
    }

    pub async fn unwatch_stream(&self, stream_id: String) -> Result<(), Error> {
        let (tx, rx) = oneshot::channel();
        self.cmd_tx
            .send(PeerCommand::UnwatchStream {
                stream_id,
                reply: tx,
            })
            .map_err(|_| p2p_err("peer actor stopped"))?;
        let _ = rx.await;
        Ok(())
    }

    pub fn notify_local_head(&self, stream_id: String, head: StreamHead) {
        let _ = self
            .cmd_tx
            .send(PeerCommand::NotifyLocalHead { stream_id, head });
    }

    pub fn query_remote_heads(&self, stream_id: String) {
        let _ = self
            .cmd_tx
            .send(PeerCommand::QueryRemoteHeads { stream_id });
    }

    pub async fn share_blob(&self, merkle_root: Hash) -> Result<(), Error> {
        let (tx, rx) = oneshot::channel();
        self.cmd_tx
            .send(PeerCommand::ShareBlob {
                merkle_root,
                reply: tx,
            })
            .map_err(|_| p2p_err("peer actor stopped"))?;
        rx.await
            .map_err(|_| p2p_err("peer actor dropped reply"))?
            .map_err(p2p_err)
    }

    pub async fn ensure_blob_chunks(
        &self,
        blob_ref: &BlobRef,
        start_chunk: u64,
        end_chunk: u64,
        timeout_ms: u64,
    ) -> Result<(), Error> {
        let missing = {
            let store = self
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            store
                .register_blob_manifest(blob_ref)
                .map_err(db::store_err)?;
            store
                .missing_blob_chunks_in_range(&blob_ref.merkle_root, start_chunk, end_chunk)
                .map_err(db::store_err)?
        };
        if missing.is_empty() {
            return Ok(());
        }

        let (watch_tx, mut watch_rx) = tokio::sync::watch::channel(0u64);
        self.cmd_tx
            .send(PeerCommand::FetchBlobChunks {
                merkle_root: blob_ref.merkle_root,
                chunk_indices: missing,
                watch_tx: watch_tx.clone(),
            })
            .map_err(|_| p2p_err("peer actor stopped"))?;

        let deadline = tokio::time::Instant::now() + Duration::from_millis(timeout_ms);
        loop {
            let still_missing = {
                let store = self
                    .store
                    .lock()
                    .map_err(|_| p2p_err("store lock poisoned"))?;
                store
                    .missing_blob_chunks_in_range(&blob_ref.merkle_root, start_chunk, end_chunk)
                    .map_err(db::store_err)?
            };
            if still_missing.is_empty() {
                return Ok(());
            }
            if tokio::time::Instant::now() >= deadline {
                return Err(p2p_err(format!(
                    "timed out fetching {} chunk(s) for blob {}",
                    still_missing.len(),
                    graph_store::encode_b64(&blob_ref.merkle_root)
                )));
            }
            let remaining = deadline.saturating_duration_since(tokio::time::Instant::now());
            let step_wait = remaining.min(Duration::from_millis(300));
            if tokio::time::timeout(step_wait, watch_rx.changed())
                .await
                .is_err()
            {
                let _ = self.cmd_tx.send(PeerCommand::FetchBlobChunks {
                    merkle_root: blob_ref.merkle_root,
                    chunk_indices: still_missing,
                    watch_tx: watch_tx.clone(),
                });
            }
        }
    }
}

fn lookup_peer_handle(item: &Item) -> Result<Arc<PeerHandle>, Error> {
    let a = assoc::Associative::try_derive(item.clone())?;
    let hid_item = a
        .get(&fit!("handle-id"))
        .ok_or_else(|| Error::expected(fit!("peer"), item.clone()))?;
    let hid: i64 = hid_item.try_fit()?;
    let guard = PEER_REGISTRY
        .lock()
        .map_err(|_| p2p_err("peer registry poisoned"))?;
    guard
        .get(&(hid as usize))
        .cloned()
        .ok_or_else(|| p2p_err(format!("peer handle {hid} is no longer active")))
}

struct PeerStartConfig {
    listen_addrs: Vec<Multiaddr>,
    listen_explicit: bool,
    bootstrap_addrs: Vec<Multiaddr>,
    relay_addrs: Vec<Multiaddr>,
    enable_mdns: bool,
    relay_server_mode: RelayServerMode,
    ephemeral: bool,
    db_path: Option<PathBuf>,
    schemas: Vec<PathBuf>,
}

impl Default for PeerStartConfig {
    fn default() -> Self {
        Self {
            listen_addrs: Vec::new(),
            listen_explicit: false,
            bootstrap_addrs: Vec::new(),
            relay_addrs: Vec::new(),
            enable_mdns: false,
            relay_server_mode: RelayServerMode::Never,
            ephemeral: false,
            db_path: None,
            schemas: Vec::new(),
        }
    }
}

fn default_dual_stack_listen_addrs() -> Vec<Multiaddr> {
    vec![
        "/ip6/::/tcp/0".parse().unwrap(),
        "/ip6/::/udp/0/quic-v1".parse().unwrap(),
        "/ip4/0.0.0.0/tcp/0".parse().unwrap(),
        "/ip4/0.0.0.0/udp/0/quic-v1".parse().unwrap(),
    ]
}

/// On Android, binding wildcard `/ip6/::` or `/ip4/0.0.0.0` exposes secondary interfaces such as
/// cellular `rmnet*` and carrier `ipsec*` in Identify/Kademlia, causing remote peers to dial the
/// phone's cellular IPv6 even while on home Wi-Fi. Query the kernel's default-route source IPs
/// (zero network I/O) and bind only those addresses when available.
fn resolve_active_route_listen_addrs() -> Vec<Multiaddr> {
    let mut out = Vec::new();
    if let Ok(sock) = std::net::UdpSocket::bind("[::]:0") {
        if sock.connect("[2001:4860:4860::8888]:80").is_ok() {
            if let Ok(std::net::SocketAddr::V6(v6)) = sock.local_addr() {
                let ip = *v6.ip();
                if !ip.is_unspecified() && !ip.is_loopback() && !ip.is_multicast() {
                    if let Ok(ma) = format!("/ip6/{ip}/tcp/0").parse() {
                        out.push(ma);
                    }
                    if let Ok(ma) = format!("/ip6/{ip}/udp/0/quic-v1").parse() {
                        out.push(ma);
                    }
                }
            }
        }
    }
    if let Ok(sock) = std::net::UdpSocket::bind("0.0.0.0:0") {
        if sock.connect("1.1.1.1:80").is_ok() {
            if let Ok(std::net::SocketAddr::V4(v4)) = sock.local_addr() {
                let ip = *v4.ip();
                if !ip.is_unspecified() && !ip.is_loopback() && !ip.is_multicast() {
                    if let Ok(ma) = format!("/ip4/{ip}/tcp/0").parse() {
                        out.push(ma);
                    }
                    if let Ok(ma) = format!("/ip4/{ip}/udp/0/quic-v1").parse() {
                        out.push(ma);
                    }
                }
            }
        }
    }
    if out.is_empty() {
        default_dual_stack_listen_addrs()
    } else {
        out
    }
}

fn default_platform_listen_addrs() -> Vec<Multiaddr> {
    if cfg!(target_os = "android") {
        resolve_active_route_listen_addrs()
    } else {
        default_dual_stack_listen_addrs()
    }
}

fn parse_peer_config(item: Item) -> Result<PeerStartConfig, Error> {
    let mut cfg = PeerStartConfig {
        listen_addrs: Vec::new(),
        listen_explicit: false,
        bootstrap_addrs: Vec::new(),
        relay_addrs: Vec::new(),
        enable_mdns: !cfg!(target_os = "android"),
        relay_server_mode: if cfg!(any(target_os = "android", target_os = "ios")) {
            RelayServerMode::Never
        } else {
            RelayServerMode::Auto
        },
        ephemeral: false,
        db_path: None,
        schemas: Vec::new(),
    };

    if !axiom::is_truthy(&item) {
        cfg.listen_addrs = default_platform_listen_addrs();
        return Ok(cfg);
    }

    let a = assoc::Associative::try_derive(item)?;
    if let Some(ep_val) = a.get(&fit!("ephemeral")) {
        cfg.ephemeral = axiom::is_truthy(&ep_val);
    }
    if cfg.ephemeral {
        cfg.enable_mdns = false;
        cfg.relay_server_mode = RelayServerMode::Never;
    }
    if let Some(mdns_val) = a.get(&fit!("mdns")) {
        cfg.enable_mdns = axiom::is_truthy(&mdns_val);
    }
    if let Some(rs_val) = a.get(&fit!("relay-server")) {
        if let Ok(s) = String::try_derive(rs_val.clone()) {
            cfg.relay_server_mode = match s.as_str() {
                "auto" => RelayServerMode::Auto,
                "always" | "true" | "on" | "✅" => RelayServerMode::Always,
                "never" | "false" | "off" | "🔳" => RelayServerMode::Never,
                _ => {
                    if axiom::is_truthy(&rs_val) {
                        RelayServerMode::Always
                    } else {
                        RelayServerMode::Never
                    }
                }
            };
        } else if axiom::is_truthy(&rs_val) {
            cfg.relay_server_mode = RelayServerMode::Always;
        } else {
            cfg.relay_server_mode = RelayServerMode::Never;
        }
    }
    if let Some(db_val) = a.get(&fit!("db")) {
        if axiom::is_truthy(&db_val) {
            let s: String = db_val.try_fit()?;
            cfg.db_path = Some(PathBuf::from(s));
        }
    }
    if let Some(listen_val) = a.get(&fit!("listen")) {
        if axiom::is_truthy(&listen_val) {
            cfg.listen_explicit = true;
            let list = coll::List::try_derive(listen_val)?;
            for elem in list {
                let s: String = elem.try_fit()?;
                let ma: Multiaddr = s
                    .parse()
                    .map_err(|e| p2p_err(format!("invalid listen multiaddr '{s}': {e}")))?;
                cfg.listen_addrs.push(ma);
            }
        }
    } else if !cfg.ephemeral {
        cfg.listen_addrs = default_platform_listen_addrs();
    } else {
        cfg.listen_addrs = vec!["/ip4/127.0.0.1/tcp/0".parse().unwrap()];
    }

    if let Some(boot_val) = a.get(&fit!("bootstrap")) {
        if axiom::is_truthy(&boot_val) {
            let list = coll::List::try_derive(boot_val)?;
            for elem in list {
                let s: String = elem.try_fit()?;
                let ma: Multiaddr = s
                    .parse()
                    .map_err(|e| p2p_err(format!("invalid bootstrap multiaddr '{s}': {e}")))?;
                cfg.bootstrap_addrs.push(ma);
            }
        }
    }

    if let Some(relay_val) = a.get(&fit!("relay")) {
        if let Ok(list) = coll::List::try_derive(relay_val) {
            for elem in list {
                let s: String = elem.try_fit()?;
                let ma: Multiaddr = s
                    .parse()
                    .map_err(|e| p2p_err(format!("invalid relay multiaddr '{s}': {e}")))?;
                cfg.relay_addrs.push(ma);
            }
        }
    }

    if let Some(schemas_val) = a.get(&fit!("schemas")) {
        if axiom::is_truthy(&schemas_val) {
            if let Ok(s) = String::try_derive(schemas_val.clone()) {
                cfg.schemas.push(PathBuf::from(s));
            } else {
                let list = coll::List::try_derive(schemas_val)?;
                for elem in list {
                    let s: String = elem.try_fit()?;
                    cfg.schemas.push(PathBuf::from(s));
                }
            }
        }
    }

    Ok(cfg)
}

fn extract_peer_id_from_multiaddr(addr: &Multiaddr) -> Option<(PeerId, Multiaddr)> {
    let mut clean = addr.clone();
    if let Some(Protocol::P2p(peer_id)) = clean.pop() {
        Some((peer_id, clean))
    } else {
        None
    }
}

async fn resolve_dns_multiaddr(addr: Multiaddr) -> Result<Multiaddr, Error> {
    let has_dns = addr.iter().any(|p| {
        matches!(
            p,
            Protocol::Dns(_) | Protocol::Dns4(_) | Protocol::Dns6(_)
        )
    });
    if !has_dns {
        return Ok(addr);
    }

    let port = addr
        .iter()
        .find_map(|p| match p {
            Protocol::Tcp(p) | Protocol::Udp(p) => Some(p),
            _ => None,
        })
        .unwrap_or(0);

    let mut resolved = Multiaddr::empty();
    for proto in addr.into_iter() {
        match proto {
            Protocol::Dns6(host) => {
                let addrs = tokio::net::lookup_host((host.as_ref(), port))
                    .await
                    .map_err(|e| p2p_err(format!("dns6 lookup failed for '{host}': {e}")))?;
                let v6_addrs: Vec<std::net::SocketAddr> = addrs
                    .filter(|sa| matches!(sa, std::net::SocketAddr::V6(_)))
                    .collect();
                let sa = select_preferred_socket_addr(&v6_addrs).ok_or_else(|| {
                    p2p_err(format!("dns6 lookup for '{host}' returned no IPv6 addresses"))
                })?;
                if let std::net::SocketAddr::V6(v6) = sa {
                    resolved.push(Protocol::Ip6(*v6.ip()));
                }
            }
            Protocol::Dns4(host) => {
                let addrs = tokio::net::lookup_host((host.as_ref(), port))
                    .await
                    .map_err(|e| p2p_err(format!("dns4 lookup failed for '{host}': {e}")))?;
                let ip4 = addrs
                    .filter_map(|sa| match sa {
                        std::net::SocketAddr::V4(v4) => Some(*v4.ip()),
                        _ => None,
                    })
                    .next()
                    .ok_or_else(|| {
                        p2p_err(format!("dns4 lookup for '{host}' returned no IPv4 addresses"))
                    })?;
                resolved.push(Protocol::Ip4(ip4));
            }
            Protocol::Dns(host) => {
                let addrs: Vec<std::net::SocketAddr> = tokio::net::lookup_host((host.as_ref(), port))
                    .await
                    .map_err(|e| p2p_err(format!("dns lookup failed for '{host}': {e}")))?
                    .collect();
                let sa = select_preferred_socket_addr(&addrs).ok_or_else(|| {
                    p2p_err(format!("dns lookup for '{host}' returned no addresses"))
                })?;
                match sa {
                    std::net::SocketAddr::V4(v4) => resolved.push(Protocol::Ip4(*v4.ip())),
                    std::net::SocketAddr::V6(v6) => resolved.push(Protocol::Ip6(*v6.ip())),
                }
            }
            other => resolved.push(other),
        }
    }
    Ok(resolved)
}

fn schedule_maint_soon(mut maint_sleep: Pin<&mut tokio::time::Sleep>, delay: Duration) {
    let target = tokio::time::Instant::now() + delay;
    if maint_sleep.deadline() > target {
        maint_sleep.as_mut().reset(target);
    }
}

async fn spawn_peer_actor(cfg: PeerStartConfig) -> Result<Arc<PeerHandle>, Error> {
    let db_path = match cfg.db_path {
        Some(p) => p,
        None => db::resolve_db_path()?,
    };
    let store = db::open_shared_store(&db_path)?;
    if !cfg.schemas.is_empty() {
        let mut guard = store
            .lock()
            .map_err(|_| p2p_err("graph store lock poisoned"))?;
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
            if cfg!(target_os = "android") {
                qcfg.keep_alive_interval = Duration::from_secs(90);
                qcfg.max_idle_timeout = 300_000;
            } else {
                qcfg.keep_alive_interval = Duration::from_secs(45);
                qcfg.max_idle_timeout = 180_000;
            }
            qcfg
        })
        .with_relay_client(noise::Config::new, yamux::Config::default)
        .map_err(|e| p2p_err(format!("relay client init failed: {e}")))?
        .with_behaviour(|key, relay_client| {
            let peer_id = key.public().to_peer_id();
            let mut kad_cfg = kad::Config::default();
            kad_cfg.set_protocol_names(vec![SUBVERSE_KAD_PROTOCOL]);
            kad_cfg.set_query_timeout(Duration::from_secs(15));
            let mut kad = kad::Behaviour::with_config(peer_id, MemoryStore::new(peer_id), kad_cfg);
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

            let ping_interval = if cfg!(target_os = "android") {
                Duration::from_secs(120)
            } else {
                Duration::from_secs(60)
            };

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
                        .with_timeout(Duration::from_secs(20)),
                ),
                kad,
                mdns: Toggle::from(mdns_opt),
                stream_rr,
            })
        })
        .map_err(|e| p2p_err(format!("swarm behaviour init failed: {e}")))?
        .with_swarm_config(|c| {
            c.with_idle_connection_timeout(if cfg!(target_os = "android") {
                Duration::from_secs(300)
            } else {
                Duration::from_secs(240)
            })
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

    tokio::spawn(async move {
        let mut tracked: HashMap<String, TrackedStream> = HashMap::new();
        if let Ok(guard) = store_actor.lock() {
            if let Ok(followed) = guard.list_followed_streams() {
                for (sid, share) in followed {
                    let ts = guard.stream_info(&sid).map(|i| i.tree_size).unwrap_or(0);
                    let miss = !guard
                        .missing_chunk_indices(&sid)
                        .unwrap_or_default()
                        .is_empty();
                    let st = tracked.entry(sid).or_default();
                    st.want_sync = true;
                    st.has_local_head = ts > 0;
                    st.has_missing_chunks = miss;
                    if share {
                        st.shared = true;
                        st.provide_dht = true;
                    }
                }
            }
        }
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
        let mut push_dial_cooldowns: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut active_circuit_listeners: HashMap<PeerId, ListenerId> = initial_circuit_listeners;
        let mut connected_endpoints: HashMap<PeerId, Multiaddr> = HashMap::new();
        let mut pending_relay_cooldowns: HashMap<Multiaddr, (u32, tokio::time::Instant)> =
            HashMap::new();
        let mut kv_records: HashMap<Vec<u8>, Vec<u8>> = HashMap::new();
        let mut pending_get_records: HashMap<Vec<u8>, Vec<PendingKvGet>> = HashMap::new();
        let mut inflight_heads: HashMap<OutboundRequestId, (PeerId, String, u64)> = HashMap::new();
        let mut dht_query_streams: HashMap<kad::QueryId, String> = HashMap::new();
        let mut tracked_blobs: HashMap<Hash, TrackedBlob> = HashMap::new();
        let mut shared_blobs: HashMap<Hash, bool> = HashMap::new();
        let mut dht_query_blobs: HashMap<kad::QueryId, Hash> = HashMap::new();
        let mut dial_cooldowns: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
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
        let mut app_foreground = !cfg!(target_os = "android");
        let mut kad_bootstrapped = false;
        let relay_key = relay_rendezvous_record_key();
        let mut last_relay_announce: Option<tokio::time::Instant> = None;
        let mut last_relay_discovery: Option<tokio::time::Instant> = None;
        let mut relay_discovery_backoff_secs: u64 = 60;
        let mut last_kad_walk: Option<tokio::time::Instant> = None;
        let mut last_policy_eval: Option<tokio::time::Instant> = None;
        let mut last_book_save: Option<tokio::time::Instant> = None;
        let mut last_low_power_relay_dial: Option<tokio::time::Instant> = None;
        let mut low_power_relay_backoff_secs: u64 = 15;
        let mut ready_tx_opt = Some(ready_tx);
        let maint_sleep = tokio::time::sleep(Duration::from_millis(500));
        tokio::pin!(maint_sleep);

        // Seed PeerBook from persisted cache (if non-ephemeral)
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
                    let connected: Vec<PeerId> = swarm.connected_peers().copied().collect();

                    // Reconcile volunteer relay, AutoNAT, and Kademlia Server/Client mode on policy changes
                    let (net_snap, pow_snap) = current_platform_snapshots();
                    let low_power_idle = is_low_power_idle(ephemeral, &pow_snap, app_foreground);
                    if last_policy_eval.is_none_or(|t| now.duration_since(t) >= Duration::from_secs(30)) {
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
                        && last_book_save.is_none_or(|t| now.duration_since(t) >= Duration::from_secs(300))
                    {
                        last_book_save = Some(now);
                        peer_book_dirty = false;
                        save_persisted_peer_book(&db_path_actor, &peer_book);
                    }

                    let mut has_missing_chunks_any = false;
                    let mut has_unsynced_connected = false;
                    let mut has_ephemeral_peers = false;
                    let mut next_dht_wait: Option<Duration> = None;
                    let mut fast_relay_wait: Option<Duration> = None;

                    if connected.is_empty() {
                        if net_snap.online
                            && (!relay_hubs.is_empty()
                                || !pending_relay_addrs.is_empty()
                                || !peer_book.is_empty())
                            && last_low_power_relay_dial.is_none_or(|t| {
                                now.duration_since(t) >= Duration::from_secs(low_power_relay_backoff_secs)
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
                                        let backoff_secs = 15u64 << fails.min(5);
                                        now.duration_since(last_try) >= Duration::from_secs(backoff_secs)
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
                                let direct_budget: usize = if low_power_idle { 1 } else { 3 };
                                let mut cands: Vec<(PeerId, bool, bool, Vec<Multiaddr>)> = peer_book
                                    .iter()
                                    .filter_map(|(&pid, entry)| {
                                        if pid == local_peer_id || relay_hubs.contains_key(&pid) {
                                            return None;
                                        }
                                        let backoff_secs = 10u64 << entry.fail_count.min(5);
                                        if entry.last_dial_attempt.is_some_and(|t| {
                                            now.duration_since(t) < Duration::from_secs(backoff_secs)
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
                                        Some((pid, has_v6, entry.is_relay, dial_addrs))
                                    })
                                    .collect();
                                let mut rng = rand::thread_rng();
                                cands.shuffle(&mut rng);
                                cands.sort_by_key(|&(_, has_v6, is_relay, _)| (!has_v6, !is_relay));
                                for (pid, _, _, dial_addrs) in cands.into_iter().take(direct_budget) {
                                    if let Some(e) = peer_book.get_mut(&pid) {
                                        e.last_dial_attempt = Some(now);
                                    }
                                    dial_cooldowns.insert(pid, now);
                                    let _ = dial_peer_ipv6_first(&mut swarm, pid, dial_addrs, false);
                                }
                            }
                            low_power_relay_backoff_secs =
                                (low_power_relay_backoff_secs * 2).min(300);
                        }
                    } else {
                        // Periodic volunteer relay DHT announcement refresh (every 10m)
                        if relay_active
                            && last_relay_announce
                                .is_none_or(|t| now.duration_since(t) >= Duration::from_secs(600))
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
                            if last_kad_walk.is_none_or(|t| now.duration_since(t) >= walk_interval)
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
                                now.duration_since(t) >= Duration::from_secs(relay_discovery_backoff_secs)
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

                        // Prune expired TTL stream subscribers and evict idle ephemeral non-relay sockets
                        for st in tracked.values_mut() {
                            st.subscribers
                                .retain(|_, ts| now.duration_since(*ts) <= SUBSCRIBER_TTL);
                        }
                        recent_transfers
                            .retain(|_, (_, _, _, ts)| now.duration_since(*ts) <= RECENT_TRANSFER_WINDOW);
                        let (target_outbound, max_peers) =
                            compute_peer_budgets(&net_snap, &pow_snap, relay_active, app_foreground);
                        let non_hub_connected = connected
                            .iter()
                            .filter(|p| !relay_hubs.contains_key(p))
                            .count();
                        let protected: HashSet<PeerId> = relay_hubs
                            .keys()
                            .copied()
                            .chain(relayed_for_others_clients.keys().copied())
                            .chain(relayed_active_circuits.keys().flat_map(|(s, d)| [*s, *d]))
                            .chain(inflight_heads.values().map(|(p, _, _)| *p))
                            .chain(pending_head_pushes.keys().copied())
                            .collect();
                        let has_active_chunk_transfer = tracked
                            .values()
                            .any(|st| !st.inflight_chunks.is_empty())
                            || tracked_blobs
                                .values()
                                .any(|tb| !tb.inflight_chunks.is_empty());
                        let mut disconnected_any = HashSet::new();
                        evicted_peers.retain(|_, until| now < *until);
                        let evict_cooldown = if low_power_idle {
                            MAX_PEERS_EVICT_COOLDOWN_LOW_POWER
                        } else {
                            MAX_PEERS_EVICT_COOLDOWN
                        };
                        if !has_active_chunk_transfer && !low_power_idle {
                            for &pid in &connected {
                                if protected.contains(&pid) {
                                    continue;
                                }
                                let idle = now.duration_since(
                                    last_activity.get(&pid).copied().unwrap_or(now),
                                );
                                if idle >= EPHEMERAL_PEER_IDLE_TIMEOUT {
                                    disconnected_any.insert(pid);
                                    evicted_peers.insert(pid, now + IDLE_EVICT_COOLDOWN);
                                    let _ = swarm.disconnect_peer_id(pid);
                                }
                            }
                        }
                        let remaining_connected = connected.len().saturating_sub(disconnected_any.len());
                        if remaining_connected > max_peers {
                            let mut evictable: Vec<(PeerId, tokio::time::Instant)> = connected
                                .iter()
                                .copied()
                                .filter(|p| !protected.contains(p) && !disconnected_any.contains(p))
                                .map(|p| (p, last_activity.get(&p).copied().unwrap_or(now)))
                                .collect();
                            evictable.sort_by_key(|(_, ts)| *ts);
                            let excess = remaining_connected.saturating_sub(max_peers);
                            for (pid, _) in evictable.into_iter().take(excess) {
                                disconnected_any.insert(pid);
                                evicted_peers.insert(pid, now + evict_cooldown);
                                let _ = swarm.disconnect_peer_id(pid);
                            }
                        }
                        has_ephemeral_peers = !low_power_idle
                            && connected
                                .iter()
                                .any(|p| !protected.contains(p) && !disconnected_any.contains(p));

                        let mut queries_to_send: Vec<(PeerId, String, u64)> = Vec::new();
                        let mut dht_queries: Vec<(String, [u8; 32])> = Vec::new();
                        let mut chunk_batches: Vec<(PeerId, String, Vec<u64>)> = Vec::new();

                        for (stream_id, st) in tracked.iter_mut() {
                            if !connected.is_empty()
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

                            let unsynced: Vec<PeerId> = connected
                                .iter()
                                .copied()
                                .filter(|pid| !st.synced_peers.contains(pid))
                                .collect();
                            if !unsynced.is_empty() {
                                has_unsynced_connected = true;
                            }

                            // Fast path: stream has no missing chunks and we only need to query unsynced peers or schedule slow DHT lookup
                            if !st.has_missing_chunks {
                                let local_tree_size = if !unsynced.is_empty() && st.has_local_head {
                                    store_actor
                                        .lock()
                                        .ok()
                                        .and_then(|g| g.stream_info(stream_id).ok().map(|i| i.tree_size))
                                        .unwrap_or(0)
                                } else {
                                    0
                                };
                                for &pid in &unsynced {
                                    queries_to_send.push((pid, stream_id.clone(), local_tree_size));
                                }

                                if !st.has_local_head && !connected.is_empty() {
                                    schedule_stream_dht_and_peers(
                                        stream_id,
                                        st,
                                        &connected,
                                        &unsynced,
                                        &inflight_heads,
                                        0,
                                        now,
                                        low_power_idle,
                                        &mut queries_to_send,
                                        &mut dht_queries,
                                        &mut next_dht_wait,
                                    );
                                }
                                continue;
                            }

                            // Active missing-chunks path: lock SQLite to inspect missing chunk indices
                            let (local_tree_size, missing) = {
                                if let Ok(guard) = store_actor.lock() {
                                    let ts = guard.stream_info(stream_id).map(|i| i.tree_size).unwrap_or(0);
                                    let miss = guard.missing_chunk_indices(stream_id).unwrap_or_default();
                                    (ts, miss)
                                } else {
                                    (0, Vec::new())
                                }
                            };
                            st.has_local_head = local_tree_size > 0;
                            st.has_missing_chunks = !missing.is_empty();

                            let mut any_connected_provider = !st.inflight_chunks.is_empty();
                            let mut any_connected_eligible_provider = !st.inflight_chunks.is_empty();
                            let mut earliest_retry_wait: Option<Duration> = None;
                            let mut eligible_missing: Vec<u64> = Vec::new();
                            if !missing.is_empty() {
                                for &idx in &missing {
                                    if let Some(r) = st.chunk_retry_backoff.get(&idx) {
                                        if now < r.next_retry_at {
                                            let rem = r.next_retry_at.saturating_duration_since(now);
                                            earliest_retry_wait = Some(
                                                earliest_retry_wait.map_or(rem, |cur| cur.min(rem)),
                                            );
                                            continue;
                                        }
                                    }
                                    eligible_missing.push(idx);
                                }
                                for (&pid, have_set) in &st.peer_chunks {
                                    if !connected.contains(&pid) {
                                        continue;
                                    }
                                    if missing.iter().any(|idx| have_set.contains(idx)) {
                                        any_connected_provider = true;
                                    }
                                    if eligible_missing.iter().any(|idx| have_set.contains(idx)) {
                                        any_connected_eligible_provider = true;
                                    }
                                    let batch: Vec<u64> = eligible_missing
                                        .iter()
                                        .copied()
                                        .filter(|idx| {
                                            have_set.contains(idx) && !st.inflight_indices.contains(idx)
                                        })
                                        .take(16)
                                        .collect();
                                    if !batch.is_empty() {
                                        for &idx in &batch {
                                            st.inflight_indices.insert(idx);
                                        }
                                        chunk_batches.push((pid, stream_id.clone(), batch));
                                    }
                                }
                            }
                            if let Some(wait) = earliest_retry_wait {
                                next_dht_wait = Some(next_dht_wait.map_or(wait, |cur| cur.min(wait)));
                            }
                            if !eligible_missing.is_empty() && any_connected_eligible_provider {
                                has_missing_chunks_any = true;
                            }

                            if local_tree_size == 0 || !missing.is_empty() {
                                for &pid in &unsynced {
                                    queries_to_send.push((pid, stream_id.clone(), local_tree_size));
                                }
                                if (local_tree_size == 0 || !any_connected_provider)
                                    && !connected.is_empty()
                                {
                                    schedule_stream_dht_and_peers(
                                        stream_id,
                                        st,
                                        &connected,
                                        &unsynced,
                                        &inflight_heads,
                                        local_tree_size,
                                        now,
                                        low_power_idle,
                                        &mut queries_to_send,
                                        &mut dht_queries,
                                        &mut next_dht_wait,
                                    );
                                }
                            }
                        }

                        // Relay GetPeers polling: bounded 5-probe exponential burst on connect, 0 in low_power_idle steady state, 60s/300s otherwise
                        for (&hub_pid, base_addr) in &relay_hubs {
                            if !connected.contains(&hub_pid) {
                                if net_snap.online
                                    && !low_power_idle
                                    && dial_cooldowns.get(&hub_pid).is_none_or(|t| {
                                        now.duration_since(*t) >= Duration::from_secs(30)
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
                            if non_hub_connected < target_outbound {
                                if let Some(fast_num) = relay_fast_polls.get(&hub_pid).copied() {
                                    if let Some(fast_delay) = relay_fast_poll_delay(fast_num) {
                                        let elapsed = last_relay_poll
                                            .get(&hub_pid)
                                            .map(|t| now.duration_since(*t));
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
                                        continue;
                                    } else {
                                        relay_fast_polls.remove(&hub_pid);
                                    }
                                }
                            } else {
                                relay_fast_polls.remove(&hub_pid);
                            }

                            if low_power_idle {
                                continue;
                            }
                            let interval = if non_hub_connected < target_outbound {
                                Duration::from_secs(60)
                            } else {
                                Duration::from_secs(300)
                            };
                            let due = last_relay_poll
                                .get(&hub_pid)
                                .is_none_or(|t| now.duration_since(*t) >= interval);
                            if due {
                                last_relay_poll.insert(hub_pid, now);
                                swarm
                                    .behaviour_mut()
                                    .stream_rr
                                    .send_request(&hub_pid, StreamWireRequest::GetPeers);
                            }
                        }

                        for (sid, key_bytes) in dht_queries {
                            let qid = swarm.behaviour_mut().kad.get_providers(RecordKey::new(&key_bytes));
                            dht_query_streams.insert(qid, sid);
                        }
                        for (pid, sid, kts) in queries_to_send {
                            send_get_head_dedup(&mut swarm, &mut inflight_heads, pid, sid, kts);
                        }
                        for (pid, sid, batch) in chunk_batches {
                            let req_id = swarm.behaviour_mut().stream_rr.send_request(
                                &pid,
                                StreamWireRequest::GetChunks {
                                    stream_id: sid.clone(),
                                    chunk_indices: batch.clone(),
                                },
                            );
                            if let Some(st) = tracked.get_mut(&sid) {
                                st.inflight_chunks.insert(req_id, (sid, batch));
                            }
                        }
                    }

                    let mut blob_roots: Vec<Hash> = tracked_blobs.keys().copied().collect();
                    blob_roots.retain(|r| {
                        tracked_blobs
                            .get(r)
                            .is_some_and(|tb| !tb.wanted_chunks.is_empty())
                    });
                    for root in blob_roots {
                        let mut trigger_dht = false;
                        if let Some(tb) = tracked_blobs.get_mut(&root) {
                            if !connected.is_empty()
                                && tb.last_dht_query.is_none_or(|t| now.duration_since(t) >= Duration::from_secs(2))
                            {
                                tb.last_dht_query = Some(now);
                                trigger_dht = true;
                            }
                            dispatch_blob_batches(&mut swarm, &store_actor, root, tb);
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
                        connected.is_empty(),
                        net_snap.online,
                        !relay_hubs.is_empty()
                            || !pending_relay_addrs.is_empty()
                            || !peer_book.is_empty(),
                        low_power_relay_backoff_secs,
                    );
                    let mut next_delay = match fast_relay_wait {
                        Some(d) => base_delay.min(d.max(Duration::from_millis(100))),
                        None => base_delay,
                    };
                    if !low_power_idle {
                        if let Some(d) = next_dht_wait {
                            next_delay = next_delay.min(d.max(Duration::from_millis(100)));
                        }
                        if has_ephemeral_peers {
                            next_delay = next_delay.min(Duration::from_secs(60));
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
                                now.duration_since(*ts) <= RECENT_TRANSFER_WINDOW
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
                                        age_ms: now.duration_since(*ts).as_millis() as u64,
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
                            for pid in stale_peers {
                                let _ = swarm.disconnect_peer_id(pid);
                            }
                            if !listen_explicit && !ephemeral && cfg!(target_os = "android") {
                                base_listen_addrs = resolve_active_route_listen_addrs();
                            }
                            for addr in &base_listen_addrs {
                                if let Ok(lid) = swarm.listen_on(addr.clone()) {
                                    active_base_listeners.push(lid);
                                }
                            }
                            // Force immediate policy, relay, circuit, and IPv6 peer recovery
                            last_policy_eval = None;
                            low_power_relay_backoff_secs = 15;
                            last_low_power_relay_dial = None;
                            pending_relay_cooldowns.clear();
                            dial_cooldowns.clear();
                            evicted_peers.clear();
                            last_peer_full_sync.clear();
                            for e in peer_book.values_mut() {
                                e.last_dial_attempt = None;
                                e.fail_count = 0;
                            }
                            let (net_snap, _) = current_platform_snapshots();
                            if net_snap.online {
                                let now = tokio::time::Instant::now();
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
                                let mut v6_peers: Vec<(
                                    PeerId,
                                    tokio::time::Instant,
                                    Vec<Multiaddr>,
                                )> = peer_book
                                    .iter()
                                    .filter_map(|(&pid, entry)| {
                                        if pid == local_peer_id || relay_hubs.contains_key(&pid) {
                                            return None;
                                        }
                                        let has_v6 = entry.addrs.iter().any(|a| {
                                            !is_circuit_multiaddr(a)
                                                && is_global_ipv6_multiaddr(a)
                                        });
                                        if !has_v6 {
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
                                            Some((pid, entry.last_seen, dial_addrs))
                                        }
                                    })
                                    .collect();
                                v6_peers.sort_by(|a, b| b.1.cmp(&a.1));
                                for (pid, _, dial_addrs) in v6_peers.into_iter().take(2) {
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
                            app_foreground = fg;
                            if fg {
                                evicted_peers.clear();
                            }
                            last_policy_eval = None;
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::ZERO);
                        }
                        PeerCommand::Connect { addr, reply } => {
                            if is_loopback_multiaddr(&addr) {
                                allow_loopback = true;
                            }
                            if let Some((pid, base_addr)) = extract_peer_id_from_multiaddr(&addr) {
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
                                if let Some(lbl) = label_hint {
                                    relay_peer_labels.insert(hub_pid, lbl);
                                }
                                if !active_circuit_listeners.contains_key(&hub_pid) {
                                    let mut circuit = base.clone();
                                    if !matches!(circuit.iter().last(), Some(Protocol::P2p(_))) {
                                        circuit.push(Protocol::P2p(hub_pid));
                                    }
                                    circuit.push(Protocol::P2pCircuit);
                                    if let Ok(lid) = swarm.listen_on(circuit) {
                                        active_circuit_listeners.insert(hub_pid, lid);
                                    }
                                }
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
                            let (local_tree_size, has_missing) = store_actor
                                .lock()
                                .ok()
                                .map(|g| {
                                    let ts = g.stream_info(&stream_id).map(|i| i.tree_size).unwrap_or(0);
                                    let miss = !g.missing_chunk_indices(&stream_id).unwrap_or_default().is_empty();
                                    (ts, miss)
                                })
                                .unwrap_or((0, false));
                            let has_peers = swarm.connected_peers().next().is_some();
                            let local_head = store_actor
                                .lock()
                                .ok()
                                .and_then(|g| g.latest_head(&stream_id).ok().flatten());
                            {
                                let st = tracked.entry(stream_id.clone()).or_default();
                                st.shared = true;
                                st.provide_dht = provide_dht;
                                st.has_local_head = local_tree_size > 0;
                                st.has_missing_chunks = has_missing;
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
                                        st,
                                        &stream_id,
                                        head,
                                        None,
                                        &relay_hubs,
                                        &mut kad_addrs,
                                        &peer_book,
                                        &known_listen_addrs,
                                        allow_loopback,
                                        &mut pending_head_pushes,
                                        &mut push_dial_cooldowns,
                                    );
                                }
                            }
                            let _ = reply.send(Ok(()));
                        }
                        PeerCommand::WatchStream { stream_id, share, reply } => {
                            let (local_tree_size, has_missing) = store_actor
                                .lock()
                                .ok()
                                .map(|g| {
                                    let ts = g.stream_info(&stream_id).map(|i| i.tree_size).unwrap_or(0);
                                    let miss = !g.missing_chunk_indices(&stream_id).unwrap_or_default().is_empty();
                                    (ts, miss)
                                })
                                .unwrap_or((0, false));
                            let connected: Vec<PeerId> = swarm.connected_peers().copied().collect();
                            let dht_key = RecordKey::new(&derive_dht_key(&stream_id));
                            let was_watching = tracked.get(&stream_id).is_some_and(|st| st.want_sync);
                            let now = tokio::time::Instant::now();
                            let st = tracked.entry(stream_id.clone()).or_default();
                            st.want_sync = true;
                            st.has_local_head = local_tree_size > 0;
                            st.has_missing_chunks = has_missing;
                            if was_watching {
                                st.synced_peers.clear();
                            }
                            st.watch_started_at = Some(now);
                            st.dht_backoff_step = 0;
                            st.last_dht_query = None;
                            st.chunk_retry_backoff.clear();
                            if share {
                                st.shared = true;
                                st.provide_dht = true;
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

                            for pid in connected {
                                send_get_head_dedup(
                                    &mut swarm,
                                    &mut inflight_heads,
                                    pid,
                                    stream_id.clone(),
                                    local_tree_size,
                                );
                            }
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::from_millis(200));
                            let _ = reply.send(Ok(()));
                        }
                        PeerCommand::UnwatchStream { stream_id, reply } => {
                            let remove_entry = if let Some(st) = tracked.get_mut(&stream_id) {
                                st.want_sync = false;
                                !st.shared
                                    && st.subscribers.is_empty()
                                    && st.inflight_chunks.is_empty()
                            } else {
                                false
                            };
                            if remove_entry {
                                tracked.remove(&stream_id);
                            }
                            let _ = reply.send(());
                        }
                        PeerCommand::NotifyLocalHead { stream_id, head } => {
                            let has_peers = swarm.connected_peers().next().is_some();
                            let st = tracked.entry(stream_id.clone()).or_default();
                            st.has_local_head = true;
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
                                st,
                                &stream_id,
                                &head,
                                None,
                                &relay_hubs,
                                &mut kad_addrs,
                                &peer_book,
                                &known_listen_addrs,
                                allow_loopback,
                                &mut pending_head_pushes,
                                &mut push_dial_cooldowns,
                            );
                        }
                        PeerCommand::QueryRemoteHeads { stream_id } => {
                            let connected: Vec<PeerId> = swarm.connected_peers().copied().collect();
                            let dht_key = RecordKey::new(&derive_dht_key(&stream_id));
                            let st = tracked.entry(stream_id.clone()).or_default();
                            st.dht_backoff_step = 0;
                            st.synced_peers.clear();
                            if !connected.is_empty() {
                                st.last_dht_query = Some(tokio::time::Instant::now());
                                let qid = swarm.behaviour_mut().kad.get_providers(dht_key);
                                dht_query_streams.insert(qid, stream_id.clone());
                            }
                            let local_tree_size = store_actor
                                .lock()
                                .ok()
                                .and_then(|g| g.stream_info(&stream_id).ok().map(|i| i.tree_size))
                                .unwrap_or(0);
                            for pid in connected {
                                send_get_head_dedup(
                                    &mut swarm,
                                    &mut inflight_heads,
                                    pid,
                                    stream_id.clone(),
                                    local_tree_size,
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
                                    tokio::time::Instant::now().duration_since(t) >= Duration::from_secs(2)
                                });
                            if trigger_dht {
                                tb.last_dht_query = Some(tokio::time::Instant::now());
                            }
                            dispatch_blob_batches(&mut swarm, &store_actor, merkle_root, tb);
                            if trigger_dht {
                                let qid = swarm
                                    .behaviour_mut()
                                    .kad
                                    .get_providers(RecordKey::new(&derive_blob_dht_key(&merkle_root)));
                                dht_query_blobs.insert(qid, merkle_root);
                            }
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::from_millis(300));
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
                                    let _ = swarm.behaviour_mut().kad.remove_peer(&pid);
                                    kad_addrs.remove(&pid);
                                    if wrong_peer_id {
                                        relay_hubs.remove(&pid);
                                    }
                                }
                            }
                        }
                        SwarmEvent::ConnectionEstablished { peer_id, endpoint, .. } => {
                            let now = tokio::time::Instant::now();
                            let remote_addr = endpoint.get_remote_address().clone();
                            let mut clean_remote = remote_addr.clone();
                            if matches!(clean_remote.iter().last(), Some(Protocol::P2p(_))) {
                                clean_remote.pop();
                            }
                            let (net_snap_c, pow_snap_c) = current_platform_snapshots();
                            let low_power_idle_c =
                                is_low_power_idle(ephemeral, &pow_snap_c, app_foreground);
                            let (_, max_peers_c) = compute_peer_budgets(
                                &net_snap_c,
                                &pow_snap_c,
                                relay_active,
                                app_foreground,
                            );
                            let is_hub_conn = pending_relay_addrs.contains(&clean_remote)
                                || relay_hubs.contains_key(&peer_id);
                            if !ephemeral
                                && !is_hub_conn
                                && !relayed_for_others_clients.contains_key(&peer_id)
                                && !pending_head_pushes.contains_key(&peer_id)
                            {
                                let recently_evicted = evicted_peers
                                    .get(&peer_id)
                                    .is_some_and(|until| now < *until);
                                let over_budget = swarm.connected_peers().count() > max_peers_c;
                                if recently_evicted || (over_budget && !endpoint.is_dialer()) {
                                    let cd = if low_power_idle_c {
                                        MAX_PEERS_EVICT_COOLDOWN_LOW_POWER
                                    } else {
                                        MAX_PEERS_EVICT_COOLDOWN
                                    };
                                    evicted_peers.insert(peer_id, now + cd);
                                    let _ = swarm.disconnect_peer_id(peer_id);
                                    continue;
                                }
                            }
                            connected_endpoints.insert(peer_id, remote_addr.clone());
                            last_activity.insert(peer_id, now);
                            low_power_relay_backoff_secs = 15;
                            last_low_power_relay_dial = None;

                            let is_known_hub = pending_relay_addrs.remove(&clean_remote);
                            if is_known_hub {
                                manually_removed_relays.remove(&peer_id);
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
                            if let Some(pushes) = pending_head_pushes.remove(&peer_id) {
                                for (sid, head) in pushes {
                                    swarm.behaviour_mut().stream_rr.send_request(
                                        &peer_id,
                                        StreamWireRequest::PushHead {
                                            stream_id: sid,
                                            head,
                                            consistency_proof: None,
                                        },
                                    );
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

                            // Start any deferred Kademlia provider announcements and query active streams on newly connected peer first!
                            let full_sync_cooldown = if ephemeral || cfg!(test) {
                                Duration::ZERO
                            } else if low_power_idle_c {
                                PEER_FULL_SYNC_COOLDOWN_LOW_POWER
                            } else {
                                PEER_FULL_SYNC_COOLDOWN_NORMAL
                            };
                            let do_full_sync = full_sync_cooldown.is_zero()
                                || last_peer_full_sync
                                    .get(&peer_id)
                                    .is_none_or(|t| now.duration_since(*t) >= full_sync_cooldown);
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
                                    let skip_on_cooldown = !do_full_sync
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
                                        store_actor
                                            .lock()
                                            .ok()
                                            .and_then(|g| g.stream_info(sid).ok().map(|i| i.tree_size))
                                            .unwrap_or(0)
                                    } else {
                                        0
                                    };
                                    to_query.push((sid.clone(), kts));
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
                            for (sid, kts) in to_query {
                                send_get_head_dedup(
                                    &mut swarm,
                                    &mut inflight_heads,
                                    peer_id,
                                    sid,
                                    kts,
                                );
                            }
                            if had_queries {
                                schedule_maint_soon(maint_sleep.as_mut(), Duration::from_millis(200));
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
                                    dispatch_blob_batches(&mut swarm, &store_actor, root, tb);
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
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::from_millis(500));
                        }
                        SwarmEvent::ConnectionClosed { peer_id, num_established: 0, .. } => {
                            connected_endpoints.remove(&peer_id);
                            confirmed_relay_reservations.remove(&peer_id);
                            peer_rtt_ms.remove(&peer_id);
                            relayed_for_others_clients.remove(&peer_id);
                            relayed_active_circuits.retain(|(s, d), _| *s != peer_id && *d != peer_id);
                            if let Some(lid) = active_circuit_listeners.remove(&peer_id) {
                                let _ = swarm.remove_listener(lid);
                            }
                            known_listen_addrs.retain(|a| !is_circuit_via_peer(a, peer_id));
                            relay_fast_polls.remove(&peer_id);
                            last_relay_poll.remove(&peer_id);
                            for st in tracked.values_mut() {
                                st.synced_peers.remove(&peer_id);
                                st.peer_chunks.remove(&peer_id);
                            }
                            for tb in tracked_blobs.values_mut() {
                                tb.queried_empty_peers.remove(&peer_id);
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
                                for st in tracked.values_mut() {
                                    st.providing_started = false;
                                }
                                for started in shared_blobs.values_mut() {
                                    *started = false;
                                }
                                low_power_relay_backoff_secs = 15;
                                last_low_power_relay_dial = None;
                                schedule_maint_soon(maint_sleep.as_mut(), Duration::from_secs(1));
                            } else if relay_hubs.contains_key(&peer_id) {
                                schedule_maint_soon(maint_sleep.as_mut(), Duration::from_secs(2));
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::Identify(identify::Event::Received { peer_id, info })) => {
                            let is_subverse_peer = info.protocol_version == SUBVERSE_ID_PROTOCOL
                                || info.protocols.iter().any(|p| {
                                    p.as_ref() == SUBVERSE_STREAM_PROTOCOL.as_ref()
                                        || p.as_ref() == SUBVERSE_KAD_PROTOCOL.as_ref()
                                });
                            if !is_subverse_peer {
                                if peer_book.remove(&peer_id).is_some() {
                                    peer_book_dirty = true;
                                }
                                let _ = swarm.behaviour_mut().kad.remove_peer(&peer_id);
                                kad_addrs.remove(&peer_id);
                                let _ = swarm.disconnect_peer_id(peer_id);
                                continue;
                            }
                            let now = tokio::time::Instant::now();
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
                            // If this peer volunteers as a relay and we need warm relay reservations, reserve a circuit!
                            // Prefer global IPv6 or public IPv4 relays on distinct subnets for zero-gap roaming.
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
                                let existing_groups: HashSet<String> = relay_hubs
                                    .values()
                                    .filter_map(multiaddr_net_group)
                                    .collect();
                                let chosen = addrs_for_book
                                    .iter()
                                    .find(|a| !is_circuit_multiaddr(a) && is_global_ipv6_multiaddr(a))
                                    .or_else(|| {
                                        addrs_for_book.iter().find(|a| {
                                            !is_circuit_multiaddr(a) && is_public_ipv4_multiaddr(a)
                                        })
                                    })
                                    .or_else(|| {
                                        if allow_loopback || relay_hubs.is_empty() {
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
                                    let distinct_ok = allow_loopback
                                        || relay_hubs.is_empty()
                                        || multiaddr_net_group(&base)
                                            .is_none_or(|g| !existing_groups.contains(&g));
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
                            schedule_maint_soon(maint_sleep.as_mut(), Duration::from_millis(50));
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::RelayClient(
                            relay::client::Event::ReservationReqAccepted { relay_peer_id, .. },
                        )) => {
                            confirmed_relay_reservations
                                .insert(relay_peer_id, tokio::time::Instant::now());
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
                            let (net_snap_m, pow_snap_m) = current_platform_snapshots();
                            let low_power_idle_m =
                                is_low_power_idle(ephemeral, &pow_snap_m, app_foreground);
                            let (_, max_peers_m) = compute_peer_budgets(
                                &net_snap_m,
                                &pow_snap_m,
                                relay_active,
                                app_foreground,
                            );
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
                                let skip_mdns_dial = swarm.is_connected(&peer_id)
                                    || conn_now >= max_peers_m
                                    || (low_power_idle_m && conn_now > 0)
                                    || evicted_peers
                                        .get(&peer_id)
                                        .is_some_and(|until| now < *until)
                                    || dial_cooldowns.get(&peer_id).is_some_and(|t| {
                                        now.duration_since(*t) < Duration::from_secs(30)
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
                            match res {
                                Ok(kad::GetProvidersOk::FoundProviders { key, providers }) => {
                                    if key == relay_key {
                                        let (net_snap_k, pow_snap_k) = current_platform_snapshots();
                                        let target_relays_k = desired_inbound_relay_slots(
                                            &net_snap_k,
                                            &pow_snap_k,
                                            relay_server_mode,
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
                                            if relay_hubs.len() < target_relays_k
                                                && !manually_removed_relays.contains(&provider)
                                                && !swarm.is_connected(&provider)
                                                && dial_cooldowns
                                                    .get(&provider)
                                                    .is_none_or(|t| now.duration_since(*t) >= Duration::from_secs(10))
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
                                        if let Some((kts, need_query)) = tracked.get(&sid).map(|st| {
                                            let kts = if st.has_local_head {
                                                store_actor
                                                    .lock()
                                                    .ok()
                                                    .and_then(|g| g.stream_info(&sid).ok().map(|i| i.tree_size))
                                                    .unwrap_or(0)
                                            } else {
                                                0
                                            };
                                            (kts, st.want_sync)
                                        }) {
                                            if need_query {
                                                for provider in providers {
                                                    if provider == local_peer_id {
                                                        continue;
                                                    }
                                                    if swarm.is_connected(&provider) {
                                                        let should_query = tracked.get(&sid).is_some_and(|st| {
                                                            !st.synced_peers.contains(&provider)
                                                        });
                                                        if should_query {
                                                            send_get_head_dedup(
                                                                &mut swarm,
                                                                &mut inflight_heads,
                                                                provider,
                                                                sid.clone(),
                                                                kts,
                                                            );
                                                        }
                                                    } else {
                                                        let (net_snap_p, pow_snap_p) =
                                                            current_platform_snapshots();
                                                        let (_, max_peers_p) = compute_peer_budgets(
                                                            &net_snap_p,
                                                            &pow_snap_p,
                                                            relay_active,
                                                            app_foreground,
                                                        );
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
                                                            max_peers_p,
                                                            now,
                                                        );
                                                    }
                                                }
                                            }
                                        }
                                    } else if let Some(broot) = dht_query_blobs.get(&query_id).copied().or_else(|| {
                                        tracked_blobs
                                            .keys()
                                            .find(|r| RecordKey::new(&derive_blob_dht_key(r)) == key)
                                            .copied()
                                    }) {
                                        for provider in providers {
                                            if provider == local_peer_id {
                                                continue;
                                            }
                                            if swarm.is_connected(&provider) {
                                                if let Some(tb) = tracked_blobs.get_mut(&broot) {
                                                    tb.queried_empty_peers.remove(&provider);
                                                    dispatch_blob_batches(&mut swarm, &store_actor, broot, tb);
                                                }
                                            } else {
                                                let (net_snap_b, pow_snap_b) =
                                                    current_platform_snapshots();
                                                let (_, max_peers_b) = compute_peer_budgets(
                                                    &net_snap_b,
                                                    &pow_snap_b,
                                                    relay_active,
                                                    app_foreground,
                                                );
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
                                                    max_peers_b,
                                                    now,
                                                );
                                            }
                                        }
                                    }
                                    if step.last {
                                        dht_query_streams.remove(&query_id);
                                        dht_query_blobs.remove(&query_id);
                                    }
                                }
                                Ok(kad::GetProvidersOk::FinishedWithNoAdditionalRecord { .. })
                                | Err(_) => {
                                    dht_query_streams.remove(&query_id);
                                    dht_query_blobs.remove(&query_id);
                                }
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::StreamRr(request_response::Event::Message { peer, message })) => {
                            last_activity.insert(peer, tokio::time::Instant::now());
                            match message {
                                request_response::Message::Request { request, channel, .. } => {
                                    if handle_inbound_request(
                                        &mut swarm,
                                        &store_actor,
                                        &db_path_actor,
                                        &mut tracked,
                                        &mut kv_records,
                                        &mut inflight_heads,
                                        &mut recent_transfers,
                                        peer,
                                        request,
                                        channel,
                                    ) {
                                        schedule_maint_soon(
                                            maint_sleep.as_mut(),
                                            Duration::from_millis(500),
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
                                        local_peer_id,
                                        &relay_hubs,
                                        &peer_book,
                                        &known_listen_addrs,
                                        &mut kad_addrs,
                                        ephemeral,
                                        app_foreground,
                                        allow_loopback,
                                        &mut kv_records,
                                        &mut pending_get_records,
                                        &mut inflight_heads,
                                        &mut dial_cooldowns,
                                        &evicted_peers,
                                        &mut recent_transfers,
                                        &mut pending_head_pushes,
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
                            let failed_head_sid = inflight_heads.remove(&request_id).map(|(_, sid, _)| sid);
                            finish_failed_kv_req(&mut pending_get_records, None, request_id);
                            let mut released_chunks = false;
                            let mut next_retry_delay: Option<Duration> = None;
                            if let Some(sid) = failed_head_sid {
                                if let Some(st) = tracked.get_mut(&sid) {
                                    if (st.has_local_head && !st.has_missing_chunks)
                                        || (!st.has_local_head && st.last_dht_query.is_some())
                                    {
                                        // Avoid pinning maint_sleep at 500ms on repeatedly failing GetHead
                                        st.synced_peers.insert(peer);
                                    }
                                    if !inflight_heads.values().any(|(_, s, _)| s == &sid)
                                        && st.want_sync
                                        && !st.has_local_head
                                        && st.last_dht_query.is_none()
                                    {
                                        released_chunks = true;
                                    }
                                }
                            }
                            for st in tracked.values_mut() {
                                if let Some((_, indices)) = st.inflight_chunks.remove(&request_id) {
                                    for idx in indices {
                                        st.inflight_indices.remove(&idx);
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
                                if let Some(indices) = tb.inflight_chunks.remove(&request_id) {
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
                                    dispatch_blob_batches(&mut swarm, &store_actor, broot, tb);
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
    });

    if let Ok(mut reg) = PEER_REGISTRY.lock() {
        reg.insert(handle_id, handle.clone());
    }
    Ok(handle)
}

#[allow(clippy::too_many_arguments)]
fn handle_inbound_request(
    swarm: &mut Swarm<SubverseBehaviour>,
    store_actor: &Arc<Mutex<GraphStore>>,
    db_path: &PathBuf,
    tracked: &mut HashMap<String, TrackedStream>,
    kv_records: &mut HashMap<Vec<u8>, Vec<u8>>,
    inflight_heads: &mut HashMap<OutboundRequestId, (PeerId, String, u64)>,
    recent_transfers: &mut HashMap<String, (String, u32, u64, tokio::time::Instant)>,
    peer: PeerId,
    request: StreamWireRequest,
    channel: ResponseChannel<StreamWireResponse>,
) -> bool {
    let mut needs_fast_maint = false;
    match request {
        StreamWireRequest::GetHead {
            stream_id,
            known_tree_size,
            subscribe,
        } => {
            if subscribe {
                let sub_now = tokio::time::Instant::now();
                if let Some(st) = tracked.get_mut(&stream_id) {
                    st.subscribers.insert(peer, sub_now);
                } else {
                    let mut st = TrackedStream::default();
                    st.subscribers.insert(peer, sub_now);
                    tracked.insert(stream_id.clone(), st);
                }
            }

            let resp = if let Ok(guard) = store_actor.lock() {
                match guard.latest_head(&stream_id) {
                    Ok(head_opt) => {
                        let have_chunks = guard.have_chunk_indices(&stream_id).unwrap_or_default();
                        let cproof = if let Some(ref h) = head_opt {
                            if known_tree_size > 0 && h.tree_size > known_tree_size {
                                guard
                                    .consistency_proof(&stream_id, known_tree_size, h.tree_size)
                                    .ok()
                            } else {
                                None
                            }
                        } else {
                            None
                        };
                        StreamWireResponse::Head {
                            stream_id,
                            head: head_opt,
                            have_chunks,
                            consistency_proof: cproof,
                        }
                    }
                    Err(e) => StreamWireResponse::Error(e.to_string()),
                }
            } else {
                StreamWireResponse::Error("store lock poisoned".into())
            };
            let _ = swarm.behaviour_mut().stream_rr.send_response(channel, resp);
        }
        StreamWireRequest::GetChunks {
            stream_id,
            chunk_indices,
        } => {
            let resp = if let Ok(guard) = store_actor.lock() {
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
                StreamWireResponse::Chunks {
                    stream_id,
                    chunks,
                    historical_heads,
                }
            } else {
                StreamWireResponse::Error("store lock poisoned".into())
            };
            let _ = swarm.behaviour_mut().stream_rr.send_response(channel, resp);
        }
        StreamWireRequest::GetBlobChunks {
            merkle_root,
            chunk_indices,
        } => {
            let resp = if let Ok(guard) = store_actor.lock() {
                let mut chunks = Vec::new();
                for idx in chunk_indices.into_iter().take(16) {
                    if let Ok(c) = guard.reconstruct_blob_chunk(&merkle_root, idx) {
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
            } else {
                StreamWireResponse::Error("store lock poisoned".into())
            };
            let _ = swarm.behaviour_mut().stream_rr.send_response(channel, resp);
        }
        StreamWireRequest::PushHead {
            stream_id,
            head,
            consistency_proof,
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

            let (prev_ts, new_ts, missing) = if let Ok(mut guard) = store_actor.lock() {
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
                if !same_head
                    && (prev_ts == 0 || consistency_proof.is_some() || head.tree_size == prev_ts)
                {
                    let _ = guard.verify_and_accept_head(&head, consistency_proof.as_deref());
                }
                let new_ts = guard
                    .stream_info(&stream_id)
                    .map(|i| i.tree_size)
                    .unwrap_or(0);
                let miss = guard.missing_chunk_indices(&stream_id).unwrap_or_default();
                (prev_ts, new_ts, miss)
            } else {
                (0, 0, Vec::new())
            };

            if let Some(st) = tracked.get_mut(&stream_id) {
                st.has_local_head = new_ts > 0;
                st.has_missing_chunks = !missing.is_empty();
            }
            if new_ts != prev_ts {
                record_recent_transfer(recent_transfers, stream_id.clone(), "down", 0, 0);
                db::notify_local_stream(db_path, &stream_id);
            }

            // Request full head + consistency proof + chunk bitfield from pushing peer only if behind or missing chunks.
            if head.tree_size > new_ts || !missing.is_empty() {
                send_get_head_dedup(swarm, inflight_heads, peer, stream_id, new_ts);
                needs_fast_maint = true;
            }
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
fn handle_inbound_response(
    swarm: &mut Swarm<SubverseBehaviour>,
    store_actor: &Arc<Mutex<GraphStore>>,
    db_path: &PathBuf,
    tracked: &mut HashMap<String, TrackedStream>,
    tracked_blobs: &mut HashMap<Hash, TrackedBlob>,
    local_peer_id: PeerId,
    relay_hubs: &HashMap<PeerId, Multiaddr>,
    peer_book: &HashMap<PeerId, PeerBookEntry>,
    known_listen_addrs: &[Multiaddr],
    kad_addrs: &mut HashMap<PeerId, Vec<Multiaddr>>,
    ephemeral: bool,
    app_foreground: bool,
    allow_loopback: bool,
    kv_records: &mut HashMap<Vec<u8>, Vec<u8>>,
    pending_get_records: &mut HashMap<Vec<u8>, Vec<PendingKvGet>>,
    inflight_heads: &mut HashMap<OutboundRequestId, (PeerId, String, u64)>,
    dial_cooldowns: &mut HashMap<PeerId, tokio::time::Instant>,
    evicted_peers: &HashMap<PeerId, tokio::time::Instant>,
    recent_transfers: &mut HashMap<String, (String, u32, u64, tokio::time::Instant)>,
    pending_head_pushes: &mut HashMap<PeerId, HashMap<String, StreamHead>>,
    push_dial_cooldowns: &mut HashMap<PeerId, tokio::time::Instant>,
    peer: PeerId,
    request_id: OutboundRequestId,
    response: StreamWireResponse,
) -> bool {
    let mut needs_fast_maint = false;
    match response {
        StreamWireResponse::Head {
            stream_id,
            head,
            have_chunks,
            consistency_proof,
        } => {
            let now = tokio::time::Instant::now();
            let sent_known_ts = inflight_heads.remove(&request_id).map(|(_, _, kts)| kts);
            let st = tracked.entry(stream_id.clone()).or_default();
            st.synced_peers.insert(peer);
            let have_set: HashSet<u64> = have_chunks.into_iter().collect();
            st.peer_chunks.insert(peer, have_set.clone());

            let (prev_ts, new_ts, missing) = if let Ok(mut guard) = store_actor.lock() {
                let prev_ts = guard
                    .stream_info(&stream_id)
                    .map(|i| i.tree_size)
                    .unwrap_or(0);
                if let Some(ref remote_head) = head {
                    let local_head = guard.latest_head(&stream_id).ok().flatten();
                    let same_head = local_head.as_ref().is_some_and(|lh| {
                        lh.tree_size == remote_head.tree_size
                            && lh.root_hash == remote_head.root_hash
                            && lh.signature == remote_head.signature
                    });
                    if !same_head {
                        let _ =
                            guard.verify_and_accept_head(remote_head, consistency_proof.as_deref());
                    }
                }
                let new_ts = guard
                    .stream_info(&stream_id)
                    .map(|i| i.tree_size)
                    .unwrap_or(0);
                let miss = guard.missing_chunk_indices(&stream_id).unwrap_or_default();
                (prev_ts, new_ts, miss)
            } else {
                (0, 0, Vec::new())
            };

            st.has_local_head = new_ts > 0;
            st.has_missing_chunks = !missing.is_empty();
            if new_ts > prev_ts {
                st.dht_backoff_step = 0;
                st.chunk_retry_backoff.clear();
            }
            let eligible_missing: Vec<u64> = missing
                .into_iter()
                .filter(|idx| {
                    !st.chunk_retry_backoff
                        .get(idx)
                        .is_some_and(|r| now < r.next_retry_at)
                })
                .collect();
            needs_fast_maint = !eligible_missing.is_empty();
            if !st.has_local_head
                && st.last_dht_query.is_none()
                && !inflight_heads.values().any(|(_, s, _)| s == &stream_id)
            {
                needs_fast_maint = true;
            }
            if new_ts != prev_ts {
                record_recent_transfer(recent_transfers, stream_id.clone(), "down", 0, 0);
                db::notify_local_stream(db_path, &stream_id);
            }

            let batch: Vec<u64> = eligible_missing
                .into_iter()
                .filter(|idx| have_set.contains(idx) && !st.inflight_indices.contains(idx))
                .take(16)
                .collect();
            if !batch.is_empty() {
                for &idx in &batch {
                    st.inflight_indices.insert(idx);
                }
                let req_id = swarm.behaviour_mut().stream_rr.send_request(
                    &peer,
                    StreamWireRequest::GetChunks {
                        stream_id: stream_id.clone(),
                        chunk_indices: batch.clone(),
                    },
                );
                st.inflight_chunks.insert(req_id, (stream_id.clone(), batch));
            }
            if let Some(ref remote_head) = head {
                if consistency_proof.is_none()
                    && new_ts > 0
                    && remote_head.tree_size > new_ts
                    && sent_known_ts != Some(new_ts)
                {
                    send_get_head_dedup(swarm, inflight_heads, peer, stream_id, new_ts);
                }
            }
        }
        StreamWireResponse::Chunks {
            stream_id,
            chunks,
            historical_heads,
        } => {
            let now = tokio::time::Instant::now();
            let requested_indices = if let Some(st) = tracked.get_mut(&stream_id) {
                if let Some((_, indices)) = st.inflight_chunks.remove(&request_id) {
                    for &idx in &indices {
                        st.inflight_indices.remove(&idx);
                    }
                    indices
                } else {
                    Vec::new()
                }
            } else {
                Vec::new()
            };

            let (new_ts, latest_head_to_forward, remaining_missing, ingested_indices, failed_chunks) =
                if let Ok(mut guard) = store_actor.lock() {
                    let is_root = guard
                        .stream_info(&stream_id)
                        .map(|i| i.kind == "root")
                        .unwrap_or(false);
                    let needed_proof_sizes: HashSet<u64> =
                        chunks.iter().map(|c| c.tree_size).collect();
                    for h in &historical_heads {
                        if is_root || needed_proof_sizes.contains(&h.tree_size) {
                            let _ = guard.verify_and_accept_head(h, None);
                        }
                    }
                    let mut ingested = Vec::new();
                    let mut failed = Vec::new();
                    for chunk in &chunks {
                        match guard.ingest_verified_chunk(chunk, None) {
                            Ok(()) => ingested.push(chunk.chunk_index),
                            Err(e) => failed.push((chunk.chunk_index, e.to_string())),
                        }
                    }
                    let new_ts = guard
                        .stream_info(&stream_id)
                        .map(|i| i.tree_size)
                        .unwrap_or(0);
                    let latest = guard.latest_head(&stream_id).ok().flatten();
                    let miss = guard.missing_chunk_indices(&stream_id).unwrap_or_default();
                    (new_ts, latest, miss, ingested, failed)
                } else {
                    (0, None, Vec::new(), Vec::new(), Vec::new())
                };

            if !ingested_indices.is_empty() {
                let total_bytes: u64 = chunks
                    .iter()
                    .filter(|c| ingested_indices.contains(&c.chunk_index))
                    .map(|c| c.wire_bytes.len() as u64)
                    .sum();
                record_recent_transfer(
                    recent_transfers,
                    stream_id.clone(),
                    "down",
                    ingested_indices.len() as u32,
                    total_bytes,
                );
                db::notify_local_stream(db_path, &stream_id);
            }

            if let Some(st) = tracked.get_mut(&stream_id) {
                for &idx in &ingested_indices {
                    st.chunk_retry_backoff.remove(&idx);
                }
                for (idx, err_msg) in &failed_chunks {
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
                let remaining_set: HashSet<u64> = remaining_missing.iter().copied().collect();
                for &req_idx in &requested_indices {
                    if remaining_set.contains(&req_idx)
                        && !chunks.iter().any(|c| c.chunk_index == req_idx)
                    {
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
                let eligible_missing: Vec<u64> = remaining_missing
                    .into_iter()
                    .filter(|idx| {
                        !st.chunk_retry_backoff
                            .get(idx)
                            .is_some_and(|r| now < r.next_retry_at)
                    })
                    .collect();
                needs_fast_maint = !eligible_missing.is_empty() && !ingested_indices.is_empty();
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
                            st,
                            &stream_id,
                            &head,
                            Some(peer),
                            relay_hubs,
                            kad_addrs,
                            peer_book,
                            known_listen_addrs,
                            allow_loopback,
                            pending_head_pushes,
                            push_dial_cooldowns,
                        );
                    }
                }

                if !ingested_indices.is_empty() {
                    if let Some(have_set) = st.peer_chunks.get(&peer).cloned() {
                        let next_batch: Vec<u64> = eligible_missing
                            .into_iter()
                            .filter(|idx| have_set.contains(idx) && !st.inflight_indices.contains(idx))
                            .take(16)
                            .collect();
                        if !next_batch.is_empty() {
                            for &idx in &next_batch {
                                st.inflight_indices.insert(idx);
                            }
                            let req_id = swarm.behaviour_mut().stream_rr.send_request(
                                &peer,
                                StreamWireRequest::GetChunks {
                                    stream_id: stream_id.clone(),
                                    chunk_indices: next_batch.clone(),
                                },
                            );
                            st.inflight_chunks.insert(req_id, (stream_id, next_batch));
                        }
                    }
                }
            }
        }
        StreamWireResponse::BlobChunks {
            merkle_root,
            chunks,
        } => {
            if let Some(tb) = tracked_blobs.get_mut(&merkle_root) {
                if let Some(indices) = tb.inflight_chunks.remove(&request_id) {
                    for idx in indices {
                        tb.inflight_indices.remove(&idx);
                    }
                }
                if chunks.is_empty() {
                    tb.queried_empty_peers.insert(peer);
                } else {
                    let mut ingested_any = false;
                    if let Ok(guard) = store_actor.lock() {
                        for c in &chunks {
                            if guard.ingest_blob_chunk(c).is_ok() {
                                ingested_any = true;
                            }
                        }
                    }
                    if ingested_any {
                        let total_bytes: u64 = chunks.iter().map(|c| c.wire_bytes.len() as u64).sum();
                        record_recent_transfer(
                            recent_transfers,
                            format!("blob:{}", graph_store::encode_b64(&merkle_root)),
                            "down",
                            chunks.len() as u32,
                            total_bytes,
                        );
                        tb.version = tb.version.wrapping_add(1);
                        tb.waiters.retain(|tx| tx.send(tb.version).is_ok());
                    }
                }
                dispatch_blob_batches(swarm, store_actor, merkle_root, tb);
                if !tb.wanted_chunks.is_empty() {
                    needs_fast_maint = true;
                }
            }
        }
        StreamWireResponse::Peers { peers } => {
            let now = tokio::time::Instant::now();
            let (net_snap, pow_snap) = current_platform_snapshots();
            let low_power_idle = is_low_power_idle(ephemeral, &pow_snap, app_foreground);
            let (target_outbound, max_peers) =
                compute_peer_budgets(&net_snap, &pow_snap, false, app_foreground);
            let current_connected = swarm.connected_peers().count();
            let non_hub_connected = swarm
                .connected_peers()
                .filter(|p| !relay_hubs.contains_key(p))
                .count();
            let mut dial_budget = if low_power_idle && current_connected > 0 {
                0
            } else {
                target_outbound
                    .saturating_sub(non_hub_connected)
                    .min(max_peers.saturating_sub(current_connected))
            };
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
                        circuit.clone(),
                        allow_loopback,
                    );
                    if dial_budget > 0
                        && !swarm.is_connected(&other_pid)
                        && !evicted_peers
                            .get(&other_pid)
                            .is_some_and(|until| now < *until)
                        && dial_cooldowns
                            .get(&other_pid)
                            .is_none_or(|t| now.duration_since(*t) >= Duration::from_secs(3))
                    {
                        dial_cooldowns.insert(other_pid, now);
                        dial_budget -= 1;
                        let known_addrs = peer_book
                            .get(&other_pid)
                            .map(|e| e.addrs.as_slice())
                            .unwrap_or(&[]);
                        let dial_addrs = build_dial_addrs_for_peer(
                            other_pid,
                            known_addrs,
                            Some(&circuit),
                            known_listen_addrs,
                            allow_loopback,
                        );
                        let _ = dial_peer_ipv6_first(swarm, other_pid, dial_addrs, false);
                    }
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
            inflight_heads.remove(&request_id);
            for st in tracked.values_mut() {
                if let Some((_, indices)) = st.inflight_chunks.remove(&request_id) {
                    for idx in indices {
                        st.inflight_indices.remove(&idx);
                    }
                }
            }
            for tb in tracked_blobs.values_mut() {
                if let Some(indices) = tb.inflight_chunks.remove(&request_id) {
                    for idx in indices {
                        tb.inflight_indices.remove(&idx);
                    }
                }
            }
        }
        StreamWireResponse::Error(_) => {
            if let Some((req_peer, sid, _)) = inflight_heads.remove(&request_id) {
                tracked.entry(sid).or_default().synced_peers.insert(req_peer);
            }
            for st in tracked.values_mut() {
                if let Some((_, indices)) = st.inflight_chunks.remove(&request_id) {
                    for idx in indices {
                        st.inflight_indices.remove(&idx);
                    }
                }
            }
            for tb in tracked_blobs.values_mut() {
                if let Some(indices) = tb.inflight_chunks.remove(&request_id) {
                    for idx in indices {
                        tb.inflight_indices.remove(&idx);
                    }
                }
            }
        }
    }
    needs_fast_maint
}

// --- Native `kcats` Pipe Types (`StreamIn`) ---

pub struct StreamIn {
    pub stream_id: String,
    pub peer: Arc<PeerHandle>,
    pub writer_lock: Arc<tokio::sync::Mutex<()>>,
    pub closed: AtomicBool,
    pub metadata: std::sync::Mutex<Option<Item>>,
    pub batch_size: usize,
    pub skip_unchanged: bool,
    pub unsealed_count: AtomicUsize,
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

    pub fn put(self: &Arc<Self>, item: Item) -> types::Sometime<'static, Result<(), Error>> {
        if self.closed.load(Ordering::Acquire) {
            return types::Sometime::Now(Err(super::closed_error(false)));
        }
        if matches!(item, Item::Error(_)) {
            return types::Sometime::Now(Err(p2p_err("cannot put an Error value into a stream")));
        }

        let writer_guard = current_scoped_writer_root();
        let scoped_persona = db::current_scoped_persona_root();

        // Putting `🔳` (empty) flushes/closes this stream handle cleanly (matching `Handoff`).
        if !axiom::is_truthy(&item) {
            let this = self.clone();
            let stream_id = self.stream_id.clone();
            let peer = self.peer.clone();
            let wlock = self.writer_lock.clone();
            return types::Sometime::Future(Box::pin(async move {
                let _guard = wlock.lock().await;
                let head_opt = {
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
                                "stream-put: stream '{stream_id}' is not accessible to active persona"
                            )));
                        }
                    }
                    this.closed.store(true, Ordering::Release);
                    this.unsealed_count.store(0, Ordering::Release);
                    db::seal_stream_auto(&mut store, &stream_id, db::now_unix())?
                };
                if let Some(head) = head_opt {
                    db::notify_local_stream(&peer.db_path, &stream_id);
                    peer.notify_local_head(stream_id, head);
                }
                Ok(())
            }));
        }

        let this = self.clone();
        let stream_id = self.stream_id.clone();
        let peer = self.peer.clone();
        let wlock = self.writer_lock.clone();
        types::Sometime::Future(Box::pin(async move {
            let _guard = wlock.lock().await;
            let (head_opt, was_first, did_append) = {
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
                            "stream-put: stream '{stream_id}' is not accessible to active persona"
                        )));
                    }
                }
                let is_first = store
                    .stream_info(&stream_id)
                    .map(|inf| inf.next_seq == 0)
                    .unwrap_or(false);
                let now = db::now_unix();
                let appended_seq = db::append_kcats_item_to_stream_ext(
                    &mut store,
                    &stream_id,
                    &item,
                    now,
                    this.skip_unchanged,
                )?;
                if appended_seq.is_none() {
                    (None, false, false)
                } else {
                    let pending = this.unsealed_count.fetch_add(1, Ordering::AcqRel) + 1;
                    let h = if is_first || pending >= this.batch_size.max(1) {
                        this.unsealed_count.store(0, Ordering::Release);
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
                    (h, is_first, true)
                }
            };
            if was_first {
                if let Ok(mut mg) = this.metadata.lock() {
                    if mg.is_none() {
                        *mg = Some(item);
                    }
                }
            }
            if did_append {
                db::notify_local_stream(&peer.db_path, &stream_id);
            }
            if let Some(head) = head_opt {
                peer.notify_local_head(stream_id, head);
            }
            Ok(())
        }))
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

    let pubkey_opt: Option<[u8; 32]> = match a.get(&fit!("pubkey")) {
        Some(v) if axiom::is_truthy(&v) => match &v {
            Item::Bytes(_) | Item::String(_) => Some(db::decode_digest_item(&v, "stream pubkey")?),
            _ => {
                let ka = assoc::Associative::try_derive(v)?;
                let pb = ka
                    .get(&fit!("public"))
                    .ok_or_else(|| p2p_err("pubkey association missing [public]"))?;
                Some(db::decode_digest_item(&pb, "stream pubkey")?)
            }
        },
        _ => None,
    };

    let (auth_mode, key_opt) = if let Some(sh) = script_hash_opt {
        ("script", Some(sh))
    } else {
        ("ed25519", pubkey_opt)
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
                    if let Some(pk) = key_opt {
                        if pk != existing.pubkey {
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
        if let Some(pk) = key_opt {
            store
                .ensure_stream_with_auth(&stream_id, &pk, kind, encrypted, auth_mode, root_id_opt.as_ref())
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
                                    .is_some_and(|sh| sh == existing.pubkey)
                                    || opts.explicit_sk.is_some_and(|sk| {
                                        SigningKey::from_bytes(&sk).verifying_key().to_bytes()
                                            == existing.pubkey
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
                })));
            }
        }

        // Create brand-new stream (either `auth_mode == "script"` or `auth_mode == "ed25519"`)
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
            let pk = sk.verifying_key().to_bytes();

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
                    "ed25519",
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
        })))
    }))
}

/// `stream-info`: `( stream_pipe_or_id_str -- info_assoc )`
/// Returns the stream's metadata & local capability fields (`id`, `pubkey`, `key`, `secret`, `tree-size`, `next-seq`).
pub fn stream_info(target: Item) -> axiom::ItemResult {
    let scoped_persona = db::current_scoped_persona_root();
    match target {
        Item::StreamIn(s) => {
            let store = s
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
            build_stream_info_assoc(&store, &s.stream_id)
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
    let res = (|| -> Result<(Arc<PeerHandle>, String), Error> {
        let peer = lookup_peer_handle(&peer_item)?;
        let sid = match target {
            Item::StreamIn(s) => s.stream_id.clone(),
            other => String::try_derive(other)?,
        };
        Ok((peer, sid))
    })();
    let (peer, stream_id) = match res {
        Ok(v) => v,
        Err(e) => return types::Sometime::Now(Err(e)),
    };
    types::Sometime::Future(Box::pin(async move {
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
    pubkey: Option<[u8; 32]>,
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
            let is_dh = type_str == "dh-key"
                || type_str == "DiffieHellmanKey"
                || label == "dh-x25519"
                || a.get(&fit!("algorithm"))
                    .and_then(|v| String::try_derive(v).ok())
                    .as_deref()
                    == Some("x25519");

            let pk_opt: Option<[u8; 32]> = a
                .get(&fit!("pubkey"))
                .or_else(|| a.get(&fit!("public")))
                .and_then(|v| Bytes::try_derive(v).ok())
                .and_then(|b| b.try_into().ok());

            let child_lock_edn = a.get(&fit!("child-lock")).map(|v| v.emit()).or_else(|| {
                if !is_dh && a.get(&fit!("child-hash")).is_none() {
                    if let Some(pk) = pk_opt {
                        let pub_assoc: Item = assoc::Association::derive_iter([
                            (fit!("public"), pk.to_vec().fit()),
                            (fit!("type"), fit!("elliptic-curve-key")),
                        ])
                        .fit();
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
            } else if !is_dh {
                if let Some(ref c_edn) = child_lock_edn {
                    db::hash_kcats_item(&c_edn.clone().fit())
                } else if let Some(v) = a.get(&fit!("script-hash")) {
                    let b: Bytes = v.try_fit()?;
                    b.try_into()
                        .map_err(|_| p2p_err("script-hash must be 32 bytes"))?
                } else if let Some(pk) = pk_opt {
                    pk
                } else {
                    return Err(p2p_err(
                        "child reference must be 32-byte hash, base64 string, or auth/key assoc",
                    ));
                }
            } else if let Some(pk) = pk_opt {
                pk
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
    let kr = store
        .get_keyring(stream_id)
        .map_err(db::store_err)?
        .ok_or_else(|| p2p_err(format!("no local keyring entry for '{stream_id}'")))?;
    let (Some(ref auth_edn), Some(ref signer_edn)) = (kr.auth_script, kr.signer_prog) else {
        return Ok((info.pubkey, vec![info.pubkey], Some(info.pubkey)));
    };
    db::ensure_head_verifier_registered();
    let probe = b"subverse-revoke-auth-probe";
    let sig_payload = db::run_script_signer(auth_edn, signer_edn, probe).map_err(db::store_err)?;
    let verifier = graph_store::default_head_verifier()
        .ok_or_else(|| p2p_err("no script HeadVerifier registered"))?;
    let verified = verifier
        .verify_script_head_with_preimages(&info.pubkey, probe, &sig_payload, &|h| {
            store.get_lock_script(h).ok().flatten()
        })
        .map_err(db::store_err)?;
    Ok((info.pubkey, verified.trace, verified.signer_hash))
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
        } else if let (Some(pub_v), Some(sec_v)) = (a.get(&fit!("public")), a.get(&fit!("secret")))
        {
            // Raw cold Ed25519 keypair: build inner `p2pk` R and top-level `T = hash(R) delegated-by`!
            let pub_assoc: Item = assoc::Association::derive_iter([
                (fit!("public"), pub_v.clone()),
                (fit!("type"), fit!("elliptic-curve-key")),
            ])
            .fit();
            let full_key: Item = assoc::Association::derive_iter([
                (fit!("public"), pub_v),
                (fit!("secret"), sec_v),
                (fit!("type"), fit!("elliptic-curve-key")),
            ])
            .fit();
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
                "root-create requires an auth bundle [[lock ...] [signer ...]] or Ed25519 keypair",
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
                    "dh-x25519".to_string()
                } else {
                    cref.label
                };
                store
                    .append_node_upsert(
                        &s.stream_id,
                        &dh_id,
                        "DiffieHellmanKey",
                        &eff_label,
                        &serde_json::json!({
                            "pubkey": child_b64,
                            "algorithm": "x25519",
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

#[cfg(test)]
mod p2p_mesh_tests {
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
        assert!(!capped.contains(&circuit), "circuit tier should sort after direct addrs");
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
        assert_eq!(compute_peer_budgets(&wifi, &bat, false, true), (0, 12));
        assert_eq!(compute_peer_budgets(&wifi, &ac, false, false), (0, 24));
        assert_eq!(compute_peer_budgets(&wifi, &ac, true, false), (0, 64));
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
                                StreamProtocol::new("/subverse/stream/1.0.0"),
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
                    p2p_suffixed(&pub_v4),
                    p2p_suffixed(&v6_circuit),
                    p2p_suffixed(&pub_v4_circuit),
                    p2p_suffixed(&off_lan_v4),
                    p2p_suffixed(&cgnat_v4),
                    p2p_suffixed(&lan_circuit),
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
                                StreamProtocol::new("/subverse/stream/1.0.0"),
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

            let kp = ed25519_dalek::SigningKey::generate(&mut rand::rngs::OsRng);
            let pk_bytes = kp.verifying_key().to_bytes();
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
            let mut tracked_b: HashMap<String, TrackedStream> = HashMap::new();
            tracked_b.entry(sid.clone()).or_default().want_sync = true;
            let mut tracked_blobs_b: HashMap<Hash, TrackedBlob> = HashMap::new();
            let mut kv_a = HashMap::new();
            let mut kv_b = HashMap::new();
            let mut pending_kv_b = HashMap::new();
            let mut inflight_heads_a = HashMap::new();
            let mut inflight_heads_b = HashMap::new();
            let mut recent_a = HashMap::new();
            let mut recent_b = HashMap::new();
            let mut pending_pushes_b = HashMap::new();
            let mut push_cd_b = HashMap::new();
            let mut kad_addrs_b = HashMap::new();
            let mut dial_cd_b = HashMap::new();
            let relay_hubs_b = HashMap::new();
            let peer_book_b = HashMap::new();

            send_get_head_dedup(&mut swarm_b, &mut inflight_heads_b, peer_a, sid.clone(), 0);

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
                                    &mut kv_a,
                                    &mut inflight_heads_a,
                                    &mut recent_a,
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
                                    peer_b,
                                    &relay_hubs_b,
                                    &peer_book_b,
                                    &[],
                                    &mut kad_addrs_b,
                                    false,
                                    true,
                                    true,
                                    &mut kv_b,
                                    &mut pending_kv_b,
                                    &mut inflight_heads_b,
                                    &mut dial_cd_b,
                                    &HashMap::new(),
                                    &mut recent_b,
                                    &mut pending_pushes_b,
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
            send_get_head_dedup(&mut swarm_b, &mut inflight_heads_b, peer_a, sid.clone(), 1);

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
                                    &mut kv_a,
                                    &mut inflight_heads_a,
                                    &mut recent_a,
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
                                    peer_b,
                                    &relay_hubs_b,
                                    &peer_book_b,
                                    &[],
                                    &mut kad_addrs_b,
                                    false,
                                    true,
                                    true,
                                    &mut kv_b,
                                    &mut pending_kv_b,
                                    &mut inflight_heads_b,
                                    &mut dial_cd_b,
                                    &HashMap::new(),
                                    &mut recent_b,
                                    &mut pending_pushes_b,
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
}
