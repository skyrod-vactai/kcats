//! Peer-to-peer stream discovery, NAT traversal, blind durability replication,
//! and native `kcats` `In::Stream` / `Out::Stream` pipes built on `libp2p` and `graph_store`.

use crate::axiom;
use crate::derivation::*;
use crate::serialize::Emit;
use crate::types::container::{self as coll, associative as assoc, error::Error};
use crate::types::{self, Bytes, Item};
use crate::{fit, list};

use super::{closed_error, db, structural_query};
use super::platform::{NetworkSnapshot, PowerSnapshot};
use crate::config::PlatformConfig;

use futures::StreamExt;
use graph_store::crypto::{
    derive_blob_dht_key, derive_dht_key, derive_stream_capability, generate_signing_key,
    generate_stream_secret, SigningKey, StreamHead, StreamKey, RAW_SIG_AUTH_MODE,
};
use graph_store::merkle::Hash;
use graph_store::store::VerifiedChunk;
use graph_store::{blob_chunk_range_for_slice, BlobRef, GraphStore, StoreError, VerifiedBlobChunk};

use libp2p::core::transport::ListenerId;
use libp2p::core::upgrade::{InboundUpgrade, UpgradeInfo};
use libp2p::core::Endpoint;
use libp2p::kad::store::{MemoryStore, MemoryStoreConfig};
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
use rand::Rng;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::{HashMap, HashSet, VecDeque};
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
    let store = db::lock_shared_store(&shared);
    check_writer_root_on_store(&store, stream_id, &active_w)
}

const SUBVERSE_KAD_PROTOCOL: StreamProtocol = StreamProtocol::new("/subverse/kad/1.0.0");
const SUBVERSE_STREAM_PROTOCOL: StreamProtocol = StreamProtocol::new("/subverse/stream/2.0.0");
const SUBVERSE_ID_PROTOCOL: &str = "/subverse/id/1.0.0";
const RELAY_RENDEZVOUS_KEY: &[u8] = b"/subverse/relay/v2";
const RELAY_HOP_PROTOCOL: &str = "/libp2p/circuit/relay/0.2.0/hop";
const MAX_GET_PEERS_SAMPLE: usize = 16;
const MAX_PEER_BOOK_ENTRIES: usize = 512;
const MAX_KAD_ADDRS_PER_PEER: usize = 8;
const MAX_BOOK_ADDRS_PER_PEER: usize = 8;
const UNUSED_SOCKET_GRACE: Duration = Duration::from_secs(30);
const OFFLINE_SUBSCRIBER_TTL: Duration = Duration::from_secs(2 * 3600);
const RECENT_TRANSFER_WINDOW: Duration = Duration::from_secs(10);
const MAX_PEERS_EVICT_COOLDOWN: Duration = Duration::from_secs(60);
const MAX_PEERS_EVICT_COOLDOWN_LOW_POWER: Duration = Duration::from_secs(300);
const MAX_CHUNKS_RESPONSE_WIRE_BYTES: usize = 256 * 1024;
const HEAD_BATCH_SIZE: usize = 64;
const MAX_INFLIGHT_HEAD_REQS_PER_PEER: usize = 6;
const MAX_PEX_PEERS_PER_STREAM: usize = 64;
const PEX_WIRE_SAMPLE_SIZE: usize = 16;
const MAX_PRE_SUBS_PER_PEER: usize = 64;
const TARGET_PUSH_UPSTREAMS: usize = 2;
const MAX_CONCURRENT_STREAM_DHT_QUERIES: usize = 12;
const FOREGROUND_ANTI_ENTROPY_INTERVAL: Duration = Duration::from_secs(30);
const HEDGE_MIN_DELAY: Duration = Duration::from_millis(400);
const EXPLORER_CHURN_INTERVAL: Duration = Duration::from_secs(600);
const STREAM_RECENT_BYTES_HALF_LIFE_SECS: f64 = 10.0;
const POS_SCORE_DECAY_K: f64 = 1e-12;
const NEG_SCORE_HALF_LIFE_SECS: f64 = 1800.0;
const NEG_SCORE_DISCONNECT_THRESHOLD: f64 = -1_000_000.0;
const NEG_SCORE_RECONNECT_BLOCK_THRESHOLD: f64 = -500_000.0;
const BAD_AUTH_BYTE_PENALTY: f64 = 50.0;

fn now_unix_ms() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_millis() as u64)
        .unwrap_or(0)
}

fn decay_peer_score(score: f64, dt_secs: f64) -> f64 {
    if !score.is_finite() {
        return 0.0;
    }
    let dt = dt_secs.max(0.0);
    if score > 0.0 {
        let s = score / (1.0 + POS_SCORE_DECAY_K * score * dt);
        if s < 1.0 { 0.0 } else { s }
    } else if score < 0.0 {
        let s = score * (-dt * (std::f64::consts::LN_2 / NEG_SCORE_HALF_LIFE_SECS)).exp();
        if s > -1.0 { 0.0 } else { s }
    } else {
        0.0
    }
}

fn peer_probation_allow(score: f64, rng: &mut impl Rng) -> bool {
    if score >= 0.0 {
        true
    } else if score <= NEG_SCORE_DISCONNECT_THRESHOLD {
        false
    } else {
        let p = 1.0 / (1.0 + (score.abs() / 50_000.0).powi(2));
        rng.gen::<f64>() < p
    }
}

fn chunk_window_for_score(score: f64, max_pos_score: f64) -> usize {
    if score < 0.0 {
        1
    } else if score == 0.0 || max_pos_score <= 0.0 {
        4
    } else {
        (2.0 + 30.0 * (score / max_pos_score).clamp(0.0, 1.0))
            .round()
            .clamp(2.0, 32.0) as usize
    }
}

fn is_bad_auth_store_error(err: &StoreError, had_known_head_for_chunk: bool) -> bool {
    match err {
        StoreError::InvalidSignature(_)
        | StoreError::InvalidConsistencyProof { .. }
        | StoreError::ForkDetected { .. } => true,
        StoreError::InvalidInclusionProof { .. } => had_known_head_for_chunk,
        _ => false,
    }
}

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
    score: f64,
    score_updated_unix_ms: u64,
}

impl PeerBookEntry {
    fn current_score(&self, now_ms: u64) -> f64 {
        if self.score == 0.0 || self.score_updated_unix_ms == 0 {
            return self.score;
        }
        let dt_secs = (now_ms.saturating_sub(self.score_updated_unix_ms) as f64) / 1000.0;
        decay_peer_score(self.score, dt_secs)
    }

    fn record_good_bytes(&mut self, good_bytes: usize, now_ms: u64) {
        let cur = self.current_score(now_ms);
        self.score = cur + (good_bytes as f64);
        self.score_updated_unix_ms = now_ms;
    }

    fn record_bad_auth_bytes(&mut self, bad_bytes: usize, now_ms: u64) -> f64 {
        let cur = self.current_score(now_ms);
        let penalty = BAD_AUTH_BYTE_PENALTY * (bad_bytes.max(1024) as f64);
        self.score = cur - penalty;
        self.score_updated_unix_ms = now_ms;
        self.score
    }

    fn record_timeout(&mut self, now_ms: u64) {
        let cur = self.current_score(now_ms);
        self.score = if cur > 0.0 { cur * 0.5 } else { cur };
        self.score_updated_unix_ms = now_ms;
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
struct PersistedPeerEntry {
    peer_id: String,
    addrs: Vec<String>,
    is_relay: bool,
    #[serde(default)]
    score: f64,
    #[serde(default)]
    score_updated_unix_ms: u64,
}

fn multiaddr_ip(ma: &Multiaddr) -> Option<IpAddr> {
    ma.iter().find_map(|p| match p {
        Protocol::Ip4(ip) => Some(IpAddr::V4(ip)),
        Protocol::Ip6(ip) => Some(IpAddr::V6(ip)),
        _ => None,
    })
}

fn is_outbound_only_tunnel_ipv6(ip: std::net::Ipv6Addr) -> bool {
    let s = ip.segments();
    // Cloudflare WARP client virtual interface pool (`2606:4700:110::/48`) is outbound-only NAT66.
    s[0] == 0x2606 && s[1] == 0x4700 && s[2] == 0x0110
}

fn is_global_ipv6_multiaddr(ma: &Multiaddr) -> bool {
    match multiaddr_ip(ma) {
        Some(IpAddr::V6(ip)) => {
            !ip.is_loopback()
                && !ip.is_unspecified()
                && !ip.is_multicast()
                && !is_outbound_only_tunnel_ipv6(ip)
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

fn routable_multiaddr_net_group(ma: &Multiaddr) -> Option<String> {
    if is_circuit_multiaddr(ma) {
        return None;
    }
    if is_global_ipv6_multiaddr(ma) || is_public_ipv4_multiaddr(ma) {
        multiaddr_net_group(ma)
    } else {
        None
    }
}

fn endpoint_relay_net_group(ma: &Multiaddr) -> Option<String> {
    if is_circuit_multiaddr(ma) || is_loopback_multiaddr(ma) {
        return None;
    }
    if let Some(g) = routable_multiaddr_net_group(ma) {
        return Some(g);
    }
    multiaddr_ip(ma).map(|ip| format!("lan:{ip}"))
}

fn collect_peer_relay_net_groups<'a>(
    primary_endpoint: Option<&Multiaddr>,
    connected_endpoint: Option<&Multiaddr>,
    advertised_addrs: impl IntoIterator<Item = &'a Multiaddr>,
) -> HashSet<String> {
    let mut groups = HashSet::new();
    if let Some(ep) = primary_endpoint.and_then(endpoint_relay_net_group) {
        groups.insert(ep);
    }
    if let Some(ep) = connected_endpoint.and_then(endpoint_relay_net_group) {
        groups.insert(ep);
    }
    for addr in advertised_addrs {
        if let Some(g) = routable_multiaddr_net_group(addr) {
            groups.insert(g);
        }
    }
    groups
}

fn collect_occupied_relay_net_groups(
    relay_hubs: &HashMap<PeerId, Multiaddr>,
    pending_relay_addrs: &HashSet<Multiaddr>,
    pending_relay_cooldowns: &HashMap<Multiaddr, (u32, tokio::time::Instant)>,
    connected_endpoints: &HashMap<PeerId, Multiaddr>,
    peer_book: &HashMap<PeerId, PeerBookEntry>,
    is_connected: impl Fn(&PeerId) -> bool,
) -> HashSet<String> {
    let mut groups = HashSet::new();
    for (hub_pid, base_addr) in relay_hubs {
        let active_or_fresh =
            is_connected(hub_pid) || peer_book.get(hub_pid).is_none_or(|e| e.fail_count <= 1);
        if !active_or_fresh {
            continue;
        }
        let book_addrs = peer_book
            .get(hub_pid)
            .map(|e| e.addrs.as_slice())
            .unwrap_or(&[]);
        groups.extend(collect_peer_relay_net_groups(
            Some(base_addr),
            connected_endpoints.get(hub_pid),
            book_addrs.iter(),
        ));
    }
    for pending in pending_relay_addrs {
        if pending_relay_cooldowns
            .get(pending)
            .is_none_or(|(fails, _)| *fails <= 1)
        {
            if let Some(g) = endpoint_relay_net_group(pending) {
                groups.insert(g);
            }
        }
    }
    groups
}

fn find_duplicate_volunteer_relays(
    relay_hubs: &HashMap<PeerId, Multiaddr>,
    explicit_relay_hubs: &HashSet<PeerId>,
    connected_endpoints: &HashMap<PeerId, Multiaddr>,
    peer_book: &HashMap<PeerId, PeerBookEntry>,
    confirmed_relay_reservations: &HashMap<PeerId, tokio::time::Instant>,
    allow_loopback: bool,
    is_connected: impl Fn(&PeerId) -> bool,
) -> Vec<PeerId> {
    if allow_loopback {
        return Vec::new();
    }
    let mut seen_groups: HashSet<String> = HashSet::new();
    for (hub_pid, base_addr) in relay_hubs {
        if explicit_relay_hubs.contains(hub_pid) && is_connected(hub_pid) {
            let book_addrs = peer_book
                .get(hub_pid)
                .map(|e| e.addrs.as_slice())
                .unwrap_or(&[]);
            seen_groups.extend(collect_peer_relay_net_groups(
                Some(base_addr),
                connected_endpoints.get(hub_pid),
                book_addrs.iter(),
            ));
        }
    }
    let mut volunteers: Vec<PeerId> = relay_hubs
        .keys()
        .copied()
        .filter(|pid| !explicit_relay_hubs.contains(pid))
        .collect();
    volunteers.sort_by(|a, b| {
        is_connected(b)
            .cmp(&is_connected(a))
            .then_with(|| {
                confirmed_relay_reservations
                    .contains_key(b)
                    .cmp(&confirmed_relay_reservations.contains_key(a))
            })
            .then_with(|| a.cmp(b))
    });
    let mut evict = Vec::new();
    for pid in volunteers {
        let book_addrs = peer_book
            .get(&pid)
            .map(|e| e.addrs.as_slice())
            .unwrap_or(&[]);
        let pid_groups = collect_peer_relay_net_groups(
            relay_hubs.get(&pid),
            connected_endpoints.get(&pid),
            book_addrs.iter(),
        );
        if !pid_groups.is_empty() && !pid_groups.is_disjoint(&seen_groups) {
            evict.push(pid);
        } else {
            seen_groups.extend(pid_groups);
        }
    }
    evict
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

fn host_has_global_ipv6_route() -> bool {
    let Ok(sock) = std::net::UdpSocket::bind("[::]:0") else {
        return false;
    };
    if sock.connect("[2001:4860:4860::8888]:80").is_err() {
        return false;
    }
    match sock.local_addr() {
        Ok(std::net::SocketAddr::V6(v6)) => {
            let ip = *v6.ip();
            !ip.is_loopback()
                && !ip.is_unspecified()
                && !ip.is_multicast()
                && !is_outbound_only_tunnel_ipv6(ip)
                && (ip.segments()[0] & 0xe000) == 0x2000
        }
        _ => false,
    }
}

fn select_preferred_socket_addr(addrs: &[std::net::SocketAddr]) -> Option<std::net::SocketAddr> {
    let has_v4 = addrs.iter().any(|sa| matches!(sa, std::net::SocketAddr::V4(_)));
    let has_v6 = addrs.iter().any(|sa| matches!(sa, std::net::SocketAddr::V6(_)));
    let prefer_v6 = !has_v4 || !has_v6 || host_has_global_ipv6_route();
    let rank = |sa: &std::net::SocketAddr| -> u8 {
        match sa {
            std::net::SocketAddr::V6(v6) => {
                let ip = *v6.ip();
                let seg0 = ip.segments()[0];
                let base = if !ip.is_loopback()
                    && !ip.is_unspecified()
                    && !ip.is_multicast()
                    && !is_outbound_only_tunnel_ipv6(ip)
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
                };
                if prefer_v6 { base } else { base + 5 }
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

fn strip_trailing_peer_id(ma: &Multiaddr) -> Multiaddr {
    let mut clean = ma.clone();
    if matches!(clean.iter().last(), Some(Protocol::P2p(_))) {
        clean.pop();
    }
    clean
}

fn normalize_peer_book_addr(ma: Multiaddr, target_peer: PeerId) -> Option<Multiaddr> {
    let mut clean = ma;
    if let Some(Protocol::P2p(pid)) = clean.iter().last() {
        if pid != target_peer {
            return None;
        }
        clean.pop();
    }
    if clean.is_empty() {
        None
    } else {
        Some(clean)
    }
}

fn prioritize_and_cap_addrs(
    addrs: impl IntoIterator<Item = Multiaddr>,
    allow_loopback: bool,
    cap: usize,
) -> Vec<Multiaddr> {
    if cap == 0 {
        return Vec::new();
    }
    let mut tiered: [Vec<Multiaddr>; 6] = std::array::from_fn(|_| Vec::new());
    let mut seen_base: HashSet<Multiaddr> = HashSet::new();
    for ma in addrs {
        if !is_routable_multiaddr(&ma, allow_loopback) {
            continue;
        }
        let dedup_key = strip_trailing_peer_id(&ma);
        if dedup_key.is_empty() {
            continue;
        }
        if seen_base.insert(dedup_key) {
            let tier = addr_priority_tier(&ma) as usize;
            tiered[tier].push(ma);
        }
    }
    for bucket in &mut tiered {
        bucket.sort_by_key(|a| !is_quic_multiaddr(a));
    }
    let [t0, t1, t2, t3, t4, t5] = tiered;
    let directs: Vec<Multiaddr> = t0.into_iter().chain(t1).chain(t2).collect();
    let circuits: Vec<Multiaddr> = t3.into_iter().chain(t4).chain(t5).collect();
    if circuits.is_empty() {
        return directs.into_iter().take(cap).collect();
    }
    if directs.is_empty() {
        return circuits.into_iter().take(cap).collect();
    }
    let reserved_circuits = circuits.len().min(if cap >= 6 {
        2
    } else if cap >= 2 {
        1
    } else {
        0
    });
    let direct_budget = cap.saturating_sub(reserved_circuits);
    let mut out: Vec<Multiaddr> = directs.iter().take(direct_budget).cloned().collect();
    let circuit_take = (cap - out.len()).min(circuits.len());
    out.extend(circuits.into_iter().take(circuit_take));
    if out.len() < cap && directs.len() > direct_budget {
        let rem = cap - out.len();
        out.extend(directs.into_iter().skip(direct_budget).take(rem));
    }
    out
}

/// Build an ordered dial candidate list for `peer_id`:
/// 0: Direct Global IPv6 (excluding outbound-only tunnel pools), 1: Direct Same-Subnet LAN IPv4 (or loopback),
/// 2: Direct Public IPv4, 3: Global IPv6 `/p2p-circuit`, 4: Public IPv4 `/p2p-circuit`,
/// 5: Other direct/circuit (off-subnet private/CGNAT/tunnel IPv4/IPv6, ULA, private circuit).
///
/// Interleaves the top `/p2p-circuit` candidate at slot 3 alongside the top 2 direct candidates
/// (`concurrency_factor = 3`) so reachable direct QUIC/TCP wins in 1-2 RTTs while blackholed
/// direct ports fall back to relay immediately without waiting 10-20s for direct dial timeouts.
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
        } else {
            4
        };
        buckets[bucket].push(norm);
    }

    for (idx, bucket) in buckets.iter_mut().enumerate() {
        if idx == 4 {
            bucket.sort_by_key(|a| {
                let has_d4 = a.iter().any(|p| matches!(p, Protocol::Dns(_) | Protocol::Dns4(_)));
                let tier = if is_public_ipv4_multiaddr(a) || has_d4 {
                    0u8
                } else if is_loopback_multiaddr(a)
                    || matches!(
                        multiaddr_ip(a),
                        Some(IpAddr::V4(ip)) if local_lan_v4.iter().any(|&loc| is_same_ipv4_subnet(ip, loc))
                    )
                {
                    1u8
                } else {
                    2u8
                };
                (tier, !is_quic_multiaddr(a))
            });
        } else {
            bucket.sort_by_key(|a| !is_quic_multiaddr(a));
        }
    }
    let [b0, b1, b2, b3, b4, b5] = buckets;
    let good_direct: Vec<Multiaddr> = b0.into_iter().chain(b1).chain(b2).collect();
    let good_circuit: Vec<Multiaddr> = b3.into_iter().chain(b4).collect();

    let mut out = Vec::with_capacity(good_direct.len() + good_circuit.len() + b5.len());
    let mut direct_it = good_direct.into_iter();
    let mut circuit_it = good_circuit.into_iter();
    for _ in 0..2 {
        if let Some(d) = direct_it.next() {
            out.push(d);
        }
    }
    if let Some(c) = circuit_it.next() {
        out.push(c);
    }
    out.extend(direct_it);
    out.extend(circuit_it);
    out.extend(b5);
    out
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
        .override_dial_concurrency_factor(NonZeroU8::new(3).unwrap())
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
        .is_some_and(|t| now.saturating_duration_since(*t) < Duration::from_secs(10))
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
    map.retain(|_, (_, _, _, ts)| now.saturating_duration_since(*ts) <= RECENT_TRANSFER_WINDOW);
    let key = format!("{direction}:{target_id}");
    if let Some((dir, prev_chunks, prev_bytes, ts)) = map.get_mut(&key) {
        if dir == direction && now.saturating_duration_since(*ts) <= RECENT_TRANSFER_WINDOW {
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
        (0, 12)
    } else if !is_ac_power(pow) {
        (0, 24)
    } else if relay_active {
        (0, 128)
    } else {
        (0, 64)
    }
}

fn compute_downstream_fanout_cap(
    net: &NetworkSnapshot,
    pow: &PowerSnapshot,
    relay_server_mode: RelayServerMode,
    relay_active: bool,
    app_foreground: bool,
) -> usize {
    if relay_server_mode == RelayServerMode::Always || relay_active {
        32
    } else if net.metered || net.saver || pow.saver || (!is_ac_power(pow) && !app_foreground) {
        0
    } else if !is_ac_power(pow) {
        4
    } else {
        16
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
    } else if connected_empty && online && has_relays {
        Duration::from_secs(relay_retry_secs.clamp(2, 5))
    } else if has_fast_dht_retry {
        Duration::from_secs(2)
    } else {
        Duration::from_secs(15)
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
    let now_ms = now_unix_ms();
    let mut entries: Vec<(&PeerId, &PeerBookEntry)> = book
        .iter()
        .filter(|(_, e)| e.fail_count < 4)
        .collect();
    entries.sort_by(|a, b| {
        b.1.current_score(now_ms)
            .partial_cmp(&a.1.current_score(now_ms))
            .unwrap_or(std::cmp::Ordering::Equal)
            .then_with(|| b.1.last_seen.cmp(&a.1.last_seen))
    });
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
            if addrs.is_empty() && e.score == 0.0 {
                None
            } else {
                Some(PersistedPeerEntry {
                    peer_id: pid.to_string(),
                    addrs,
                    is_relay: e.is_relay,
                    score: e.current_score(now_ms),
                    score_updated_unix_ms: now_ms,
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
    let cleaned_input = addrs
        .into_iter()
        .filter_map(|ma| normalize_peer_book_addr(ma, peer_id));
    let filtered = prioritize_and_cap_addrs(cleaned_input, allow_loopback, MAX_BOOK_ADDRS_PER_PEER);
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
        score: 0.0,
        score_updated_unix_ms: 0,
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

// --- Wire Protocol (`/subverse/stream/2.0.0`) ---

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub struct WirePeerAddr {
    pub peer_id: String,
    pub addrs: Vec<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct GetHeadEntry {
    pub stream_id: String,
    pub known_tree_size: u64,
    pub subscribe: bool,
    pub share: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HeadEntry {
    pub stream_id: String,
    pub up_to_date: bool,
    pub head: Option<StreamHead>,
    pub have_chunks: Vec<u64>,
    pub consistency_proof: Option<Vec<Hash>>,
    pub subscribed: bool,
    pub peers: Vec<WirePeerAddr>,
    #[serde(default)]
    pub is_source: bool,
    #[serde(default)]
    pub preimages: Vec<([u8; 32], String)>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum StreamWireRequest {
    GetHeads {
        entries: Vec<GetHeadEntry>,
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
        #[serde(default)]
        from_tree_size: u64,
        consistency_proof: Option<Vec<Hash>>,
        peers_sample: Vec<WirePeerAddr>,
        #[serde(default)]
        is_source: bool,
        #[serde(default)]
        preimages: Vec<([u8; 32], String)>,
    },
    Unsubscribe {
        stream_ids: Vec<String>,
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
    Heads {
        entries: Vec<HeadEntry>,
    },
    Chunks {
        stream_id: String,
        chunks: Vec<VerifiedChunk>,
        historical_heads: Vec<StreamHead>,
        #[serde(default)]
        preimages: Vec<([u8; 32], String)>,
    },
    Busy {
        stream_id: String,
        peers: Vec<WirePeerAddr>,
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

#[cfg(test)]
#[derive(Clone, Debug, Default)]
pub struct TestStreamSnapshot {
    pub live_subscribers: Vec<PeerId>,
    pub offline_subscribers: Vec<PeerId>,
    pub subscribed_upstreams: Vec<(PeerId, f64, u32)>,
    pub known_swarm_peers: Vec<PeerId>,
    pub recent_bytes: f64,
}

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
    PushHeadToPeer {
        target_peer: PeerId,
        stream_id: String,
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
    #[cfg(test)]
    SetTestMeshLimits {
        fanout_cap: Option<usize>,
        max_peers: Option<usize>,
        unused_grace: Option<Duration>,
        trigger_explorer_churn: bool,
        age_live_subscribers_by: Option<Duration>,
        age_offline_subscribers_by: Option<Duration>,
        reply: oneshot::Sender<()>,
    },
    #[cfg(test)]
    DebugInspectStream {
        stream_id: String,
        reply: oneshot::Sender<TestStreamSnapshot>,
    },
    Stop(oneshot::Sender<()>),
}

#[derive(Default)]
struct TrackedBlob {
    wanted_chunks: Vec<u64>,
    inflight_chunks: HashMap<OutboundRequestId, (PeerId, Vec<u64>)>,
    inflight_indices: HashSet<u64>,
    queried_empty_peers: HashSet<PeerId>,
    waiters: Vec<tokio::sync::watch::Sender<u64>>,
    version: u64,
    last_dht_query: Option<tokio::time::Instant>,
    recent_bytes: f64,
    recent_bytes_updated_at: Option<tokio::time::Instant>,
}

impl TrackedBlob {
    fn add_recent_bytes(&mut self, bytes: usize, now: tokio::time::Instant) {
        if let Some(prev) = self.recent_bytes_updated_at {
            let dt = now.saturating_duration_since(prev).as_secs_f64();
            if dt > 0.0 {
                self.recent_bytes *=
                    (-dt * (std::f64::consts::LN_2 / STREAM_RECENT_BYTES_HALF_LIFE_SECS)).exp();
                if self.recent_bytes < 1.0 {
                    self.recent_bytes = 0.0;
                }
            }
        }
        self.recent_bytes_updated_at = Some(now);
        self.recent_bytes += bytes as f64;
    }
}

fn dispatch_blob_batches(
    swarm: &mut Swarm<SubverseBehaviour>,
    store_actor: &Arc<Mutex<GraphStore>>,
    merkle_root: Hash,
    tb: &mut TrackedBlob,
    peer_book: &HashMap<PeerId, PeerBookEntry>,
) {
    if tb.wanted_chunks.is_empty() {
        return;
    }
    let missing_set: HashSet<u64> = {
        let g = db::lock_shared_store(store_actor);
        g.missing_blob_chunks(&merkle_root)
            .ok()
            .map(|v| v.into_iter().collect())
            .unwrap_or_default()
    };
    tb.wanted_chunks.retain(|idx| missing_set.contains(idx));
    if tb.wanted_chunks.is_empty() {
        tb.version = tb.version.wrapping_add(1);
        tb.waiters.retain(|tx| tx.send(tb.version).is_ok());
        return;
    }

    let now_ms = now_unix_ms();
    let mut connected: Vec<(PeerId, f64)> = swarm
        .connected_peers()
        .copied()
        .filter(|pid| !tb.queried_empty_peers.contains(pid))
        .filter_map(|pid| {
            let sc = peer_book
                .get(&pid)
                .map(|e| e.current_score(now_ms))
                .unwrap_or(0.0);
            if sc <= NEG_SCORE_DISCONNECT_THRESHOLD {
                None
            } else {
                Some((pid, sc))
            }
        })
        .collect();
    if connected.is_empty() {
        return;
    }
    connected.sort_by(|a, b| b.1.partial_cmp(&a.1).unwrap_or(std::cmp::Ordering::Equal));

    let available: Vec<u64> = tb
        .wanted_chunks
        .iter()
        .copied()
        .filter(|idx| !tb.inflight_indices.contains(idx))
        .collect();
    if available.is_empty() {
        return;
    }

    let mut rng = rand::thread_rng();
    let mut cursor = 0usize;
    for (pid, sc) in connected {
        if cursor >= available.len() {
            break;
        }
        if sc < 0.0 && !peer_probation_allow(sc, &mut rng) {
            continue;
        }
        let take_n = if sc < 0.0 { 1 } else { 8 };
        let end = (cursor + take_n).min(available.len());
        let batch_vec = available[cursor..end].to_vec();
        cursor = end;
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
        tb.inflight_chunks.insert(req_id, (pid, batch_vec));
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

#[derive(Clone, Debug)]
struct QueuedHeadQuery {
    known_tree_size: u64,
    subscribe: bool,
    share: bool,
}

struct PeerHeadQueue {
    identify_done: bool,
    connected_at: tokio::time::Instant,
    pending_order: VecDeque<String>,
    pending_map: HashMap<String, QueuedHeadQuery>,
}

impl PeerHeadQueue {
    fn new(now: tokio::time::Instant, identify_done: bool) -> Self {
        Self {
            identify_done,
            connected_at: now,
            pending_order: VecDeque::new(),
            pending_map: HashMap::new(),
        }
    }
}

#[derive(Clone, Debug)]
struct PreSubEntry {
    stream_id: String,
    known_tree_size: u64,
    shares_stream: bool,
}

#[derive(Clone, Debug)]
struct SubscriberEntry {
    #[allow(dead_code)]
    subscribed_at: tokio::time::Instant,
    disconnected_at: Option<tokio::time::Instant>,
    known_tree_size: u64,
    shares_stream: bool,
}

#[derive(Clone, Debug)]
struct UpstreamMetrics {
    ema_lag_ms: f64,
    samples: u32,
    last_pushed_tree_size: u64,
    subscribed_at: tokio::time::Instant,
    is_source: bool,
}

#[derive(Clone, Debug)]
struct InflightChunkReq {
    peer: PeerId,
    indices: Vec<u64>,
    sent_at: tokio::time::Instant,
    hedged: bool,
    est_bytes: u64,
}

#[derive(Clone, Copy, Debug)]
struct ChunkRetryState {
    failures: u8,
    next_retry_at: tokio::time::Instant,
}

fn chunk_retry_backoff_delay(failures: u8) -> Duration {
    Duration::from_secs((2u64 << failures.saturating_sub(1).min(8)).min(300))
}

fn head_fail_backoff_delay(failures: u8) -> Option<Duration> {
    match failures {
        0 | 1 => Some(Duration::from_secs(2)),
        2 => Some(Duration::from_secs(8)),
        3 => Some(Duration::from_secs(30)),
        _ => None,
    }
}

#[derive(Default)]
struct TrackedStream {
    root_id: Option<[u8; 32]>,
    shared: bool,
    provide_dht: bool,
    providing_started: bool,
    want_sync: bool,
    is_local_writer: bool,
    subscribers: HashMap<PeerId, SubscriberEntry>,
    subscribed_upstreams: HashMap<PeerId, UpstreamMetrics>,
    rejected_subscribe_peers: HashMap<PeerId, tokio::time::Instant>,
    known_swarm_peers: VecDeque<PeerId>,
    first_head_arrival: Option<(u64, PeerId, tokio::time::Instant)>,
    last_explorer_probe: Option<tokio::time::Instant>,
    last_upstream_topup: Option<tokio::time::Instant>,
    last_straggler_swap: Option<tokio::time::Instant>,
    synced_peers: HashSet<PeerId>,
    head_fail_backoff: HashMap<PeerId, (u8, tokio::time::Instant)>,
    has_local_head: bool,
    has_missing_chunks: bool,
    last_dht_query: Option<tokio::time::Instant>,
    dht_backoff_step: u8,
    watch_started_at: Option<tokio::time::Instant>,
    peer_chunks: HashMap<PeerId, HashSet<u64>>,
    inflight_chunks: HashMap<OutboundRequestId, InflightChunkReq>,
    inflight_indices: HashMap<u64, usize>,
    chunk_retry_backoff: HashMap<u64, ChunkRetryState>,
    recent_bytes: f64,
    recent_bytes_updated_at: Option<tokio::time::Instant>,
}

impl TrackedStream {
    fn reset_recovery_backoff(&mut self) {
        self.dht_backoff_step = 0;
        self.last_dht_query = None;
        self.last_upstream_topup = None;
        self.head_fail_backoff.clear();
        self.rejected_subscribe_peers.clear();
    }

    fn decayed_recent_bytes(&mut self, now: tokio::time::Instant) -> f64 {
        if let Some(prev) = self.recent_bytes_updated_at {
            let dt = now.saturating_duration_since(prev).as_secs_f64();
            if dt > 0.0 {
                self.recent_bytes *=
                    (-dt * (std::f64::consts::LN_2 / STREAM_RECENT_BYTES_HALF_LIFE_SECS)).exp();
                if self.recent_bytes < 1.0 {
                    self.recent_bytes = 0.0;
                }
            }
        }
        self.recent_bytes_updated_at = Some(now);
        self.recent_bytes
    }

    fn add_recent_bytes(&mut self, bytes: usize, now: tokio::time::Instant) {
        let cur = self.decayed_recent_bytes(now);
        self.recent_bytes = cur + (bytes as f64);
    }

    fn inflight_est_bytes(&self) -> f64 {
        self.inflight_chunks
            .values()
            .map(|r| r.est_bytes as f64)
            .sum()
    }

    fn scheduling_weight(&mut self, now: tokio::time::Instant) -> f64 {
        self.decayed_recent_bytes(now) + self.inflight_est_bytes()
    }

    fn record_swarm_peer(&mut self, local_peer_id: PeerId, pid: PeerId) {
        if pid == local_peer_id {
            return;
        }
        self.known_swarm_peers.retain(|&p| p != pid);
        if self.known_swarm_peers.len() >= MAX_PEX_PEERS_PER_STREAM {
            self.known_swarm_peers.pop_front();
        }
        self.known_swarm_peers.push_back(pid);
    }

    fn release_inflight_chunk_req(&mut self, req_id: &OutboundRequestId) -> Option<InflightChunkReq> {
        let req = self.inflight_chunks.remove(req_id)?;
        for &idx in &req.indices {
            if let Some(cnt) = self.inflight_indices.get_mut(&idx) {
                *cnt = cnt.saturating_sub(1);
                if *cnt == 0 {
                    self.inflight_indices.remove(&idx);
                }
            }
        }
        Some(req)
    }

    fn retain_active_subscribers(&mut self, now: tokio::time::Instant) {
        self.subscribers.retain(|_, sub| {
            sub.disconnected_at
                .is_none_or(|disc_ts| now.saturating_duration_since(disc_ts) <= OFFLINE_SUBSCRIBER_TTL)
        });
    }
}

fn store_has_write_key(store: &GraphStore, stream_id: &str) -> bool {
    store
        .get_keyring(stream_id)
        .ok()
        .flatten()
        .is_some_and(|kr| {
            kr.signing_secret.is_some() || (kr.auth_script.is_some() && kr.signer_prog.is_some())
        })
}

fn any_inflight_or_queued_head_for_stream(
    stream_id: &str,
    peer_head_queues: &HashMap<PeerId, PeerHeadQueue>,
    inflight_head_batches: &HashMap<OutboundRequestId, (PeerId, Vec<GetHeadEntry>)>,
) -> bool {
    peer_head_queues
        .values()
        .any(|q| q.pending_map.contains_key(stream_id))
        || inflight_head_batches
            .values()
            .any(|(_, entries)| entries.iter().any(|e| e.stream_id == stream_id))
}

fn propagate_root_swarm_peer(
    tracked: &mut HashMap<String, TrackedStream>,
    local_peer_id: PeerId,
    root_id: Option<[u8; 32]>,
    provider: PeerId,
) {
    let Some(rid) = root_id else {
        return;
    };
    if provider == local_peer_id {
        return;
    }
    for other_st in tracked.values_mut() {
        if other_st.want_sync && other_st.root_id == Some(rid) {
            other_st.record_swarm_peer(local_peer_id, provider);
            if other_st.subscribed_upstreams.is_empty() {
                other_st.last_upstream_topup = None;
            }
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn schedule_stream_dht_and_peers(
    stream_id: &str,
    st: &mut TrackedStream,
    connected: &[PeerId],
    unsynced: &[PeerId],
    peer_head_queues: &HashMap<PeerId, PeerHeadQueue>,
    inflight_head_batches: &HashMap<OutboundRequestId, (PeerId, Vec<GetHeadEntry>)>,
    active_dht_streams: &HashSet<String>,
    dht_slots_used: &mut usize,
    local_tree_size: u64,
    now: tokio::time::Instant,
    low_power_idle: bool,
    queries_to_send: &mut Vec<(PeerId, String, u64, bool, bool)>,
    dht_queries: &mut Vec<(String, [u8; 32])>,
    next_dht_wait: &mut Option<Duration>,
) {
    let skip_dht = low_power_idle && st.last_dht_query.is_some();
    let any_inflight = any_inflight_or_queued_head_for_stream(
        stream_id,
        peer_head_queues,
        inflight_head_batches,
    );
    let waiting_direct = st.last_dht_query.is_none()
        && (!unsynced.is_empty() || any_inflight)
        && st
            .watch_started_at
            .is_some_and(|t| now.saturating_duration_since(t) < Duration::from_millis(500));
    if waiting_direct {
        let rem = Duration::from_millis(500)
            .saturating_sub(now.saturating_duration_since(st.watch_started_at.unwrap()));
        *next_dht_wait = Some(next_dht_wait.map_or(rem, |cur| cur.min(rem)));
    } else if !skip_dht {
        if active_dht_streams.contains(stream_id) {
            return;
        }
        match st.last_dht_query {
            None => {
                if *dht_slots_used >= MAX_CONCURRENT_STREAM_DHT_QUERIES {
                    let retry = Duration::from_millis(250);
                    *next_dht_wait = Some(next_dht_wait.map_or(retry, |cur| cur.min(retry)));
                    return;
                }
                *dht_slots_used += 1;
                st.last_dht_query = Some(now);
                st.dht_backoff_step = 0;
                dht_queries.push((stream_id.to_string(), derive_dht_key(stream_id)));
                let wait = dht_backoff_delay(0);
                *next_dht_wait = Some(next_dht_wait.map_or(wait, |cur| cur.min(wait)));
            }
            Some(last_t) => {
                let interval = dht_backoff_delay(st.dht_backoff_step);
                let elapsed = now.saturating_duration_since(last_t);
                if elapsed >= interval {
                    if *dht_slots_used >= MAX_CONCURRENT_STREAM_DHT_QUERIES {
                        let retry = Duration::from_millis(250);
                        *next_dht_wait = Some(next_dht_wait.map_or(retry, |cur| cur.min(retry)));
                        return;
                    }
                    *dht_slots_used += 1;
                    st.last_dht_query = Some(now);
                    st.dht_backoff_step =
                        (st.dht_backoff_step + 1).min((DHT_BACKOFF_SCHEDULE.len() - 1) as u8);
                    st.synced_peers.clear();
                    let want_sub = st.subscribed_upstreams.len() < TARGET_PUSH_UPSTREAMS;
                    for &pid in connected {
                        if !unsynced.contains(&pid) {
                            let already_up = st.subscribed_upstreams.contains_key(&pid);
                            queries_to_send.push((
                                pid,
                                stream_id.to_string(),
                                local_tree_size,
                                want_sub || already_up,
                                st.shared,
                            ));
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

fn sample_pex_peers(
    st: &TrackedStream,
    exclude_peer: Option<PeerId>,
    local_peer_id: PeerId,
    peer_book: &HashMap<PeerId, PeerBookEntry>,
    kad_addrs: &HashMap<PeerId, Vec<Multiaddr>>,
    allow_loopback: bool,
) -> Vec<WirePeerAddr> {
    let mut seen = HashSet::new();
    let mut cands = Vec::new();
    for &pid in st.subscribed_upstreams.keys() {
        if pid != local_peer_id && Some(pid) != exclude_peer && seen.insert(pid) {
            cands.push(pid);
        }
    }
    for (&pid, sub) in &st.subscribers {
        if sub.shares_stream
            && sub.disconnected_at.is_none()
            && pid != local_peer_id
            && Some(pid) != exclude_peer
            && seen.insert(pid)
        {
            cands.push(pid);
        }
    }
    for &pid in &st.known_swarm_peers {
        if pid != local_peer_id && Some(pid) != exclude_peer && seen.insert(pid) {
            cands.push(pid);
        }
    }
    if cands.is_empty() {
        return Vec::new();
    }
    let mut rng = rand::thread_rng();
    cands.shuffle(&mut rng);
    cands.truncate(PEX_WIRE_SAMPLE_SIZE);
    cands
        .into_iter()
        .map(|pid| {
            let mut raw_addrs: Vec<Multiaddr> = Vec::new();
            if let Some(entry) = peer_book.get(&pid) {
                raw_addrs.extend(entry.addrs.iter().cloned());
            }
            if let Some(ka) = kad_addrs.get(&pid) {
                raw_addrs.extend(ka.iter().cloned());
            }
            let capped = prioritize_and_cap_addrs(raw_addrs, allow_loopback, 4);
            let addrs = capped
                .into_iter()
                .map(|mut a| {
                    if matches!(a.iter().last(), Some(Protocol::P2p(_))) {
                        a.pop();
                    }
                    a.to_string()
                })
                .filter(|s| !s.is_empty())
                .collect();
            WirePeerAddr {
                peer_id: pid.to_string(),
                addrs,
            }
        })
        .collect()
}

fn ingest_pex_peers(
    swarm: &mut Swarm<SubverseBehaviour>,
    st: &mut TrackedStream,
    pex_peers: &[WirePeerAddr],
    local_peer_id: PeerId,
    peer_book: &mut HashMap<PeerId, PeerBookEntry>,
    peer_book_dirty: &mut bool,
    kad_addrs: &mut HashMap<PeerId, Vec<Multiaddr>>,
    allow_loopback: bool,
    now: tokio::time::Instant,
) {
    for wp in pex_peers.iter().take(MAX_PEX_PEERS_PER_STREAM) {
        let Ok(pid) = wp.peer_id.parse::<PeerId>() else {
            continue;
        };
        if pid == local_peer_id {
            continue;
        }
        let parsed: Vec<Multiaddr> = wp
            .addrs
            .iter()
            .take(4)
            .filter_map(|s| s.parse::<Multiaddr>().ok())
            .filter(|a| is_routable_multiaddr(a, allow_loopback))
            .collect();
        for a in &parsed {
            add_kad_peer_addr_bounded(swarm, kad_addrs, pid, a.clone(), allow_loopback);
        }
        if !parsed.is_empty() {
            let changed = upsert_peer_book(
                peer_book,
                pid,
                parsed,
                None,
                now,
                false,
                allow_loopback,
            );
            *peer_book_dirty |= changed;
        }
        st.record_swarm_peer(local_peer_id, pid);
    }
}

fn record_pre_subscription(
    pre_subscriptions: &mut HashMap<PeerId, VecDeque<PreSubEntry>>,
    peer: PeerId,
    stream_id: &str,
    known_tree_size: u64,
    shares_stream: bool,
) {
    let q = pre_subscriptions.entry(peer).or_default();
    if let Some(existing) = q.iter_mut().find(|e| e.stream_id == stream_id) {
        existing.known_tree_size = known_tree_size;
        existing.shares_stream = shares_stream;
        return;
    }
    if q.len() >= MAX_PRE_SUBS_PER_PEER {
        q.pop_front();
    }
    q.push_back(PreSubEntry {
        stream_id: stream_id.to_string(),
        known_tree_size,
        shares_stream,
    });
}

fn promote_pre_subscriptions(
    swarm: &Swarm<SubverseBehaviour>,
    pre_subscriptions: &mut HashMap<PeerId, VecDeque<PreSubEntry>>,
    stream_id: &str,
    st: &mut TrackedStream,
    eff_f_cap: usize,
    now: tokio::time::Instant,
) {
    if eff_f_cap == 0 {
        return;
    }
    let mut live_count = st
        .subscribers
        .values()
        .filter(|s| s.disconnected_at.is_none())
        .count();
    let mut empty_peers = Vec::new();
    for (&pid, q) in pre_subscriptions.iter_mut() {
        if let Some(pos) = q.iter().position(|e| e.stream_id == stream_id) {
            let entry = q.remove(pos).unwrap();
            if swarm.is_connected(&pid)
                && (st.subscribers.contains_key(&pid) || live_count < eff_f_cap)
            {
                if !st.subscribers.contains_key(&pid) {
                    live_count += 1;
                }
                st.subscribers.insert(
                    pid,
                    SubscriberEntry {
                        subscribed_at: now,
                        disconnected_at: None,
                        known_tree_size: entry.known_tree_size,
                        shares_stream: entry.shares_stream,
                    },
                );
            }
        }
        if q.is_empty() {
            empty_peers.push(pid);
        }
    }
    for pid in empty_peers {
        pre_subscriptions.remove(&pid);
    }
}

fn prune_excess_upstreams(
    swarm: &mut Swarm<SubverseBehaviour>,
    stream_id: &str,
    st: &mut TrackedStream,
    peer_rtt_ms: &HashMap<PeerId, u32>,
    peer_book: &HashMap<PeerId, PeerBookEntry>,
    now: tokio::time::Instant,
    force_if_unmeasured: bool,
) {
    if st.subscribed_upstreams.len() <= TARGET_PUSH_UPSTREAMS {
        return;
    }
    if let Some((first_ts, _, first_at)) = st.first_head_arrival {
        if now.saturating_duration_since(first_at) >= HEDGE_MIN_DELAY {
            for u in st.subscribed_upstreams.values_mut() {
                if u.subscribed_at <= first_at && u.last_pushed_tree_size < first_ts {
                    u.ema_lag_ms = if u.samples == 0 {
                        1000.0
                    } else {
                        0.7 * u.ema_lag_ms + 0.3 * 1000.0
                    };
                    u.samples = u.samples.saturating_add(1);
                    u.last_pushed_tree_size = first_ts;
                }
            }
        }
    }
    let any_measured = st.subscribed_upstreams.values().any(|u| u.samples > 0);
    let has_source_and_nonsource = st
        .subscribed_upstreams
        .values()
        .any(|u| u.is_source && !(u.samples > 0 && u.ema_lag_ms >= 800.0))
        && st.subscribed_upstreams.values().any(|u| !u.is_source);
    let newest_age = st
        .subscribed_upstreams
        .values()
        .map(|u| now.saturating_duration_since(u.subscribed_at))
        .min()
        .unwrap_or(Duration::ZERO);
    if !any_measured
        && !force_if_unmeasured
        && !has_source_and_nonsource
        && newest_age < Duration::from_secs(15)
    {
        return;
    }
    let now_ms = now_unix_ms();
    while st.subscribed_upstreams.len() > TARGET_PUSH_UPSTREAMS {
        let worst_pid = st
            .subscribed_upstreams
            .iter()
            .max_by(|(pa, ua), (pb, ub)| {
                let healthy_source_a =
                    ua.is_source && !(ua.samples > 0 && ua.ema_lag_ms >= 800.0);
                let healthy_source_b =
                    ub.is_source && !(ub.samples > 0 && ub.ema_lag_ms >= 800.0);
                (!healthy_source_a)
                    .cmp(&(!healthy_source_b))
                    .then_with(|| {
                        let lag_a = if ua.samples > 0 {
                            ua.ema_lag_ms
                        } else {
                            peer_rtt_ms.get(pa).copied().unwrap_or(250) as f64
                        };
                        let lag_b = if ub.samples > 0 {
                            ub.ema_lag_ms
                        } else {
                            peer_rtt_ms.get(pb).copied().unwrap_or(250) as f64
                        };
                        lag_a
                            .partial_cmp(&lag_b)
                            .unwrap_or(std::cmp::Ordering::Equal)
                    })
                    .then_with(|| {
                        let sa = peer_book
                            .get(pa)
                            .map(|e| e.current_score(now_ms))
                            .unwrap_or(0.0);
                        let sb = peer_book
                            .get(pb)
                            .map(|e| e.current_score(now_ms))
                            .unwrap_or(0.0);
                        sb.partial_cmp(&sa).unwrap_or(std::cmp::Ordering::Equal)
                    })
            })
            .map(|(p, _)| *p);
        let Some(drop_pid) = worst_pid else {
            break;
        };
        st.subscribed_upstreams.remove(&drop_pid);
        if swarm.is_connected(&drop_pid) {
            swarm.behaviour_mut().stream_rr.send_request(
                &drop_pid,
                StreamWireRequest::Unsubscribe {
                    stream_ids: vec![stream_id.to_string()],
                },
            );
        }
    }
}

fn dial_peer_with_relays(
    swarm: &mut Swarm<SubverseBehaviour>,
    target_pid: PeerId,
    relay_hubs: &HashMap<PeerId, Multiaddr>,
    kad_addrs: &mut HashMap<PeerId, Vec<Multiaddr>>,
    peer_book: &HashMap<PeerId, PeerBookEntry>,
    known_listen_addrs: &[Multiaddr],
    allow_loopback: bool,
) {
    let mut candidate_addrs: Vec<Multiaddr> = Vec::new();
    if let Some(entry) = peer_book.get(&target_pid) {
        candidate_addrs.extend(entry.addrs.iter().cloned());
    }
    if let Some(kaddrs) = kad_addrs.get(&target_pid) {
        candidate_addrs.extend(kaddrs.iter().cloned());
    }
    for (&hub_pid, hub_base) in relay_hubs {
        if hub_pid == target_pid || !swarm.is_connected(&hub_pid) {
            continue;
        }
        let mut circuit = hub_base.clone();
        if !matches!(circuit.iter().last(), Some(Protocol::P2p(_))) {
            circuit.push(Protocol::P2p(hub_pid));
        }
        circuit.push(Protocol::P2pCircuit);
        circuit.push(Protocol::P2p(target_pid));
        add_kad_peer_addr_bounded(
            swarm,
            kad_addrs,
            target_pid,
            circuit.clone(),
            allow_loopback,
        );
        candidate_addrs.push(circuit);
    }
    let dial_addrs = build_dial_addrs_for_peer(
        target_pid,
        &candidate_addrs,
        None,
        known_listen_addrs,
        allow_loopback,
    );
    if !dial_addrs.is_empty() {
        let _ = dial_peer_ipv6_first(swarm, target_pid, dial_addrs, false);
    } else {
        let _ = swarm.dial(target_pid);
    }
}

#[allow(clippy::too_many_arguments)]
fn dispatch_or_queue_head_push(
    swarm: &mut Swarm<SubverseBehaviour>,
    store_actor: &Arc<Mutex<GraphStore>>,
    st: &mut TrackedStream,
    stream_id: &str,
    head: &StreamHead,
    exclude_peer: Option<PeerId>,
    allow_unsubscribed_fallback: bool,
    local_peer_id: PeerId,
    relay_hubs: &HashMap<PeerId, Multiaddr>,
    kad_addrs: &mut HashMap<PeerId, Vec<Multiaddr>>,
    peer_book: &HashMap<PeerId, PeerBookEntry>,
    known_listen_addrs: &[Multiaddr],
    allow_loopback: bool,
    pending_head_pushes: &mut HashMap<PeerId, HashMap<String, StreamHead>>,
    inflight_head_pushes: &mut HashMap<OutboundRequestId, (PeerId, String, StreamHead)>,
    push_dial_cooldowns: &mut HashMap<PeerId, tokio::time::Instant>,
) {
    let now = tokio::time::Instant::now();
    let is_source = st.is_local_writer || (st.shared && !st.want_sync);
    st.retain_active_subscribers(now);
    let peers_sample = sample_pex_peers(
        st,
        None,
        local_peer_id,
        peer_book,
        kad_addrs,
        allow_loopback,
    );
    if st.subscribers.is_empty() {
        if !allow_unsubscribed_fallback || exclude_peer.is_some() || !is_source {
            return;
        }
        let max_fallback = TARGET_PUSH_UPSTREAMS.max(4);
        let mut fallback_targets: Vec<PeerId> = Vec::new();
        for &cand in &st.known_swarm_peers {
            if cand != local_peer_id
                && swarm.is_connected(&cand)
                && !fallback_targets.contains(&cand)
            {
                fallback_targets.push(cand);
                if fallback_targets.len() >= max_fallback {
                    break;
                }
            }
        }
        if fallback_targets.len() < max_fallback {
            let mut other_conn: Vec<PeerId> = swarm
                .connected_peers()
                .copied()
                .filter(|p| {
                    *p != local_peer_id
                        && !relay_hubs.contains_key(p)
                        && !fallback_targets.contains(p)
                })
                .collect();
            other_conn.truncate(max_fallback - fallback_targets.len());
            fallback_targets.extend(other_conn);
        }
        if fallback_targets.len() < max_fallback {
            for &cand in &st.known_swarm_peers {
                if cand != local_peer_id && !fallback_targets.contains(&cand) {
                    fallback_targets.push(cand);
                    if fallback_targets.len() >= max_fallback {
                        break;
                    }
                }
            }
        }
        if fallback_targets.len() < max_fallback {
            for &cand in peer_book.keys() {
                if cand != local_peer_id
                    && !relay_hubs.contains_key(&cand)
                    && !fallback_targets.contains(&cand)
                {
                    fallback_targets.push(cand);
                    if fallback_targets.len() >= max_fallback {
                        break;
                    }
                }
            }
        }
        for target_pid in fallback_targets {
            if swarm.is_connected(&target_pid) {
                let filtered_sample: Vec<WirePeerAddr> = peers_sample
                    .iter()
                    .filter(|wp| wp.peer_id != target_pid.to_string())
                    .cloned()
                    .collect();
                let preimages = {
                    let g = db::lock_shared_store(store_actor);
                    db::collect_head_preimages(&g, &head.signature)
                };
                let req_id = swarm.behaviour_mut().stream_rr.send_request(
                    &target_pid,
                    StreamWireRequest::PushHead {
                        stream_id: stream_id.to_string(),
                        head: head.clone(),
                        from_tree_size: 0,
                        consistency_proof: None,
                        peers_sample: filtered_sample,
                        is_source: true,
                        preimages,
                    },
                );
                inflight_head_pushes.insert(req_id, (target_pid, stream_id.to_string(), head.clone()));
            } else {
                pending_head_pushes
                    .entry(target_pid)
                    .or_default()
                    .insert(stream_id.to_string(), head.clone());
                let cooled = push_dial_cooldowns
                    .get(&target_pid)
                    .is_none_or(|t| now.saturating_duration_since(*t) >= Duration::from_secs(2));
                if cooled {
                    push_dial_cooldowns.insert(target_pid, now);
                    dial_peer_with_relays(
                        swarm,
                        target_pid,
                        relay_hubs,
                        kad_addrs,
                        peer_book,
                        known_listen_addrs,
                        allow_loopback,
                    );
                }
            }
        }
        return;
    }
    let subs: Vec<(PeerId, u64)> = st
        .subscribers
        .iter()
        .map(|(&pid, sub)| (pid, sub.known_tree_size))
        .collect();
    for (sub_pid, prev_known_ts) in subs {
        if Some(sub_pid) == exclude_peer {
            continue;
        }
        if swarm.is_connected(&sub_pid) {
            let cproof = if prev_known_ts > 0 && head.tree_size > prev_known_ts {
                let g = db::lock_shared_store(store_actor);
                g.consistency_proof(stream_id, prev_known_ts, head.tree_size)
                    .ok()
            } else {
                None
            };
            if let Some(sub) = st.subscribers.get_mut(&sub_pid) {
                sub.disconnected_at = None;
            }
            let filtered_sample: Vec<WirePeerAddr> = peers_sample
                .iter()
                .filter(|wp| wp.peer_id != sub_pid.to_string())
                .cloned()
                .collect();
            let from_ts = if cproof.is_some() { prev_known_ts } else { 0 };
            let preimages = {
                let g = db::lock_shared_store(store_actor);
                db::collect_head_preimages(&g, &head.signature)
            };
            let req_id = swarm.behaviour_mut().stream_rr.send_request(
                &sub_pid,
                StreamWireRequest::PushHead {
                    stream_id: stream_id.to_string(),
                    head: head.clone(),
                    from_tree_size: from_ts,
                    consistency_proof: cproof,
                    peers_sample: filtered_sample,
                    is_source,
                    preimages,
                },
            );
            inflight_head_pushes.insert(req_id, (sub_pid, stream_id.to_string(), head.clone()));
        } else {
            pending_head_pushes
                .entry(sub_pid)
                .or_default()
                .insert(stream_id.to_string(), head.clone());
            let cooled = push_dial_cooldowns
                .get(&sub_pid)
                .is_none_or(|t| now.saturating_duration_since(*t) >= Duration::from_secs(2));
            if cooled {
                push_dial_cooldowns.insert(sub_pid, now);
                dial_peer_with_relays(
                    swarm,
                    sub_pid,
                    relay_hubs,
                    kad_addrs,
                    peer_book,
                    known_listen_addrs,
                    allow_loopback,
                );
            }
        }
    }
}

fn flush_peer_head_queue(
    swarm: &mut Swarm<SubverseBehaviour>,
    peer_id: PeerId,
    peer_head_queues: &mut HashMap<PeerId, PeerHeadQueue>,
    inflight_head_batches: &mut HashMap<OutboundRequestId, (PeerId, Vec<GetHeadEntry>)>,
    now: tokio::time::Instant,
) {
    if !swarm.is_connected(&peer_id) {
        return;
    }
    let Some(q) = peer_head_queues.get_mut(&peer_id) else {
        return;
    };
    if !q.identify_done && now.saturating_duration_since(q.connected_at) < Duration::from_millis(120) {
        return;
    }
    let mut inflight_for_peer = inflight_head_batches
        .values()
        .filter(|(p, _)| *p == peer_id)
        .count();
    while inflight_for_peer < MAX_INFLIGHT_HEAD_REQS_PER_PEER && !q.pending_order.is_empty() {
        let mut batch = Vec::with_capacity(HEAD_BATCH_SIZE.min(q.pending_order.len()));
        while batch.len() < HEAD_BATCH_SIZE {
            let Some(sid) = q.pending_order.pop_front() else {
                break;
            };
            if let Some(info) = q.pending_map.remove(&sid) {
                batch.push(GetHeadEntry {
                    stream_id: sid,
                    known_tree_size: info.known_tree_size,
                    subscribe: info.subscribe,
                    share: info.share,
                });
            }
        }
        if batch.is_empty() {
            break;
        }
        let req_id = swarm.behaviour_mut().stream_rr.send_request(
            &peer_id,
            StreamWireRequest::GetHeads {
                entries: batch.clone(),
            },
        );
        inflight_head_batches.insert(req_id, (peer_id, batch));
        inflight_for_peer += 1;
    }
}

fn flush_all_ready_head_queues(
    swarm: &mut Swarm<SubverseBehaviour>,
    peer_head_queues: &mut HashMap<PeerId, PeerHeadQueue>,
    inflight_head_batches: &mut HashMap<OutboundRequestId, (PeerId, Vec<GetHeadEntry>)>,
    now: tokio::time::Instant,
) -> Option<Duration> {
    let pids: Vec<PeerId> = peer_head_queues.keys().copied().collect();
    let mut next_wait: Option<Duration> = None;
    for pid in pids {
        flush_peer_head_queue(swarm, pid, peer_head_queues, inflight_head_batches, now);
        if let Some(q) = peer_head_queues.get(&pid) {
            if !q.pending_order.is_empty() && !q.identify_done {
                let rem = Duration::from_millis(120)
                    .saturating_sub(now.saturating_duration_since(q.connected_at));
                next_wait = Some(next_wait.map_or(rem, |cur| cur.min(rem)));
            }
        }
    }
    next_wait
}

#[allow(clippy::too_many_arguments)]
fn queue_get_head_dedup(
    swarm: &mut Swarm<SubverseBehaviour>,
    peer_head_queues: &mut HashMap<PeerId, PeerHeadQueue>,
    inflight_head_batches: &mut HashMap<OutboundRequestId, (PeerId, Vec<GetHeadEntry>)>,
    peer_id: PeerId,
    stream_id: String,
    known_tree_size: u64,
    subscribe: bool,
    share: bool,
    flush_if_ready: bool,
) {
    let already_inflight = inflight_head_batches.values().any(|(p, entries)| {
        *p == peer_id
            && entries
                .iter()
                .any(|e| e.stream_id == stream_id && e.known_tree_size == known_tree_size)
    });
    if already_inflight {
        return;
    }
    let now = tokio::time::Instant::now();
    let q = peer_head_queues
        .entry(peer_id)
        .or_insert_with(|| PeerHeadQueue::new(now, true));
    if let Some(existing) = q.pending_map.get_mut(&stream_id) {
        existing.known_tree_size = known_tree_size;
        existing.subscribe |= subscribe;
        existing.share |= share;
    } else {
        q.pending_order.push_back(stream_id.clone());
        q.pending_map.insert(
            stream_id,
            QueuedHeadQuery {
                known_tree_size,
                subscribe,
                share,
            },
        );
    }
    if flush_if_ready {
        flush_peer_head_queue(swarm, peer_id, peer_head_queues, inflight_head_batches, now);
    }
}

fn peer_has_any_subscription_or_role(
    pid: PeerId,
    tracked: &HashMap<String, TrackedStream>,
    pre_subscriptions: &HashMap<PeerId, VecDeque<PreSubEntry>>,
    relay_hubs: &HashMap<PeerId, Multiaddr>,
    relayed_for_others_clients: &HashMap<PeerId, tokio::time::Instant>,
    relayed_active_circuits: &HashMap<(PeerId, PeerId), usize>,
) -> bool {
    if relay_hubs.contains_key(&pid)
        || relayed_for_others_clients.contains_key(&pid)
        || relayed_active_circuits
            .keys()
            .any(|(s, d)| *s == pid || *d == pid)
        || pre_subscriptions.get(&pid).is_some_and(|q| !q.is_empty())
    {
        return true;
    }
    tracked.values().any(|st| {
        st.subscribed_upstreams.contains_key(&pid)
            || st
                .subscribers
                .get(&pid)
                .is_some_and(|sub| sub.disconnected_at.is_none())
    })
}

#[allow(clippy::too_many_arguments)]
fn schedule_fair_chunk_downloads(
    swarm: &mut Swarm<SubverseBehaviour>,
    store_actor: &Arc<Mutex<GraphStore>>,
    tracked: &mut HashMap<String, TrackedStream>,
    pre_subscriptions: &HashMap<PeerId, VecDeque<PreSubEntry>>,
    local_peer_id: PeerId,
    relay_hubs: &HashMap<PeerId, Multiaddr>,
    relayed_for_others_clients: &HashMap<PeerId, tokio::time::Instant>,
    relayed_active_circuits: &HashMap<(PeerId, PeerId), usize>,
    kad_addrs: &mut HashMap<PeerId, Vec<Multiaddr>>,
    peer_book: &HashMap<PeerId, PeerBookEntry>,
    known_listen_addrs: &[Multiaddr],
    allow_loopback: bool,
    peer_rtt_ms: &HashMap<PeerId, u32>,
    connected_since: &HashMap<PeerId, tokio::time::Instant>,
    dial_cooldowns: &mut HashMap<PeerId, tokio::time::Instant>,
    evicted_peers: &HashMap<PeerId, tokio::time::Instant>,
    max_peers: usize,
    low_power_idle: bool,
    now: tokio::time::Instant,
) -> (bool, Option<Duration>) {
    let connected: Vec<PeerId> = swarm.connected_peers().copied().collect();
    if connected.is_empty() {
        return (false, None);
    }
    let now_ms = now_unix_ms();
    let mut peer_scores: HashMap<PeerId, f64> = HashMap::with_capacity(connected.len());
    let mut max_pos_score: f64 = 0.0;
    for &pid in &connected {
        let sc = peer_book
            .get(&pid)
            .map(|e| e.current_score(now_ms))
            .unwrap_or(0.0);
        if sc > max_pos_score {
            max_pos_score = sc;
        }
        peer_scores.insert(pid, sc);
    }
    let mut peer_inflight: HashMap<PeerId, usize> = HashMap::new();
    for st in tracked.values() {
        for req in st.inflight_chunks.values() {
            *peer_inflight.entry(req.peer).or_insert(0) += req.indices.len();
        }
    }

    let mut candidate_streams: Vec<(String, f64)> = tracked
        .iter_mut()
        .filter(|(_, st)| st.want_sync && st.has_missing_chunks)
        .map(|(sid, st)| (sid.clone(), st.scheduling_weight(now)))
        .collect();
    if candidate_streams.is_empty() {
        return (false, None);
    }
    candidate_streams.sort_by(|a, b| a.1.partial_cmp(&b.1).unwrap_or(std::cmp::Ordering::Equal));

    let mut has_missing_chunks_any = false;
    let mut earliest_wait: Option<Duration> = None;
    let mut rng = rand::thread_rng();
    let bulk_socket_cap = ((max_peers * 3) / 4).max(TARGET_PUSH_UPSTREAMS);
    let pending_dials = dial_cooldowns
        .iter()
        .filter(|(pid, ts)| {
            now.saturating_duration_since(**ts) < Duration::from_secs(5) && !connected.contains(pid)
        })
        .count();
    let mut cur_socket_count = connected.len().saturating_add(pending_dials);

    for (stream_id, _) in candidate_streams {
        let (local_tree_size, missing) = {
            let guard = db::lock_shared_store(store_actor);
            let ts = guard
                .stream_info(&stream_id)
                .map(|i| i.tree_size)
                .unwrap_or(0);
            let miss = guard.missing_chunk_indices(&stream_id).unwrap_or_default();
            (ts, miss)
        };
        let Some(st) = tracked.get_mut(&stream_id) else {
            continue;
        };
        st.has_local_head = local_tree_size > 0;
        st.has_missing_chunks = !missing.is_empty();
        if missing.is_empty() {
            continue;
        }
        let missing_set: HashSet<u64> = missing.iter().copied().collect();

        // 1. Tail hedging (`<= 4` missing chunks, `max(3 * rtt, 400ms)`):
        if missing.len() <= 4 {
            let mut hedges_to_send: Vec<(OutboundRequestId, PeerId, Vec<u64>)> = Vec::new();
            for (&req_id, req) in st.inflight_chunks.iter() {
                if req.hedged {
                    continue;
                }
                let still_needed: Vec<u64> = req
                    .indices
                    .iter()
                    .copied()
                    .filter(|idx| missing_set.contains(idx))
                    .collect();
                if still_needed.is_empty() {
                    continue;
                }
                let hedge_delay = peer_rtt_ms
                    .get(&req.peer)
                    .map(|&ms| Duration::from_millis((ms as u64).saturating_mul(3)))
                    .unwrap_or(HEDGE_MIN_DELAY)
                    .max(HEDGE_MIN_DELAY);
                let elapsed = now.saturating_duration_since(req.sent_at);
                if elapsed >= hedge_delay {
                    let alt = connected
                        .iter()
                        .copied()
                        .filter(|&pid| {
                            pid != req.peer
                                && peer_scores
                                    .get(&pid)
                                    .copied()
                                    .unwrap_or(0.0)
                                    > NEG_SCORE_DISCONNECT_THRESHOLD
                                && (st
                                    .peer_chunks
                                    .get(&pid)
                                    .is_some_and(|s| still_needed.iter().any(|i| s.contains(i)))
                                    || st.subscribed_upstreams.contains_key(&pid))
                        })
                        .max_by(|a, b| {
                            peer_scores
                                .get(a)
                                .unwrap_or(&0.0)
                                .partial_cmp(peer_scores.get(b).unwrap_or(&0.0))
                                .unwrap_or(std::cmp::Ordering::Equal)
                        });
                    if let Some(alt_pid) = alt {
                        hedges_to_send.push((req_id, alt_pid, still_needed));
                    }
                } else {
                    let rem = hedge_delay.saturating_sub(elapsed);
                    earliest_wait = Some(earliest_wait.map_or(rem, |cur| cur.min(rem)));
                }
            }
            for (orig_req_id, alt_pid, batch) in hedges_to_send {
                if let Some(orig) = st.inflight_chunks.get_mut(&orig_req_id) {
                    orig.hedged = true;
                }
                for &idx in &batch {
                    *st.inflight_indices.entry(idx).or_insert(0) += 1;
                }
                *peer_inflight.entry(alt_pid).or_insert(0) += batch.len();
                let est_bytes = (batch.len() as u64) * 16 * 1024;
                let h_req_id = swarm.behaviour_mut().stream_rr.send_request(
                    &alt_pid,
                    StreamWireRequest::GetChunks {
                        stream_id: stream_id.clone(),
                        chunk_indices: batch.clone(),
                    },
                );
                st.inflight_chunks.insert(
                    h_req_id,
                    InflightChunkReq {
                        peer: alt_pid,
                        indices: batch,
                        sent_at: now,
                        hedged: true,
                        est_bytes,
                    },
                );
            }
        }

        // 2. Filter retry backoffs & build unassigned eligible chunk list:
        let mut eligible_missing = Vec::new();
        for &idx in &missing {
            if let Some(r) = st.chunk_retry_backoff.get(&idx) {
                if now < r.next_retry_at {
                    let rem = r.next_retry_at.saturating_duration_since(now);
                    earliest_wait = Some(earliest_wait.map_or(rem, |cur| cur.min(rem)));
                    continue;
                }
            }
            eligible_missing.push(idx);
        }
        let mut unassigned: Vec<u64> = eligible_missing
            .iter()
            .copied()
            .filter(|idx| !st.inflight_indices.contains_key(idx))
            .collect();
        let is_sparse = st.decayed_recent_bytes(now) < 64.0 * 1024.0 && st.inflight_chunks.is_empty();

        let mut providers: Vec<(PeerId, f64)> = connected
            .iter()
            .copied()
            .filter_map(|pid| {
                let sc = peer_scores.get(&pid).copied().unwrap_or(0.0);
                if sc <= NEG_SCORE_DISCONNECT_THRESHOLD {
                    return None;
                }
                let has_any = st
                    .peer_chunks
                    .get(&pid)
                    .is_some_and(|s| eligible_missing.iter().any(|idx| s.contains(idx)));
                if has_any {
                    Some((pid, sc))
                } else {
                    None
                }
            })
            .collect();
        if !providers.is_empty() && !eligible_missing.is_empty() {
            has_missing_chunks_any = true;
        }
        providers.sort_by(|a, b| b.1.partial_cmp(&a.1).unwrap_or(std::cmp::Ordering::Equal));

        for (pid, sc) in providers {
            if unassigned.is_empty() {
                break;
            }
            let cur_inf = peer_inflight.get(&pid).copied().unwrap_or(0);
            let win = chunk_window_for_score(sc, max_pos_score);
            if sc < 0.0 {
                if cur_inf > 0 || !peer_probation_allow(sc, &mut rng) {
                    continue;
                }
            }
            let mut avail_cap = win.saturating_sub(cur_inf);
            if avail_cap == 0 && is_sparse && sc >= 0.0 {
                avail_cap = 4;
            }
            if avail_cap == 0 {
                continue;
            }
            let batch_limit = if sc < 0.0 { 1 } else { avail_cap.min(16) };
            let Some(have_set) = st.peer_chunks.get(&pid) else {
                continue;
            };
            let batch: Vec<u64> = unassigned
                .iter()
                .copied()
                .filter(|idx| have_set.contains(idx))
                .take(batch_limit)
                .collect();
            if batch.is_empty() {
                continue;
            }
            let batch_set: HashSet<u64> = batch.iter().copied().collect();
            unassigned.retain(|idx| !batch_set.contains(idx));
            for &idx in &batch {
                *st.inflight_indices.entry(idx).or_insert(0) += 1;
            }
            *peer_inflight.entry(pid).or_insert(0) += batch.len();
            let est_bytes = (batch.len() as u64) * 16 * 1024;
            let req_id = swarm.behaviour_mut().stream_rr.send_request(
                &pid,
                StreamWireRequest::GetChunks {
                    stream_id: stream_id.clone(),
                    chunk_indices: batch.clone(),
                },
            );
            st.inflight_chunks.insert(
                req_id,
                InflightChunkReq {
                    peer: pid,
                    indices: batch,
                    sent_at: now,
                    hedged: false,
                    est_bytes,
                },
            );
        }

        // 3. Ramp up `subscribe: false` swarm catch-up helpers up to `75%` of `max_peers`
        // (never evicting `subscribe: true` sockets; swapping lowest-score download-only straggler at cap).
        let still_unassigned = !unassigned.is_empty();
        if still_unassigned && !low_power_idle {
            let mut swarm_cands: Vec<(PeerId, f64)> = st
                .known_swarm_peers
                .iter()
                .copied()
                .filter(|&pid| {
                    pid != local_peer_id
                        && !connected.contains(&pid)
                        && !evicted_peers.get(&pid).is_some_and(|until| now < *until)
                        && dial_cooldowns
                            .get(&pid)
                            .is_none_or(|t| now.saturating_duration_since(*t) >= Duration::from_secs(10))
                })
                .filter_map(|pid| {
                    let sc = peer_book
                        .get(&pid)
                        .map(|e| e.current_score(now_ms))
                        .unwrap_or(0.0);
                    if sc <= NEG_SCORE_RECONNECT_BLOCK_THRESHOLD {
                        None
                    } else {
                        Some((pid, sc))
                    }
                })
                .collect();
            swarm_cands.sort_by(|a, b| b.1.partial_cmp(&a.1).unwrap_or(std::cmp::Ordering::Equal));

            let mut dialed_this_stream = 0usize;
            for &(cand_pid, _) in &swarm_cands {
                if cur_socket_count >= bulk_socket_cap || dialed_this_stream >= 4 {
                    break;
                }
                let before_cd = dial_cooldowns.contains_key(&cand_pid);
                dial_discovered_provider(
                    swarm,
                    cand_pid,
                    relay_hubs,
                    kad_addrs,
                    peer_book,
                    known_listen_addrs,
                    allow_loopback,
                    dial_cooldowns,
                    evicted_peers,
                    bulk_socket_cap,
                    now,
                );
                if !before_cd && dial_cooldowns.contains_key(&cand_pid) {
                    cur_socket_count += 1;
                    dialed_this_stream += 1;
                }
            }

            let can_swap_straggler = cur_socket_count >= bulk_socket_cap
                && !swarm_cands.is_empty()
                && tracked
                    .get(&stream_id)
                    .is_some_and(|s| {
                        s.last_straggler_swap
                            .is_none_or(|t| now.saturating_duration_since(t) >= Duration::from_secs(15))
                    });
            if can_swap_straggler {
                let (best_cand, best_cand_sc) = swarm_cands[0];
                let worst_dl = connected
                    .iter()
                    .copied()
                    .filter(|&pid| {
                        connected_since
                            .get(&pid)
                            .is_some_and(|t| now.saturating_duration_since(*t) >= Duration::from_secs(15))
                            && !peer_has_any_subscription_or_role(
                                pid,
                                tracked,
                                pre_subscriptions,
                                relay_hubs,
                                relayed_for_others_clients,
                                relayed_active_circuits,
                            )
                    })
                    .min_by(|a, b| {
                        peer_scores
                            .get(a)
                            .unwrap_or(&0.0)
                            .partial_cmp(peer_scores.get(b).unwrap_or(&0.0))
                            .unwrap_or(std::cmp::Ordering::Equal)
                    });
                if let Some(worst_pid) = worst_dl {
                    let worst_sc = peer_scores.get(&worst_pid).copied().unwrap_or(0.0);
                    if best_cand_sc > worst_sc {
                        let _ = swarm.disconnect_peer_id(worst_pid);
                        dial_discovered_provider(
                            swarm,
                            best_cand,
                            relay_hubs,
                            kad_addrs,
                            peer_book,
                            known_listen_addrs,
                            allow_loopback,
                            dial_cooldowns,
                            evicted_peers,
                            bulk_socket_cap.saturating_add(1),
                            now,
                        );
                        if let Some(s) = tracked.get_mut(&stream_id) {
                            s.last_straggler_swap = Some(now);
                        }
                    }
                }
            }
        }
    }

    (has_missing_chunks_any, earliest_wait)
}

pub struct PeerHandle {
    pub handle_id: usize,
    pub peer_id: PeerId,
    pub db_path: PathBuf,
    pub store: Arc<Mutex<GraphStore>>,
    cmd_tx: mpsc::UnboundedSender<PeerCommand>,
    listen_addrs: Mutex<Vec<String>>,
    peer_count_rx: tokio::sync::watch::Receiver<usize>,
    pub(super) demand_watchers: Arc<Mutex<Vec<flume::Sender<Item>>>>,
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

    pub fn push_head_to_peer(&self, target_peer: PeerId, stream_id: String) {
        let _ = self.cmd_tx.send(PeerCommand::PushHeadToPeer {
            target_peer,
            stream_id,
        });
    }

    pub fn subscribe_demand_receiver(&self) -> flume::Receiver<Item> {
        let (tx, rx) = flume::bounded(1024);
        if let Ok(mut guard) = self.demand_watchers.lock() {
            guard.retain(|s| !s.is_disconnected());
            guard.push(tx);
        }
        rx
    }

    pub fn subscribe_demand_pipe(&self) -> super::channel::Handoff<Item> {
        let (id_alloc, _) = super::channel::Handoff::<Item>::unbounded_sink();
        let rx = self.subscribe_demand_receiver();
        super::channel::Handoff {
            receiver: Some(rx),
            sender: None,
            bidirectional: false,
            id: id_alloc.id,
        }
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
            let store = db::lock_shared_store(&self.store);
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
                let store = db::lock_shared_store(&self.store);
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
    if cfg!(any(target_os = "android", target_os = "ios")) {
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

#[path = "p2p_actor.rs"]
mod p2p_actor;
use p2p_actor::*;

#[path = "p2p_axioms.rs"]
mod p2p_axioms;
pub use p2p_axioms::*;

#[cfg(test)]
#[path = "p2p_tests.rs"]
mod p2p_mesh_tests;
