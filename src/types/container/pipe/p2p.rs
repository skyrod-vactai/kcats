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
use super::FutureTake;
use crate::config::PlatformConfig;

use futures::StreamExt;
use graph_store::crypto::{
    derive_dht_key, derive_stream_capability, generate_signing_key, generate_stream_secret,
    StreamHead, StreamKey,
};
use graph_store::ed25519_dalek::SigningKey;
use graph_store::merkle::Hash;
use graph_store::store::VerifiedChunk;
use graph_store::GraphStore;

use libp2p::core::transport::ListenerId;
use libp2p::kad::store::MemoryStore;
use libp2p::kad::{self, Mode as KadMode, RecordKey};
use libp2p::multiaddr::Protocol;
use libp2p::request_response::{self, OutboundRequestId, ProtocolSupport, ResponseChannel};
use libp2p::swarm::behaviour::toggle::Toggle;
use libp2p::swarm::{NetworkBehaviour, SwarmEvent};
use libp2p::{autonat, dcutr, identify, identity, mdns, noise, ping, relay, tcp, yamux};
use libp2p::{Multiaddr, PeerId, StreamProtocol, Swarm};

use once_cell::sync::Lazy;
use rand::seq::SliceRandom;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::{HashMap, HashSet};
use std::net::IpAddr;
use std::path::{Path, PathBuf};
use std::pin::Pin;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;
use tokio::sync::{mpsc, oneshot};
use tokio::task::JoinHandle;

const RELAY_RENDEZVOUS_KEY: &[u8] = b"/subverse/relay/v2";
const RELAY_HOP_PROTOCOL: &str = "/libp2p/circuit/relay/0.2.0/hop";
const MAX_GET_PEERS_SAMPLE: usize = 16;
const MAX_PEER_BOOK_ENTRIES: usize = 512;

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
pub struct PeerRuntimeInfo {
    pub peer_id: String,
    pub listen_addrs: Vec<String>,
    pub external_addrs: Vec<String>,
    pub connected_peers: Vec<String>,
    pub nat_status: String,
    pub relay_role: String,
    pub known_peer_count: usize,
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
            let ac_power =
                !pow.saver && (pow.charging || pow.level.is_none() || pow.source == "ac");
            reachable && unmetered && ac_power
        }
    }
}

fn compute_peer_budgets(
    net: &NetworkSnapshot,
    pow: &PowerSnapshot,
    relay_active: bool,
) -> (usize, usize) {
    if net.metered || net.saver || pow.saver {
        (3, 12)
    } else if relay_active {
        (8, 64)
    } else {
        (8, 32)
    }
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
    let mut entries: Vec<(&PeerId, &PeerBookEntry)> = book.iter().collect();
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
                .take(4)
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
) {
    if book.len() >= MAX_PEER_BOOK_ENTRIES && !book.contains_key(&peer_id) {
        if let Some(oldest) = book
            .iter()
            .filter(|(_, e)| !e.is_relay)
            .min_by_key(|(_, e)| e.last_seen)
            .map(|(p, _)| *p)
        {
            book.remove(&oldest);
        }
    }
    let entry = book.entry(peer_id).or_insert_with(|| PeerBookEntry {
        addrs: Vec::new(),
        is_relay: false,
        last_seen: now,
        last_dial_attempt: None,
        fail_count: 0,
        net_group: None,
    });
    entry.last_seen = now;
    if let Some(r) = is_relay {
        entry.is_relay = r;
    }
    for a in addrs {
        if entry.net_group.is_none() {
            entry.net_group = multiaddr_net_group(&a);
        }
        if !entry.addrs.contains(&a) && entry.addrs.len() < 8 {
            entry.addrs.push(a);
        }
    }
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

#[derive(NetworkBehaviour)]
struct SubverseBehaviour {
    relay_client: relay::client::Behaviour,
    relay_server: Toggle<relay::Behaviour>,
    dcutr: dcutr::Behaviour,
    autonat: autonat::Behaviour,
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
    Connect {
        addr: Multiaddr,
        reply: oneshot::Sender<Result<(), String>>,
    },
    ListenRelay {
        addr: Multiaddr,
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
    NotifyLocalHead {
        stream_id: String,
        head: StreamHead,
    },
    QueryRemoteHeads {
        stream_id: String,
    },
    Stop(oneshot::Sender<()>),
}

#[derive(Default)]
struct TrackedStream {
    shared: bool,
    provide_dht: bool,
    providing_started: bool,
    want_sync: bool,
    subscribers: HashSet<PeerId>,
    synced_peers: HashSet<PeerId>,
    has_local_head: bool,
    has_missing_chunks: bool,
    last_dht_query: Option<tokio::time::Instant>,
    dht_backoff: Duration,
    peer_chunks: HashMap<PeerId, HashSet<u64>>,
    inflight_chunks: HashMap<OutboundRequestId, (String, Vec<u64>)>,
    inflight_indices: HashSet<u64>,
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

fn send_get_head_dedup(
    swarm: &mut Swarm<SubverseBehaviour>,
    inflight_heads: &mut HashMap<OutboundRequestId, (PeerId, String)>,
    peer_id: PeerId,
    stream_id: String,
    known_tree_size: u64,
) {
    if inflight_heads
        .values()
        .any(|(p, s)| *p == peer_id && s == &stream_id)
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
    inflight_heads.insert(req_id, (peer_id, stream_id));
}

pub struct PeerHandle {
    pub handle_id: usize,
    pub peer_id: PeerId,
    pub db_path: PathBuf,
    pub store: Arc<Mutex<GraphStore>>,
    cmd_tx: mpsc::UnboundedSender<PeerCommand>,
    listen_addrs: Mutex<Vec<String>>,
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
        "/ip4/0.0.0.0/tcp/0".parse().unwrap(),
        "/ip4/0.0.0.0/udp/0/quic-v1".parse().unwrap(),
        "/ip6/::/tcp/0".parse().unwrap(),
        "/ip6/::/udp/0/quic-v1".parse().unwrap(),
    ]
}

fn parse_peer_config(item: Item) -> Result<PeerStartConfig, Error> {
    let mut cfg = PeerStartConfig {
        listen_addrs: Vec::new(),
        listen_explicit: false,
        bootstrap_addrs: Vec::new(),
        relay_addrs: Vec::new(),
        enable_mdns: true,
        relay_server_mode: RelayServerMode::Auto,
        ephemeral: false,
        db_path: None,
        schemas: Vec::new(),
    };

    if !axiom::is_truthy(&item) {
        cfg.listen_addrs = default_dual_stack_listen_addrs();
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
        cfg.listen_addrs = default_dual_stack_listen_addrs();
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
                let ip6 = addrs
                    .filter_map(|sa| match sa {
                        std::net::SocketAddr::V6(v6) => Some(*v6.ip()),
                        _ => None,
                    })
                    .next()
                    .ok_or_else(|| {
                        p2p_err(format!("dns6 lookup for '{host}' returned no IPv6 addresses"))
                    })?;
                resolved.push(Protocol::Ip6(ip6));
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
                let addrs = tokio::net::lookup_host((host.as_ref(), port))
                    .await
                    .map_err(|e| p2p_err(format!("dns lookup failed for '{host}': {e}")))?;
                let sa = addrs.into_iter().next().ok_or_else(|| {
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

    let id_keys = identity::Keypair::generate_ed25519();
    let local_peer_id = id_keys.public().to_peer_id();
    let enable_mdns = cfg.enable_mdns;
    let relay_server_mode = cfg.relay_server_mode;
    let initial_relay_active = relay_server_mode == RelayServerMode::Always;
    let ephemeral = cfg.ephemeral;

    let mut swarm: Swarm<SubverseBehaviour> = libp2p::SwarmBuilder::with_existing_identity(id_keys)
        .with_tokio()
        .with_tcp(
            tcp::Config::default(),
            noise::Config::new,
            yamux::Config::default,
        )
        .map_err(|e| p2p_err(format!("tcp transport init failed: {e}")))?
        .with_quic()
        .with_relay_client(noise::Config::new, yamux::Config::default)
        .map_err(|e| p2p_err(format!("relay client init failed: {e}")))?
        .with_behaviour(|key, relay_client| {
            let peer_id = key.public().to_peer_id();
            let mut kad_cfg = kad::Config::default();
            kad_cfg.set_query_timeout(Duration::from_secs(15));
            let mut kad = kad::Behaviour::with_config(peer_id, MemoryStore::new(peer_id), kad_cfg);
            kad.set_mode(Some(if ephemeral {
                KadMode::Client
            } else {
                KadMode::Server
            }));

            let mdns_opt = if enable_mdns {
                mdns::tokio::Behaviour::new(mdns::Config::default(), peer_id).ok()
            } else {
                None
            };

            let relay_server_opt = if initial_relay_active {
                Some(build_relay_server_behaviour(peer_id, true))
            } else {
                None
            };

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
                relay_server: Toggle::from(relay_server_opt),
                dcutr: dcutr::Behaviour::new(peer_id),
                autonat: autonat::Behaviour::new(peer_id, autonat::Config::default()),
                identify: identify::Behaviour::new(identify::Config::new(
                    "/subverse/id/1.0.0".to_string(),
                    key.public(),
                )),
                ping: ping::Behaviour::new(ping::Config::new()),
                kad,
                mdns: Toggle::from(mdns_opt),
                stream_rr,
            })
        })
        .map_err(|e| p2p_err(format!("swarm behaviour init failed: {e}")))?
        .with_swarm_config(|c| c.with_idle_connection_timeout(Duration::from_secs(120)))
        .build();

    let base_listen_addrs = cfg.listen_addrs.clone();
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
                swarm.behaviour_mut().kad.add_address(&pid, base_addr);
            }
        }
        let _ = swarm.dial(boot);
    }

    let mut initial_relay_hubs: HashMap<PeerId, Multiaddr> = HashMap::new();
    let mut initial_pending_relays: HashSet<Multiaddr> = HashSet::new();
    for relay_raw in &cfg.relay_addrs {
        let relay_ma = match resolve_dns_multiaddr(relay_raw.clone()).await {
            Ok(ma) => ma,
            Err(_) => continue,
        };
        if let Some((pid, base_addr)) = extract_peer_id_from_multiaddr(&relay_ma) {
            if !base_addr.is_empty() {
                swarm.behaviour_mut().kad.add_address(&pid, base_addr.clone());
                initial_relay_hubs.insert(pid, base_addr);
            }
            let _ = swarm.dial(relay_ma.clone());
            let circuit = relay_ma.clone().with(Protocol::P2pCircuit);
            let _ = swarm.listen_on(circuit);
        } else {
            initial_pending_relays.insert(relay_ma.clone());
            let _ = swarm.dial(relay_ma);
        }
    }

    let (cmd_tx, mut cmd_rx) = mpsc::unbounded_channel::<PeerCommand>();
    let (ready_tx, ready_rx) = oneshot::channel::<Vec<String>>();

    let store_actor = store.clone();
    let db_path_actor = db_path.clone();

    tokio::spawn(async move {
        let mut tracked: HashMap<String, TrackedStream> = HashMap::new();
        let mut relay_hubs: HashMap<PeerId, Multiaddr> = initial_relay_hubs;
        let mut pending_relay_addrs: HashSet<Multiaddr> = initial_pending_relays;
        let mut kv_records: HashMap<Vec<u8>, Vec<u8>> = HashMap::new();
        let mut pending_get_records: HashMap<Vec<u8>, Vec<PendingKvGet>> = HashMap::new();
        let mut inflight_heads: HashMap<OutboundRequestId, (PeerId, String)> = HashMap::new();
        let mut dht_query_streams: HashMap<kad::QueryId, String> = HashMap::new();
        let mut dial_cooldowns: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut relay_connected_at: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut last_relay_poll: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut known_listen_addrs: Vec<Multiaddr> = Vec::new();
        let mut confirmed_external_addrs: Vec<Multiaddr> = Vec::new();
        let mut peer_book: HashMap<PeerId, PeerBookEntry> = HashMap::new();
        let mut last_activity: HashMap<PeerId, tokio::time::Instant> = HashMap::new();
        let mut current_nat_status = autonat::NatStatus::Unknown;
        let mut relay_active = initial_relay_active;
        let mut kad_bootstrapped = false;
        let relay_key = relay_rendezvous_record_key();
        let mut last_relay_announce: Option<tokio::time::Instant> = None;
        let mut last_relay_discovery: Option<tokio::time::Instant> = None;
        let mut last_kad_walk: Option<tokio::time::Instant> = None;
        let mut last_peer_sample: Option<tokio::time::Instant> = None;
        let mut last_policy_eval: Option<tokio::time::Instant> = None;
        let mut last_book_save: Option<tokio::time::Instant> = None;
        let mut ready_tx_opt = Some(ready_tx);
        let mut sync_tick = tokio::time::interval(Duration::from_millis(500));
        sync_tick.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);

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
                    for a in &parsed {
                        swarm.behaviour_mut().kad.add_address(&pid, a.clone());
                    }
                    upsert_peer_book(&mut peer_book, pid, parsed, Some(entry.is_relay), boot_now);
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
                _ = sync_tick.tick() => {
                    let now = tokio::time::Instant::now();
                    let connected: Vec<PeerId> = swarm.connected_peers().copied().collect();

                    // Periodic volunteer relay policy + peer budget evaluation (every 5s)
                    let (net_snap, pow_snap) = current_platform_snapshots();
                    if last_policy_eval.is_none_or(|t| now.duration_since(t) >= Duration::from_secs(5)) {
                        last_policy_eval = Some(now);
                        let desired_relay = evaluate_volunteer_relay(
                            relay_server_mode,
                            &current_nat_status,
                            &known_listen_addrs,
                            &net_snap,
                            &pow_snap,
                        );
                        if desired_relay != relay_active {
                            relay_active = desired_relay;
                            if relay_active {
                                let dedicated = relay_server_mode == RelayServerMode::Always;
                                swarm.behaviour_mut().relay_server = Toggle::from(Some(
                                    build_relay_server_behaviour(local_peer_id, dedicated),
                                ));
                                for a in &known_listen_addrs {
                                    if dedicated || is_global_ipv6_multiaddr(a) {
                                        swarm.add_external_address(a.clone());
                                    }
                                }
                                if !connected.is_empty() {
                                    let _ = swarm.behaviour_mut().kad.start_providing(relay_key.clone());
                                    last_relay_announce = Some(now);
                                }
                            } else {
                                swarm.behaviour_mut().relay_server = Toggle::from(None);
                                swarm.behaviour_mut().kad.stop_providing(&relay_key);
                                last_relay_announce = None;
                            }
                        }
                    }

                    // Persist peer book every 60s when non-ephemeral
                    if !ephemeral
                        && !peer_book.is_empty()
                        && last_book_save.is_none_or(|t| now.duration_since(t) >= Duration::from_secs(60))
                    {
                        last_book_save = Some(now);
                        save_persisted_peer_book(&db_path_actor, &peer_book);
                    }

                    if connected.is_empty() {
                        continue;
                    }

                    // Periodic volunteer relay DHT announcement refresh (every 10m)
                    if relay_active
                        && last_relay_announce.is_none_or(|t| now.duration_since(t) >= Duration::from_secs(600))
                    {
                        let _ = swarm.behaviour_mut().kad.start_providing(relay_key.clone());
                        last_relay_announce = Some(now);
                    }

                    // Periodic Kademlia random walk to keep routing table populated at 1000+ nodes
                    let walk_interval = if peer_book.len() < 12 {
                        Duration::from_secs(30)
                    } else {
                        Duration::from_secs(300)
                    };
                    if last_kad_walk.is_none_or(|t| now.duration_since(t) >= walk_interval) {
                        last_kad_walk = Some(now);
                        swarm.behaviour_mut().kad.get_closest_peers(PeerId::random());
                    }

                    // Discover volunteer relays via DHT when we are not a relay and have < 2 hubs
                    if !relay_active
                        && relay_hubs.len() < 2
                        && last_relay_discovery.is_none_or(|t| now.duration_since(t) >= Duration::from_secs(60))
                    {
                        last_relay_discovery = Some(now);
                        swarm.behaviour_mut().kad.get_providers(relay_key.clone());
                    }

                    // Adaptive Bitcoin-style random outbound sampling + graceful eviction (every 15s)
                    let (target_outbound, max_peers) = compute_peer_budgets(&net_snap, &pow_snap, relay_active);
                    if last_peer_sample.is_none_or(|t| now.duration_since(t) >= Duration::from_secs(15)) {
                        last_peer_sample = Some(now);
                        if connected.len() < target_outbound && !peer_book.is_empty() {
                            let connected_set: HashSet<PeerId> = connected.iter().copied().collect();
                            let active_groups: HashSet<String> = connected
                                .iter()
                                .filter_map(|p| peer_book.get(p).and_then(|e| e.net_group.clone()))
                                .collect();
                            let mut diverse_cands: Vec<(PeerId, Multiaddr)> = Vec::new();
                            let mut other_cands: Vec<(PeerId, Multiaddr)> = Vec::new();
                            for (&pid, entry) in &peer_book {
                                if pid == local_peer_id || connected_set.contains(&pid) {
                                    continue;
                                }
                                let backoff_secs = 10u64 << entry.fail_count.min(5);
                                if entry
                                    .last_dial_attempt
                                    .is_some_and(|t| now.duration_since(t) < Duration::from_secs(backoff_secs))
                                {
                                    continue;
                                }
                                if let Some(addr) = entry.addrs.first().cloned() {
                                    let is_diverse = entry
                                        .net_group
                                        .as_ref()
                                        .is_none_or(|g| !active_groups.contains(g));
                                    if is_diverse {
                                        diverse_cands.push((pid, addr));
                                    } else {
                                        other_cands.push((pid, addr));
                                    }
                                }
                            }
                            let mut rng = rand::thread_rng();
                            diverse_cands.shuffle(&mut rng);
                            other_cands.shuffle(&mut rng);
                            let need = target_outbound.saturating_sub(connected.len());
                            for (pid, addr) in diverse_cands.into_iter().chain(other_cands).take(need) {
                                if let Some(e) = peer_book.get_mut(&pid) {
                                    e.last_dial_attempt = Some(now);
                                }
                                dial_cooldowns.insert(pid, now);
                                let _ = swarm.dial(addr);
                            }
                        } else if connected.len() > max_peers {
                            let protected: HashSet<PeerId> = relay_hubs
                                .keys()
                                .copied()
                                .chain(tracked.values().flat_map(|st| st.subscribers.iter().copied()))
                                .collect();
                            let mut evictable: Vec<(PeerId, tokio::time::Instant)> = connected
                                .iter()
                                .copied()
                                .filter(|p| !protected.contains(p))
                                .map(|p| (p, last_activity.get(&p).copied().unwrap_or(now)))
                                .collect();
                            evictable.sort_by_key(|(_, ts)| *ts);
                            let excess = connected.len().saturating_sub(max_peers);
                            for (pid, _) in evictable.into_iter().take(excess) {
                                let _ = swarm.disconnect_peer_id(pid);
                            }
                        }
                    }

                    let mut queries_to_send: Vec<(PeerId, String, u64)> = Vec::new();
                    let mut dht_queries: Vec<(String, [u8; 32])> = Vec::new();
                    let mut chunk_batches: Vec<(PeerId, String, Vec<u64>)> = Vec::new();

                    for (stream_id, st) in tracked.iter_mut() {
                        if st.shared && st.provide_dht && !st.providing_started {
                            let dht_key = RecordKey::new(&derive_dht_key(stream_id));
                            if swarm.behaviour_mut().kad.start_providing(dht_key).is_ok() {
                                st.providing_started = true;
                            }
                        }

                        if !st.want_sync {
                            continue;
                        }

                        if st.has_local_head && !st.has_missing_chunks {
                            let unsynced: Vec<PeerId> = connected
                                .iter()
                                .copied()
                                .filter(|pid| !st.synced_peers.contains(pid))
                                .collect();
                            if !unsynced.is_empty() {
                                let local_tree_size = store_actor
                                    .lock()
                                    .ok()
                                    .and_then(|g| g.stream_info(stream_id).ok().map(|i| i.tree_size))
                                    .unwrap_or(0);
                                for pid in unsynced {
                                    queries_to_send.push((pid, stream_id.clone(), local_tree_size));
                                }
                            }
                            continue;
                        }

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

                        if local_tree_size == 0 || !missing.is_empty() {
                            let min_interval = if !missing.is_empty() {
                                Duration::from_secs(2)
                            } else {
                                st.dht_backoff.max(Duration::from_secs(2))
                            };
                            let dht_due = st
                                .last_dht_query
                                .is_none_or(|t| now.duration_since(t) >= min_interval);
                            if dht_due {
                                st.last_dht_query = Some(now);
                                if missing.is_empty() {
                                    st.dht_backoff = (min_interval * 2).min(Duration::from_secs(60));
                                } else {
                                    st.dht_backoff = Duration::from_secs(2);
                                }
                                dht_queries.push((stream_id.clone(), derive_dht_key(stream_id)));
                            }
                            for &pid in &connected {
                                if !st.synced_peers.contains(&pid) {
                                    queries_to_send.push((pid, stream_id.clone(), local_tree_size));
                                }
                            }
                        }

                        if !missing.is_empty() {
                            for (&pid, have_set) in &st.peer_chunks {
                                if !connected.contains(&pid) {
                                    continue;
                                }
                                let batch: Vec<u64> = missing
                                    .iter()
                                    .copied()
                                    .filter(|idx| have_set.contains(idx) && !st.inflight_indices.contains(idx))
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
                    }

                    for (&hub_pid, _) in &relay_hubs {
                        if connected.contains(&hub_pid) {
                            let fast_window = relay_connected_at
                                .get(&hub_pid)
                                .is_some_and(|t| now.duration_since(*t) < Duration::from_secs(3));
                            let interval = if fast_window {
                                Duration::from_millis(500)
                            } else {
                                Duration::from_secs(5)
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
                cmd_opt = cmd_rx.recv() => {
                    let Some(cmd) = cmd_opt else { break; };
                    match cmd {
                        PeerCommand::GetStatus(reply) => {
                            let _ = reply.send((local_peer_id, format_addrs(&known_listen_addrs, local_peer_id)));
                        }
                        PeerCommand::GetRuntimeInfo(reply) => {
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
                            let _ = reply.send(PeerRuntimeInfo {
                                peer_id: local_peer_id.to_string(),
                                listen_addrs: format_addrs(&known_listen_addrs, local_peer_id),
                                external_addrs: format_addrs(&confirmed_external_addrs, local_peer_id),
                                connected_peers,
                                nat_status,
                                relay_role,
                                known_peer_count: peer_book.len(),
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
                            // Drop old base listeners and re-bind so libp2p re-enumerates OS interfaces (Wi-Fi <-> cellular)
                            for lid in active_base_listeners.drain(..) {
                                let _ = swarm.remove_listener(lid);
                            }
                            known_listen_addrs.retain(|a| a.iter().any(|p| matches!(p, Protocol::P2pCircuit)));
                            for addr in &base_listen_addrs {
                                if let Ok(lid) = swarm.listen_on(addr.clone()) {
                                    active_base_listeners.push(lid);
                                }
                            }
                            // Force re-evaluation of volunteer relay policy on next tick
                            last_policy_eval = None;
                            // Re-dial any disconnected relay hubs or pending relay addresses
                            for (&hub_pid, base_addr) in &relay_hubs {
                                if !swarm.is_connected(&hub_pid) {
                                    let mut full = base_addr.clone();
                                    full.push(Protocol::P2p(hub_pid));
                                    let _ = swarm.dial(full);
                                }
                            }
                            for pending in &pending_relay_addrs {
                                let _ = swarm.dial(pending.clone());
                            }
                            let _ = reply.send(Ok(()));
                        }
                        PeerCommand::Connect { addr, reply } => {
                            if let Some((pid, base_addr)) = extract_peer_id_from_multiaddr(&addr) {
                                if !base_addr.is_empty() {
                                    swarm.behaviour_mut().kad.add_address(&pid, base_addr);
                                }
                            }
                            let res = swarm.dial(addr).map_err(|e| e.to_string());
                            let _ = reply.send(res);
                        }
                        PeerCommand::ListenRelay { addr, reply } => {
                            if let Some((pid, base_addr)) = extract_peer_id_from_multiaddr(&addr) {
                                if !base_addr.is_empty() {
                                    swarm.behaviour_mut().kad.add_address(&pid, base_addr.clone());
                                    relay_hubs.insert(pid, base_addr);
                                }
                                let res = swarm.dial(addr.clone()).map_err(|e| e.to_string());
                                let circuit = addr.with(Protocol::P2pCircuit);
                                let _ = swarm.listen_on(circuit);
                                let _ = reply.send(res);
                            } else {
                                pending_relay_addrs.insert(addr.clone());
                                let res = swarm.dial(addr).map_err(|e| e.to_string());
                                let _ = reply.send(res);
                            }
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
                            let subs_to_push = {
                                let st = tracked.entry(stream_id.clone()).or_default();
                                st.shared = true;
                                st.provide_dht = provide_dht;
                                if provide_dht {
                                    let dht_key = RecordKey::new(&derive_dht_key(&stream_id));
                                    if swarm.behaviour_mut().kad.start_providing(dht_key).is_ok() {
                                        st.providing_started = true;
                                    }
                                }
                                if st.subscribers.is_empty() {
                                    Vec::new()
                                } else {
                                    st.subscribers.iter().copied().collect()
                                }
                            };
                            if !subs_to_push.is_empty() {
                                if let Some(head) = store_actor
                                    .lock()
                                    .ok()
                                    .and_then(|g| g.latest_head(&stream_id).ok().flatten())
                                {
                                    for pid in subs_to_push {
                                        swarm.behaviour_mut().stream_rr.send_request(
                                            &pid,
                                            StreamWireRequest::PushHead {
                                                stream_id: stream_id.clone(),
                                                head: head.clone(),
                                                consistency_proof: None,
                                            },
                                        );
                                    }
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
                            let st = tracked.entry(stream_id.clone()).or_default();
                            st.want_sync = true;
                            st.has_local_head = local_tree_size > 0;
                            st.has_missing_chunks = has_missing;
                            st.dht_backoff = Duration::from_secs(2);
                            if share {
                                st.shared = true;
                                st.provide_dht = true;
                            }
                            if st.provide_dht && swarm.behaviour_mut().kad.start_providing(dht_key.clone()).is_ok() {
                                st.providing_started = true;
                            }
                            if !connected.is_empty() {
                                st.last_dht_query = Some(tokio::time::Instant::now());
                                let qid = swarm.behaviour_mut().kad.get_providers(dht_key);
                                dht_query_streams.insert(qid, stream_id.clone());
                            } else {
                                st.last_dht_query = None;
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
                            let _ = reply.send(Ok(()));
                        }
                        PeerCommand::NotifyLocalHead { stream_id, head } => {
                            let st = tracked.entry(stream_id.clone()).or_default();
                            if st.provide_dht && !st.providing_started {
                                let dht_key = RecordKey::new(&derive_dht_key(&stream_id));
                                if swarm.behaviour_mut().kad.start_providing(dht_key).is_ok() {
                                    st.providing_started = true;
                                }
                            }
                            let subs: Vec<PeerId> = st.subscribers.iter().copied().collect();
                            for pid in subs {
                                swarm.behaviour_mut().stream_rr.send_request(
                                    &pid,
                                    StreamWireRequest::PushHead {
                                        stream_id: stream_id.clone(),
                                        head: head.clone(),
                                        consistency_proof: None,
                                    },
                                );
                            }
                        }
                        PeerCommand::QueryRemoteHeads { stream_id } => {
                            let connected: Vec<PeerId> = swarm.connected_peers().copied().collect();
                            let dht_key = RecordKey::new(&derive_dht_key(&stream_id));
                            let st = tracked.entry(stream_id.clone()).or_default();
                            st.dht_backoff = Duration::from_secs(2);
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
                        }
                        PeerCommand::Stop(reply) => {
                            let _ = reply.send(());
                            break;
                        }
                    }
                }
                event = swarm.select_next_some() => {
                    match event {
                        SwarmEvent::NewListenAddr { address, .. } => {
                            if relay_active
                                && (relay_server_mode == RelayServerMode::Always
                                    || is_global_ipv6_multiaddr(&address))
                            {
                                swarm.add_external_address(address.clone());
                            }
                            if !known_listen_addrs.contains(&address) {
                                known_listen_addrs.push(address);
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
                        SwarmEvent::ExternalAddrConfirmed { address } => {
                            if !confirmed_external_addrs.contains(&address) {
                                confirmed_external_addrs.push(address);
                            }
                        }
                        SwarmEvent::ExternalAddrExpired { address } => {
                            confirmed_external_addrs.retain(|a| a != &address);
                        }
                        SwarmEvent::OutgoingConnectionError { peer_id: Some(pid), .. } => {
                            if let Some(e) = peer_book.get_mut(&pid) {
                                e.fail_count = e.fail_count.saturating_add(1);
                                e.last_dial_attempt = Some(tokio::time::Instant::now());
                            }
                        }
                        SwarmEvent::ConnectionEstablished { peer_id, endpoint, .. } => {
                            let now = tokio::time::Instant::now();
                            let remote_addr = endpoint.get_remote_address().clone();
                            swarm.behaviour_mut().kad.add_address(&peer_id, remote_addr.clone());
                            last_activity.insert(peer_id, now);

                            let mut clean_remote = remote_addr.clone();
                            if matches!(clean_remote.iter().last(), Some(Protocol::P2p(_))) {
                                clean_remote.pop();
                            }
                            let is_known_hub = pending_relay_addrs.remove(&clean_remote);
                            if is_known_hub {
                                relay_hubs.insert(peer_id, clean_remote.clone());
                                let mut circuit = clean_remote.clone();
                                circuit.push(Protocol::P2p(peer_id));
                                circuit.push(Protocol::P2pCircuit);
                                let _ = swarm.listen_on(circuit);
                            }
                            upsert_peer_book(
                                &mut peer_book,
                                peer_id,
                                std::iter::once(clean_remote.clone()),
                                if is_known_hub || relay_hubs.contains_key(&peer_id) {
                                    Some(true)
                                } else {
                                    None
                                },
                                now,
                            );
                            if let Some(e) = peer_book.get_mut(&peer_id) {
                                e.fail_count = 0;
                            }

                            if !kad_bootstrapped {
                                let _ = swarm.behaviour_mut().kad.bootstrap();
                                kad_bootstrapped = true;
                            }
                            if relay_active && last_relay_announce.is_none() {
                                let _ = swarm.behaviour_mut().kad.start_providing(relay_key.clone());
                                last_relay_announce = Some(now);
                            }

                            if relay_hubs.contains_key(&peer_id) {
                                relay_connected_at.insert(peer_id, now);
                                last_relay_poll.insert(peer_id, now);
                                swarm
                                    .behaviour_mut()
                                    .stream_rr
                                    .send_request(&peer_id, StreamWireRequest::GetPeers);
                            }

                            // Start any deferred Kademlia provider announcements and query active streams on newly connected peer!
                            let mut to_query = Vec::new();
                            let mut to_provide = Vec::new();
                            let mut to_find_providers = Vec::new();
                            for (sid, st) in tracked.iter_mut() {
                                if st.shared && st.provide_dht && !st.providing_started {
                                    to_provide.push(sid.clone());
                                    st.providing_started = true;
                                }
                                if st.want_sync {
                                    if st.last_dht_query.is_none() {
                                        st.last_dht_query = Some(now);
                                        to_find_providers.push(sid.clone());
                                    }
                                    let kts = store_actor
                                        .lock()
                                        .ok()
                                        .and_then(|g| g.stream_info(sid).ok().map(|i| i.tree_size))
                                        .unwrap_or(0);
                                    to_query.push((sid.clone(), kts));
                                }
                            }
                            for sid in to_provide {
                                let _ = swarm.behaviour_mut().kad.start_providing(RecordKey::new(&derive_dht_key(&sid)));
                            }
                            for sid in to_find_providers {
                                let qid = swarm.behaviour_mut().kad.get_providers(RecordKey::new(&derive_dht_key(&sid)));
                                dht_query_streams.insert(qid, sid);
                            }
                            for (sid, kts) in to_query {
                                send_get_head_dedup(
                                    &mut swarm,
                                    &mut inflight_heads,
                                    peer_id,
                                    sid,
                                    kts,
                                );
                            }
                        }
                        SwarmEvent::ConnectionClosed { peer_id, num_established: 0, .. } => {
                            relay_connected_at.remove(&peer_id);
                            last_relay_poll.remove(&peer_id);
                            for st in tracked.values_mut() {
                                st.synced_peers.remove(&peer_id);
                                st.subscribers.remove(&peer_id);
                                st.peer_chunks.remove(&peer_id);
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::Identify(identify::Event::Received { peer_id, info })) => {
                            let now = tokio::time::Instant::now();
                            let supports_relay_hop = info
                                .protocols
                                .iter()
                                .any(|p| p.as_ref() == RELAY_HOP_PROTOCOL);
                            let mut addrs_for_book: Vec<Multiaddr> = Vec::new();
                            for addr in info.listen_addrs {
                                swarm.behaviour_mut().kad.add_address(&peer_id, addr.clone());
                                addrs_for_book.push(addr);
                            }
                            upsert_peer_book(
                                &mut peer_book,
                                peer_id,
                                addrs_for_book.clone(),
                                Some(supports_relay_hop),
                                now,
                            );
                            // If this peer volunteers as a relay and we need a relay hub, reserve a circuit!
                            if supports_relay_hop
                                && !relay_active
                                && !relay_hubs.contains_key(&peer_id)
                                && relay_hubs.len() < 2
                            {
                                if let Some(base) = addrs_for_book
                                    .iter()
                                    .find(|a| is_global_ipv6_multiaddr(a))
                                    .or_else(|| addrs_for_book.first())
                                    .cloned()
                                {
                                    relay_hubs.insert(peer_id, base.clone());
                                    let mut circuit = base;
                                    if !matches!(circuit.iter().last(), Some(Protocol::P2p(_))) {
                                        circuit.push(Protocol::P2p(peer_id));
                                    }
                                    circuit.push(Protocol::P2pCircuit);
                                    let _ = swarm.listen_on(circuit);
                                }
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::Autonat(autonat::Event::StatusChanged { new, .. })) => {
                            current_nat_status = new;
                            last_policy_eval = None;
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::Mdns(mdns::Event::Discovered(list))) => {
                            let now = tokio::time::Instant::now();
                            for (peer_id, addr) in list {
                                swarm.behaviour_mut().kad.add_address(&peer_id, addr.clone());
                                upsert_peer_book(
                                    &mut peer_book,
                                    peer_id,
                                    std::iter::once(addr.clone()),
                                    None,
                                    now,
                                );
                                if !swarm.is_connected(&peer_id) {
                                    let _ = swarm.dial(addr);
                                }
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::Kad(kad::Event::RoutingUpdated { peer, addresses, .. })) => {
                            let now = tokio::time::Instant::now();
                            upsert_peer_book(
                                &mut peer_book,
                                peer,
                                addresses.iter().cloned(),
                                None,
                                now,
                            );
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
                                        for provider in providers {
                                            if provider == local_peer_id {
                                                continue;
                                            }
                                            upsert_peer_book(
                                                &mut peer_book,
                                                provider,
                                                std::iter::empty(),
                                                Some(true),
                                                now,
                                            );
                                            if !relay_active
                                                && relay_hubs.len() < 2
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
                                                    } else if dial_cooldowns
                                                        .get(&provider)
                                                        .is_none_or(|t| now.duration_since(*t) >= Duration::from_secs(10))
                                                    {
                                                        dial_cooldowns.insert(provider, now);
                                                        let _ = swarm.dial(provider);
                                                    }
                                                }
                                            }
                                        }
                                    }
                                    if step.last {
                                        dht_query_streams.remove(&query_id);
                                    }
                                }
                                Ok(kad::GetProvidersOk::FinishedWithNoAdditionalRecord { .. })
                                | Err(_) => {
                                    dht_query_streams.remove(&query_id);
                                }
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::StreamRr(request_response::Event::Message { peer, message })) => {
                            match message {
                                request_response::Message::Request { request, channel, .. } => {
                                    handle_inbound_request(
                                        &mut swarm,
                                        &store_actor,
                                        &db_path_actor,
                                        &mut tracked,
                                        &mut kv_records,
                                        &mut inflight_heads,
                                        peer,
                                        request,
                                        channel,
                                    );
                                }
                                request_response::Message::Response { request_id, response } => {
                                    handle_inbound_response(
                                        &mut swarm,
                                        &store_actor,
                                        &db_path_actor,
                                        &mut tracked,
                                        local_peer_id,
                                        &relay_hubs,
                                        &mut kv_records,
                                        &mut pending_get_records,
                                        &mut inflight_heads,
                                        &mut dial_cooldowns,
                                        peer,
                                        request_id,
                                        response,
                                    );
                                }
                            }
                        }
                        SwarmEvent::Behaviour(SubverseBehaviourEvent::StreamRr(request_response::Event::OutboundFailure { request_id, .. })) => {
                            inflight_heads.remove(&request_id);
                            finish_failed_kv_req(&mut pending_get_records, None, request_id);
                            for st in tracked.values_mut() {
                                if let Some((_, indices)) = st.inflight_chunks.remove(&request_id) {
                                    for idx in indices {
                                        st.inflight_indices.remove(&idx);
                                    }
                                }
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
    inflight_heads: &mut HashMap<OutboundRequestId, (PeerId, String)>,
    peer: PeerId,
    request: StreamWireRequest,
    channel: ResponseChannel<StreamWireResponse>,
) {
    match request {
        StreamWireRequest::GetHead {
            stream_id,
            known_tree_size,
            subscribe,
        } => {
            if subscribe {
                if let Some(st) = tracked.get_mut(&stream_id) {
                    st.subscribers.insert(peer);
                } else {
                    let mut st = TrackedStream::default();
                    st.subscribers.insert(peer);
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
                let mut chunks = Vec::new();
                let mut hist_sizes = HashSet::new();
                let mut historical_heads = Vec::new();
                for idx in chunk_indices.into_iter().take(32) {
                    if let Ok(c) = guard.reconstruct_chunk(&stream_id, idx, None) {
                        for ts in [idx + 1, c.tree_size] {
                            if hist_sizes.insert(ts) {
                                if let Ok(Some(h)) = guard.head_at_tree_size(&stream_id, ts) {
                                    historical_heads.push(h);
                                }
                            }
                        }
                        chunks.push(c);
                    }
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
                return;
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
                db::notify_local_stream(db_path, &stream_id);
            }

            // Request full head + consistency proof + chunk bitfield from pushing peer only if behind or missing chunks.
            if head.tree_size > new_ts || !missing.is_empty() {
                send_get_head_dedup(swarm, inflight_heads, peer, stream_id, new_ts);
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
}

#[allow(clippy::too_many_arguments)]
fn handle_inbound_response(
    swarm: &mut Swarm<SubverseBehaviour>,
    store_actor: &Arc<Mutex<GraphStore>>,
    db_path: &PathBuf,
    tracked: &mut HashMap<String, TrackedStream>,
    local_peer_id: PeerId,
    relay_hubs: &HashMap<PeerId, Multiaddr>,
    kv_records: &mut HashMap<Vec<u8>, Vec<u8>>,
    pending_get_records: &mut HashMap<Vec<u8>, Vec<PendingKvGet>>,
    inflight_heads: &mut HashMap<OutboundRequestId, (PeerId, String)>,
    dial_cooldowns: &mut HashMap<PeerId, tokio::time::Instant>,
    peer: PeerId,
    request_id: OutboundRequestId,
    response: StreamWireResponse,
) {
    match response {
        StreamWireResponse::Head {
            stream_id,
            head,
            have_chunks,
            consistency_proof,
        } => {
            inflight_heads.remove(&request_id);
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
            if new_ts != prev_ts {
                db::notify_local_stream(db_path, &stream_id);
            }

            let batch: Vec<u64> = missing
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
                if consistency_proof.is_none() && new_ts > 0 && remote_head.tree_size > new_ts {
                    send_get_head_dedup(swarm, inflight_heads, peer, stream_id, new_ts);
                }
            }
        }
        StreamWireResponse::Chunks {
            stream_id,
            chunks,
            historical_heads,
        } => {
            if let Some(st) = tracked.get_mut(&stream_id) {
                if let Some((_, indices)) = st.inflight_chunks.remove(&request_id) {
                    for idx in indices {
                        st.inflight_indices.remove(&idx);
                    }
                }
            }

            let (new_ts, latest_head_to_forward, remaining_missing) =
                if let Ok(mut guard) = store_actor.lock() {
                    for h in &historical_heads {
                        let _ = guard.verify_and_accept_head(h, None);
                    }
                    for chunk in &chunks {
                        let _ = guard.ingest_verified_chunk(chunk, None);
                    }
                    let new_ts = guard
                        .stream_info(&stream_id)
                        .map(|i| i.tree_size)
                        .unwrap_or(0);
                    let latest = guard.latest_head(&stream_id).ok().flatten();
                    let miss = guard.missing_chunk_indices(&stream_id).unwrap_or_default();
                    (new_ts, latest, miss)
                } else {
                    (0, None, Vec::new())
                };

            if !chunks.is_empty() {
                db::notify_local_stream(db_path, &stream_id);
            }

            if let Some(st) = tracked.get_mut(&stream_id) {
                st.has_local_head = new_ts > 0;
                st.has_missing_chunks = !remaining_missing.is_empty();
                if st.shared && st.provide_dht && !st.providing_started {
                    let dht_key = RecordKey::new(&derive_dht_key(&stream_id));
                    if swarm.behaviour_mut().kad.start_providing(dht_key).is_ok() {
                        st.providing_started = true;
                    }
                }
                if st.shared && remaining_missing.is_empty() {
                    if let Some(head) = latest_head_to_forward {
                        let subs: Vec<PeerId> = st.subscribers.iter().copied().collect();
                        for sub_pid in subs {
                            if sub_pid != peer {
                                swarm.behaviour_mut().stream_rr.send_request(
                                    &sub_pid,
                                    StreamWireRequest::PushHead {
                                        stream_id: stream_id.clone(),
                                        head: head.clone(),
                                        consistency_proof: None,
                                    },
                                );
                            }
                        }
                    }
                }

                if let Some(have_set) = st.peer_chunks.get(&peer).cloned() {
                    let next_batch: Vec<u64> = remaining_missing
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
        StreamWireResponse::Peers { peers } => {
            let now = tokio::time::Instant::now();
            let (net_snap, pow_snap) = current_platform_snapshots();
            let (target_outbound, max_peers) = compute_peer_budgets(&net_snap, &pow_snap, false);
            let current_connected = swarm.connected_peers().count();
            let mut dial_budget = target_outbound.max(4).saturating_sub(current_connected).min(max_peers.saturating_sub(current_connected));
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
                    swarm
                        .behaviour_mut()
                        .kad
                        .add_address(&other_pid, circuit.clone());
                    if dial_budget > 0
                        && !swarm.is_connected(&other_pid)
                        && dial_cooldowns
                            .get(&other_pid)
                            .is_none_or(|t| now.duration_since(*t) >= Duration::from_secs(10))
                    {
                        dial_cooldowns.insert(other_pid, now);
                        dial_budget -= 1;
                        let _ = swarm.dial(circuit);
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
        }
        StreamWireResponse::Error(_) => {
            if let Some((req_peer, sid)) = inflight_heads.remove(&request_id) {
                tracked.entry(sid).or_default().synced_peers.insert(req_peer);
            }
            for st in tracked.values_mut() {
                if let Some((_, indices)) = st.inflight_chunks.remove(&request_id) {
                    for idx in indices {
                        st.inflight_indices.remove(&idx);
                    }
                }
            }
        }
    }
}

// --- Native `kcats` Pipe Types (`StreamIn` & `StreamOut`) ---

pub struct StreamIn {
    pub stream_id: String,
    pub peer: Arc<PeerHandle>,
    pub writer_lock: Arc<tokio::sync::Mutex<()>>,
    pub closed: AtomicBool,
    pub metadata: std::sync::Mutex<Option<Item>>,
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

        // Putting `🔳` (empty) flushes/closes this stream handle cleanly (matching `Handoff`).
        if !axiom::is_truthy(&item) {
            self.closed.store(true, Ordering::Release);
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
            let (head_opt, was_first) = {
                let mut store = peer
                    .store
                    .lock()
                    .map_err(|_| p2p_err("store lock poisoned"))?;
                let is_first = store
                    .stream_info(&stream_id)
                    .map(|inf| inf.next_seq <= 1)
                    .unwrap_or(false);
                let now = db::now_unix();
                db::append_kcats_item_to_stream(&mut store, &stream_id, &item, now)?;
                let h = match db::seal_stream_auto(&mut store, &stream_id, now) {
                    Ok(h) => h,
                    Err(e) => {
                        let _ = store.discard_unsealed_tail(&stream_id);
                        return Err(e);
                    }
                };
                (h, is_first)
            };
            if was_first {
                if let Ok(mut mg) = this.metadata.lock() {
                    if mg.is_none() {
                        *mg = Some(item);
                    }
                }
            }
            db::notify_local_stream(&peer.db_path, &stream_id);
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

struct AbortOnDrop(JoinHandle<()>);
impl Drop for AbortOnDrop {
    fn drop(&mut self) {
        self.0.abort();
    }
}

pub struct StreamOut {
    pub stream_id: String,
    pub consumer_id: Option<String>,
    pub peer: Arc<PeerHandle>,
    pub receiver: flume::Receiver<Item>,
    pub metadata: std::sync::Mutex<Option<Item>>,
    _feeder: Arc<AbortOnDrop>,
}

impl StreamOut {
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
}

impl std::fmt::Debug for StreamOut {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "StreamOut({})", self.stream_id)
    }
}

impl FutureTake for StreamOut {
    type Item = Item;
    fn take_future<'a>(
        &'a mut self,
    ) -> Pin<Box<dyn std::future::Future<Output = Result<Option<Self::Item>, Error>> + Send + 'a>>
    {
        let rx = self.receiver.clone();
        Box::pin(async move { rx.recv_async().await.map(Some).or_else(|_| Ok(None)) })
    }
}

impl crate::serialize::Display for StreamOut {
    fn representation(&self) -> Item {
        let mut props = vec![
            (fit!("type"), fit!("pipe")),
            (fit!("pipe-type"), fit!("stream-out")),
            (fit!("id"), self.stream_id.clone().fit()),
            (fit!("peer-id"), self.peer.peer_id.to_string().fit()),
        ];
        if let Some(ref cid) = self.consumer_id {
            props.push((fit!("consumer"), cid.clone().fit()));
        }
        if let Some(meta) = self.metadata() {
            props.push((fit!("metadata"), meta));
        }
        assoc::Association::derive_iter(props).fit()
    }
}

// --- Parsed Stream Spec Helper ---

struct StreamWatchSpec {
    stream_id: String,
    encrypted: bool,
    share: bool,
    from_seq: Option<u64>,
    consumer_id: Option<String>,
    timeout_ms: u64,
    min_tree_size: u64,
}

fn ensure_stream_from_spec(
    peer: &Arc<PeerHandle>,
    spec_item: Item,
) -> Result<StreamWatchSpec, Error> {
    // Shorthand: bare string `stream_id` for a stream already registered in local SQLite!
    if let Item::String(s) = spec_item {
        let info = peer
            .store
            .lock()
            .map_err(|_| p2p_err("store lock poisoned"))?
            .stream_info(&s)
            .map_err(db::store_err)?;
        return Ok(StreamWatchSpec {
            stream_id: info.stream_id,
            encrypted: info.encrypted,
            share: false,
            from_seq: None,
            consumer_id: None,
            timeout_ms: 8000,
            min_tree_size: 1,
        });
    }

    let a = assoc::Associative::try_derive(spec_item)?;
    let secret_opt: Option<[u8; 32]> = match a.get(&fit!("secret")) {
        Some(v) if axiom::is_truthy(&v) => {
            let b: Bytes = v.try_fit()?;
            Some(
                b.try_into()
                    .map_err(|_| p2p_err("secret must be 32 bytes"))?,
            )
        }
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
        Some(v) if axiom::is_truthy(&v) => {
            let s: String = v.try_fit()?;
            s
        }
        _ => derived_id.ok_or_else(|| p2p_err("stream spec requires [id ...] or [secret ...]"))?,
    };

    let explicit_key: Option<StreamKey> = match a.get(&fit!("key")) {
        Some(v) if axiom::is_truthy(&v) => {
            let b: Bytes = v.try_fit()?;
            Some(b.try_into().map_err(|_| p2p_err("key must be 32 bytes"))?)
        }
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

    let from_seq = match a.get(&fit!("from-seq")) {
        Some(v) if axiom::is_truthy(&v) => {
            let n: i64 = v.try_fit()?;
            Some(n.max(0) as u64)
        }
        _ => None,
    };

    let consumer_id = match a.get(&fit!("consumer")) {
        Some(v) if axiom::is_truthy(&v) => {
            let s: String = v.try_fit()?;
            Some(s)
        }
        _ => None,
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
        Some(v) if axiom::is_truthy(&v) => {
            let b: Bytes = v.try_fit()?;
            Some(
                b.try_into()
                    .map_err(|_| p2p_err("root-id must be 32 bytes"))?,
            )
        }
        _ => None,
    };

    let script_hash_opt: Option<[u8; 32]> = match a.get(&fit!("script-hash")) {
        Some(v) if axiom::is_truthy(&v) => {
            let b: Bytes = v.try_fit()?;
            Some(
                b.try_into()
                    .map_err(|_| p2p_err("script-hash must be 32 bytes"))?,
            )
        }
        _ => match a.get(&fit!("lock")) {
            Some(lock_item) if axiom::is_truthy(&lock_item) => {
                Some(db::hash_kcats_item(&lock_item))
            }
            _ => None,
        },
    };

    let pubkey_opt: Option<[u8; 32]> = match a.get(&fit!("pubkey")) {
        Some(v) if axiom::is_truthy(&v) => {
            let b: Bytes = match v {
                Item::Bytes(b) => *b,
                other => {
                    let ka = assoc::Associative::try_derive(other)?;
                    let pb = ka
                        .get(&fit!("public"))
                        .ok_or_else(|| p2p_err("pubkey association missing [public]"))?;
                    Bytes::try_derive(pb)?
                }
            };
            Some(
                b.try_into()
                    .map_err(|_| p2p_err("stream pubkey must be 32 bytes"))?,
            )
        }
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
    }

    Ok(StreamWatchSpec {
        stream_id,
        encrypted,
        share,
        from_seq,
        consumer_id,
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
        let addr = resolve_dns_multiaddr(addr).await?;
        let (tx, rx) = oneshot::channel();
        handle
            .cmd_tx
            .send(PeerCommand::ListenRelay { addr, reply: tx })
            .map_err(|_| p2p_err("peer actor stopped"))?;
        rx.await
            .map_err(|_| p2p_err("peer actor dropped reply"))?
            .map_err(p2p_err)?;
        tokio::time::sleep(Duration::from_millis(80)).await;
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
            });
            return Ok(Item::StreamIn(pipe));
        }

        // Parse options association (or empty `🔳` for defaults)
        struct OpenOpts {
            encrypted: bool,
            share: bool,
            provide_dht: bool,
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
            let id_opt = match a.get(&fit!("id")) {
                Some(v) if axiom::is_truthy(&v) => Some(String::try_derive(v)?),
                _ => None,
            };
            let sec_opt: Option<[u8; 32]> = match a.get(&fit!("secret")) {
                Some(v) if axiom::is_truthy(&v) => {
                    let b: Bytes = v.try_fit()?;
                    Some(
                        b.try_into()
                            .map_err(|_| p2p_err("secret must be 32 bytes"))?,
                    )
                }
                _ => None,
            };
            let sk_opt: Option<[u8; 32]> = match a.get(&fit!("signing-key")) {
                Some(v) if axiom::is_truthy(&v) => {
                    let ka = assoc::Associative::try_derive(v)?;
                    let sb = ka
                        .get(&fit!("secret"))
                        .ok_or_else(|| p2p_err("signing-key missing [secret]"))?;
                    let b: Bytes = sb.try_fit()?;
                    Some(
                        b.try_into()
                            .map_err(|_| p2p_err("signing secret must be 32 bytes"))?,
                    )
                }
                _ => None,
            };
            let lock_item_opt = a.get(&fit!("lock")).filter(|v| axiom::is_truthy(v));
            let lock_edn = lock_item_opt.as_ref().map(|v| v.emit());
            let script_hash = match a.get(&fit!("script-hash")) {
                Some(v) if axiom::is_truthy(&v) => {
                    let b: Bytes = v.try_fit()?;
                    Some(
                        b.try_into()
                            .map_err(|_| p2p_err("script-hash must be 32 bytes"))?,
                    )
                }
                _ => lock_item_opt.as_ref().map(db::hash_kcats_item),
            };
            let signer_edn = a
                .get(&fit!("signer"))
                .filter(|v| axiom::is_truthy(v))
                .map(|v| v.emit());
            let root_id: Option<[u8; 32]> = match a.get(&fit!("root-id")) {
                Some(v) if axiom::is_truthy(&v) => {
                    let b: Bytes = v.try_fit()?;
                    Some(
                        b.try_into()
                            .map_err(|_| p2p_err("root-id must be 32 bytes"))?,
                    )
                }
                _ => None,
            };
            let metadata = a.get(&fit!("metadata")).filter(|v| axiom::is_truthy(v));
            OpenOpts {
                encrypted: enc,
                share: sh,
                provide_dht: prov,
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

        // Check if `[id "..."]` refers to an already-existing local stream (resume OR in-place signer rotation!)
        if let Some(ref existing_id) = opts.explicit_id {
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
        })))
    }))
}

/// `stream-info`: `( stream_pipe_or_id_str -- info_assoc )`
/// Returns the stream's metadata & local capability fields (`id`, `pubkey`, `key`, `secret`, `tree-size`, `next-seq`).
pub fn stream_info(target: Item) -> axiom::ItemResult {
    match target {
        Item::StreamIn(s) => {
            let store = s
                .peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            build_stream_info_assoc(&store, &s.stream_id)
        }
        Item::StreamOut(s) => {
            let store = s
                .peer
                .store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?;
            build_stream_info_assoc(&store, &s.stream_id)
        }
        other => {
            let stream_id: String = other.try_fit()?;
            let db_path = db::resolve_db_path()?;
            let shared = db::open_shared_store(&db_path)?;
            let store = shared.lock().map_err(|_| p2p_err("store lock poisoned"))?;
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
            Item::StreamOut(s) => s.stream_id.clone(),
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

        let store = peer
            .store
            .lock()
            .map_err(|_| p2p_err("store lock poisoned"))?;
        build_stream_info_assoc(&store, &spec.stream_id)
    }))
}

/// `stream-watch`: `( peer_assoc stream_spec -- stream_out_pipe )`
/// Feeds verified `kcats` objects from local SQLite first (resuming from `consumer` cursor if given),
/// while swarming missing & live chunks from peers in the background and yielding them in strict `seq` order.
pub fn stream_watch(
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
        let _ = spec.encrypted;
        let mut cursor_seq = if let Some(explicit) = spec.from_seq {
            explicit
        } else if let Some(ref cid) = spec.consumer_id {
            peer.store
                .lock()
                .map_err(|_| p2p_err("store lock poisoned"))?
                .get_cursor(cid, &spec.stream_id)
                .map_err(db::store_err)?
        } else {
            0
        };

        let mut watch_rx = db::subscribe_local_stream(&peer.db_path, &spec.stream_id);
        peer.watch_stream(spec.stream_id.clone(), spec.share)
            .await?;

        // Bounded(0) rendezvous channel guarantees `stream_cursors` advances strictly 1-for-1
        // as items are actually taken by `📤` or `attend`!
        let (tx, rx) = flume::bounded::<Item>(0);
        let peer_feeder = peer.clone();
        let stream_id_feeder = spec.stream_id.clone();
        let consumer_feeder = spec.consumer_id.clone();

        let join_handle = tokio::spawn(async move {
            loop {
                loop {
                    let batch_res: Result<(u64, Vec<graph_store::StreamEvent>), Error> = {
                        if let Ok(store) = peer_feeder.store.lock() {
                            let frontier = store
                                .contiguous_readable_seq(&stream_id_feeder)
                                .unwrap_or(cursor_seq);
                            if cursor_seq < frontier {
                                let end = (cursor_seq + 32).min(frontier);
                                match store.read_events(&stream_id_feeder, cursor_seq, end) {
                                    Ok(evs) => Ok((frontier, evs)),
                                    Err(e) => Err(db::store_err(e)),
                                }
                            } else {
                                Ok((frontier, Vec::new()))
                            }
                        } else {
                            break;
                        }
                    };

                    let Ok((_, events)) = batch_res else {
                        break;
                    };
                    if events.is_empty() {
                        break;
                    }

                    for ev in events {
                        let next_after = ev.seq() + 1;
                        let Ok(item) = db::stream_event_to_kcats_item(&ev) else {
                            cursor_seq = next_after;
                            continue;
                        };
                        if tx.send_async(item).await.is_err() {
                            return;
                        }
                        cursor_seq = next_after;
                        if let Some(ref cid) = consumer_feeder {
                            if let Ok(store) = peer_feeder.store.lock() {
                                let _ = store.set_cursor(cid, &stream_id_feeder, cursor_seq);
                            }
                        }
                    }
                }

                if tx.is_disconnected() {
                    return;
                }
                if watch_rx.changed().await.is_err() {
                    return;
                }
            }
        });

        let initial_meta = peer
            .store
            .lock()
            .ok()
            .and_then(|s| db::read_first_stream_item(&s, &spec.stream_id));

        let out = Arc::new(StreamOut {
            stream_id: spec.stream_id,
            consumer_id: spec.consumer_id,
            peer,
            receiver: rx,
            metadata: std::sync::Mutex::new(initial_meta),
            _feeder: Arc::new(AbortOnDrop(join_handle)),
        });
        Ok(Item::StreamOut(out))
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
        let public_v6: Vec<Multiaddr> = vec!["/ip6/2804:14c:87d0:51b5::100/tcp/41017".parse().unwrap()];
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
}
