use crate::derivation::*;
use crate::fit;
use crate::types::container::associative as assoc;
use crate::types::Item;
use std::sync::{Arc, Mutex};

/// Cross-platform network connectivity snapshot.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NetworkSnapshot {
    pub online: bool,
    pub metered: bool,
    pub saver: bool,
    /// One of `"wifi"`, `"cellular"`, `"wired"`, `"other"`, or `None` when offline/unknown.
    pub kind: Option<String>,
}

impl Default for NetworkSnapshot {
    fn default() -> Self {
        Self {
            online: false,
            metered: false,
            saver: false,
            kind: None,
        }
    }
}

impl NetworkSnapshot {
    pub fn to_item(&self) -> Item {
        let kind_item = match self.kind.as_deref() {
            Some(k) if !k.is_empty() => k.try_fit().unwrap_or(Item::Nothing),
            _ => Item::Nothing,
        };
        assoc::Association::derive_iter([
            (fit!("online?"), self.online.fit()),
            (fit!("metered?"), self.metered.fit()),
            (fit!("saver?"), self.saver.fit()),
            (fit!("kind"), kind_item),
        ])
        .fit()
    }
}

/// Cross-platform power / battery snapshot.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PowerSnapshot {
    /// `"battery"`, `"ac"`, or `"unknown"`.
    pub source: String,
    /// Battery percentage `0..=100`, or `None` (`🔳`) on devices without a battery.
    pub level: Option<i64>,
    pub charging: bool,
    pub saver: bool,
}

impl Default for PowerSnapshot {
    fn default() -> Self {
        Self {
            source: "unknown".to_string(),
            level: None,
            charging: false,
            saver: false,
        }
    }
}

impl PowerSnapshot {
    pub fn to_item(&self) -> Item {
        let src = if self.source.is_empty() {
            fit!("unknown")
        } else {
            self.source.as_str().try_fit().unwrap_or_else(|_| fit!("unknown"))
        };
        let lvl = match self.level {
            Some(pct) => Item::Int(pct.clamp(0, 100)),
            None => Item::Nothing,
        };
        assoc::Association::derive_iter([
            (fit!("source"), src),
            (fit!("level"), lvl),
            (fit!("charging?"), self.charging.fit()),
            (fit!("saver?"), self.saver.fit()),
        ])
        .fit()
    }
}

struct TopicChannel {
    current: Item,
    subscribers: Vec<(flume::Sender<Item>, flume::Receiver<Item>)>,
}

impl TopicChannel {
    fn new(initial: Item) -> Self {
        Self {
            current: initial,
            subscribers: Vec::new(),
        }
    }

    fn subscribe(&mut self, topic: &'static str) -> Arc<WatchPipe> {
        // Prune dropped WatchPipes (only our internal clone of Receiver remains when count == 1).
        self.subscribers
            .retain(|(_, sub_rx)| sub_rx.receiver_count() > 1);

        let (tx, rx) = flume::bounded(1);
        let _ = tx.try_send(self.current.clone());
        self.subscribers.push((tx, rx.clone()));

        Arc::new(WatchPipe {
            topic,
            receiver: rx,
        })
    }

    fn publish(&mut self, next: Item) {
        if self.current == next {
            return;
        }
        self.current = next.clone();
        self.subscribers.retain(|(sub_tx, sub_rx)| {
            if sub_rx.receiver_count() <= 1 {
                return false;
            }
            // Coalesce any unread stale value so slow readers always observe latest state.
            let _ = sub_rx.try_recv();
            let _ = sub_tx.try_send(next.clone());
            true
        });
    }
}

/// Central hub holding latest OS snapshots and feeding `WatchPipe` subscribers.
pub struct PlatformStateHub {
    network: Mutex<TopicChannel>,
    power: Mutex<TopicChannel>,
    latest_net: Mutex<NetworkSnapshot>,
    latest_pow: Mutex<PowerSnapshot>,
}

impl std::fmt::Debug for PlatformStateHub {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("PlatformStateHub").finish()
    }
}

impl Default for PlatformStateHub {
    fn default() -> Self {
        Self::new(detect_initial_network(), detect_initial_power())
    }
}

impl PlatformStateHub {
    pub fn new(initial_net: NetworkSnapshot, initial_power: PowerSnapshot) -> Self {
        Self {
            network: Mutex::new(TopicChannel::new(initial_net.to_item())),
            power: Mutex::new(TopicChannel::new(initial_power.to_item())),
            latest_net: Mutex::new(initial_net),
            latest_pow: Mutex::new(initial_power),
        }
    }

    pub fn latest_network(&self) -> NetworkSnapshot {
        self.latest_net.lock().unwrap().clone()
    }

    pub fn latest_power(&self) -> PowerSnapshot {
        self.latest_pow.lock().unwrap().clone()
    }

    pub fn watch_network(&self) -> Arc<WatchPipe> {
        self.network.lock().unwrap().subscribe("network")
    }

    pub fn watch_power(&self) -> Arc<WatchPipe> {
        self.power.lock().unwrap().subscribe("power")
    }

    pub fn update_network(&self, snapshot: NetworkSnapshot) {
        *self.latest_net.lock().unwrap() = snapshot.clone();
        self.network.lock().unwrap().publish(snapshot.to_item());
    }

    pub fn update_power(&self, snapshot: PowerSnapshot) {
        *self.latest_pow.lock().unwrap() = snapshot.clone();
        self.power.lock().unwrap().publish(snapshot.to_item());
    }

    pub fn to_platform_assoc(&self) -> Item {
        let net_pipe = Item::Watch(self.watch_network());
        let pow_pipe = Item::Watch(self.watch_power());
        assoc::Association::derive_iter([
            (fit!("network"), net_pipe),
            (fit!("power"), pow_pipe),
        ])
        .fit()
    }
}

/// Readable watch-pipe: 1st `📤` yields the current snapshot immediately;
/// subsequent `📤`s await OS state changes (and work directly with `attend`).
#[derive(Debug)]
pub struct WatchPipe {
    pub topic: &'static str,
    pub receiver: flume::Receiver<Item>,
}

impl WatchPipe {
    pub fn representation(&self) -> Item {
        let topic_item: Item = self.topic.try_fit().unwrap_or_else(|_| fit!("unknown"));
        assoc::Association::derive_iter([
            (fit!("type"), fit!("pipe")),
            (fit!("endpoint"), fit!("platform")),
            (fit!("topic"), topic_item),
        ])
        .fit()
    }
}

#[cfg(all(target_os = "linux", not(target_os = "android")))]
pub fn detect_initial_network() -> NetworkSnapshot {
    use std::fs;
    use std::path::Path;

    let net_dir = Path::new("/sys/class/net");
    if let Ok(entries) = fs::read_dir(net_dir) {
        let mut found_online = false;
        let mut detected_kind: Option<String> = None;

        for entry in entries.flatten() {
            let name = entry.file_name().to_string_lossy().to_string();
            if name == "lo" || name.starts_with("docker") || name.starts_with("veth") {
                continue;
            }
            let oper = fs::read_to_string(entry.path().join("operstate"))
                .unwrap_or_default();
            if oper.trim() == "up" {
                found_online = true;
                let is_wifi = entry.path().join("wireless").exists();
                let is_wwan = name.starts_with("wwan") || name.starts_with("rmnet");
                if is_wifi {
                    detected_kind = Some("wifi".to_string());
                    break;
                } else if is_wwan {
                    detected_kind = Some("cellular".to_string());
                } else if detected_kind.is_none() {
                    detected_kind = Some("wired".to_string());
                }
            }
        }

        if found_online {
            let metered = detected_kind.as_deref() == Some("cellular");
            return NetworkSnapshot {
                online: true,
                metered,
                saver: false,
                kind: detected_kind,
            };
        }
    }

    NetworkSnapshot::default()
}

#[cfg(not(all(target_os = "linux", not(target_os = "android"))))]
pub fn detect_initial_network() -> NetworkSnapshot {
    NetworkSnapshot::default()
}

#[cfg(all(target_os = "linux", not(target_os = "android")))]
pub fn detect_initial_power() -> PowerSnapshot {
    use std::fs;
    use std::path::Path;

    let ps_dir = Path::new("/sys/class/power_supply");
    if let Ok(entries) = fs::read_dir(ps_dir) {
        let mut bat_level: Option<i64> = None;
        let mut charging = false;
        let mut ac_online = false;

        for entry in entries.flatten() {
            let p = entry.path();
            let supply_type = fs::read_to_string(p.join("type")).unwrap_or_default();
            match supply_type.trim() {
                "Battery" => {
                    if let Ok(cap_str) = fs::read_to_string(p.join("capacity")) {
                        if let Ok(cap) = cap_str.trim().parse::<i64>() {
                            bat_level = Some(cap);
                        }
                    }
                    let status = fs::read_to_string(p.join("status")).unwrap_or_default();
                    if status.trim().eq_ignore_ascii_case("charging") {
                        charging = true;
                    }
                }
                "Mains" | "USB" => {
                    if fs::read_to_string(p.join("online"))
                        .unwrap_or_default()
                        .trim()
                        == "1"
                    {
                        ac_online = true;
                    }
                }
                _ => {}
            }
        }

        if let Some(level) = bat_level {
            return PowerSnapshot {
                source: if ac_online && !charging {
                    "ac".to_string()
                } else {
                    "battery".to_string()
                },
                level: Some(level),
                charging,
                saver: false,
            };
        } else if ac_online {
            return PowerSnapshot {
                source: "ac".to_string(),
                level: None,
                charging: false,
                saver: false,
            };
        }
    }

    PowerSnapshot {
        source: "ac".to_string(),
        level: None,
        charging: false,
        saver: false,
    }
}

#[cfg(not(all(target_os = "linux", not(target_os = "android"))))]
pub fn detect_initial_power() -> PowerSnapshot {
    PowerSnapshot::default()
}
