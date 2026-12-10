use crate::axiom::eval;
use crate::derivation::*;
use crate::fit;
use crate::list;
use crate::serialize::Emit;
use crate::types::container::associative as assoc;
use crate::types::container::environment::Environment;
use crate::types::Item;
use std::sync::atomic::{AtomicU64, AtomicU8, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{SystemTime, UNIX_EPOCH};
use tokio::task::AbortHandle;

static NEXT_TASK_ID: AtomicU64 = AtomicU64::new(1);

pub const STATUS_RUNNING: u8 = 0;
pub const STATUS_FINISHED: u8 = 1;
pub const STATUS_ERRORED: u8 = 2;
pub const STATUS_HALTED: u8 = 3;

/// Handle pipe for an animated `kcats` background `Environment`.
///
/// - `📤` (`take_future`) awaits completion and yields the final `Environment` once
///   (and `🔳` thereafter, or immediately `🔳` if halted).
/// - `attend` / `select` can wait on any number of `TaskPipe`s alongside timers and handoffs.
/// - Dropping the last `Arc<TaskPipe>` (`🗑️` / `close`) or calling `halt` aborts the underlying
///   Tokio task immediately, cleaning up any pipes/sockets owned exclusively by that task.
#[derive(Debug)]
pub struct TaskPipe {
    pub id: u64,
    pub label: String,
    pub started_unix_ms: i64,
    pub status: Arc<AtomicU8>,
    pub last_error: Arc<Mutex<Option<Item>>>,
    pub receiver: flume::Receiver<Item>,
    sender_slot: Arc<Mutex<Option<flume::Sender<Item>>>>,
    abort_handle: AbortHandle,
}

impl TaskPipe {
    pub fn spawn(inner: Environment) -> Arc<Self> {
        let id = NEXT_TASK_ID.fetch_add(1, Ordering::Relaxed);
        let raw_prog: Item = inner.program.clone().fit();
        let prog_str = raw_prog.emit().replace('\n', " ");
        let collapsed = prog_str.split_whitespace().collect::<Vec<_>>().join(" ");
        let label = if collapsed.chars().count() > 72 {
            let prefix: String = collapsed.chars().take(71).collect();
            format!("{}…", prefix)
        } else if collapsed.is_empty() {
            "🔳".to_string()
        } else {
            collapsed
        };

        let started_unix_ms = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map(|d| d.as_millis() as i64)
            .unwrap_or(0);

        let (tx, rx) = flume::bounded::<Item>(1);
        let sender_slot = Arc::new(Mutex::new(Some(tx)));
        let status = Arc::new(AtomicU8::new(STATUS_RUNNING));
        let last_error = Arc::new(Mutex::new(None));

        let status_bg = Arc::clone(&status);
        let err_bg = Arc::clone(&last_error);
        let sender_bg = Arc::clone(&sender_slot);
        #[cfg(feature = "database")]
        let inherited_db = super::db::current_scoped_db_path();
        #[cfg(feature = "database")]
        let inherited_persona = super::db::current_scoped_persona_root();
        #[cfg(feature = "database")]
        let inherited_writer = super::p2p::current_scoped_writer_root();

        let join = tokio::spawn(async move {
            #[cfg(feature = "database")]
            let finished = {
                let fut = async move {
                    if let Some(db_p) = inherited_db {
                        super::db::with_scoped_db_path(db_p, eval(inner)).await
                    } else {
                        eval(inner).await
                    }
                };
                super::db::with_scoped_persona_root(
                    inherited_persona,
                    super::p2p::with_scoped_writer_root(inherited_writer, fut),
                )
                .await
            };
            #[cfg(not(feature = "database"))]
            let finished = eval(inner).await;
            let top_err = finished.stack.front().and_then(|item| {
                if matches!(item, Item::Error(_)) {
                    Some(item.clone())
                } else {
                    None
                }
            });

            if let Some(err_item) = top_err {
                if let Ok(mut g) = err_bg.lock() {
                    *g = Some(err_item);
                }
                let _ = status_bg.compare_exchange(
                    STATUS_RUNNING,
                    STATUS_ERRORED,
                    Ordering::SeqCst,
                    Ordering::SeqCst,
                );
            } else {
                let _ = status_bg.compare_exchange(
                    STATUS_RUNNING,
                    STATUS_FINISHED,
                    Ordering::SeqCst,
                    Ordering::SeqCst,
                );
            }

            let tx_opt = sender_bg.lock().ok().and_then(|mut g| g.take());
            if let Some(tx) = tx_opt {
                let _ = tx.send(Item::derive(finished));
            }
        });

        Arc::new(Self {
            id,
            label,
            started_unix_ms,
            status,
            last_error,
            receiver: rx,
            sender_slot,
            abort_handle: join.abort_handle(),
        })
    }

    pub fn halt(&self) -> bool {
        if let Ok(mut g) = self.sender_slot.lock() {
            g.take();
        }
        self.abort_handle.abort();
        self.status
            .compare_exchange(
                STATUS_RUNNING,
                STATUS_HALTED,
                Ordering::SeqCst,
                Ordering::SeqCst,
            )
            .is_ok()
    }

    pub fn status_str(&self) -> &'static str {
        match self.status.load(Ordering::SeqCst) {
            STATUS_RUNNING => "running",
            STATUS_FINISHED => "finished",
            STATUS_ERRORED => "errored",
            STATUS_HALTED => "halted",
            _ => "unknown",
        }
    }

    pub fn representation(&self) -> Item {
        let status_item: Item = match self.status.load(Ordering::SeqCst) {
            STATUS_RUNNING => fit!("running"),
            STATUS_FINISHED => fit!("finished"),
            STATUS_ERRORED => fit!("errored"),
            STATUS_HALTED => fit!("halted"),
            _ => fit!("unknown"),
        };
        let label_item: Item = self.label.clone().fit();
        let task_word: Item = fit!("task");
        let id_item: Item = (self.id as i64).fit();
        let inner_endpoint: Item = list![task_word, id_item].fit();
        let endpoint_item: Item = list![inner_endpoint].fit();

        let mut pairs: Vec<(assoc::KeyItem, Item)> = vec![
            (fit!("type"), fit!("pipe")),
            (fit!("endpoint"), endpoint_item),
            (fit!("status"), status_item),
            (fit!("out"), fit!("environment")),
            (fit!("label"), label_item),
            (fit!("started"), (self.started_unix_ms).fit()),
        ];
        if let Ok(g) = self.last_error.lock() {
            if let Some(err_item) = g.as_ref() {
                pairs.push((fit!("error"), err_item.clone()));
            }
        }
        assoc::Association::derive_iter(pairs).fit()
    }
}

impl Drop for TaskPipe {
    fn drop(&mut self) {
        if let Ok(mut g) = self.sender_slot.lock() {
            g.take();
        }
        self.abort_handle.abort();
    }
}
