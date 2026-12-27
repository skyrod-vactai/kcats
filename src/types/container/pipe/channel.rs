use crate::axiom;
use crate::derivation::*;
use crate::fit;
use crate::types::container as coll;
use crate::types::container::error::Error;
use crate::types::container::pipe::FutureTake;
use crate::types::container::{associative as assoc, environment::Environment, error, pipe};
use crate::types::number::Int;
use crate::types::{self, Item};

use flume;
use std::future;
use std::pin::Pin;
use std::ptr;
use std::sync::atomic::{AtomicUsize, Ordering};
use tokio::task::JoinHandle;
use tokio::time::{sleep, Duration};

#[derive(Debug, Clone)]
// Use Option because we want to be able to drop senders/receivers to
// close the channel
pub struct Handoff<T> {
    pub receiver: Option<flume::Receiver<T>>,
    pub sender: Option<flume::Sender<T>>,
    pub bidirectional: bool,
    pub id: usize,
}

impl<T> PartialEq for Handoff<T> {
    fn eq(&self, other: &Self) -> bool {
        match (&self.receiver, &other.receiver, &self.sender, &other.sender) {
            (Some(sr), Some(or), Some(ss), Some(os)) => {
                (ptr::eq(&sr, &or) && ptr::eq(&ss, &os)) || self.id == other.id
            }
            (None, None, Some(_), Some(_)) => self.id == other.id,
            _ => false,
        }
    }
}

static ID: AtomicUsize = AtomicUsize::new(0);

impl FutureTake for Handoff<Item> {
    type Item = Item;
    fn take_future<'a>(
        &'a mut self,
    ) -> Pin<Box<dyn std::future::Future<Output = Result<Option<Self::Item>, Error>> + Send + 'a>>
    {
        // println!(
        //     "Taking from channel: {:?} on {:?}",
        //     self,
        //     thread::current().id()
        // );
        if !self.bidirectional {
            self.close_put();
        }
        if let Some(ch) = self.receiver.clone() {
            Box::pin(async move { ch.recv_async().await.map(Some).or_else(|_| Ok(None)) })
        } else {
            Box::pin(future::ready(Ok(None)))
        }
    }
}

impl Handoff<Item> {
    pub fn new(bidirectional: bool) -> Handoff<Item> {
        let (sender, receiver) = flume::bounded::<Item>(0);
        let id = ID.fetch_add(1, Ordering::Relaxed);
        Handoff::<Item> {
            sender: Some(sender),
            receiver: Some(receiver),
            bidirectional,
            id,
        }
    }

    pub fn unbounded_sink() -> (Handoff<Item>, flume::Receiver<Item>) {
        let (sender, receiver) = flume::unbounded::<Item>();
        let id = ID.fetch_add(1, Ordering::Relaxed);
        (
            Handoff::<Item> {
                sender: Some(sender),
                receiver: None,
                bidirectional: false,
                id,
            },
            receiver,
        )
    }

    /// Creates a full-duplex `Handoff` endpoint:
    /// - `kcats` `📮` sends outbound items to `outbound_rx`.
    /// - Host pushes incoming items to `inbound_tx` (`kcats` `📤` / `attend` reads them via `receiver`).
    pub fn duplex_endpoint() -> (
        Handoff<Item>,
        flume::Receiver<Item>,
        flume::Sender<Item>,
        flume::Receiver<Item>,
    ) {
        let (out_tx, out_rx) = flume::unbounded::<Item>();
        let (in_tx, in_rx) = flume::bounded::<Item>(64);
        let in_drain = in_rx.clone();
        let id = ID.fetch_add(1, Ordering::Relaxed);
        (
            Handoff::<Item> {
                sender: Some(out_tx),
                receiver: Some(in_rx),
                bidirectional: true,
                id,
            },
            out_rx,
            in_tx,
            in_drain,
        )
    }

    pub fn put(&mut self, i: Item) -> types::Sometime<'static, Result<(), error::Error>> {
        // println!(
        //     "Putting into channel: {} into {:?} on {:?}",
        //     i.clone(),
        //     self,
        //     thread::current().id()
        // );
        if !self.bidirectional {
            self.close_take()
        };
        if let Some(ch) = self.sender.clone() {
            if axiom::is_truthy(&i) {
                types::Sometime::Future(Box::pin(async move {
                    ch.send_async(i)
                        .await
                        .map_err(|_| pipe::closed_error(false))
                }))
            } else {
                // If we're putting 'nothing', that indicates end of
                // input, so we drop the sender.
                self.close_put();
                types::Sometime::Now(Ok(()))
            }
        } else {
            types::Sometime::Now(Err(pipe::closed_error(false)))
        }
    }

    pub fn close_take(&mut self) {
        if self.receiver.is_some() {
            //println!("Dropping receiver");
            self.receiver = None;
        }
    }

    pub fn close_put(&mut self) {
        if self.sender.is_some() {
            //println!("Dropping sender");
            self.sender = None;
        }
    }
}

impl crate::serialize::Display for Handoff<Item> {
    fn representation(&self) -> Item {
        let mut props = [
            (fit!("type"), fit!("pipe")),
            (
                fit!("senders"),
                self.sender
                    .as_ref()
                    .map(|s| s.sender_count() as Int)
                    .unwrap_or_default()
                    .fit(),
            ),
            (
                fit!("receivers"),
                self.receiver
                    .as_ref()
                    .map(|s| s.receiver_count() as Int)
                    .unwrap_or_default()
                    .fit(),
            ),
            (
                fit!("endpoint"),
                assoc::Association::derive_iter([(fit!("handoff"), (self.id as Int).fit())]).fit(),
            ),
        ]
        .to_vec();

        if self.sender.is_some() {
            props.push((fit!("in"), fit!("item")));
            props.push((
                fit!("capacity"),
                (self.sender.as_ref().unwrap().capacity().unwrap_or_default() as Int).fit(),
            ));
        }
        if self.receiver.is_some() {
            props.push((fit!("out"), fit!("item")));
            props.push((
                fit!("capacity"),
                (self
                    .receiver
                    .as_ref()
                    .unwrap()
                    .capacity()
                    .unwrap_or_default() as Int)
                    .fit(),
            ));
        }

        assoc::Association::derive_iter(props).fit()
    }
}

pub fn handoff(env: &mut Environment) -> types::StepResult {

    env.push(pipe::Tunnel::Handoff(Box::new(Handoff::new(false))));
    types::StepResult::Done
}

impl From<flume::RecvError> for error::Error {
    fn from(_: flume::RecvError) -> Self {
        pipe::closed_error(false) // todo fix this
    }
}

impl From<flume::SendError<Item>> for error::Error {
    fn from(_: flume::SendError<Item>) -> Self {
        pipe::closed_error(false)
    }
}

enum AttendOp {
    Send(flume::Sender<Item>, Item),
    Receive(flume::Receiver<Item>),
}

/// Asynchronous multi-pipe multiplexor (`attend`): takes a list of pipes (receive)
/// or `[handoff item]` pairs (send), yields cooperatively on the async runtime, and
/// pushes `[ready_pipe item_or_nothing]` (or `ready_pipe` for sends).
pub fn attend(env: &mut Environment) -> types::StepResult {
    let Some(tos) = env.stack.pop_front() else {
        env.push_err(error::Error::stack_underflow());
        return types::StepResult::Done;
    };
    let l = match coll::List::try_derive(tos) {
        Ok(l) => l,
        Err(e) => {
            env.push_err(e);
            return types::StepResult::Done;
        }
    };
    if l.is_empty() {
        env.push_err(error::Error::short_list(1));
        return types::StepResult::Done;
    }
    let original = l.clone();

    let ops = match l
        .iter()
        .cloned()
        .map(|i| match i {
            Item::Handoff(p) => p
                .receiver
                .ok_or_else(|| pipe::closed_error(false))
                .map(AttendOp::Receive),

            // Start timer pipes immediately before registering receive futures.
            Item::Timer(t) => {
                let mut t = t.clone();
                t.start();
                Ok(AttendOp::Receive(t.receiver.unwrap()))
            }
            Item::Watch(w) => Ok(AttendOp::Receive(w.receiver.clone())),
            Item::Task(t) => Ok(AttendOp::Receive(t.receiver.clone())),
            #[cfg(feature = "database")]
            Item::GraphWatch(g) => Ok(AttendOp::Receive(g.receiver.clone())),
            i => {
                let pair = coll::List::try_derive(i)?;
                let p = pair.front();
                let val = pair.get(1);
                match (p, val) {
                    (Some(Item::Handoff(p)), Some(val)) => p
                        .sender
                        .clone()
                        .ok_or_else(|| pipe::closed_error(true))
                        .map(|s| AttendOp::Send(s, val.clone())),
                    (Some(p), Some(_)) => Err(error::Error::expected(fit!("handoff"), p.clone())),
                    _ => Err(error::Error::short_list(2)),
                }
            }
        })
        .collect::<Result<Vec<AttendOp>, error::Error>>()
    {
        Ok(ops) => ops,
        Err(e) => {
            env.push_err(e);
            return types::StepResult::Done;
        }
    };

    let mut env_owned = std::mem::replace(env, Environment::empty());
    types::StepResult::Async(Box::pin(async move {
        // Flush any task woken into the current Tokio worker's LIFO slot before awaiting.
        if tokio::runtime::Handle::try_current().is_ok() {
            tokio::task::yield_now().await;
        }

        if !ops.iter().any(|op| matches!(op, AttendOp::Send(..))) {
            let futs: Vec<Pin<Box<dyn future::Future<Output = (Item, usize)> + Send>>> = ops
                .into_iter()
                .enumerate()
                .map(|(idx, op)| match op {
                    AttendOp::Receive(r) => {
                        let fut: Pin<Box<dyn future::Future<Output = (Item, usize)> + Send>> =
                            Box::pin(async move {
                                let item = r.into_recv_async().await.unwrap_or_default();
                                (item, idx)
                            });
                        fut
                    }
                    AttendOp::Send(..) => unreachable!(),
                })
                .collect();
            let ((item, idx), _, _) = futures::future::select_all(futs).await;
            let selected = original.get(idx).unwrap().clone();
            let out: Item = coll::List::derive_iter(vec![selected, item]).fit();
            env_owned.push(out);
            return env_owned;
        }

        let run_selector = move || -> (Result<Option<Item>, error::Error>, usize) {
            let mut selector = flume::Selector::new();
            for (idx, op) in ops.iter().enumerate() {
                match op {
                    AttendOp::Receive(r) => {
                        selector = selector.recv(r, move |res| match res {
                            Ok(v) => (Ok(Some(v)), idx),
                            Err(_) => (Ok(Some(Item::default())), idx),
                        });
                    }
                    AttendOp::Send(s, i) => {
                        selector = selector.send(s, i.clone(), move |res| {
                            (res.map(|_| None).map_err(error::Error::from), idx)
                        });
                    }
                }
            }
            selector.wait()
        };

        let (res, idx) = if tokio::runtime::Handle::try_current().is_ok() {
            tokio::task::spawn_blocking(run_selector).await.unwrap()
        } else {
            run_selector()
        };

        let selected = original.get(idx).unwrap().clone();
        match res {
            Ok(Some(i)) => {
                let l: Item = coll::List::derive_iter(vec![selected, i]).fit();
                env_owned.push(l);
            }
            Ok(None) => env_owned.push(selected),
            Err(e) => env_owned.push_err(e),
        }
        env_owned
    }))
}

impl TryDerive<Item> for Handoff<Item> {
    fn try_derive(i: Item) -> Result<Self, Error> {
        match i {
            Item::Handoff(p) => Ok(*p),
            i => Err(Error::expected(fit!("handoff"), i)),
        }
    }
}

// drop the receiver side of the handoff and return the handoff item
pub fn sender(i: Item) -> axiom::ItemResult {
    let mut h = Handoff::try_derive(i).map_err(Error::derive)?;
    h.close_take();
    Ok(Item::Handoff(Box::new(h)))
}

// drop the sender side of the handoff and return the handoff item
pub fn receiver(i: Item) -> axiom::ItemResult {
    let mut h = Handoff::try_derive(i).map_err(Error::derive)?;
    h.close_put();
    Ok(Item::Handoff(Box::new(h)))
}

#[derive(Debug)]
pub struct Timer {
    receiver: Option<flume::Receiver<Item>>,
    handle: Option<JoinHandle<()>>,
    duration: Duration,
}

// Cloning a timeout makes a new one, clears state
impl Clone for Timer {
    fn clone(&self) -> Self {
        Self {
            receiver: None,
            handle: None,
            duration: self.duration,
        }
    }
}
impl FutureTake for Timer {
    type Item = Item;
    fn take_future<'a>(
        &'a mut self,
    ) -> Pin<Box<dyn std::future::Future<Output = Result<Option<Self::Item>, Error>> + Send + 'a>>
    {
        self.start();
        let receiver = self.receiver.clone().unwrap();
        Box::pin(async move {
            //println!("Receiving");
            receiver.recv_async().await.map(Some).or_else(|_| Ok(None))
        })
    }
}

impl Timer {
    fn new(duration: Duration) -> Timer {
        Timer {
            receiver: None,
            handle: None,
            duration,
        }
    }

    fn start(&mut self) {
        if self.handle.is_none() {
            let (sender, receiver) = flume::bounded(1);
            let duration = self.duration;
            self.receiver = Some(receiver);
            self.handle = Some(tokio::spawn(async move {
                sleep(duration).await;
                //TODO handle error condition on send
                let _ = sender.send(Item::default());
            }));
        }
    }
}

impl Derive<Timer> for Item {
    fn derive(t: Timer) -> Self {
        Item::Timer(Box::new(t))
    }
}

impl crate::serialize::Display for Timer {
    fn representation(&self) -> Item {
        assoc::Association::derive_iter([
            (fit!("type"), fit!("pipe")),
            (fit!("timeout"), (self.duration.as_millis() as Int).fit()),
        ])
        .fit()
    }
}

pub fn timer(i: Item) -> axiom::ItemResult {
    let ms = Int::try_derive(i).map_err(Error::derive)?;
    //TODO: check for negative values
    Ok(Timer::new(Duration::from_millis(ms as u64)).fit())
}
