use purust_core::CancelToken;
use std::future::Future;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

pub struct CancelFlag {
    flag: AtomicBool,
}

pub struct OrderedQueue {
    items: Mutex<Vec<String>>,
}

pub fn newFlag() -> CancelFlag {
    CancelFlag { flag: AtomicBool::new(false) }
}

pub fn readFlag(flag: &CancelFlag) -> bool {
    flag.flag.load(Ordering::Acquire)
}

pub fn newQueue() -> OrderedQueue {
    OrderedQueue { items: Mutex::new(Vec::new()) }
}

pub async fn greetAsync(name: &str) -> Result<String, String> {
    tokio::task::yield_now().await;
    if name == "fail" {
        Err("async-boom".to_owned())
    } else {
        Ok(format!("async:{name}"))
    }
}

pub async fn asyncNoErr(n: i64) -> i64 {
    tokio::task::yield_now().await;
    n * 2
}

// Non-async EffectFnAff runs synchronously via from_sync_with (zero Tokio spawn)
pub fn fastSyncAff(s: &str) -> String {
    format!("sync:{s}")
}

// Synchronous pre-spawn enqueueing (Postgres dedicated connection pattern)
pub fn orderedPush(
    queue: &OrderedQueue,
    label: &str,
) -> impl Future<Output = Result<String, String>> + Send + 'static {
    let seq = {
        let mut items = queue.items.lock().unwrap();
        items.push(label.to_owned());
        format!("{}:{}", items.len(), label)
    };
    async move {
        tokio::task::yield_now().await;
        Ok(seq)
    }
}

// Cooperative cancellation with leading CancelToken
pub async fn waitCoopCancel(token: CancelToken, flag: Arc<CancelFlag>) -> Result<String, String> {
    token.cancelled().await;
    flag.flag.store(true, Ordering::Release);
    Err("coop-cancelled".to_owned())
}

// Leak-free cooperative async cleanup with standard tokio::sync::oneshot::Receiver<()>
pub async fn waitCoopOneshot(
    cancel: tokio::sync::oneshot::Receiver<()>,
    flag: Arc<CancelFlag>,
) -> Result<String, String> {
    let _ = cancel.await;
    tokio::task::yield_now().await;
    flag.flag.store(true, Ordering::Release);
    Err("oneshot-cancelled".to_owned())
}

// Leak-free cooperative polling with pure Rust std Arc<AtomicBool>
pub async fn waitCoopAtomic(
    cancelled: Arc<AtomicBool>,
    flag: Arc<CancelFlag>,
) -> Result<String, String> {
    while !cancelled.load(Ordering::Acquire) {
        tokio::time::sleep(std::time::Duration::from_millis(2)).await;
    }
    flag.flag.store(true, Ordering::Release);
    Err("atomic-cancelled".to_owned())
}

// Automatic cancellation via Tokio abort() (Drop guard fires when aborted)
pub async fn waitAutoAbort(flag: Arc<CancelFlag>) -> Result<String, String> {
    struct DropGuard(Arc<CancelFlag>);
    impl Drop for DropGuard {
        fn drop(&mut self) {
            self.0.flag.store(true, Ordering::Release);
        }
    }
    let _guard = DropGuard(flag);
    std::future::pending::<()>().await;
    Ok("never".to_owned())
}

// Background event stream delivering serially on the Aff microtask checkpoint
pub async fn startStream(
    items: Vec<String>,
    on_item: impl Fn(&str) + Send + Sync + 'static,
) -> Result<(), purust_core::Error> {
    let on_item = Arc::new(on_item);
    purust_core::aff::spawn_background(async move {
        for item in items {
            tokio::task::yield_now().await;
            let cb = on_item.clone();
            purust_core::aff::run_on_microtask(move || cb(&item)).await?;
        }
        Ok::<(), purust_core::Error>(())
    });
    Ok(())
}

// Verify callback exception aborts BEFORE post-callback step (ack semantics)
pub async fn startStreamCountAck(
    items: Vec<String>,
    acked_after_throw: Arc<CancelFlag>,
    on_item: impl Fn(&str) + Send + Sync + 'static,
) -> Result<(), purust_core::Error> {
    let on_item = Arc::new(on_item);
    purust_core::aff::spawn_background(async move {
        for item in items {
            tokio::task::yield_now().await;
            let is_poison = item == "poison";
            let cb = on_item.clone();
            if purust_core::aff::run_on_microtask(move || cb(&item)).await.is_err() {
                // Exception caught before ack! Exit cleanly without setting flag.
                return Ok::<(), purust_core::Error>(());
            }
            if is_poison {
                acked_after_throw.flag.store(true, Ordering::Release);
            }
        }
        Ok::<(), purust_core::Error>(())
    });
    Ok(())
}
