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

// Case B1 async: &mut AsyncClient in async fn -> tokio::sync::Mutex + try_lock in sync fn
pub struct AsyncClient {
    count: i64,
}

pub fn newAsyncClient(initial: i64) -> AsyncClient {
    AsyncClient { count: initial }
}

pub async fn asyncStep(c: &mut AsyncClient, delta: i64) -> Result<i64, String> {
    tokio::task::yield_now().await;
    c.count += delta;
    Ok(c.count)
}

pub fn peekAsyncClientSync(c: &AsyncClient) -> i64 {
    c.count
}

pub async fn asyncMerge(dst: &mut AsyncClient, src: &AsyncClient) -> Result<i64, String> {
    tokio::task::yield_now().await;
    dst.count += src.count;
    Ok(dst.count)
}

// Case B2 async: &mut Tx in async fn + by-value commit/rollback -> tokio::sync::Mutex<Option<Tx>>
pub struct Tx {
    queries: Vec<String>,
    rollback_flag: Arc<CancelFlag>,
}

pub fn beginTx(flag: Arc<CancelFlag>) -> Tx {
    Tx { queries: Vec::new(), rollback_flag: flag }
}

pub async fn queryTx(tx: &mut Tx, sql: &str) -> Result<String, String> {
    tokio::task::yield_now().await;
    tx.queries.push(sql.to_owned());
    Ok(format!("ok:{sql}"))
}

pub async fn slowQueryTx(tx: &mut Tx) -> Result<String, String> {
    tx.queries.push("slow".to_owned());
    std::future::pending::<()>().await;
    Ok("never".to_owned())
}

pub async fn commitTx(tx: Tx) -> Result<String, String> {
    tokio::task::yield_now().await;
    Ok(tx.queries.join(";"))
}

pub async fn rollbackTx(tx: Tx) -> Result<(), String> {
    tokio::task::yield_now().await;
    tx.rollback_flag.flag.store(true, Ordering::Release);
    Ok(())
}

// Case B2 async consume-only: sync &mut + async by-value consume -> std::sync::Mutex (released before .await)
pub struct CommitOnlyTx {
    label: String,
}

pub fn newCommitOnly(label: &str) -> CommitOnlyTx {
    CommitOnlyTx { label: label.to_owned() }
}

pub fn appendCommitOnly(tx: &mut CommitOnlyTx, part: &str) {
    tx.label.push_str(part);
}

pub async fn finishCommitOnly(tx: CommitOnlyTx) -> Result<String, String> {
    tokio::task::yield_now().await;
    Ok(tx.label)
}

type BoxError = Box<dyn std::error::Error + Send + Sync>;
type BoxFuture<T> = std::pin::Pin<Box<dyn Future<Output = T> + Send>>;
type Opaque = Box<dyn std::any::Any + Send + Sync>;

// Leak-free background stream: async microtask callback + returned background Future
pub async fn startStreamIdiomatic(
    items: Vec<String>,
    on_item: impl Fn(String) -> BoxFuture<Result<(), String>> + Send + Sync + 'static,
) -> Result<BoxFuture<Result<(), BoxError>>, String> {
    let on_item = Arc::new(on_item);
    Ok(Box::pin(async move {
        for item in items {
            tokio::task::yield_now().await;
            on_item(item).await?;
        }
        Ok(())
    }))
}

pub async fn startStreamIdiomaticAck(
    items: Vec<String>,
    acked_after_throw: Arc<CancelFlag>,
    on_item: impl Fn(String) -> BoxFuture<Result<(), String>> + Send + Sync + 'static,
) -> Result<BoxFuture<Result<(), BoxError>>, String> {
    let on_item = Arc::new(on_item);
    Ok(Box::pin(async move {
        for item in items {
            tokio::task::yield_now().await;
            let is_poison = item == "poison";
            if on_item(item).await.is_err() {
                return Ok(());
            }
            if is_poison {
                acked_after_throw.flag.store(true, Ordering::Release);
            }
        }
        Ok(())
    }))
}

// Non-async fn returning Pin<Box<dyn Future<Output = Result<String, String>> + Send>>
pub fn boxedFuturePush(
    queue: &OrderedQueue,
    label: &str,
) -> BoxFuture<Result<String, String>> {
    let seq = {
        let mut items = queue.items.lock().unwrap();
        items.push(label.to_owned());
        format!("box:{}:{}", items.len(), label)
    };
    Box::pin(async move {
        tokio::task::yield_now().await;
        Ok(seq)
    })
}

// Threaded Arc<dyn Fn(Box<dyn Any + Send + Sync>) -> Box<dyn Any + Send + Sync> + Send + Sync>
pub fn routeAny(
    handler: Arc<dyn Fn(Opaque) -> Opaque + Send + Sync>,
    payload: Opaque,
) -> Opaque {
    handler(payload)
}
