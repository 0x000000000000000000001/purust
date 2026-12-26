use purust_core::{Func1, Func2, RawString, Value};
use rustc_hash::FxHashMap;
use sha2::{Digest, Sha256};
use std::borrow::Cow;
use std::cell::UnsafeCell;
use std::collections::HashSet;
use std::fmt::Write as _;
use std::io::Write as _;
use std::ops::{Deref, DerefMut};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{mpsc, Arc, Condvar, Mutex};
use std::time::UNIX_EPOCH;
use unicode_general_category::{get_general_category, GeneralCategory};

// -----------------------------------------------------------------------------
// Fast uncontended spinlock for per-module handles (avoids pthread overhead)
// -----------------------------------------------------------------------------

struct SpinLock<T> {
    locked: AtomicBool,
    data: UnsafeCell<T>,
}

unsafe impl<T: Send> Send for SpinLock<T> {}
unsafe impl<T: Send> Sync for SpinLock<T> {}

struct SpinGuard<'a, T> {
    lock: &'a SpinLock<T>,
}

impl<T> SpinLock<T> {
    #[inline(always)]
    fn new(val: T) -> Self {
        Self {
            locked: AtomicBool::new(false),
            data: UnsafeCell::new(val),
        }
    }
    #[inline(always)]
    fn lock(&self) -> SpinGuard<'_, T> {
        while self
            .locked
            .compare_exchange_weak(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            std::hint::spin_loop();
        }
        SpinGuard { lock: self }
    }
}

impl<T> Deref for SpinGuard<'_, T> {
    type Target = T;
    #[inline(always)]
    fn deref(&self) -> &T {
        unsafe { &*self.lock.data.get() }
    }
}

impl<T> DerefMut for SpinGuard<'_, T> {
    #[inline(always)]
    fn deref_mut(&mut self) -> &mut T {
        unsafe { &mut *self.lock.data.get() }
    }
}

impl<T> Drop for SpinGuard<'_, T> {
    #[inline(always)]
    fn drop(&mut self) {
        self.lock.locked.store(false, Ordering::Release);
    }
}

#[inline(always)]
fn push_i64(dst: &mut String, n: i64) {
    let mut buf = [0u8; 24];
    let mut pos = buf.len();
    let neg = n < 0;
    let mut u = if neg { n.wrapping_neg() as u64 } else { n as u64 };
    if u == 0 {
        dst.push('0');
        return;
    }
    while u > 0 {
        pos -= 1;
        buf[pos] = b'0' + (u % 10) as u8;
        u /= 10;
    }
    if neg {
        pos -= 1;
        buf[pos] = b'-';
    }
    dst.push_str(unsafe { std::str::from_utf8_unchecked(&buf[pos..]) });
}

// -----------------------------------------------------------------------------
// Persistent global worker pool (32 MiB stacks, P-core sized, zero pthread churn)
// -----------------------------------------------------------------------------

fn perf_core_count() -> usize {
    #[cfg(target_os = "macos")]
    {
        unsafe extern "C" {
            fn sysctlbyname(
                name: *const i8,
                oldp: *mut std::ffi::c_void,
                oldlenp: *mut usize,
                newp: *const std::ffi::c_void,
                newlen: usize,
            ) -> i32;
        }
        let mut val: u32 = 0;
        let mut len = std::mem::size_of::<u32>();
        let rc = unsafe {
            sysctlbyname(
                b"hw.perflevel0.physicalcpu\0".as_ptr() as *const i8,
                (&mut val as *mut u32).cast(),
                &mut len,
                std::ptr::null(),
                0,
            )
        };
        if rc == 0 && val > 0 {
            return val as usize;
        }
    }
    std::thread::available_parallelism()
        .map(|p| p.get())
        .unwrap_or(1)
}

struct PoolJob {
    func: *const (dyn Fn(usize) + Sync),
    workers: usize,
    done_lock: *const Mutex<usize>,
    done_cv: *const Condvar,
    panic: *const Mutex<Option<Box<dyn std::any::Any + Send>>>,
}

unsafe impl Send for PoolJob {}

struct PoolState {
    epoch: u64,
    job: Option<PoolJob>,
}

struct MuWorkerPool {
    num_workers: usize,
    dispatch_lock: Mutex<()>,
    state: Arc<(Mutex<PoolState>, Condvar)>,
}

std::thread_local! {
    static IN_MU_POOL: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

static MU_POOL: std::sync::OnceLock<MuWorkerPool> = std::sync::OnceLock::new();
static BATCH_IMMORTAL: AtomicBool = AtomicBool::new(false);

unsafe extern "C" {
    fn mi_option_get(option: std::ffi::c_int) -> std::ffi::c_long;
    fn mi_collect(force: bool);
}

pub fn enableBatchMode() {
    let enabled = std::env::var("MU_NO_IMMORTAL").ok().as_deref() != Some("1");
    BATCH_IMMORTAL.store(enabled, Ordering::Relaxed);
}

impl MuWorkerPool {
    fn global() -> &'static Self {
        MU_POOL.get_or_init(|| {
            let num_workers = std::env::var("MU_WORKERS")
                .ok()
                .and_then(|s| s.parse::<usize>().ok())
                .filter(|&n| n >= 1)
                .unwrap_or_else(perf_core_count);
            let state = Arc::new((
                Mutex::new(PoolState { epoch: 0, job: None }),
                Condvar::new(),
            ));
            let stack_size = std::env::var("PURUST_WORKER_STACK_SIZE")
                .ok()
                .or_else(|| std::env::var("PURUST_STACK_SIZE").ok())
                .and_then(|value| value.parse::<usize>().ok())
                .filter(|&size| size >= 64 * 1024)
                .unwrap_or(128 * 1024 * 1024);
            for wid in 0..num_workers {
                let st = Arc::clone(&state);
                std::thread::Builder::new()
                    .name(format!("purust-mu-{wid}"))
                    .stack_size(stack_size)
                    .spawn(move || {
                        IN_MU_POOL.with(|c| c.set(true));
                        let mut seen_epoch = 0u64;
                        let (lock, cv) = &*st;
                        loop {
                            let job = {
                                let mut g = lock.lock().unwrap();
                                while g.epoch == seen_epoch {
                                    g = cv.wait(g).unwrap();
                                }
                                seen_epoch = g.epoch;
                                match g.job.as_ref() {
                                    Some(j) if wid < j.workers => Some(PoolJob {
                                        func: j.func,
                                        workers: j.workers,
                                        done_lock: j.done_lock,
                                        done_cv: j.done_cv,
                                        panic: j.panic,
                                    }),
                                    _ => None,
                                }
                            };
                            if let Some(j) = job {
                                let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(
                                    || unsafe { (&*j.func)(wid) },
                                ));
                                if let Err(p) = res {
                                    let mut pg = unsafe { (&*j.panic).lock().unwrap() };
                                    if pg.is_none() {
                                        *pg = Some(p);
                                    }
                                }
                                let mut rem = unsafe { (&*j.done_lock).lock().unwrap() };
                                *rem -= 1;
                                if *rem == 0 {
                                    unsafe { (&*j.done_cv).notify_one() };
                                }
                                drop(rem);
                                // In long-lived daemon mode (`mi_option_purge_delay >= 0`),
                                // release temporary worker-thread heap segments back to the OS
                                // asynchronously after waking the caller.
                                if unsafe { mi_option_get(15) } >= 0 {
                                    unsafe { mi_collect(true) };
                                }
                            }
                        }
                    })
                    .expect("spawn purust mu worker");
            }
            MuWorkerPool {
                num_workers,
                dispatch_lock: Mutex::new(()),
                state,
            }
        })
    }

    fn run<F: Fn(usize) + Sync>(&self, workers: usize, f: F) {
        let w = workers.min(self.num_workers);
        if w <= 1 {
            f(0);
            return;
        }
        if IN_MU_POOL.with(|c| c.get()) {
            std::thread::scope(|s| {
                for wid in 0..w {
                    let f_ref = &f;
                    s.spawn(move || f_ref(wid));
                }
            });
            return;
        }
        let _dispatch = self.dispatch_lock.lock().unwrap();
        let f_dyn: &(dyn Fn(usize) + Sync) = &f;
        let f_ptr: *const (dyn Fn(usize) + Sync) = unsafe { std::mem::transmute(f_dyn) };
        let done_lock = Mutex::new(w);
        let done_cv = Condvar::new();
        let panic_slot: Mutex<Option<Box<dyn std::any::Any + Send>>> = Mutex::new(None);
        {
            let (lock, cv) = &*self.state;
            let mut g = lock.lock().unwrap();
            g.job = Some(PoolJob {
                func: f_ptr,
                workers: w,
                done_lock: &done_lock,
                done_cv: &done_cv,
                panic: &panic_slot,
            });
            g.epoch += 1;
            cv.notify_all();
        }
        {
            let mut rem = done_lock.lock().unwrap();
            while *rem > 0 {
                rem = done_cv.wait(rem).unwrap();
            }
        }
        {
            let (lock, _) = &*self.state;
            lock.lock().unwrap().job = None;
        }
        if let Some(p) = panic_slot.into_inner().unwrap() {
            std::panic::resume_unwind(p);
        }
    }
}

fn parallel_map_idx<T: Send, F: Fn(usize) -> T + Sync>(
    n: usize,
    seq_threshold: usize,
    max_workers: usize,
    _stack_bytes: Option<usize>,
    f: F,
) -> Vec<T> {
    if n == 0 {
        return Vec::new();
    }
    if n <= seq_threshold {
        return (0..n).map(f).collect();
    }
    let pool = MuWorkerPool::global();
    let workers = pool.num_workers.min(max_workers).min(n);
    let next = AtomicUsize::new(0);
    let buckets: Vec<Mutex<Vec<(usize, T)>>> = (0..workers)
        .map(|_| Mutex::new(Vec::with_capacity(n / workers + 8)))
        .collect();
    pool.run(workers, |wid| {
        let mut local = Vec::with_capacity(n / workers + 8);
        loop {
            let i = next.fetch_add(1, Ordering::Relaxed);
            if i >= n {
                break;
            }
            local.push((i, f(i)));
        }
        *buckets[wid].lock().unwrap() = local;
    });
    let mut slots: Vec<Option<T>> = (0..n).map(|_| None).collect();
    for b in buckets {
        for (i, val) in b.into_inner().unwrap() {
            slots[i] = Some(val);
        }
    }
    slots.into_iter().map(|s| s.unwrap()).collect()
}

fn parallel_for<F: Fn(usize) + Sync>(n: usize, seq_threshold: usize, max_workers: usize, f: F) {
    if n == 0 {
        return;
    }
    if n <= seq_threshold {
        for i in 0..n {
            f(i);
        }
        return;
    }
    let pool = MuWorkerPool::global();
    let workers = pool.num_workers.min(max_workers).min(n);
    let next = AtomicUsize::new(0);
    pool.run(workers, |_wid| loop {
        let i = next.fetch_add(1, Ordering::Relaxed);
        if i >= n {
            return;
        }
        f(i);
    });
}

// -----------------------------------------------------------------------------
// Record types matching Mu.Api / Purust.Frontend.MuHost
// -----------------------------------------------------------------------------

pub struct ReadResult {
    pub error: String,
    pub ok: bool,
    pub value: String,
}

pub struct ReadFileItem {
    pub error: String,
    pub ok: bool,
    pub path: String,
    pub value: String,
}

pub struct WriteResult {
    pub error: String,
    pub ok: bool,
}

pub struct WriteOutputItem {
    pub json: String,
    pub modName: String,
}

pub struct WriteFileItem {
    pub content: String,
    pub path: String,
}

pub struct StatItem {
    pub exists: bool,
    pub mtimeNs: String,
    pub path: String,
    pub size: i64,
}

pub struct NumberResult {
    pub ok: bool,
    pub value: f64,
}

pub struct IntResult {
    pub ok: bool,
    pub value: i64,
}

pub struct DagPlan {
    pub depFlat: Vec<i64>,
    pub depOffsets: Vec<i64>,
    pub order: Vec<i64>,
}

pub struct FastSpagoResult {
    pub censorWarnings: Vec<String>,
    pub files: Vec<String>,
    pub ok: bool,
    pub packageDirs: Vec<String>,
}

// -----------------------------------------------------------------------------
// Filesystem and console I/O
// -----------------------------------------------------------------------------

pub fn readTextFile(path: &str) -> ReadResult {
    match std::fs::read_to_string(path) {
        Ok(value) => ReadResult { ok: true, value, error: String::new() },
        Err(e) => ReadResult { ok: false, value: String::new(), error: e.to_string() },
    }
}

pub fn readTextFilesPar(paths: &[String]) -> Vec<ReadFileItem> {
    parallel_map_idx(paths.len(), 4, 8, None, |i| {
        let p = &paths[i];
        match std::fs::read_to_string(p) {
            Ok(value) => ReadFileItem { path: p.clone(), ok: true, value, error: String::new() },
            Err(e) => ReadFileItem { path: p.clone(), ok: false, value: String::new(), error: e.to_string() },
        }
    })
}

pub fn statFilesPar(paths: &[String]) -> Vec<StatItem> {
    parallel_map_idx(paths.len(), 8, 8, None, |i| {
        let p = &paths[i];
        match std::fs::metadata(p) {
            Ok(info) => {
                let mtime_ns = info
                    .modified()
                    .ok()
                    .and_then(|t| t.duration_since(UNIX_EPOCH).ok())
                    .map(|d| d.as_nanos().to_string())
                    .unwrap_or_default();
                StatItem {
                    path: p.clone(),
                    exists: true,
                    mtimeNs: mtime_ns,
                    size: info.len() as i64,
                }
            }
            Err(_) => StatItem {
                path: p.clone(),
                exists: false,
                mtimeNs: String::new(),
                size: 0,
            },
        }
    })
}

pub fn writeTextFile(path: &str, content: &str) -> WriteResult {
    match std::fs::write(path, content) {
        Ok(()) => WriteResult { ok: true, error: String::new() },
        Err(e) => WriteResult { ok: false, error: e.to_string() },
    }
}

pub fn writeFilesPar(items: &[WriteFileItem]) -> WriteResult {
    let n = items.len();
    if n == 0 {
        return WriteResult { ok: true, error: String::new() };
    }
    let mut dirs = HashSet::new();
    for it in items {
        if let Some(d) = Path::new(&it.path).parent() {
            if !d.as_os_str().is_empty() && dirs.insert(d.to_path_buf()) {
                if let Err(e) = std::fs::create_dir_all(d) {
                    return WriteResult {
                        ok: false,
                        error: format!("mu: failed to create {}: {e}", d.display()),
                    };
                }
            }
        }
    }
    let errs: Vec<Mutex<Option<String>>> = (0..n).map(|_| Mutex::new(None)).collect();
    parallel_for(n, 4, 32, |i| {
        let it = &items[i];
        if let Err(e) = std::fs::write(&it.path, &it.content) {
            *errs[i].lock().unwrap() = Some(format!("mu: failed to write {}: {e}", it.path));
        }
    });
    for e in errs {
        if let Some(msg) = e.into_inner().unwrap() {
            return WriteResult { ok: false, error: msg };
        }
    }
    WriteResult { ok: true, error: String::new() }
}

pub fn writeOutputsPar(output_dir: &str, quiet: bool, items: &[WriteOutputItem]) -> WriteResult {
    let n = items.len();
    if n == 0 {
        return WriteResult { ok: true, error: String::new() };
    }
    if let Err(e) = std::fs::create_dir_all(output_dir) {
        return WriteResult {
            ok: false,
            error: format!("mu: failed to create {output_dir}: {e}"),
        };
    }
    let errs: Vec<Mutex<Option<String>>> = (0..n).map(|_| Mutex::new(None)).collect();
    parallel_for(n, 1, 32, |i| {
        let it = &items[i];
        let mod_dir = format!("{output_dir}/{}", it.modName);
        if let Err(e) = std::fs::create_dir_all(&mod_dir) {
            *errs[i].lock().unwrap() = Some(format!("mu: failed to create {mod_dir}: {e}"));
            return;
        }
        let out_path = format!("{mod_dir}/corefn.json");
        if let Err(e) = std::fs::write(&out_path, &it.json) {
            *errs[i].lock().unwrap() = Some(format!("mu: failed to write {out_path}: {e}"));
        }
    });
    for e in errs {
        if let Some(msg) = e.into_inner().unwrap() {
            return WriteResult { ok: false, error: msg };
        }
    }
    let names: Vec<String> = items.iter().map(|it| it.modName.clone()).collect();
    printCompiledSummary(output_dir, quiet, &names);
    WriteResult { ok: true, error: String::new() }
}

pub fn mkdirAll(path: &str) -> WriteResult {
    match std::fs::create_dir_all(path) {
        Ok(()) => WriteResult { ok: true, error: String::new() },
        Err(e) => WriteResult { ok: false, error: e.to_string() },
    }
}

pub fn fileExists(path: &str) -> bool {
    std::fs::metadata(path).is_ok()
}

fn is_tast_corefn_file(p: &Path) -> bool {
    let Ok(data) = std::fs::read(p) else {
        return false;
    };
    let Ok(s) = std::str::from_utf8(&data) else {
        return false;
    };
    if !s.contains("\"dataDecls\"") && !s.contains("\"classDecls\"") && !s.contains("\"typeTable\"") {
        return false;
    }
    let Ok(serde_json::Value::Object(map)) = serde_json::from_slice::<serde_json::Value>(&data) else {
        return false;
    };
    map.contains_key("dataDecls") || map.contains_key("classDecls") || map.contains_key("typeTable")
}

pub fn hasCorefnOutput(output_dir: &str) -> bool {
    let root = Path::new(output_dir);
    if root.join(".mu-cache").exists() {
        return false;
    }
    let Ok(entries) = std::fs::read_dir(root) else {
        return false;
    };
    for ent in entries.filter_map(Result::ok) {
        let Ok(ft) = ent.file_type() else { continue; };
        if !ft.is_dir() {
            continue;
        }
        let name = ent.file_name();
        let name_s = name.to_string_lossy();
        if name_s.starts_with('.')
            || matches!(
                name_s.as_ref(),
                "gopurs_runtime" | "purescript" | "main" | "purust_output"
            )
        {
            continue;
        }
        if is_tast_corefn_file(&ent.path().join("corefn.json")) {
            return true;
        }
    }
    false
}

pub fn printLine(message: &str) {
    println!("{message}");
}

pub fn printErrLine(message: &str) {
    eprintln!("{message}");
}

pub fn printCompiledSummary(output_dir: &str, quiet: bool, mod_names: &[String]) {
    let n = mod_names.len();
    if n == 0 {
        return;
    }
    if quiet {
        let mut out = std::io::BufWriter::new(std::io::stderr().lock());
        for (i, m) in mod_names.iter().enumerate() {
            let _ = writeln!(out, "[{} of {}] Compiling {}", i + 1, n, m);
        }
        let _ = out.flush();
    } else {
        let mut out = std::io::BufWriter::new(std::io::stdout().lock());
        for m in mod_names {
            let _ = writeln!(out, "mu: compiled {} -> {}/{}/corefn.json", m, output_dir, m);
        }
        let _ = out.flush();
    }
}

// -----------------------------------------------------------------------------
// Packfile cache (.mu-cache/externs.pack + manifest)
// -----------------------------------------------------------------------------

struct PackCache {
    abs_path: PathBuf,
    mtime_ns: u128,
    file_len: u64,
    bytes: Vec<u8>,
    index: Option<FxHashMap<String, (usize, usize)>>,
}

static PACK_CACHE: Mutex<PackCache> = Mutex::new(PackCache {
    abs_path: PathBuf::new(),
    mtime_ns: 0,
    file_len: 0,
    bytes: Vec::new(),
    index: None,
});

fn resolve_abs_pack_path(p: &str) -> PathBuf {
    let path = Path::new(p);
    if path.is_absolute() {
        path.to_path_buf()
    } else if let Ok(cwd) = std::env::current_dir() {
        cwd.join(path)
    } else {
        path.to_path_buf()
    }
}

fn pack_stat_token(p: &Path) -> Option<(u128, u64)> {
    let meta = std::fs::metadata(p).ok()?;
    let mt = meta
        .modified()
        .ok()
        .and_then(|t| t.duration_since(UNIX_EPOCH).ok())
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    Some((mt, meta.len()))
}

fn invalidate_pack(c: &mut PackCache) {
    c.abs_path.clear();
    c.mtime_ns = 0;
    c.file_len = 0;
    c.bytes.clear();
    c.index = None;
}

fn load_pack_locked(c: &mut PackCache, pack_path: &str) {
    let abs = resolve_abs_pack_path(pack_path);
    let Some((mt, len)) = pack_stat_token(&abs) else {
        c.abs_path = abs;
        c.mtime_ns = 0;
        c.file_len = 0;
        c.bytes.clear();
        c.index = Some(FxHashMap::default());
        return;
    };
    if c.abs_path == abs && c.mtime_ns == mt && c.file_len == len && c.index.is_some() {
        return;
    }
    let Ok(data) = std::fs::read(&abs) else {
        c.abs_path = abs;
        c.mtime_ns = 0;
        c.file_len = 0;
        c.bytes.clear();
        c.index = Some(FxHashMap::default());
        return;
    };
    let mut idx = FxHashMap::with_capacity_and_hasher(512, Default::default());
    let mut pos = 0usize;
    let n = data.len();
    while pos + 8 <= n {
        let k_len = u32::from_be_bytes(data[pos..pos + 4].try_into().unwrap()) as usize;
        let v_len = u32::from_be_bytes(data[pos + 4..pos + 8].try_into().unwrap()) as usize;
        pos += 8;
        let rem = n - pos;
        if k_len > rem || v_len > rem - k_len {
            break;
        }
        let k_end = pos + k_len;
        let v_end = k_end + v_len;
        let key = String::from_utf8_lossy(&data[pos..k_end]).into_owned();
        idx.insert(key, (k_end, v_end));
        pos = v_end;
    }
    c.abs_path = abs;
    c.mtime_ns = mt;
    c.file_len = len;
    c.bytes = data;
    c.index = Some(idx);
}

fn push_frame(buf: &mut Vec<u8>, k_prefix: &str, k_suffix: &str, val: &str) {
    let k_len = (k_prefix.len() + k_suffix.len()) as u32;
    let v_len = val.len() as u32;
    buf.extend_from_slice(&k_len.to_be_bytes());
    buf.extend_from_slice(&v_len.to_be_bytes());
    buf.extend_from_slice(k_prefix.as_bytes());
    buf.extend_from_slice(k_suffix.as_bytes());
    buf.extend_from_slice(val.as_bytes());
}

pub fn packExistingKeys(pack_path: &str) -> Vec<String> {
    let mut c = PACK_CACHE.lock().unwrap();
    load_pack_locked(&mut c, pack_path);
    c.index.as_ref().unwrap().keys().cloned().collect()
}

pub fn readPackEntries(pack_path: &str, keys: &[String]) -> Vec<ReadFileItem> {
    let mut c = PACK_CACHE.lock().unwrap();
    load_pack_locked(&mut c, pack_path);
    let idx = c.index.as_ref().unwrap();
    keys.iter()
        .map(|k| match idx.get(k) {
            Some(&(s, e)) => ReadFileItem {
                path: k.clone(),
                ok: true,
                value: String::from_utf8_lossy(&c.bytes[s..e]).into_owned(),
                error: String::new(),
            },
            None => ReadFileItem {
                path: k.clone(),
                ok: false,
                value: String::new(),
                error: format!("missing pack entry: {k}"),
            },
        })
        .collect()
}

pub fn writePackEntries(pack_path: &str, reset: bool, items: &[WriteFileItem]) -> WriteResult {
    let mut c = PACK_CACHE.lock().unwrap();
    invalidate_pack(&mut c);
    if items.is_empty() && !reset {
        return WriteResult { ok: true, error: String::new() };
    }
    if let Some(d) = Path::new(pack_path).parent() {
        if !d.as_os_str().is_empty() {
            if let Err(e) = std::fs::create_dir_all(d) {
                return WriteResult {
                    ok: false,
                    error: format!("mu: failed to create {}: {e}", d.display()),
                };
            }
        }
    }
    let total: usize = items.iter().map(|it| 8 + it.path.len() + it.content.len()).sum();
    let mut buf = Vec::with_capacity(total);
    for it in items {
        push_frame(&mut buf, &it.path, "", &it.content);
    }
    let res = if reset {
        std::fs::write(pack_path, &buf)
    } else {
        std::fs::OpenOptions::new()
            .create(true)
            .append(true)
            .open(pack_path)
            .and_then(|mut f| f.write_all(&buf))
    };
    match res {
        Ok(()) => WriteResult { ok: true, error: String::new() },
        Err(e) => WriteResult { ok: false, error: format!("mu: failed to write {pack_path}: {e}") },
    }
}

pub fn writeColdCache(
    pack_path: &str,
    manifest_path: &str,
    mod_keys: &[String],
    iface_strs: &[String],
    insts_strs: &[String],
    manifest_entries: &[String],
) -> WriteResult {
    let n = mod_keys.len();
    if let Some(d) = Path::new(pack_path).parent() {
        if !d.as_os_str().is_empty() {
            if let Err(e) = std::fs::create_dir_all(d) {
                return WriteResult { ok: false, error: format!("mu: failed to create {}: {e}", d.display()) };
            }
        }
    }
    if let Some(d) = Path::new(manifest_path).parent() {
        if !d.as_os_str().is_empty() {
            if let Err(e) = std::fs::create_dir_all(d) {
                return WriteResult { ok: false, error: format!("mu: failed to create {}: {e}", d.display()) };
            }
        }
    }
    let mut pack_err = String::new();
    let mut man_err = String::new();
    std::thread::scope(|s| {
        let pe = &mut pack_err;
        let me = &mut man_err;
        s.spawn(move || {
            let mut total = 0usize;
            for i in 0..n {
                let k_len = mod_keys[i].len() + 6;
                total += 8 + k_len + iface_strs[i].len();
                if !insts_strs[i].is_empty() {
                    total += 8 + k_len + insts_strs[i].len();
                }
            }
            let mut buf = Vec::with_capacity(total);
            for i in 0..n {
                push_frame(&mut buf, &mod_keys[i], ".iface", &iface_strs[i]);
                if !insts_strs[i].is_empty() {
                    push_frame(&mut buf, &mod_keys[i], ".insts", &insts_strs[i]);
                }
            }
            let mut c = PACK_CACHE.lock().unwrap();
            invalidate_pack(&mut c);
            if let Err(e) = std::fs::write(pack_path, &buf) {
                *pe = format!("mu: failed to write {pack_path}: {e}");
            }
        });
        s.spawn(move || {
            let mut sb = String::with_capacity(32 + manifest_entries.len() * 256);
            sb.push_str("mu-externs-v3\n");
            let _ = write!(sb, "{}", manifest_entries.len());
            for e in manifest_entries {
                sb.push('\n');
                sb.push_str(e);
            }
            if let Err(e) = std::fs::write(manifest_path, &sb) {
                *me = format!("mu: failed to write {manifest_path}: {e}");
            }
        });
    });
    if !pack_err.is_empty() {
        return WriteResult { ok: false, error: pack_err };
    }
    if !man_err.is_empty() {
        return WriteResult { ok: false, error: man_err };
    }
    WriteResult { ok: true, error: String::new() }
}

// -----------------------------------------------------------------------------
// Async corefn.json output writer
// -----------------------------------------------------------------------------

struct AsyncWriter {
    tx: Option<mpsc::SyncSender<(String, String)>>,
    handles: Vec<std::thread::JoinHandle<()>>,
    err: Arc<Mutex<Option<String>>>,
}

static ASYNC_WRITER: Mutex<Option<(String, AsyncWriter)>> = Mutex::new(None);

fn write_output_file_sync(output_dir: &str, mod_name: &str, json_str: &str) -> String {
    let mod_dir = format!("{output_dir}/{mod_name}");
    if let Err(e) = std::fs::create_dir(&mod_dir) {
        if e.kind() != std::io::ErrorKind::AlreadyExists {
            if let Err(e2) = std::fs::create_dir_all(&mod_dir) {
                return format!("mu: failed to create {mod_dir}: {e2}");
            }
        }
    }
    let out_path = format!("{mod_dir}/corefn.json");
    match std::fs::write(&out_path, json_str) {
        Ok(()) => String::new(),
        Err(e) => format!("mu: failed to write {out_path}: {e}"),
    }
}

fn close_writer(mut w: AsyncWriter) -> Option<String> {
    drop(w.tx.take());
    for h in w.handles.drain(..) {
        let _ = h.join();
    }
    w.err.lock().unwrap().clone()
}

pub fn startAsyncOutputWriter(output_dir: &str) -> i64 {
    if let Some((_, prev)) = ASYNC_WRITER.lock().unwrap().take() {
        let _ = close_writer(prev);
    }
    let err_slot = Arc::new(Mutex::new(None));
    let _ = std::fs::create_dir_all(output_dir);
    let (tx, rx) = mpsc::sync_channel::<(String, String)>(256);
    let rx = Arc::new(Mutex::new(rx));
    let mut handles = Vec::with_capacity(8);
    for _ in 0..8 {
        let rx_c = rx.clone();
        let dir_c = output_dir.to_owned();
        let err_c = err_slot.clone();
        handles.push(std::thread::spawn(move || loop {
            let job = { rx_c.lock().unwrap().recv() };
            let Ok((m, j)) = job else { return; };
            let e = write_output_file_sync(&dir_c, &m, &j);
            if !e.is_empty() {
                let mut g = err_c.lock().unwrap();
                if g.is_none() {
                    *g = Some(e);
                }
            }
        }));
    }
    *ASYNC_WRITER.lock().unwrap() = Some((
        output_dir.to_owned(),
        AsyncWriter {
            tx: Some(tx),
            handles,
            err: err_slot,
        },
    ));
    1
}

pub fn enqueueOutputFile(_h: i64, mod_name: &str, json_str: &str) -> String {
    let tx_and_dir = {
        let g = ASYNC_WRITER.lock().unwrap();
        g.as_ref().map(|(d, w)| (d.clone(), w.tx.clone()))
    };
    if let Some((dir, Some(tx))) = tx_and_dir {
        if tx.send((mod_name.to_owned(), json_str.to_owned())).is_ok() {
            return String::new();
        }
        return write_output_file_sync(&dir, mod_name, json_str);
    }
    String::new()
}

pub fn flushAsyncOutputWriter(_x: Value) -> WriteResult {
    let prev = ASYNC_WRITER.lock().unwrap().take();
    if let Some((_, w)) = prev {
        if let Some(err) = close_writer(w) {
            return WriteResult { ok: false, error: err };
        }
    }
    WriteResult { ok: true, error: String::new() }
}

// -----------------------------------------------------------------------------
// Hashing, glob expansion, parallel map, DAG scheduler
// -----------------------------------------------------------------------------

pub fn sha256Hex(s: &str) -> String {
    let sum = Sha256::digest(s.as_bytes());
    hex::encode(sum)
}

fn match_wildcard(pat: &str, text: &str) -> bool {
    glob::Pattern::new(pat)
        .map(|p| p.matches(text))
        .unwrap_or(false)
}

fn expand_one_glob(pat: &str) -> Vec<String> {
    if !pat.contains(['*', '?', '[']) {
        return vec![pat.to_owned()];
    }
    if let Some(idx) = pat.find("**") {
        let raw_prefix = &pat[..idx];
        let prefix = raw_prefix.trim_end_matches('/');
        let prefix = if prefix.is_empty() {
            if raw_prefix.starts_with('/') { "/" } else { "." }
        } else {
            prefix
        };
        let suffix = pat[idx + 2..].trim_start_matches('/');
        let has_slash = suffix.contains('/');
        let ext_suffix = if !has_slash
            && suffix.starts_with("*.")
            && !suffix[2..].contains(['*', '?', '['])
        {
            Some(&suffix[1..])
        } else {
            None
        };
        let Ok(real_root) = std::fs::canonicalize(prefix) else {
            return Vec::new();
        };
        let mut visited = HashSet::new();
        visited.insert(real_root);
        let mut matched = Vec::new();
        let mut stack = vec![PathBuf::from(prefix)];
        let root_path = Path::new(prefix);
        while let Some(dir) = stack.pop() {
            let Ok(rd) = std::fs::read_dir(&dir) else { continue; };
            for ent in rd.filter_map(Result::ok) {
                let Ok(ft) = ent.file_type() else { continue; };
                if ft.is_dir() {
                    stack.push(ent.path());
                    continue;
                }
                if ft.is_symlink() {
                    let full = ent.path();
                    let Ok(meta) = std::fs::metadata(&full) else { continue; };
                    if meta.is_dir() {
                        if let Ok(real_dir) = std::fs::canonicalize(&full) {
                            if visited.insert(real_dir) {
                                stack.push(full);
                            }
                        }
                        continue;
                    }
                    if !meta.is_file() {
                        continue;
                    }
                }
                let fname = ent.file_name();
                let base = fname.to_string_lossy();
                let ok = if suffix.is_empty() {
                    true
                } else if let Some(ext) = ext_suffix {
                    base.ends_with(ext)
                } else if !has_slash {
                    match_wildcard(suffix, &base)
                } else {
                    let full = ent.path();
                    let rel = full.strip_prefix(root_path).unwrap_or(&full);
                    let rel_s = rel.to_string_lossy().replace('\\', "/");
                    match_wildcard(suffix, &rel_s)
                        || rel_s
                            .match_indices('/')
                            .any(|(i, _)| match_wildcard(suffix, &rel_s[i + 1..]))
                };
                if ok {
                    matched.push(ent.path().to_string_lossy().into_owned());
                }
            }
        }
        matched.sort();
        return matched;
    }
    if let Ok(paths) = glob::glob(pat) {
        let mut ms: Vec<String> = paths
            .filter_map(Result::ok)
            .map(|p| p.to_string_lossy().into_owned())
            .collect();
        ms.sort();
        return ms;
    }
    Vec::new()
}

pub fn expandGlobs(patterns: &[String]) -> Vec<String> {
    let mut work: Vec<(usize, String)> = Vec::with_capacity(patterns.len() * 2);
    let mut direct: Vec<(usize, Vec<String>)> = Vec::new();
    for (pi, pat) in patterns.iter().enumerate() {
        if let Some(idx) = pat.find("**") {
            let raw_prefix = &pat[..idx];
            let prefix = raw_prefix.trim_end_matches('/');
            let suffix = pat[idx + 2..].trim_start_matches('/');
            let is_simple_ext = !prefix.is_empty()
                && !suffix.contains('/')
                && suffix.starts_with("*.")
                && !suffix[2..].contains(['*', '?', '[']);
            if is_simple_ext {
                let ext = &suffix[1..];
                if let Ok(rd) = std::fs::read_dir(prefix) {
                    let mut root_files = Vec::new();
                    let mut sub_pats = Vec::new();
                    for ent in rd.filter_map(Result::ok) {
                        let Ok(ft) = ent.file_type() else { continue; };
                        let p = ent.path();
                        if ft.is_dir() {
                            sub_pats.push(format!("{}/**/{suffix}", p.to_string_lossy()));
                        } else if ft.is_symlink() {
                            if let Ok(meta) = std::fs::metadata(&p) {
                                if meta.is_dir() {
                                    sub_pats.push(format!("{}/**/{suffix}", p.to_string_lossy()));
                                } else if meta.is_file()
                                    && ent.file_name().to_string_lossy().ends_with(ext)
                                {
                                    root_files.push(p.to_string_lossy().into_owned());
                                }
                            }
                        } else if ent.file_name().to_string_lossy().ends_with(ext) {
                            root_files.push(p.to_string_lossy().into_owned());
                        }
                    }
                    if !root_files.is_empty() {
                        root_files.sort();
                        direct.push((pi, root_files));
                    }
                    sub_pats.sort();
                    for sp in sub_pats {
                        work.push((pi, sp));
                    }
                    continue;
                }
            }
        }
        work.push((pi, pat.clone()));
    }
    let lists = parallel_map_idx(work.len(), 2, 16, None, |i| expand_one_glob(&work[i].1));
    let mut by_pat: Vec<Vec<String>> = (0..patterns.len()).map(|_| Vec::new()).collect();
    for (pi, files) in direct {
        by_pat[pi].extend(files);
    }
    for ((pi, _), files) in work.into_iter().zip(lists) {
        by_pat[pi].extend(files);
    }
    for v in &mut by_pat {
        v.sort();
    }
    let total: usize = by_pat.iter().map(|v| v.len()).sum();
    let mut seen = HashSet::with_capacity(total);
    let mut out = Vec::with_capacity(total);
    for ms in by_pat {
        for m in ms {
            if seen.insert(m.clone()) {
                out.push(m);
            }
        }
    }
    out
}

pub fn parMap(f: Func1<Value, Value>, xs: &[Value]) -> Vec<Value> {
    parallel_map_idx(xs.len(), 1, 64, Some(32 * 1024 * 1024), |i| f(xs[i].clone()))
}

fn alloc_reverse_csr(rev_count: &[i32]) -> (Vec<i32>, Vec<i32>, Vec<i32>) {
    let n = rev_count.len();
    let mut rev_offs = vec![0i32; n + 1];
    for i in 0..n {
        rev_offs[i + 1] = rev_offs[i] + rev_count[i];
    }
    let rev_flat = vec![0i32; rev_offs[n] as usize];
    let cursor = rev_offs[..n].to_vec();
    (rev_offs, rev_flat, cursor)
}

fn heap_push<F: Fn(usize, usize) -> bool>(heap: &mut Vec<usize>, node: usize, better: &F) {
    heap.push(node);
    let mut i = heap.len() - 1;
    while i > 0 {
        let p = (i - 1) >> 1;
        if !better(heap[i], heap[p]) {
            break;
        }
        heap.swap(p, i);
        i = p;
    }
}

fn heap_pop<F: Fn(usize, usize) -> bool>(heap: &mut Vec<usize>, better: &F) -> usize {
    let top = heap[0];
    let last = heap.pop().unwrap();
    if !heap.is_empty() {
        heap[0] = last;
        let mut i = 0;
        let sz = heap.len();
        loop {
            let l = 2 * i + 1;
            if l >= sz {
                break;
            }
            let mut best = l;
            let r = l + 1;
            if r < sz && better(heap[r], heap[l]) {
                best = r;
            }
            if !better(heap[best], heap[i]) {
                break;
            }
            heap.swap(i, best);
            i = best;
        }
    }
    top
}

pub fn runDag(
    _jobs: i64,
    dep_offsets: &[i64],
    dep_flat: &[i64],
    priorities: &[i64],
    init_env: Value,
    worker_fn: Func2<Value, i64, Value>,
    commit_fn: Func2<Value, Value, Value>,
    is_err_fn: Func1<Value, bool>,
) -> Vec<Value> {
    let n = priorities.len();
    if n == 0 {
        return Vec::new();
    }
    let mut indegree = vec![0i32; n];
    let mut rev_count = vec![0i32; n];
    for i in 0..n {
        let start = dep_offsets[i] as usize;
        let end = dep_offsets[i + 1] as usize;
        indegree[i] = (end - start) as i32;
        for &d in &dep_flat[start..end] {
            rev_count[d as usize] += 1;
        }
    }
    let (rev_offs, mut rev_flat, mut cursor) = alloc_reverse_csr(&rev_count);
    for i in 0..n {
        let start = dep_offsets[i] as usize;
        let end = dep_offsets[i + 1] as usize;
        for &d in &dep_flat[start..end] {
            let du = d as usize;
            rev_flat[cursor[du] as usize] = i as i32;
            cursor[du] += 1;
        }
    }

    let mut cp_weight = vec![0i64; n];
    for i in (0..n).rev() {
        let mut max_w = 0i64;
        for k in rev_offs[i]..rev_offs[i + 1] {
            let w = cp_weight[rev_flat[k as usize] as usize];
            if w > max_w {
                max_w = w;
            }
        }
        cp_weight[i] = priorities[i].max(256) + max_w;
    }
    let higher = |a: usize, b: usize| cp_weight[a] > cp_weight[b];
    let mut ready = Vec::with_capacity(n);
    for i in 0..n {
        if indegree[i] == 0 {
            heap_push(&mut ready, i, &higher);
        }
    }

    let immortal = BATCH_IMMORTAL.load(Ordering::Relaxed);
    if immortal {
        purust_core::freeze_immortal(&init_env);
    }

    struct State {
        ready: Vec<usize>,
        indegree: Vec<i32>,
        shared_env: Value,
        results: Vec<Option<Value>>,
        remaining: usize,
        had_err: bool,
        first_err: Option<Value>,
    }

    let state = Mutex::new(State {
        ready,
        indegree,
        shared_env: init_env,
        results: (0..n).map(|_| None).collect(),
        remaining: n,
        had_err: false,
        first_err: None,
    });
    let cond = Condvar::new();
    let pool = MuWorkerPool::global();
    let workers = pool.num_workers.min(n);

    pool.run(workers, |_wid| {
        let higher_w = |a: usize, b: usize| cp_weight[a] > cp_weight[b];
        loop {
            let (node, snap) = {
                let mut g = state.lock().unwrap();
                while g.ready.is_empty() && g.remaining > 0 && !g.had_err {
                    g = cond.wait(g).unwrap();
                }
                if g.had_err || g.remaining == 0 {
                    return;
                }
                let node = heap_pop(&mut g.ready, &higher_w);
                let snap = g.shared_env.clone();
                (node, snap)
            };
            let res = worker_fn(snap, node as i64);
            let is_err = is_err_fn(res.clone());
            let mut g = state.lock().unwrap();
            if is_err {
                if !g.had_err {
                    g.had_err = true;
                    g.first_err = Some(res);
                }
                cond.notify_all();
                return;
            }
            g.results[node] = Some(res.clone());
            let prev_env = std::mem::replace(&mut g.shared_env, Value::Unit);
            g.shared_env = commit_fn(res, prev_env);
            if immortal {
                purust_core::freeze_immortal(&g.shared_env);
            }
            g.remaining -= 1;
            let mut pushed = 0usize;
            for k in rev_offs[node]..rev_offs[node + 1] {
                let dep = rev_flat[k as usize] as usize;
                g.indegree[dep] -= 1;
                if g.indegree[dep] == 0 {
                    heap_push(&mut g.ready, dep, &higher_w);
                    pushed += 1;
                }
            }
            if g.remaining == 0 || pushed > 1 {
                cond.notify_all();
            } else if pushed == 1 {
                cond.notify_one();
            }
        }
    });

    let st = state.into_inner().unwrap();
    if st.had_err {
        return vec![st.first_err.unwrap()];
    }
    st.results.into_iter().map(|v| v.unwrap()).collect()
}

// -----------------------------------------------------------------------------
// Pointer memoization and string interning
// -----------------------------------------------------------------------------

struct PtrMemoInner {
    small: Vec<(usize, Value, Value)>,
    map: Option<FxHashMap<usize, (Value, Value)>>,
}

pub struct NativePtrMemo {
    inner: SpinLock<PtrMemoInner>,
}

pub fn newNativePtrMemo(_cap_hint: i64) -> NativePtrMemo {
    NativePtrMemo {
        inner: SpinLock::new(PtrMemoInner {
            small: Vec::with_capacity(4),
            map: None,
        }),
    }
}

pub fn nativePtrMemoApply(m: &NativePtrMemo, f: Func1<Value, Value>, v: Value) -> Value {
    let Some(id) = v.ptr_identity() else {
        return f(v);
    };
    {
        let st = m.inner.lock();
        if let Some(ref mp) = st.map {
            if let Some((_, val)) = mp.get(&id) {
                return val.clone();
            }
        } else {
            for (k, _, val) in &st.small {
                if *k == id {
                    return val.clone();
                }
            }
        }
    }
    let res = f(v.clone());
    let mut st = m.inner.lock();
    if let Some(ref mut mp) = st.map {
        mp.insert(id, (v, res.clone()));
        return res;
    }
    for (k, _, val) in &mut st.small {
        if *k == id {
            *val = res.clone();
            return res;
        }
    }
    if st.small.len() < 4 {
        st.small.push((id, v, res.clone()));
        return res;
    }
    let mut mp = FxHashMap::with_capacity_and_hasher(8, Default::default());
    for (k, kv, vv) in st.small.drain(..) {
        mp.insert(k, (kv, vv));
    }
    mp.insert(id, (v, res.clone()));
    st.map = Some(mp);
    res
}

pub struct NativeStrInterner {
    by_str: SpinLock<FxHashMap<String, String>>,
}

pub fn newNativeStrInterner(cap_hint: i64) -> NativeStrInterner {
    let cap = cap_hint.max(16) as usize;
    NativeStrInterner {
        by_str: SpinLock::new(FxHashMap::with_capacity_and_hasher(cap, Default::default())),
    }
}

pub fn nativeStrIntern(m: &NativeStrInterner, s: &str) -> String {
    let mut map = m.by_str.lock();
    if let Some(id) = map.get(s) {
        return id.clone();
    }
    let mut id = String::with_capacity(8);
    id.push('#');
    push_i64(&mut id, map.len() as i64);
    map.insert(s.to_owned(), id.clone());
    id
}

// -----------------------------------------------------------------------------
// String, JSON, numeric, and Unicode code-point helpers
// -----------------------------------------------------------------------------

pub fn joinStrings(sep: &str, xs: &[String]) -> String {
    xs.join(sep)
}

pub fn joinInts(sep: &str, xs: &[i64]) -> String {
    if xs.is_empty() {
        return String::new();
    }
    let mut out = String::with_capacity(xs.len() * 4);
    push_i64(&mut out, xs[0]);
    for &x in &xs[1..] {
        out.push_str(sep);
        push_i64(&mut out, x);
    }
    out
}

pub fn escapeJsonString(s: &str) -> Cow<'_, str> {
    if !s.bytes().any(|c| c < 0x20 || c == b'"' || c == b'\\') {
        return Cow::Borrowed(s);
    }
    const HEX: &[u8; 16] = b"0123456789abcdef";
    let mut out = String::with_capacity(s.len() + 8);
    for ch in s.chars() {
        match ch {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if (c as u32) < 0x20 => {
                let b = c as u8;
                out.push_str("\\u00");
                out.push(HEX[(b >> 4) as usize] as char);
                out.push(HEX[(b & 0x0f) as usize] as char);
            }
            c => out.push(c),
        }
    }
    Cow::Owned(out)
}

pub fn escapeLine(s: &str) -> Cow<'_, str> {
    if !s.bytes().any(|c| matches!(c, b'\\' | b'\n' | b'\r' | b'\t')) {
        return Cow::Borrowed(s);
    }
    let mut out = String::with_capacity(s.len() + 8);
    for ch in s.chars() {
        match ch {
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c => out.push(c),
        }
    }
    Cow::Owned(out)
}

pub fn unescapeLine(s: &str) -> Cow<'_, str> {
    if !s.contains('\\') {
        return Cow::Borrowed(s);
    }
    let mut out = String::with_capacity(s.len());
    let mut chars = s.chars();
    while let Some(c) = chars.next() {
        if c == '\\' {
            if let Some(n) = chars.next() {
                match n {
                    'n' => out.push('\n'),
                    'r' => out.push('\r'),
                    't' => out.push('\t'),
                    '\\' => out.push('\\'),
                    other => {
                        out.push('\\');
                        out.push(other);
                    }
                }
            } else {
                out.push('\\');
            }
        } else {
            out.push(c);
        }
    }
    Cow::Owned(out)
}

pub fn splitLines(s: &str) -> Vec<String> {
    s.split('\n').map(|p| p.to_owned()).collect()
}

pub fn parseNumberImpl(s: &str) -> NumberResult {
    match s.parse::<f64>() {
        Ok(v) if v.is_finite() => NumberResult { ok: true, value: v },
        _ => NumberResult { ok: false, value: 0.0 },
    }
}

pub fn parseHexIntImpl(s: &str) -> IntResult {
    match i64::from_str_radix(s, 16) {
        Ok(v) => IntResult { ok: true, value: v },
        Err(_) => IntResult { ok: false, value: 0 },
    }
}

pub fn charFromCode(code: i64) -> char {
    purust_core::purust_char_from_code_unit((code & 0xFFFF) as u16)
}

fn raw_to_code_points(raw: &str) -> Vec<u32> {
    let units: Vec<u16> = raw.chars().map(purust_core::purust_char_to_code_unit).collect();
    let mut cps = Vec::with_capacity(units.len());
    let mut i = 0;
    while i < units.len() {
        let u = units[i] as u32;
        if (0xD800..=0xDBFF).contains(&u) && i + 1 < units.len() {
            let lo = units[i + 1] as u32;
            if (0xDC00..=0xDFFF).contains(&lo) {
                cps.push(0x10000 + ((u - 0xD800) << 10) + (lo - 0xDC00));
                i += 2;
                continue;
            }
        }
        cps.push(u);
        i += 1;
    }
    cps
}

fn encode_cps_to_raw(cps: &[u32]) -> RawString {
    let mut out = String::with_capacity(cps.len() * 2);
    for &cp in cps {
        if cp <= 0xFFFF {
            out.push(purust_core::purust_char_from_code_unit(cp as u16));
        } else if let Some(ch) = char::from_u32(cp) {
            let mut buf = [0u16; 2];
            for &mut u in ch.encode_utf16(&mut buf) {
                out.push(purust_core::purust_char_from_code_unit(u));
            }
        }
    }
    RawString::from(out)
}

pub struct NativeCodePoints {
    ascii: Option<String>,
    cps: Vec<u32>,
}

pub fn newNativeCodePoints(s: &RawString) -> NativeCodePoints {
    let raw = s.as_str();
    if raw.is_ascii() {
        return NativeCodePoints {
            ascii: Some(raw.to_owned()),
            cps: Vec::new(),
        };
    }
    NativeCodePoints {
        ascii: None,
        cps: raw_to_code_points(raw),
    }
}

pub fn nativeCodePointsArray(ncp: &NativeCodePoints) -> Vec<i64> {
    if let Some(ref s) = ncp.ascii {
        s.as_bytes().iter().map(|&b| b as i64).collect()
    } else {
        ncp.cps.iter().map(|&c| c as i64).collect()
    }
}

pub fn nativeCodePointsSlice(ncp: &NativeCodePoints, start: i64, end: i64) -> RawString {
    let n = if let Some(ref s) = ncp.ascii {
        s.len() as i64
    } else {
        ncp.cps.len() as i64
    };
    let st = start.max(0) as usize;
    let en = end.min(n) as usize;
    if st >= en {
        return RawString::from(String::new());
    }
    if let Some(ref s) = ncp.ascii {
        RawString::from(s[st..en].to_owned())
    } else {
        encode_cps_to_raw(&ncp.cps[st..en])
    }
}

pub fn codePointsToString(cps: &[i64]) -> RawString {
    if cps.is_empty() {
        return RawString::from(String::new());
    }
    if cps.iter().all(|&cp| (0..0x80).contains(&cp)) {
        let bytes: Vec<u8> = cps.iter().map(|&cp| cp as u8).collect();
        return RawString::from(unsafe { String::from_utf8_unchecked(bytes) });
    }
    let mut u32s = Vec::with_capacity(cps.len());
    let mut i = 0;
    while i < cps.len() {
        let cp = cps[i];
        if (0xD800..=0xDBFF).contains(&cp) && i + 1 < cps.len() {
            let next = cps[i + 1];
            if (0xDC00..=0xDFFF).contains(&next) {
                u32s.push((0x10000 + ((cp - 0xD800) << 10) + (next - 0xDC00)) as u32);
                i += 2;
                continue;
            }
        }
        u32s.push(cp.max(0) as u32);
        i += 1;
    }
    encode_cps_to_raw(&u32s)
}

pub fn isUnicodeLower(cp: i64) -> bool {
    let Some(ch) = char::from_u32(cp as u32) else { return false; };
    matches!(
        get_general_category(ch),
        GeneralCategory::LowercaseLetter
            | GeneralCategory::ModifierLetter
            | GeneralCategory::OtherLetter
    )
}

pub fn isUnicodeUpper(cp: i64) -> bool {
    let Some(ch) = char::from_u32(cp as u32) else { return false; };
    matches!(
        get_general_category(ch),
        GeneralCategory::UppercaseLetter | GeneralCategory::TitlecaseLetter
    )
}

pub fn isUnicodeOp(cp: i64) -> bool {
    let Some(ch) = char::from_u32(cp as u32) else { return false; };
    matches!(
        get_general_category(ch),
        GeneralCategory::MathSymbol
            | GeneralCategory::CurrencySymbol
            | GeneralCategory::ModifierSymbol
            | GeneralCategory::OtherSymbol
            | GeneralCategory::ConnectorPunctuation
            | GeneralCategory::DashPunctuation
            | GeneralCategory::OpenPunctuation
            | GeneralCategory::ClosePunctuation
            | GeneralCategory::InitialPunctuation
            | GeneralCategory::FinalPunctuation
            | GeneralCategory::OtherPunctuation
    )
}

// -----------------------------------------------------------------------------
// Module dependency DAG planning and reachability
// -----------------------------------------------------------------------------

pub fn buildDagPlan(names: &[String], dep_csvs: &[String]) -> DagPlan {
    let n = names.len();
    if n == 0 {
        return DagPlan {
            order: Vec::new(),
            depOffsets: vec![0],
            depFlat: Vec::new(),
        };
    }
    let mut name_to_idx: FxHashMap<&str, usize> =
        FxHashMap::with_capacity_and_hasher(n, Default::default());
    for (i, name) in names.iter().enumerate() {
        name_to_idx.insert(name.as_str(), i);
    }
    let mut indegree = vec![0i32; n];
    let mut rev_count = vec![0i32; n];
    let mut seen = vec![0i32; n];
    let mut local_deps = Vec::with_capacity(n * 8);
    let mut local_offs = vec![0i32; n + 1];
    for i in 0..n {
        let stamp = (i + 1) as i32;
        seen[i] = stamp;
        for dep_name in dep_csvs[i].split(',') {
            if !dep_name.is_empty() {
                if let Some(&d_idx) = name_to_idx.get(dep_name) {
                    if seen[d_idx] != stamp {
                        seen[d_idx] = stamp;
                        local_deps.push(d_idx as i32);
                        indegree[i] += 1;
                        rev_count[d_idx] += 1;
                    }
                }
            }
        }
        local_offs[i + 1] = local_deps.len() as i32;
    }
    let (rev_offs, mut rev_flat, mut cursor) = alloc_reverse_csr(&rev_count);
    for i in 0..n {
        for k in local_offs[i]..local_offs[i + 1] {
            let d = local_deps[k as usize] as usize;
            rev_flat[cursor[d] as usize] = i as i32;
            cursor[d] += 1;
        }
    }
    let earlier = |a: usize, b: usize| names[a] < names[b];
    let mut ready = Vec::with_capacity(n);
    for i in 0..n {
        if indegree[i] == 0 {
            heap_push(&mut ready, i, &earlier);
        }
    }
    let mut order = Vec::with_capacity(n);
    let mut pos_in_order = vec![0i64; n];
    while !ready.is_empty() {
        let u = heap_pop(&mut ready, &earlier);
        pos_in_order[u] = order.len() as i64;
        order.push(u as i64);
        for k in rev_offs[u]..rev_offs[u + 1] {
            let v = rev_flat[k as usize] as usize;
            indegree[v] -= 1;
            if indegree[v] == 0 {
                heap_push(&mut ready, v, &earlier);
            }
        }
    }
    if order.len() < n {
        return DagPlan {
            order: vec![-1],
            depOffsets: vec![0],
            depFlat: Vec::new(),
        };
    }
    let mut dag_offs = vec![0i64; n + 1];
    let mut dag_flat = Vec::with_capacity(local_deps.len());
    for new_idx in 0..n {
        let orig_idx = order[new_idx] as usize;
        for k in local_offs[orig_idx]..local_offs[orig_idx + 1] {
            dag_flat.push(pos_in_order[local_deps[k as usize] as usize]);
        }
        dag_offs[new_idx + 1] = dag_flat.len() as i64;
    }
    DagPlan {
        order,
        depOffsets: dag_offs,
        depFlat: dag_flat,
    }
}

pub fn computeAncestors(dep_offsets: &[i64], dep_flat: &[i64], seeds: &[i64]) -> Vec<bool> {
    let n = dep_offsets.len().saturating_sub(1);
    if n == 0 {
        return Vec::new();
    }
    let mut visited = vec![false; n];
    let mut stack = Vec::with_capacity(seeds.len() * 2 + 16);
    for &s in seeds {
        if s >= 0 && (s as usize) < n && !visited[s as usize] {
            visited[s as usize] = true;
            stack.push(s as usize);
        }
    }
    while let Some(u) = stack.pop() {
        let start = dep_offsets[u] as usize;
        let end = dep_offsets[u + 1] as usize;
        for &d in &dep_flat[start..end] {
            if d >= 0 && (d as usize) < n && !visited[d as usize] {
                visited[d as usize] = true;
                stack.push(d as usize);
            }
        }
    }
    visited
}

// -----------------------------------------------------------------------------
// Fast spago scope cache + synchronization lock
// -----------------------------------------------------------------------------

fn file_stamp(p: &str) -> String {
    let Ok(info) = std::fs::metadata(p) else {
        return String::new();
    };
    if !info.is_file() {
        return String::new();
    }
    let mtime_ns = info
        .modified()
        .ok()
        .and_then(|t| t.duration_since(UNIX_EPOCH).ok())
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    format!("{}:{mtime_ns}", info.len())
}

fn json_str_vec(obj: &serde_json::Map<String, serde_json::Value>, key: &str) -> Vec<String> {
    obj.get(key)
        .and_then(|v| v.as_array())
        .map(|arr| {
            arr.iter()
                .filter_map(|x| x.as_str().map(|s| s.to_owned()))
                .collect()
        })
        .unwrap_or_default()
}

pub fn tryFastSpagoScope(
    cache_path: &str,
    scope_path: &str,
    scope_key: &str,
    spago_yaml: &str,
    spago_lock: &str,
    include_tests: bool,
    pkg_name: &str,
) -> FastSpagoResult {
    let empty = || FastSpagoResult {
        censorWarnings: Vec::new(),
        files: Vec::new(),
        ok: false,
        packageDirs: Vec::new(),
    };
    if scope_key.is_empty() {
        return empty();
    }
    let Ok(scope_str) = std::fs::read_to_string(scope_path) else {
        return empty();
    };
    if scope_str != scope_key {
        return empty();
    }
    let Ok(raw) = std::fs::read(cache_path) else {
        return empty();
    };
    let Ok(serde_json::Value::Object(obj)) = serde_json::from_slice::<serde_json::Value>(&raw) else {
        return empty();
    };
    let schema = obj.get("schema").and_then(|v| v.as_i64()).unwrap_or(0);
    let saved_scope = obj.get("scopeKey").and_then(|v| v.as_str()).unwrap_or("");
    let saved_tests = obj.get("includeTests").and_then(|v| v.as_bool()).unwrap_or(false);
    let saved_pkg = obj.get("packageName").and_then(|v| v.as_str()).unwrap_or("");
    let files = json_str_vec(&obj, "files");
    if schema != 1
        || saved_scope != scope_key
        || saved_tests != include_tests
        || saved_pkg != pkg_name
        || files.is_empty()
    {
        return empty();
    }
    let y_stamp = file_stamp(spago_yaml);
    let l_stamp = file_stamp(spago_lock);
    let saved_y = obj.get("yamlStamp").and_then(|v| v.as_str()).unwrap_or("");
    let saved_l = obj.get("lockStamp").and_then(|v| v.as_str()).unwrap_or("");
    if y_stamp.is_empty() || l_stamp.is_empty() || y_stamp != saved_y || l_stamp != saved_l {
        return empty();
    }
    FastSpagoResult {
        censorWarnings: json_str_vec(&obj, "censorWarnings"),
        files,
        ok: true,
        packageDirs: json_str_vec(&obj, "packageDirs"),
    }
}

pub fn saveFastSpagoScope(
    cache_path: &str,
    scope_key: &str,
    spago_yaml: &str,
    spago_lock: &str,
    include_tests: bool,
    pkg_name: &str,
    package_dirs: &[String],
    censor_warnings: &[String],
    files: &[String],
) -> WriteResult {
    if scope_key.is_empty() || files.is_empty() {
        return WriteResult { ok: true, error: String::new() };
    }
    let y_stamp = file_stamp(spago_yaml);
    let l_stamp = file_stamp(spago_lock);
    if y_stamp.is_empty() || l_stamp.is_empty() {
        return WriteResult { ok: true, error: String::new() };
    }
    let payload = serde_json::json!({
        "schema": 1,
        "scopeKey": scope_key,
        "includeTests": include_tests,
        "packageName": pkg_name,
        "yamlStamp": y_stamp,
        "lockStamp": l_stamp,
        "packageDirs": package_dirs,
        "censorWarnings": censor_warnings,
        "files": files,
    });
    let Ok(raw) = serde_json::to_vec(&payload) else {
        return WriteResult { ok: false, error: "failed to serialize fast spago scope".into() };
    };
    if let Some(d) = Path::new(cache_path).parent() {
        let _ = std::fs::create_dir_all(d);
    }
    match std::fs::write(cache_path, raw) {
        Ok(()) => WriteResult { ok: true, error: String::new() },
        Err(e) => WriteResult { ok: false, error: e.to_string() },
    }
}

pub struct MuLock {
    mu: Mutex<()>,
}

pub fn newMuLock() -> MuLock {
    MuLock { mu: Mutex::new(()) }
}

pub fn withMuLockImpl(lock: &MuLock, action: impl Fn(()) -> Value) -> Value {
    let _guard = lock.mu.lock().unwrap();
    action(())
}

