// Native host implementation of the opt-in persistent Unix-socket build daemon.
use purust_core::{Func1, Value};
use sha2::{Digest, Sha256};
use std::io::Write;
use std::sync::{Condvar, Mutex};

const FORWARDED_ENV_VARS: &[&str] = &[
    "PURUST_QUIET",
    "PURUST_VERBOSE",
    "PURUST_NO_PRUNE",
    "PURUST_NO_CACHE",
    "PURUST_JOBS",
    "PURUST_MONOMORPHIZE",
    "PURUST_TRACE_PHASES",
    "PURUST_REWRITE_LIMIT",
    "PURUST_RELEASE_LTO",
    "PURUST_ARENA_RECORDS",
    "PURUST_GROUP_THRESHOLD",
    "PURUST_PGO_GENERATE",
    "PURUST_PGO_USE",
    "PURUST_PGO_GEN_LTO",
    "PURUST_RELEASE_STRIP",
    "CARGO_TARGET_DIR",
    "RUSTFLAGS",
    "CFLAGS",
];

pub struct DaemonServer {
    inner: platform::ServerInner,
}

pub struct DaemonConn {
    inner: platform::ConnInner,
}

pub struct DaemonLatch {
    state: Mutex<Option<(bool, String)>>,
    cv: Condvar,
}

pub struct StartResult {
    pub alreadyRunning: bool,
    pub message: String,
    pub ok: bool,
}

pub struct StopResult {
    pub message: String,
    pub ok: bool,
    pub wasRunning: bool,
}

pub struct StatusResult {
    pub message: String,
    pub running: bool,
}

pub struct ClientBuildResult {
    pub exitCode: i64,
    pub fallback: bool,
}

pub struct BindServerResult {
    pub error: String,
    pub ok: bool,
    pub server: DaemonServer,
}

pub struct DaemonReq {
    pub args: Vec<String>,
    pub conn: DaemonConn,
    pub cwd: String,
    pub envPairs: Vec<String>,
    pub kind: String,
}

pub struct CaptureResult {
    pub exitCode: i64,
    pub stderr: String,
    pub stdout: String,
}

pub struct LatchResult {
    pub error: String,
    pub ok: bool,
}

fn is_ci_env() -> bool {
    match std::env::var("CI") {
        Ok(v) => {
            let t = v.trim();
            !t.is_empty() && t != "0" && !t.eq_ignore_ascii_case("false")
        }
        Err(_) => false,
    }
}

pub fn isDaemonSupported() -> bool {
    platform::is_daemon_supported()
}

pub fn daemonEnvEnabled() -> bool {
    platform::daemon_env_enabled()
}

pub fn isInteractiveStderr() -> bool {
    platform::is_interactive_stderr()
}

unsafe extern "C" {
    fn mi_option_set(option: std::ffi::c_int, value: std::ffi::c_long);
    fn mi_collect(force: bool);
}

pub fn exitProcessArena() {
    perceus_ptr::PhaseArena::exit_process();
    // Batch CLI binaries disable mimalloc purging (`mi_option_purge_delay = -1`).
    // Re-enable page purging (10 ms delay) in the long-lived daemon process so
    // temporary build allocations return cleanly to the OS between builds.
    unsafe {
        mi_option_set(15, 10);
    }
}

pub fn currentWorkingDir() -> String {
    std::env::current_dir()
        .and_then(|p| std::fs::canonicalize(&p).or(Ok(p)))
        .map(|p| p.to_string_lossy().into_owned())
        .unwrap_or_else(|_| ".".to_owned())
}

pub fn defaultSocketPath() -> String {
    platform::default_socket_path()
}

pub fn daemonStart(socket_path: &str) -> StartResult {
    platform::daemon_start(socket_path)
}

pub fn daemonStop(socket_path: &str) -> StopResult {
    platform::daemon_stop(socket_path)
}

pub fn daemonStatus(socket_path: &str) -> StatusResult {
    platform::daemon_status(socket_path)
}

pub fn daemonClientBuild(socket_path: &str, args: Vec<String>) -> ClientBuildResult {
    platform::daemon_client_build(socket_path, args)
}

pub fn daemonBind(socket_path: &str) -> BindServerResult {
    platform::daemon_bind(socket_path)
}

pub fn daemonAccept(server: &DaemonServer) -> DaemonReq {
    platform::daemon_accept(server)
}

pub fn daemonReplyStatus(conn: &DaemonConn, server: &DaemonServer, workspaces: i64) {
    platform::daemon_reply_status(conn, server, workspaces)
}

pub fn daemonReplyStop(conn: &DaemonConn) {
    platform::daemon_reply_stop(conn)
}

pub fn daemonReplyBuild(conn: &DaemonConn, exit_code: i64, stdout: &str, stderr: &str) {
    platform::daemon_reply_build(conn, exit_code, stdout, stderr)
}

pub fn daemonCloseServer(server: &DaemonServer) {
    platform::daemon_close_server(server)
}

pub fn runCapturedInDirImpl(
    cwd: &str,
    env_pairs: &[String],
    action: Func1<(), Value>,
) -> CaptureResult {
    platform::run_captured_in_dir(cwd, env_pairs, action)
}

pub fn newLatch() -> DaemonLatch {
    DaemonLatch {
        state: Mutex::new(None),
        cv: Condvar::new(),
    }
}

pub fn signalLatch(latch: &DaemonLatch, is_err: bool, err_msg: &str) {
    let mut g = latch.state.lock().unwrap();
    *g = Some((!is_err, err_msg.to_owned()));
    latch.cv.notify_all();
}

pub fn waitLatch(latch: &DaemonLatch) -> LatchResult {
    let mut g = latch.state.lock().unwrap();
    while g.is_none() {
        g = latch.cv.wait(g).unwrap();
    }
    let (ok, error) = g.take().unwrap();
    LatchResult { ok, error }
}

pub fn exitWithCode(code: i64) {
    let _ = std::io::stdout().flush();
    let _ = std::io::stderr().flush();
    std::process::exit(code.clamp(0, 255) as i32);
}

#[cfg(unix)]
mod platform {
    use super::*;
    use std::ffi::c_char;
    use std::io::{BufRead, BufReader, Read};
    use std::os::unix::fs::PermissionsExt;
    use std::os::unix::io::{AsRawFd, FromRawFd};
    use std::os::unix::net::{UnixListener, UnixStream};
    use std::os::unix::process::CommandExt;
    use std::path::Path;
    use std::process::{Command, Stdio};
    use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
    use std::time::{Duration, Instant, UNIX_EPOCH};

    #[cfg(target_os = "macos")]
    type NfdsT = u32;
    #[cfg(not(target_os = "macos"))]
    type NfdsT = std::ffi::c_ulong;

    #[repr(C)]
    struct PollFd {
        fd: i32,
        events: i16,
        revents: i16,
    }

    const POLLIN: i16 = 0x0001;
    const DEFAULT_IDLE_TIMEOUT_SECS: u64 = 1800; // 30 minutes
    const SIGINT: i32 = 2;
    const SIGTERM: i32 = 15;

    unsafe extern "C" {
        fn getuid() -> u32;
        fn isatty(fd: i32) -> i32;
        fn setsid() -> i32;
        fn pipe(fds: *mut i32) -> i32;
        fn dup(oldfd: i32) -> i32;
        fn dup2(oldfd: i32, newfd: i32) -> i32;
        fn close(fd: i32) -> i32;
        fn poll(fds: *mut PollFd, nfds: NfdsT, timeout: i32) -> i32;
        fn unlink(path: *const c_char) -> i32;
        fn signal(sig: i32, handler: extern "C" fn(i32)) -> usize;
        fn _exit(status: i32) -> !;
    }

    static SIG_SOCKET_READY: AtomicBool = AtomicBool::new(false);
    static mut SIG_SOCKET_BYTES: [u8; 512] = [0u8; 512];

    extern "C" fn handle_shutdown_signal(_sig: i32) {
        if SIG_SOCKET_READY.load(Ordering::Acquire) {
            unsafe {
                let ptr = std::ptr::addr_of!(SIG_SOCKET_BYTES) as *const c_char;
                unlink(ptr);
            }
        }
        unsafe {
            _exit(0);
        }
    }

    fn register_signal_cleanup(socket_path: &str) {
        let bytes = socket_path.as_bytes();
        if bytes.len() + 1 <= 512 {
            unsafe {
                let dst = std::ptr::addr_of_mut!(SIG_SOCKET_BYTES) as *mut u8;
                std::ptr::copy_nonoverlapping(bytes.as_ptr(), dst, bytes.len());
                *dst.add(bytes.len()) = 0;
            }
            SIG_SOCKET_READY.store(true, Ordering::Release);
            unsafe {
                signal(SIGINT, handle_shutdown_signal);
                signal(SIGTERM, handle_shutdown_signal);
            }
        }
    }

    pub struct ServerInner {
        listener: Option<UnixListener>,
        socket_path: String,
        started: Instant,
        requests: AtomicU64,
        idle_timeout: Option<Duration>,
    }

    pub struct ConnInner {
        stream: Mutex<Option<UnixStream>>,
    }

    struct StatusInfo {
        pid: u64,
        uptime_ms: u64,
        requests: u64,
        workspaces: i64,
        socket: String,
    }

    struct EnvGuard {
        saved: Vec<(&'static str, Option<String>)>,
    }

    impl EnvGuard {
        fn apply(env_pairs: &[String]) -> Self {
            let mut saved = Vec::with_capacity(FORWARDED_ENV_VARS.len());
            for &key in FORWARDED_ENV_VARS {
                saved.push((key, std::env::var(key).ok()));
                std::env::remove_var(key);
            }
            for pair in env_pairs {
                if let Some((k, v)) = pair.split_once('=') {
                    if FORWARDED_ENV_VARS.contains(&k) {
                        std::env::set_var(k, v);
                    }
                }
            }
            Self { saved }
        }
    }

    impl Drop for EnvGuard {
        fn drop(&mut self) {
            for (key, orig) in self.saved.drain(..) {
                match orig {
                    Some(v) => std::env::set_var(key, v),
                    None => std::env::remove_var(key),
                }
            }
        }
    }

    fn collect_client_env_pairs() -> Vec<String> {
        let mut out = Vec::new();
        for &key in FORWARDED_ENV_VARS {
            if let Ok(val) = std::env::var(key) {
                out.push(format!("{key}={val}"));
            }
        }
        out
    }

    fn configured_idle_timeout() -> Option<Duration> {
        let secs = std::env::var("PURUST_DAEMON_IDLE_SECS")
            .ok()
            .and_then(|v| v.trim().parse::<u64>().ok())
            .unwrap_or(DEFAULT_IDLE_TIMEOUT_SECS);
        if secs == 0 {
            None
        } else {
            Some(Duration::from_secs(secs))
        }
    }

    pub fn is_daemon_supported() -> bool {
        true
    }

    pub fn daemon_env_enabled() -> bool {
        if is_ci_env() {
            return false;
        }
        match std::env::var("PURUST_DAEMON") {
            Ok(v) => {
                let t = v.trim();
                t == "1" || t.eq_ignore_ascii_case("true")
            }
            Err(_) => false,
        }
    }

    pub fn is_interactive_stderr() -> bool {
        !is_ci_env() && unsafe { isatty(2) != 0 }
    }

    pub fn default_socket_path() -> String {
        if let Ok(env_sock) = std::env::var("PURUST_DAEMON_SOCKET") {
            let trimmed = env_sock.trim();
            if !trimmed.is_empty() {
                return trimmed.to_owned();
            }
        }
        let uid = unsafe { getuid() };
        let exe_key = match std::env::current_exe() {
            Ok(p) => {
                let canon = std::fs::canonicalize(&p).unwrap_or(p);
                let (len, mt) = std::fs::metadata(&canon)
                    .map(|m| {
                        let ns = m
                            .modified()
                            .ok()
                            .and_then(|t| t.duration_since(UNIX_EPOCH).ok())
                            .map(|d| d.as_nanos())
                            .unwrap_or(0);
                        (m.len(), ns)
                    })
                    .unwrap_or((0, 0));
                format!("{}:{}:{}", canon.display(), len, mt)
            }
            Err(_) => "purust".to_owned(),
        };
        let digest = Sha256::digest(exe_key.as_bytes());
        let tag = hex::encode(&digest[..6]);
        format!("/tmp/purust-daemon-{uid}-{tag}.sock")
    }

    fn send_json_line(stream: &mut UnixStream, payload: &serde_json::Value) -> std::io::Result<()> {
        let mut line = serde_json::to_vec(payload)
            .map_err(|e| std::io::Error::new(std::io::ErrorKind::InvalidData, e))?;
        line.push(b'\n');
        stream.write_all(&line)?;
        stream.flush()
    }

    fn query_status_raw(socket_path: &str) -> std::io::Result<StatusInfo> {
        let mut stream = UnixStream::connect(socket_path)?;
        let _ = stream.set_read_timeout(Some(Duration::from_secs(5)));
        let _ = stream.set_write_timeout(Some(Duration::from_secs(5)));
        send_json_line(&mut stream, &serde_json::json!({ "cmd": "status" }))?;
        let mut reader = BufReader::new(stream);
        let mut line = String::new();
        reader.read_line(&mut line)?;
        let val: serde_json::Value = serde_json::from_str(line.trim())
            .map_err(|e| std::io::Error::new(std::io::ErrorKind::InvalidData, e))?;
        let obj = val
            .as_object()
            .ok_or_else(|| std::io::Error::new(std::io::ErrorKind::InvalidData, "not an object"))?;
        Ok(StatusInfo {
            pid: obj.get("pid").and_then(|v| v.as_u64()).unwrap_or(0),
            uptime_ms: obj.get("uptime_ms").and_then(|v| v.as_u64()).unwrap_or(0),
            requests: obj.get("requests").and_then(|v| v.as_u64()).unwrap_or(0),
            workspaces: obj.get("workspaces").and_then(|v| v.as_i64()).unwrap_or(0),
            socket: obj
                .get("socket")
                .and_then(|v| v.as_str())
                .unwrap_or(socket_path)
                .to_owned(),
        })
    }

    fn spawn_detached_daemon(socket_path: &str) -> std::io::Result<()> {
        let exe = std::env::current_exe()?;
        let mut cmd = Command::new(exe);
        cmd.arg("daemon")
            .arg("serve")
            .arg("--socket")
            .arg(socket_path)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null());
        for &var in FORWARDED_ENV_VARS {
            cmd.env_remove(var);
        }
        unsafe {
            cmd.pre_exec(|| {
                setsid();
                Ok(())
            });
        }
        cmd.spawn()?;
        Ok(())
    }

    fn wait_for_daemon_ready(socket_path: &str, max_wait: Duration) -> Option<StatusInfo> {
        let start = Instant::now();
        let mut sleep_ms = 1u64;
        while start.elapsed() < max_wait {
            if let Ok(st) = query_status_raw(socket_path) {
                return Some(st);
            }
            std::thread::sleep(Duration::from_millis(sleep_ms));
            if sleep_ms < 10 {
                sleep_ms = (sleep_ms * 2).min(10);
            }
        }
        None
    }

    pub fn daemon_start(socket_path: &str) -> StartResult {
        if let Ok(st) = query_status_raw(socket_path) {
            return StartResult {
                ok: true,
                alreadyRunning: true,
                message: format!(
                    "purust daemon already running (pid={}, socket={})",
                    st.pid, socket_path
                ),
            };
        }
        if Path::new(socket_path).exists() {
            let _ = std::fs::remove_file(socket_path);
        }
        if let Err(e) = spawn_detached_daemon(socket_path) {
            return StartResult {
                ok: false,
                alreadyRunning: false,
                message: format!("failed to spawn purust daemon: {e}"),
            };
        }
        match wait_for_daemon_ready(socket_path, Duration::from_secs(5)) {
            Some(st) => StartResult {
                ok: true,
                alreadyRunning: false,
                message: format!("purust daemon started (pid={}, socket={})", st.pid, socket_path),
            },
            None => StartResult {
                ok: false,
                alreadyRunning: false,
                message: format!("purust daemon failed to become ready at {socket_path}"),
            },
        }
    }

    pub fn daemon_stop(socket_path: &str) -> StopResult {
        let Ok(mut stream) = UnixStream::connect(socket_path) else {
            if Path::new(socket_path).exists() {
                let _ = std::fs::remove_file(socket_path);
            }
            return StopResult {
                ok: true,
                wasRunning: false,
                message: format!("purust daemon not running ({socket_path})"),
            };
        };
        let _ = stream.set_read_timeout(Some(Duration::from_secs(5)));
        let _ = stream.set_write_timeout(Some(Duration::from_secs(5)));
        let _ = send_json_line(&mut stream, &serde_json::json!({ "cmd": "stop" }));
        let mut ack = [0u8; 16];
        let _ = stream.read(&mut ack);
        drop(stream);
        let start = Instant::now();
        while start.elapsed() < Duration::from_secs(2) && Path::new(socket_path).exists() {
            if UnixStream::connect(socket_path).is_err() {
                break;
            }
            std::thread::sleep(Duration::from_millis(5));
        }
        StopResult {
            ok: true,
            wasRunning: true,
            message: format!("purust daemon stopped ({socket_path})"),
        }
    }

    pub fn daemon_status(socket_path: &str) -> StatusResult {
        match query_status_raw(socket_path) {
            Ok(st) => StatusResult {
                running: true,
                message: format!(
                    "purust daemon running (pid={}, uptime={}ms, requests={}, workspaces={}, socket={})",
                    st.pid, st.uptime_ms, st.requests, st.workspaces, st.socket
                ),
            },
            Err(_) => StatusResult {
                running: false,
                message: format!("purust daemon not running ({socket_path})"),
            },
        }
    }

    fn connect_or_autostart(socket_path: &str) -> std::io::Result<UnixStream> {
        if let Ok(stream) = UnixStream::connect(socket_path) {
            return Ok(stream);
        }
        if Path::new(socket_path).exists() {
            let _ = std::fs::remove_file(socket_path);
        }
        spawn_detached_daemon(socket_path)?;
        let start = Instant::now();
        let mut sleep_ms = 1u64;
        while start.elapsed() < Duration::from_secs(5) {
            if let Ok(stream) = UnixStream::connect(socket_path) {
                return Ok(stream);
            }
            std::thread::sleep(Duration::from_millis(sleep_ms));
            if sleep_ms < 10 {
                sleep_ms = (sleep_ms * 2).min(10);
            }
        }
        Err(std::io::Error::new(
            std::io::ErrorKind::TimedOut,
            "timed out waiting for purust daemon",
        ))
    }

    fn read_exact_u32(r: &mut impl Read) -> std::io::Result<usize> {
        let mut buf = [0u8; 4];
        r.read_exact(&mut buf)?;
        Ok(u32::from_be_bytes(buf) as usize)
    }

    pub fn daemon_client_build(socket_path: &str, args: Vec<String>) -> ClientBuildResult {
        let Ok(mut stream) = connect_or_autostart(socket_path) else {
            return ClientBuildResult {
                fallback: true,
                exitCode: 0,
            };
        };
        let cwd = currentWorkingDir();
        let env_pairs = collect_client_env_pairs();
        let payload = serde_json::json!({
            "cmd": "build",
            "cwd": cwd,
            "args": args,
            "env": env_pairs,
        });
        if send_json_line(&mut stream, &payload).is_err() {
            return ClientBuildResult {
                fallback: true,
                exitCode: 0,
            };
        }
        let mut exit_buf = [0u8; 1];
        if stream.read_exact(&mut exit_buf).is_err() {
            return ClientBuildResult {
                fallback: true,
                exitCode: 0,
            };
        }
        let Ok(out_len) = read_exact_u32(&mut stream) else {
            return ClientBuildResult {
                fallback: true,
                exitCode: 0,
            };
        };
        if out_len > 0 {
            let mut out_bytes = vec![0u8; out_len];
            if stream.read_exact(&mut out_bytes).is_err() {
                return ClientBuildResult {
                    fallback: true,
                    exitCode: 0,
                };
            }
            let mut out = std::io::stdout().lock();
            let _ = out.write_all(&out_bytes);
            let _ = out.flush();
        }
        let Ok(err_len) = read_exact_u32(&mut stream) else {
            return ClientBuildResult {
                fallback: true,
                exitCode: 0,
            };
        };
        if err_len > 0 {
            let mut err_bytes = vec![0u8; err_len];
            if stream.read_exact(&mut err_bytes).is_err() {
                return ClientBuildResult {
                    fallback: true,
                    exitCode: 0,
                };
            }
            let mut err = std::io::stderr().lock();
            let _ = err.write_all(&err_bytes);
            let _ = err.flush();
        }
        ClientBuildResult {
            fallback: false,
            exitCode: exit_buf[0] as i64,
        }
    }

    pub fn daemon_bind(socket_path: &str) -> BindServerResult {
        perceus_ptr::PhaseArena::exit_process();
        if Path::new(socket_path).exists() {
            if UnixStream::connect(socket_path).is_ok() {
                return BindServerResult {
                    ok: false,
                    error: format!("purust daemon already running at {socket_path}"),
                    server: DaemonServer {
                        inner: ServerInner {
                            listener: None,
                            socket_path: String::new(),
                            started: Instant::now(),
                            requests: AtomicU64::new(0),
                            idle_timeout: None,
                        },
                    },
                };
            }
            let _ = std::fs::remove_file(socket_path);
        }
        if let Some(parent) = Path::new(socket_path).parent() {
            let _ = std::fs::create_dir_all(parent);
        }
        match UnixListener::bind(socket_path) {
            Ok(listener) => {
                let _ = std::fs::set_permissions(socket_path, std::fs::Permissions::from_mode(0o600));
                register_signal_cleanup(socket_path);
                BindServerResult {
                    ok: true,
                    error: String::new(),
                    server: DaemonServer {
                        inner: ServerInner {
                            listener: Some(listener),
                            socket_path: socket_path.to_owned(),
                            started: Instant::now(),
                            requests: AtomicU64::new(0),
                            idle_timeout: configured_idle_timeout(),
                        },
                    },
                }
            }
            Err(e) => BindServerResult {
                ok: false,
                error: format!("failed to bind daemon socket {socket_path}: {e}"),
                server: DaemonServer {
                    inner: ServerInner {
                        listener: None,
                        socket_path: String::new(),
                        started: Instant::now(),
                        requests: AtomicU64::new(0),
                        idle_timeout: None,
                    },
                },
            },
        }
    }

    fn eof_req() -> DaemonReq {
        DaemonReq {
            kind: "eof".to_owned(),
            cwd: String::new(),
            args: Vec::new(),
            envPairs: Vec::new(),
            conn: DaemonConn {
                inner: ConnInner {
                    stream: Mutex::new(None),
                },
            },
        }
    }

    pub fn daemon_accept(server: &DaemonServer) -> DaemonReq {
        let Some(ref listener) = server.inner.listener else {
            return eof_req();
        };
        let wait_start = Instant::now();
        loop {
            if let Some(limit) = server.inner.idle_timeout {
                let elapsed = wait_start.elapsed();
                if elapsed >= limit {
                    return eof_req();
                }
                let rem_ms = limit
                    .saturating_sub(elapsed)
                    .as_millis()
                    .min(i32::MAX as u128) as i32;
                let mut pfd = PollFd {
                    fd: listener.as_raw_fd(),
                    events: POLLIN,
                    revents: 0,
                };
                let rc = unsafe { poll(&mut pfd as *mut PollFd, 1, rem_ms.max(1)) };
                if rc == 0 {
                    return eof_req();
                }
                if rc < 0 {
                    continue;
                }
            }
            let Ok((stream, _)) = listener.accept() else {
                return eof_req();
            };
            let _ = stream.set_read_timeout(Some(Duration::from_secs(30)));
            let mut reader = BufReader::new(stream);
            let mut line = String::new();
            let Ok(n) = reader.read_line(&mut line) else {
                continue;
            };
            if n == 0 {
                continue;
            }
            let Ok(serde_json::Value::Object(obj)) = serde_json::from_str::<serde_json::Value>(line.trim()) else {
                continue;
            };
            let cmd = obj
                .get("cmd")
                .and_then(|v| v.as_str())
                .unwrap_or("")
                .to_owned();
            let cwd = obj
                .get("cwd")
                .and_then(|v| v.as_str())
                .unwrap_or("")
                .to_owned();
            let args: Vec<String> = obj
                .get("args")
                .and_then(|v| v.as_array())
                .map(|arr| {
                    arr.iter()
                        .filter_map(|x| x.as_str().map(|s| s.to_owned()))
                        .collect()
                })
                .unwrap_or_default();
            let env_pairs: Vec<String> = obj
                .get("env")
                .and_then(|v| v.as_array())
                .map(|arr| {
                    arr.iter()
                        .filter_map(|x| x.as_str().map(|s| s.to_owned()))
                        .collect()
                })
                .unwrap_or_default();
            let stream = reader.into_inner();
            let _ = stream.set_read_timeout(None);
            if cmd == "build" {
                server.inner.requests.fetch_add(1, Ordering::Relaxed);
            }
            return DaemonReq {
                kind: cmd,
                cwd,
                args,
                envPairs: env_pairs,
                conn: DaemonConn {
                    inner: ConnInner {
                        stream: Mutex::new(Some(stream)),
                    },
                },
            };
        }
    }

    pub fn daemon_reply_status(conn: &DaemonConn, server: &DaemonServer, workspaces: i64) {
        if let Some(mut stream) = conn.inner.stream.lock().unwrap().take() {
            let st = serde_json::json!({
                "pid": std::process::id(),
                "uptime_ms": server.inner.started.elapsed().as_millis() as u64,
                "requests": server.inner.requests.load(Ordering::Relaxed),
                "workspaces": workspaces,
                "socket": server.inner.socket_path,
            });
            let _ = send_json_line(&mut stream, &st);
        }
    }

    pub fn daemon_reply_stop(conn: &DaemonConn) {
        if let Some(mut stream) = conn.inner.stream.lock().unwrap().take() {
            let _ = stream.write_all(b"ok\n");
            let _ = stream.flush();
        }
    }

    pub fn daemon_reply_build(conn: &DaemonConn, exit_code: i64, stdout: &str, stderr: &str) {
        if let Some(mut stream) = conn.inner.stream.lock().unwrap().take() {
            let out_b = stdout.as_bytes();
            let err_b = stderr.as_bytes();
            let code = exit_code.clamp(0, 255) as u8;
            let mut frame = Vec::with_capacity(1 + 4 + out_b.len() + 4 + err_b.len());
            frame.push(code);
            frame.extend_from_slice(&(out_b.len() as u32).to_be_bytes());
            frame.extend_from_slice(out_b);
            frame.extend_from_slice(&(err_b.len() as u32).to_be_bytes());
            frame.extend_from_slice(err_b);
            let _ = stream.write_all(&frame);
            let _ = stream.flush();
        }
    }

    pub fn daemon_close_server(server: &DaemonServer) {
        SIG_SOCKET_READY.store(false, Ordering::Release);
        if !server.inner.socket_path.is_empty() {
            let _ = std::fs::remove_file(&server.inner.socket_path);
        }
    }

    pub fn run_captured_in_dir(
        cwd: &str,
        env_pairs: &[String],
        action: Func1<(), Value>,
    ) -> CaptureResult {
        if let Err(e) = std::env::set_current_dir(cwd) {
            return CaptureResult {
                exitCode: 1,
                stdout: String::new(),
                stderr: format!("[purust] error: failed to chdir to {cwd}: {e}\n"),
            };
        }
        let _env_guard = EnvGuard::apply(env_pairs);
        let _ = std::io::stdout().flush();
        let _ = std::io::stderr().flush();

        let mut out_fds = [-1i32; 2];
        let mut err_fds = [-1i32; 2];
        if unsafe { pipe(out_fds.as_mut_ptr()) } != 0 {
            return CaptureResult {
                exitCode: 1,
                stdout: String::new(),
                stderr: "[purust] error: failed to create stdout pipe\n".to_owned(),
            };
        }
        if unsafe { pipe(err_fds.as_mut_ptr()) } != 0 {
            unsafe {
                close(out_fds[0]);
                close(out_fds[1]);
            }
            return CaptureResult {
                exitCode: 1,
                stdout: String::new(),
                stderr: "[purust] error: failed to create stderr pipe\n".to_owned(),
            };
        }

        let saved_out = unsafe { dup(1) };
        let saved_err = unsafe { dup(2) };
        unsafe {
            dup2(out_fds[1], 1);
            dup2(err_fds[1], 2);
            close(out_fds[1]);
            close(err_fds[1]);
        }

        let out_reader_fd = out_fds[0];
        let err_reader_fd = err_fds[0];
        let out_thread = std::thread::spawn(move || {
            let mut f = unsafe { std::fs::File::from_raw_fd(out_reader_fd) };
            let mut buf = Vec::new();
            let _ = f.read_to_end(&mut buf);
            buf
        });
        let err_thread = std::thread::spawn(move || {
            let mut f = unsafe { std::fs::File::from_raw_fd(err_reader_fd) };
            let mut buf = Vec::new();
            let _ = f.read_to_end(&mut buf);
            buf
        });

        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            action(()).call_effect_ref().unwrap_int()
        }));

        let (exit_code, panic_msg) = match res {
            Ok(code) => (code, None),
            Err(payload) => {
                let msg = if let Some(s) = payload.downcast_ref::<&'static str>() {
                    (*s).to_owned()
                } else if let Some(s) = payload.downcast_ref::<String>() {
                    s.clone()
                } else {
                    "internal compiler panic".to_owned()
                };
                (1, Some(format!("[purust] error: {msg}\n")))
            }
        };

        let _ = std::io::stdout().flush();
        let _ = std::io::stderr().flush();
        unsafe {
            dup2(saved_out, 1);
            dup2(saved_err, 2);
            close(saved_out);
            close(saved_err);
        }

        let out_bytes = out_thread.join().unwrap_or_default();
        let mut err_bytes = err_thread.join().unwrap_or_default();
        if let Some(msg) = panic_msg {
            err_bytes.extend_from_slice(msg.as_bytes());
        }

        // Promptly return freed temporary build pages to the OS.
        unsafe {
            mi_collect(true);
        }

        CaptureResult {
            exitCode: exit_code,
            stdout: String::from_utf8_lossy(&out_bytes).into_owned(),
            stderr: String::from_utf8_lossy(&err_bytes).into_owned(),
        }
    }
}

#[cfg(not(unix))]
mod platform {
    use super::*;

    pub struct ServerInner;
    pub struct ConnInner;

    pub fn is_daemon_supported() -> bool {
        false
    }

    pub fn daemon_env_enabled() -> bool {
        false
    }

    pub fn is_interactive_stderr() -> bool {
        false
    }

    pub fn default_socket_path() -> String {
        String::new()
    }

    pub fn daemon_start(_socket_path: &str) -> StartResult {
        StartResult {
            ok: false,
            alreadyRunning: false,
            message: "purust daemon is only supported on Unix platforms".to_owned(),
        }
    }

    pub fn daemon_stop(_socket_path: &str) -> StopResult {
        StopResult {
            ok: true,
            wasRunning: false,
            message: "purust daemon is not supported on this platform".to_owned(),
        }
    }

    pub fn daemon_status(_socket_path: &str) -> StatusResult {
        StatusResult {
            running: false,
            message: "purust daemon is not supported on this platform".to_owned(),
        }
    }

    pub fn daemon_client_build(_socket_path: &str, _args: Vec<String>) -> ClientBuildResult {
        ClientBuildResult {
            fallback: true,
            exitCode: 0,
        }
    }

    pub fn daemon_bind(_socket_path: &str) -> BindServerResult {
        BindServerResult {
            ok: false,
            error: "purust daemon is only supported on Unix platforms".to_owned(),
            server: DaemonServer { inner: ServerInner },
        }
    }

    pub fn daemon_accept(_server: &DaemonServer) -> DaemonReq {
        DaemonReq {
            kind: "eof".to_owned(),
            cwd: String::new(),
            args: Vec::new(),
            envPairs: Vec::new(),
            conn: DaemonConn { inner: ConnInner },
        }
    }

    pub fn daemon_reply_status(_conn: &DaemonConn, _server: &DaemonServer, _workspaces: i64) {}
    pub fn daemon_reply_stop(_conn: &DaemonConn) {}
    pub fn daemon_reply_build(_conn: &DaemonConn, _exit_code: i64, _stdout: &str, _stderr: &str) {}
    pub fn daemon_close_server(_server: &DaemonServer) {}

    pub fn run_captured_in_dir(
        _cwd: &str,
        _env_pairs: &[String],
        _action: Func1<(), Value>,
    ) -> CaptureResult {
        CaptureResult {
            exitCode: 1,
            stdout: String::new(),
            stderr: "[purust] error: daemon capture unsupported on this platform\n".to_owned(),
        }
    }
}
