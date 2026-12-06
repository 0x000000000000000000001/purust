static PURUST_QUIET_FLAG: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);
static PURUST_VERBOSE_FLAG: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

pub fn Purust_Metrics_now() -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(|_| {
        static START: std::sync::OnceLock<std::time::Instant> = std::sync::OnceLock::new();
        Value::Number(START.get_or_init(std::time::Instant::now).elapsed().as_secs_f64() * 1000.0)
    })))
}

pub fn Purust_Metrics_setVerbosity(quiet: bool, verbose: bool) -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| {
        PURUST_QUIET_FLAG.store(quiet, std::sync::atomic::Ordering::SeqCst);
        PURUST_VERBOSE_FLAG.store(verbose, std::sync::atomic::Ordering::SeqCst);
        Value::Unit
    })))
}

pub fn Purust_Metrics_isQuiet() -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(|_| {
        let env_q = std::env::var("PURUST_QUIET").ok().as_deref() == Some("1");
        Value::Bool(PURUST_QUIET_FLAG.load(std::sync::atomic::Ordering::SeqCst) || env_q)
    })))
}

pub fn Purust_Metrics_isVerbose() -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(|_| {
        let env_v = std::env::var("PURUST_VERBOSE").ok().as_deref() == Some("1");
        Value::Bool(PURUST_VERBOSE_FLAG.load(std::sync::atomic::Ordering::SeqCst) || env_v)
    })))
}
