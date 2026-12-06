// Handwritten FFI for Purust.Host.Watch (Rust host).
pub fn Purust_Host_Watch_waitForSourceChange(paths: Value, poll_ms: i64) -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| {
        let sleep_ms = poll_ms.max(50) as u64;
        let path_vec: Vec<String> = paths.array_iter().map(|v| v.unwrap_string()).collect();
        let snap = |ps: &[String]| -> Vec<Option<(std::time::SystemTime, u64)>> {
            ps.iter()
                .map(|p| {
                    std::fs::metadata(p)
                        .ok()
                        .and_then(|m| m.modified().ok().map(|t| (t, m.len())))
                })
                .collect()
        };
        let base = snap(&path_vec);
        loop {
            std::thread::sleep(std::time::Duration::from_millis(sleep_ms));
            if snap(&path_vec) != base {
                return Value::Bool(true);
            }
        }
    })))
}
