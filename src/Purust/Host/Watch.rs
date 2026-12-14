// Handwritten FFI for Purust.Host.Watch (Rust host).
pub fn waitForSourceChange(paths: &[String], poll_ms: i64) -> bool {
    let sleep_ms = poll_ms.max(50) as u64;
    let snap = |ps: &[String]| -> Vec<Option<(std::time::SystemTime, u64)>> {
        ps.iter()
            .map(|p| {
                std::fs::metadata(p)
                    .ok()
                    .and_then(|m| m.modified().ok().map(|t| (t, m.len())))
            })
            .collect()
    };
    let base = snap(paths);
    loop {
        std::thread::sleep(std::time::Duration::from_millis(sleep_ms));
        if snap(paths) != base {
            return true;
        }
    }
}
