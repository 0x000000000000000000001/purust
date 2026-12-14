use std::sync::atomic::{AtomicI64, Ordering};

static BUMPS: AtomicI64 = AtomicI64::new(0);

pub fn CafMonomorphRecords_bumpInt(x: i64) -> i64 {
    BUMPS.fetch_add(1, Ordering::SeqCst);
    x
}

pub fn CafMonomorphRecords_bumpNum(x: f64) -> f64 {
    BUMPS.fetch_add(1, Ordering::SeqCst);
    x
}

pub fn CafMonomorphRecords_bumpStr(s: String) -> String {
    BUMPS.fetch_add(1, Ordering::SeqCst);
    s
}

pub fn CafMonomorphRecords_getBumps(_unit: ()) -> i64 {
    BUMPS.load(Ordering::SeqCst)
}
