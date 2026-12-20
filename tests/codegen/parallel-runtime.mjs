// Runtime unit tests for purust_core::purust_par in both Rc (local) and Arc (--threaded) modes:
// covers empty/1/non-multiple lengths, aliasing, nested reentrancy, concurrent callers,
// panic drop-safety and pool reuse, IEEE-754 special f64 values, i32 modular folds, and env flags.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { spawnSync } from 'node:child_process';
import { codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { empty as emptySet } from '../../output/Data.Set/index.js';
import { threadedPrelude } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

function runSuite(threaded, envExtra = {}) {
  const basePrelude = codegenPrelude(emptySet);
  const prelude = threaded ? threadedPrelude(basePrelude) : basePrelude;
  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;

use std::sync::atomic::{AtomicUsize, Ordering};

struct DropCounter {
    val: i32,
    drops: &'static AtomicUsize,
}
impl Drop for DropCounter {
    fn drop(&mut self) {
        self.drops.fetch_add(1, Ordering::SeqCst);
    }
}

fn bitmix(mut x: i32) -> i32 {
    for _ in 0..16 {
        x = x.wrapping_mul(0x45d9f3bu32 as i32) ^ ((x as u32) >> 13) as i32;
        x = x.wrapping_add(0x165667bu32 as i32) ^ (x << 7);
    }
    x
}

fn main() {
    use purust_core::purust_par::*;

    // 1. Edge lengths: 0, 1, 2, 777 (non-multiple of core count), 20000
    for len in [0usize, 1, 2, 7, 63, 64, 777, 20000] {
        let src: Vec<i32> = (0..len).map(|i| (i as i32).wrapping_mul(17).wrapping_sub(500)).collect();
        let expected: Vec<i32> = src.iter().map(|&x| bitmix(x)).collect();
        let actual = par_map_slice(&src, 16, |&x| bitmix(x));
        assert_eq!(actual, expected, "par_map_slice failed at len={len}");

        let exp_idx: Vec<i32> = src.iter().enumerate().map(|(i, &x)| bitmix(x ^ (i as i32))).collect();
        let act_idx = par_map_indexed_slice(&src, 16, |i, &x| bitmix(x ^ (i as i32)));
        assert_eq!(act_idx, exp_idx, "par_map_indexed_slice failed at len={len}");

        // Aliasing: same slice passed as both a and b
        let exp_zip: Vec<i32> = src.iter().zip(src.iter()).map(|(&a, &b)| a.wrapping_add(b.wrapping_mul(3))).collect();
        let act_zip = par_zip_with_slice(&src, &src, 16, |&a, &b| a.wrapping_add(b.wrapping_mul(3)));
        assert_eq!(act_zip, exp_zip, "par_zip_with_slice aliasing failed at len={len}");

        // Filter preserves exact order
        let exp_flt: Vec<i32> = src.iter().copied().filter(|&x| (x & 3) == 1).collect();
        let act_flt = par_filter_copy_slice(&src, 16, |&x| (x & 3) == 1);
        assert_eq!(act_flt, exp_flt, "par_filter_copy_slice failed at len={len}");

        let exp_fltc: Vec<String> = src.iter().filter(|&&x| (x & 7) == 0).map(|x| x.to_string()).collect();
        let str_src: Vec<String> = src.iter().map(|x| x.to_string()).collect();
        let act_fltc = par_filter_clone_slice(&str_src, 16, |s| (s.parse::<i32>().unwrap() & 7) == 0);
        assert_eq!(act_fltc, exp_fltc, "par_filter_clone_slice failed at len={len}");

        // Associative i32 folds: add, mul, xor, min, max with non-zero init and modular overflow
        let exp_add = src.iter().fold(i32::MAX - 5, |a, &x| a.wrapping_add(bitmix(x)));
        let act_add = par_foldl_i32_slice(&src, i32::MAX - 5, 16, |_, &x| bitmix(x), i32::wrapping_add);
        assert_eq!(act_add, exp_add, "fold add len={len}");

        let exp_mul = src.iter().fold(3i32, |a, &x| a.wrapping_mul(x | 1));
        let act_mul = par_foldl_i32_slice(&src, 3i32, 16, |_, &x| x | 1, i32::wrapping_mul);
        assert_eq!(act_mul, exp_mul, "fold mul len={len}");

        let exp_xor = src.iter().fold(0x55aa55aau32 as i32, |a, &x| a ^ bitmix(x));
        let act_xor = par_foldl_i32_slice(&src, 0x55aa55aau32 as i32, 16, |_, &x| bitmix(x), |a, b| a ^ b);
        assert_eq!(act_xor, exp_xor, "fold xor len={len}");

        let exp_min = src.iter().fold(12345i32, |a, &x| a.min(x));
        let act_min = par_foldl_i32_slice(&src, 12345i32, 16, |_, &x| x, i32::min);
        assert_eq!(act_min, exp_min, "fold min len={len}");

        let exp_max = src.iter().fold(-12345i32, |a, &x| a.max(x));
        let act_max = par_foldl_i32_slice(&src, -12345i32, 16, |_, &x| x, i32::max);
        assert_eq!(act_max, exp_max, "fold max len={len}");
    }

    // 2. Range fold ascending, descending, empty non-bidir, extreme i32 bounds
    let r_asc_exp = (1i64..=2000).fold(7i32, |a, x| a.wrapping_add(bitmix(x as i32)));
    let r_asc_act = par_foldl_i32_range(1, 2000, true, 7, 16, |x| bitmix(x as i32), i32::wrapping_add);
    assert_eq!(r_asc_act, r_asc_exp);

    let r_desc_exp = (1i64..=2000).rev().fold(7i32, |a, x| a ^ bitmix(x as i32));
    let r_desc_act = par_foldl_i32_range(2000, 1, true, 7, 16, |x| bitmix(x as i32), |a, b| a ^ b);
    assert_eq!(r_desc_act, r_desc_exp);

    assert_eq!(par_foldl_i32_range(10, 5, false, 99, 16, |x| x as i32, i32::wrapping_add), 99);

    let lo_ext = i32::MAX as i64 - 500;
    let hi_ext = i32::MAX as i64;
    let r_ext_exp = (lo_ext..=hi_ext).fold(0i32, |a, x| a.wrapping_add(x as i32));
    let r_ext_act = par_foldl_i32_range(lo_ext, hi_ext, true, 0, 16, |x| x as i32, i32::wrapping_add);
    assert_eq!(r_ext_act, r_ext_exp);

    // 3. IEEE-754 bit-exact preservation on f64 (NaN, -0.0, +0.0, +Inf, -Inf, subnormal)
    let mut f_src = vec![0.0_f64, -0.0_f64, f64::INFINITY, f64::NEG_INFINITY, f64::NAN, f64::MIN_POSITIVE, -1.5, 42.25];
    for i in 0..4000 {
        f_src.push((i as f64 - 2000.0) * 0.125);
    }
    let f_exp: Vec<u64> = f_src.iter().map(|&x| (x * 1.5 - 0.0).to_bits()).collect();
    let f_act: Vec<u64> = par_map_slice(&f_src, 16, |&x| x * 1.5 - 0.0).into_iter().map(f64::to_bits).collect();
    assert_eq!(f_act, f_exp);

    // 4. Nested reentrancy (map inside map): must NEVER deadlock
    let outer: Vec<i32> = (0..256).collect();
    let inner_base: Vec<i32> = (0..128).collect();
    let nested = par_map_slice(&outer, 4, |&o| {
        let sub = par_map_slice(&inner_base, 4, |&i| o.wrapping_add(i));
        sub.into_iter().fold(0i32, i32::wrapping_add)
    });
    for (o, &sum) in nested.iter().enumerate() {
        let exp: i32 = (0..128).map(|i| (o as i32) + i).sum();
        assert_eq!(sum, exp);
    }

    // 5. Concurrent external callers (4 threads hitting the global pool simultaneously)
    let handles: Vec<_> = (0..4).map(|t| {
        std::thread::spawn(move || {
            let data: Vec<i32> = (0..4096).map(|i| i + t * 10000).collect();
            let got = par_map_slice(&data, 32, |&x| bitmix(x));
            let exp: Vec<i32> = data.iter().map(|&x| bitmix(x)).collect();
            assert_eq!(got, exp);
        })
    }).collect();
    for h in handles {
        h.join().unwrap();
    }

    // 6. Panic safety + drop cleanup + pool stays usable afterward
    static DROPS: AtomicUsize = AtomicUsize::new(0);
    static CREATED: AtomicUsize = AtomicUsize::new(0);
    let panic_src: Vec<i32> = (0..4096).collect();
    let caught = std::panic::catch_unwind(|| {
        let _ = par_map_slice(&panic_src, 32, |&x| {
            if x == 2048 {
                panic!("intentional worker panic");
            }
            CREATED.fetch_add(1, Ordering::SeqCst);
            DropCounter { val: x, drops: &DROPS }
        });
    });
    assert!(caught.is_err(), "expected panic propagation");
    assert_eq!(DROPS.load(Ordering::SeqCst), CREATED.load(Ordering::SeqCst), "DropCounter leak on panic");

    // Pool must still work cleanly after a worker panic!
    let post_src: Vec<i32> = (0..2048).collect();
    let post_res = par_map_slice(&post_src, 32, |&x| x.wrapping_mul(3).wrapping_add(1));
    assert_eq!(post_res, post_src.iter().map(|&x| x.wrapping_mul(3).wrapping_add(1)).collect::<Vec<_>>());
}
`;
  const dir = mkdtempSync(join(tmpdir(), 'purust-par-rt-'));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src, 'utf8');
    const args = ['--edition=2021', '-O', rsPath, '-o', binPath];
    if (threaded) args.push('--cfg', 'feature="threaded"');
    const comp = spawnSync('rustc', args, { encoding: 'utf8' });
    assert.equal(comp.status, 0, `rustc failed (threaded=${threaded}):\n${comp.stderr}`);
    const run = spawnSync(binPath, [], {
      encoding: 'utf8',
      env: { ...process.env, ...envExtra },
      timeout: 30000,
    });
    assert.equal(run.status, 0, `binary failed (threaded=${threaded}):\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('purust_par runtime executes cleanly in Rc mode (multi-core)', () => {
  runSuite(false);
});

test('purust_par runtime executes cleanly in Arc (--threaded) mode (multi-core)', () => {
  runSuite(true);
});

test('purust_par runtime respects PURUST_NO_AUTO_PAR=1 fallback', () => {
  runSuite(false, { PURUST_NO_AUTO_PAR: '1' });
});
