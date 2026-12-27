-- | Zero-dependency Ryu d2s IEEE-754 f64 shortest-decimal formatter for `purust_show_number_into`.
module Purust.CodeGen.Prelude.FloatFormat
  ( floatFormatRuntimeSource
  ) where

import Prelude

floatFormatRuntimeSource :: String
floatFormatRuntimeSource =
  "const RYU_POW5_INV_BITCOUNT: i32 = 125;\n" <>
  "const RYU_POW5_BITCOUNT: i32 = 125;\n\n" <>
  "#[inline(always)]\nconst fn ryu_pow5bits(e: i32) -> i32 {\n" <>
  "    if e == 0 { 1 } else { (((e as u32) * 1217359) >> 19) as i32 + 1 }\n" <>
  "}\n\n" <>
  "#[inline(always)]\nconst fn ryu_log10_pow2(e: i32) -> u32 {\n" <>
  "    ((e as u32) * 78913) >> 18\n" <>
  "}\n\n" <>
  "#[inline(always)]\nconst fn ryu_log10_pow5(e: i32) -> u32 {\n" <>
  "    ((e as u32) * 732923) >> 20\n" <>
  "}\n\n" <>
  "const fn ryu_extract_bits(words: &[u64], shift: usize) -> (u64, u64) {\n" <>
  "    let w = shift >> 6;\n" <>
  "    let b = shift & 63;\n" <>
  "    let lo = if b == 0 {\n" <>
  "        words[w]\n" <>
  "    } else {\n" <>
  "        let low = words[w] >> b;\n" <>
  "        let high = if w + 1 < words.len() { words[w + 1] << (64 - b) } else { 0 };\n" <>
  "        low | high\n" <>
  "    };\n" <>
  "    let hi = if b == 0 {\n" <>
  "        if w + 1 < words.len() { words[w + 1] } else { 0 }\n" <>
  "    } else {\n" <>
  "        let low = if w + 1 < words.len() { words[w + 1] >> b } else { 0 };\n" <>
  "        let high = if w + 2 < words.len() { words[w + 2] << (64 - b) } else { 0 };\n" <>
  "        low | high\n" <>
  "    };\n" <>
  "    (lo, hi)\n" <>
  "}\n\n" <>
  "const RYU_POW5_SPLIT: [(u64, u64); 326] = {\n" <>
  "    let mut table = [(0u64, 0u64); 326];\n" <>
  "    let mut big = [0u64; 13];\n" <>
  "    big[0] = 1;\n" <>
  "    let mut i = 0usize;\n" <>
  "    while i < 326 {\n" <>
  "        let bits = ryu_pow5bits(i as i32);\n" <>
  "        let k = bits - RYU_POW5_BITCOUNT;\n" <>
  "        if k <= 0 {\n" <>
  "            let v = ((big[0] as u128) | ((big[1] as u128) << 64)) << ((-k) as u32);\n" <>
  "            table[i] = (v as u64, (v >> 64) as u64);\n" <>
  "        } else {\n" <>
  "            table[i] = ryu_extract_bits(&big, k as usize);\n" <>
  "        }\n" <>
  "        let mut carry = 0u128;\n" <>
  "        let mut w = 0usize;\n" <>
  "        while w < 13 {\n" <>
  "            let prod = (big[w] as u128) * 5 + carry;\n" <>
  "            big[w] = prod as u64;\n" <>
  "            carry = prod >> 64;\n" <>
  "            w += 1;\n" <>
  "        }\n" <>
  "        i += 1;\n" <>
  "    }\n" <>
  "    table\n" <>
  "};\n\n" <>
  "const RYU_POW5_INV_SPLIT: [(u64, u64); 342] = {\n" <>
  "    let mut table = [(0u64, 0u64); 342];\n" <>
  "    let mut inv = [0u64; 17];\n" <>
  "    inv[16] = 1;\n" <>
  "    let mut q = 0usize;\n" <>
  "    while q < 342 {\n" <>
  "        let k = RYU_POW5_INV_BITCOUNT + ryu_pow5bits(q as i32) - 1;\n" <>
  "        let (lo, hi) = ryu_extract_bits(&inv, (1024 - k) as usize);\n" <>
  "        let v = ((lo as u128) | ((hi as u128) << 64)) + 1;\n" <>
  "        table[q] = (v as u64, (v >> 64) as u64);\n" <>
  "        let mut rem = 0u128;\n" <>
  "        let mut w = 17usize;\n" <>
  "        while w > 0 {\n" <>
  "            w -= 1;\n" <>
  "            let cur = (rem << 64) | (inv[w] as u128);\n" <>
  "            inv[w] = (cur / 5) as u64;\n" <>
  "            rem = cur % 5;\n" <>
  "        }\n" <>
  "        q += 1;\n" <>
  "    }\n" <>
  "    table\n" <>
  "};\n\n" <>
  "const RYU_DIGIT_PAIRS: &[u8; 200] = b\"00010203040506070809101112131415161718192021222324252627282930313233343536373839404142434445464748495051525354555657585960616263646566676869707172737475767778798081828384858687888990919293949596979899\";\n\n" <>
  "#[inline(always)]\nfn ryu_mul_shift_all_64(mv: u64, mm_shift: u64, mul: (u64, u64), j: u32) -> (u64, u64, u64) {\n" <>
  "    let m0 = mul.0 as u128;\n" <>
  "    let m1 = mul.1 as u128;\n" <>
  "    let b0 = (mv as u128) * m0;\n" <>
  "    let b2 = (mv as u128) * m1;\n" <>
  "    let sh = j - 64;\n" <>
  "    let vr = (((b0 >> 64) + b2) >> sh) as u64;\n" <>
  "    let vp = ((((b0 + (m0 << 1)) >> 64) + (b2 + (m1 << 1))) >> sh) as u64;\n" <>
  "    let vm = ((((b0 - (m0 << mm_shift)) >> 64) + (b2 - (m1 << mm_shift))) >> sh) as u64;\n" <>
  "    (vr, vp, vm)\n" <>
  "}\n\n" <>
  "#[inline(always)]\nfn ryu_pow5_factor(mut value: u64) -> u32 {\n" <>
  "    let mut count = 0u32;\n" <>
  "    loop {\n" <>
  "        let q = value / 5;\n" <>
  "        if value - q * 5 != 0 { return count; }\n" <>
  "        value = q;\n" <>
  "        count += 1;\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(always)]\nfn ryu_multiple_of_pow5(value: u64, p: u32) -> bool {\n" <>
  "    ryu_pow5_factor(value) >= p\n" <>
  "}\n\n" <>
  "#[inline(always)]\nfn ryu_multiple_of_pow2(value: u64, p: u32) -> bool {\n" <>
  "    (value & ((1u64 << p) - 1)) == 0\n" <>
  "}\n\n" <>
  "#[inline(always)]\nfn ryu_d2s_core(abs_n: f64) -> (u64, i32) {\n" <>
  "    let bits = abs_n.to_bits();\n" <>
  "    let ieee_mantissa = bits & ((1u64 << 52) - 1);\n" <>
  "    let ieee_exponent = ((bits >> 52) & ((1u64 << 11) - 1)) as u32;\n" <>
  "    let (e2, m2): (i32, u64) = if ieee_exponent == 0 {\n" <>
  "        (1 - 1023 - 52 - 2, ieee_mantissa)\n" <>
  "    } else {\n" <>
  "        (ieee_exponent as i32 - 1023 - 52 - 2, (1u64 << 52) | ieee_mantissa)\n" <>
  "    };\n" <>
  "    let even = (m2 & 1) == 0;\n" <>
  "    let accept_bounds = even;\n" <>
  "    let mv = 4 * m2;\n" <>
  "    let mm_shift: u64 = if ieee_mantissa != 0 || ieee_exponent <= 1 { 1 } else { 0 };\n" <>
  "    let mut vr: u64;\n" <>
  "    let mut vp: u64;\n" <>
  "    let mut vm: u64;\n" <>
  "    let e10: i32;\n" <>
  "    let mut vm_is_trailing_zeros = false;\n" <>
  "    let mut vr_is_trailing_zeros = false;\n" <>
  "    if e2 >= 0 {\n" <>
  "        let q = ryu_log10_pow2(e2) - if e2 > 3 { 1 } else { 0 };\n" <>
  "        e10 = q as i32;\n" <>
  "        let k = RYU_POW5_INV_BITCOUNT + ryu_pow5bits(q as i32) - 1;\n" <>
  "        let i = (-e2 + q as i32 + k) as u32;\n" <>
  "        debug_assert!((q as usize) < RYU_POW5_INV_SPLIT.len());\n" <>
  "        let mul = unsafe { *RYU_POW5_INV_SPLIT.get_unchecked(q as usize) };\n" <>
  "        let (t_vr, t_vp, t_vm) = ryu_mul_shift_all_64(mv, mm_shift, mul, i);\n" <>
  "        vr = t_vr; vp = t_vp; vm = t_vm;\n" <>
  "        if q <= 21 {\n" <>
  "            let mv_mod5 = mv - 5 * (mv / 5);\n" <>
  "            if mv_mod5 == 0 {\n" <>
  "                vr_is_trailing_zeros = ryu_multiple_of_pow5(mv, q);\n" <>
  "            } else if accept_bounds {\n" <>
  "                vm_is_trailing_zeros = ryu_multiple_of_pow5(mv - 1 - mm_shift, q);\n" <>
  "            } else {\n" <>
  "                vp -= ryu_multiple_of_pow5(mv + 2, q) as u64;\n" <>
  "            }\n" <>
  "        }\n" <>
  "    } else {\n" <>
  "        let q = ryu_log10_pow5(-e2) - if -e2 > 1 { 1 } else { 0 };\n" <>
  "        e10 = q as i32 + e2;\n" <>
  "        let i = -e2 - q as i32;\n" <>
  "        let k = ryu_pow5bits(i) - RYU_POW5_BITCOUNT;\n" <>
  "        let j = (q as i32 - k) as u32;\n" <>
  "        debug_assert!((i as usize) < RYU_POW5_SPLIT.len());\n" <>
  "        let mul = unsafe { *RYU_POW5_SPLIT.get_unchecked(i as usize) };\n" <>
  "        let (t_vr, t_vp, t_vm) = ryu_mul_shift_all_64(mv, mm_shift, mul, j);\n" <>
  "        vr = t_vr; vp = t_vp; vm = t_vm;\n" <>
  "        if q <= 1 {\n" <>
  "            vr_is_trailing_zeros = true;\n" <>
  "            if accept_bounds { vm_is_trailing_zeros = mm_shift == 1; } else { vp -= 1; }\n" <>
  "        } else if q < 63 {\n" <>
  "            vr_is_trailing_zeros = ryu_multiple_of_pow2(mv, q - 1);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    let mut removed = 0i32;\n" <>
  "    let mut last_removed_digit = 0u8;\n" <>
  "    let output: u64;\n" <>
  "    if vm_is_trailing_zeros || vr_is_trailing_zeros {\n" <>
  "        loop {\n" <>
  "            let vp_div10 = vp / 10;\n" <>
  "            let vm_div10 = vm / 10;\n" <>
  "            if vp_div10 <= vm_div10 { break; }\n" <>
  "            let vm_mod10 = (vm - 10 * vm_div10) as u8;\n" <>
  "            let vr_div10 = vr / 10;\n" <>
  "            let vr_mod10 = (vr - 10 * vr_div10) as u8;\n" <>
  "            vm_is_trailing_zeros &= vm_mod10 == 0;\n" <>
  "            vr_is_trailing_zeros &= last_removed_digit == 0;\n" <>
  "            last_removed_digit = vr_mod10;\n" <>
  "            vr = vr_div10; vp = vp_div10; vm = vm_div10;\n" <>
  "            removed += 1;\n" <>
  "        }\n" <>
  "        if vm_is_trailing_zeros {\n" <>
  "            loop {\n" <>
  "                let vm_div10 = vm / 10;\n" <>
  "                let vm_mod10 = (vm - 10 * vm_div10) as u8;\n" <>
  "                if vm_mod10 != 0 { break; }\n" <>
  "                let vp_div10 = vp / 10;\n" <>
  "                let vr_div10 = vr / 10;\n" <>
  "                let vr_mod10 = (vr - 10 * vr_div10) as u8;\n" <>
  "                vr_is_trailing_zeros &= last_removed_digit == 0;\n" <>
  "                last_removed_digit = vr_mod10;\n" <>
  "                vr = vr_div10; vp = vp_div10; vm = vm_div10;\n" <>
  "                removed += 1;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        if vr_is_trailing_zeros && last_removed_digit == 5 && vr % 2 == 0 {\n" <>
  "            last_removed_digit = 4;\n" <>
  "        }\n" <>
  "        output = vr + ((vr == vm && (!accept_bounds || !vm_is_trailing_zeros)) || last_removed_digit >= 5) as u64;\n" <>
  "    } else {\n" <>
  "        let mut round_up = false;\n" <>
  "        let vp_div100 = vp / 100;\n" <>
  "        let vm_div100 = vm / 100;\n" <>
  "        if vp_div100 > vm_div100 {\n" <>
  "            let vr_div100 = vr / 100;\n" <>
  "            round_up = (vr - 100 * vr_div100) >= 50;\n" <>
  "            vr = vr_div100; vp = vp_div100; vm = vm_div100;\n" <>
  "            removed += 2;\n" <>
  "            loop {\n" <>
  "                let vp2 = vp / 100;\n" <>
  "                let vm2 = vm / 100;\n" <>
  "                if vp2 <= vm2 { break; }\n" <>
  "                let vr2 = vr / 100;\n" <>
  "                round_up = (vr - 100 * vr2) >= 50;\n" <>
  "                vr = vr2; vp = vp2; vm = vm2;\n" <>
  "                removed += 2;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        let vp_div10 = vp / 10;\n" <>
  "        let vm_div10 = vm / 10;\n" <>
  "        if vp_div10 > vm_div10 {\n" <>
  "            let vr_div10 = vr / 10;\n" <>
  "            round_up = (vr - 10 * vr_div10) >= 5;\n" <>
  "            vr = vr_div10; vp = vp_div10; vm = vm_div10;\n" <>
  "            removed += 1;\n" <>
  "        }\n" <>
  "        output = vr + (vr == vm || round_up) as u64;\n" <>
  "    }\n" <>
  "    (output, e10 + removed)\n" <>
  "}\n\n" <>
  "#[inline(always)]\nunsafe fn ryu_write_pair(dst: *mut u8, val2: u32) {\n" <>
  "    std::ptr::copy_nonoverlapping(RYU_DIGIT_PAIRS.as_ptr().add((val2 as usize) * 2), dst, 2);\n" <>
  "}\n\n" <>
  "#[inline(always)]\nunsafe fn ryu_write_8digits(dst: *mut u8, v: u32) {\n" <>
  "    let hi = v / 10_000;\n" <>
  "    let lo = v - hi * 10_000;\n" <>
  "    let hi_h = hi / 100;\n" <>
  "    let hi_l = hi - hi_h * 100;\n" <>
  "    let lo_h = lo / 100;\n" <>
  "    let lo_l = lo - lo_h * 100;\n" <>
  "    ryu_write_pair(dst, hi_h);\n" <>
  "    ryu_write_pair(dst.add(2), hi_l);\n" <>
  "    ryu_write_pair(dst.add(4), lo_h);\n" <>
  "    ryu_write_pair(dst.add(6), lo_l);\n" <>
  "}\n\n" <>
  "#[inline(always)]\nunsafe fn ryu_write_u32_back(mut ptr: *mut u8, mut v: u32) -> *mut u8 {\n" <>
  "    if v >= 10_000 {\n" <>
  "        let q = v / 10_000;\n" <>
  "        let r = v - q * 10_000;\n" <>
  "        v = q;\n" <>
  "        let rh = r / 100;\n" <>
  "        let rl = r - rh * 100;\n" <>
  "        ptr = ptr.sub(4);\n" <>
  "        ryu_write_pair(ptr, rh);\n" <>
  "        ryu_write_pair(ptr.add(2), rl);\n" <>
  "    }\n" <>
  "    if v >= 100 {\n" <>
  "        let q = v / 100;\n" <>
  "        let r = v - q * 100;\n" <>
  "        v = q;\n" <>
  "        ptr = ptr.sub(2);\n" <>
  "        ryu_write_pair(ptr, r);\n" <>
  "    }\n" <>
  "    if v >= 10 {\n" <>
  "        ptr = ptr.sub(2);\n" <>
  "        ryu_write_pair(ptr, v);\n" <>
  "    } else {\n" <>
  "        ptr = ptr.sub(1);\n" <>
  "        *ptr = b'0' + v as u8;\n" <>
  "    }\n" <>
  "    ptr\n" <>
  "}\n\n" <>
  "#[inline(always)]\nfn ryu_decimal_length17(v: u64) -> usize {\n" <>
  "    if v >= 100_000_000_000_000_000 { 18 }\n" <>
  "    else if v >= 10_000_000_000_000_000 { 17 }\n" <>
  "    else if v >= 1_000_000_000_000_000 { 16 }\n" <>
  "    else if v >= 100_000_000_000_000 { 15 }\n" <>
  "    else if v >= 10_000_000_000_000 { 14 }\n" <>
  "    else if v >= 1_000_000_000_000 { 13 }\n" <>
  "    else if v >= 100_000_000_000 { 12 }\n" <>
  "    else if v >= 10_000_000_000 { 11 }\n" <>
  "    else if v >= 1_000_000_000 { 10 }\n" <>
  "    else if v >= 100_000_000 { 9 }\n" <>
  "    else if v >= 10_000_000 { 8 }\n" <>
  "    else if v >= 1_000_000 { 7 }\n" <>
  "    else if v >= 100_000 { 6 }\n" <>
  "    else if v >= 10_000 { 5 }\n" <>
  "    else if v >= 1_000 { 4 }\n" <>
  "    else if v >= 100 { 3 }\n" <>
  "    else if v >= 10 { 2 }\n" <>
  "    else { 1 }\n" <>
  "}\n\n" <>
  "#[inline]\nunsafe fn purust_write_number_ptr(dst: *mut u8, n: f64) -> usize {\n" <>
  "    let bits = n.to_bits();\n" <>
  "    let abs_bits = bits & 0x7fff_ffff_ffff_ffff;\n" <>
  "    if abs_bits == 0 {\n" <>
  "        std::ptr::copy_nonoverlapping(b\"0.0\".as_ptr(), dst, 3);\n" <>
  "        return 3;\n" <>
  "    }\n" <>
  "    let neg = (bits >> 63) != 0;\n" <>
  "    if abs_bits >= 0x7ff0_0000_0000_0000 {\n" <>
  "        if abs_bits > 0x7ff0_0000_0000_0000 {\n" <>
  "            std::ptr::copy_nonoverlapping(b\"NaN\".as_ptr(), dst, 3);\n" <>
  "            return 3;\n" <>
  "        }\n" <>
  "        return if neg {\n" <>
  "            std::ptr::copy_nonoverlapping(b\"-Infinity\".as_ptr(), dst, 9);\n" <>
  "            9\n" <>
  "        } else {\n" <>
  "            std::ptr::copy_nonoverlapping(b\"Infinity\".as_ptr(), dst, 8);\n" <>
  "            8\n" <>
  "        };\n" <>
  "    }\n" <>
  "    let abs_n = f64::from_bits(abs_bits);\n" <>
  "    if abs_n < 9_007_199_254_740_992.0 && abs_n.trunc() == abs_n {\n" <>
  "        let mut d_buf = std::mem::MaybeUninit::<[u8; 24]>::uninit();\n" <>
  "        let end_ptr = d_buf.as_mut_ptr().cast::<u8>().add(24);\n" <>
  "        let mut start_ptr = end_ptr;\n" <>
  "        let mut u = abs_n as u64;\n" <>
  "        if u >= 100_000_000 {\n" <>
  "            let q = u / 100_000_000;\n" <>
  "            let r = (u - q * 100_000_000) as u32;\n" <>
  "            start_ptr = start_ptr.sub(8);\n" <>
  "            ryu_write_8digits(start_ptr, r);\n" <>
  "            u = q;\n" <>
  "        }\n" <>
  "        start_ptr = ryu_write_u32_back(start_ptr, u as u32);\n" <>
  "        let k = end_ptr.offset_from(start_ptr) as usize;\n" <>
  "        let mut pos = 0usize;\n" <>
  "        if neg { *dst = b'-'; pos = 1; }\n" <>
  "        std::ptr::copy_nonoverlapping(start_ptr, dst.add(pos), k);\n" <>
  "        pos += k;\n" <>
  "        *dst.add(pos) = b'.';\n" <>
  "        *dst.add(pos + 1) = b'0';\n" <>
  "        return pos + 2;\n" <>
  "    }\n" <>
  "    let (mut mant, mut exp10) = ryu_d2s_core(abs_n);\n" <>
  "    let k0 = ryu_decimal_length17(mant);\n" <>
  "    let point0 = exp10 + k0 as i32;\n" <>
  "    if point0 > 0 && point0 < k0 as i32 {\n" <>
  "        let mut pos = 0usize;\n" <>
  "        if neg { *dst = b'-'; pos = 1; }\n" <>
  "        let mut ptr = dst.add(pos + 1 + k0);\n" <>
  "        let mut m = mant;\n" <>
  "        if m >= 100_000_000 {\n" <>
  "            let q = m / 100_000_000;\n" <>
  "            let r = (m - q * 100_000_000) as u32;\n" <>
  "            m = q;\n" <>
  "            ptr = ptr.sub(8);\n" <>
  "            ryu_write_8digits(ptr, r);\n" <>
  "            if m >= 100_000_000 {\n" <>
  "                let q2 = m / 100_000_000;\n" <>
  "                let r2 = (m - q2 * 100_000_000) as u32;\n" <>
  "                m = q2;\n" <>
  "                ptr = ptr.sub(8);\n" <>
  "                ryu_write_8digits(ptr, r2);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        ryu_write_u32_back(ptr, m as u32);\n" <>
  "        let split = point0 as usize;\n" <>
  "        let mut end = k0;\n" <>
  "        while end > split && *dst.add(pos + end) == b'0' {\n" <>
  "            end -= 1;\n" <>
  "        }\n" <>
  "        let mut j = 0usize;\n" <>
  "        while j < split {\n" <>
  "            *dst.add(pos + j) = *dst.add(pos + j + 1);\n" <>
  "            j += 1;\n" <>
  "        }\n" <>
  "        *dst.add(pos + split) = b'.';\n" <>
  "        if end == split {\n" <>
  "            *dst.add(pos + split + 1) = b'0';\n" <>
  "            return pos + split + 2;\n" <>
  "        }\n" <>
  "        return pos + end + 1;\n" <>
  "    }\n" <>
  "    let mut d_buf = std::mem::MaybeUninit::<[u8; 24]>::uninit();\n" <>
  "    let base_end = d_buf.as_mut_ptr().cast::<u8>().add(24);\n" <>
  "    let mut start_ptr = base_end;\n" <>
  "    let mut end_ptr = base_end;\n" <>
  "    if mant >= 100_000_000 {\n" <>
  "        let q = mant / 100_000_000;\n" <>
  "        let r = (mant - q * 100_000_000) as u32;\n" <>
  "        mant = q;\n" <>
  "        if r == 0 {\n" <>
  "            exp10 += 8;\n" <>
  "        } else {\n" <>
  "            start_ptr = start_ptr.sub(8);\n" <>
  "            ryu_write_8digits(start_ptr, r);\n" <>
  "        }\n" <>
  "        if mant >= 100_000_000 {\n" <>
  "            let q2 = mant / 100_000_000;\n" <>
  "            let r2 = (mant - q2 * 100_000_000) as u32;\n" <>
  "            mant = q2;\n" <>
  "            if start_ptr == end_ptr && r2 == 0 {\n" <>
  "                exp10 += 8;\n" <>
  "            } else {\n" <>
  "                start_ptr = start_ptr.sub(8);\n" <>
  "                ryu_write_8digits(start_ptr, r2);\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    start_ptr = ryu_write_u32_back(start_ptr, mant as u32);\n" <>
  "    while end_ptr > start_ptr.add(1) && *end_ptr.sub(1) == b'0' {\n" <>
  "        end_ptr = end_ptr.sub(1);\n" <>
  "        exp10 += 1;\n" <>
  "    }\n" <>
  "    let k = end_ptr.offset_from(start_ptr) as usize;\n" <>
  "    let ki = k as i32;\n" <>
  "    let point = exp10 + ki;\n" <>
  "    let mut pos = 0usize;\n" <>
  "    if neg { *dst = b'-'; pos = 1; }\n" <>
  "    if ki <= point && point <= 21 {\n" <>
  "        std::ptr::copy_nonoverlapping(start_ptr, dst.add(pos), k);\n" <>
  "        pos += k;\n" <>
  "        let zeros = (point - ki) as usize;\n" <>
  "        std::ptr::write_bytes(dst.add(pos), b'0', zeros);\n" <>
  "        pos += zeros;\n" <>
  "        *dst.add(pos) = b'.';\n" <>
  "        *dst.add(pos + 1) = b'0';\n" <>
  "        pos += 2;\n" <>
  "    } else if 0 < point && point <= 21 {\n" <>
  "        let split = point as usize;\n" <>
  "        std::ptr::copy_nonoverlapping(start_ptr, dst.add(pos), split);\n" <>
  "        pos += split;\n" <>
  "        *dst.add(pos) = b'.';\n" <>
  "        pos += 1;\n" <>
  "        let rem = k - split;\n" <>
  "        std::ptr::copy_nonoverlapping(start_ptr.add(split), dst.add(pos), rem);\n" <>
  "        pos += rem;\n" <>
  "    } else if -6 < point && point <= 0 {\n" <>
  "        *dst.add(pos) = b'0';\n" <>
  "        *dst.add(pos + 1) = b'.';\n" <>
  "        pos += 2;\n" <>
  "        let zeros = (-point) as usize;\n" <>
  "        std::ptr::write_bytes(dst.add(pos), b'0', zeros);\n" <>
  "        pos += zeros;\n" <>
  "        std::ptr::copy_nonoverlapping(start_ptr, dst.add(pos), k);\n" <>
  "        pos += k;\n" <>
  "    } else {\n" <>
  "        let exp = point - 1;\n" <>
  "        *dst.add(pos) = *start_ptr;\n" <>
  "        pos += 1;\n" <>
  "        if k > 1 {\n" <>
  "            *dst.add(pos) = b'.';\n" <>
  "            pos += 1;\n" <>
  "            std::ptr::copy_nonoverlapping(start_ptr.add(1), dst.add(pos), k - 1);\n" <>
  "            pos += k - 1;\n" <>
  "        }\n" <>
  "        *dst.add(pos) = b'e';\n" <>
  "        *dst.add(pos + 1) = if exp >= 0 { b'+' } else { b'-' };\n" <>
  "        pos += 2;\n" <>
  "        let e = exp.unsigned_abs();\n" <>
  "        if e >= 100 {\n" <>
  "            let h = e / 100;\n" <>
  "            *dst.add(pos) = b'0' + h as u8;\n" <>
  "            ryu_write_pair(dst.add(pos + 1), e - h * 100);\n" <>
  "            pos += 3;\n" <>
  "        } else if e >= 10 {\n" <>
  "            ryu_write_pair(dst.add(pos), e);\n" <>
  "            pos += 2;\n" <>
  "        } else {\n" <>
  "            *dst.add(pos) = b'0' + e as u8;\n" <>
  "            pos += 1;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    pos\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_number_buf(res: &mut [u8; 32], n: f64) -> usize {\n" <>
  "    unsafe { purust_write_number_ptr(res.as_mut_ptr(), n) }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_number_into(out: &mut String, n: f64) {\n" <>
  "    let vec = unsafe { out.as_mut_vec() };\n" <>
  "    if vec.capacity() - vec.len() < 32 {\n" <>
  "        vec.reserve(32);\n" <>
  "    }\n" <>
  "    let old_len = vec.len();\n" <>
  "    let len = unsafe { purust_write_number_ptr(vec.as_mut_ptr().add(old_len), n) };\n" <>
  "    unsafe { vec.set_len(old_len + len); }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_number_purs_string(n: f64) -> PursString {\n" <>
  "    if n.is_nan() { return const { PursString::from_static_inline_ascii(\"NaN\") }; }\n" <>
  "    if n == 0.0 { return const { PursString::from_static_inline_ascii(\"0.0\") }; }\n" <>
  "    let mut res = std::mem::MaybeUninit::<[u8; 32]>::uninit();\n" <>
  "    let len = unsafe { purust_write_number_ptr(res.as_mut_ptr().cast::<u8>(), n) };\n" <>
  "    let bytes = unsafe { std::slice::from_raw_parts(res.as_ptr().cast::<u8>(), len) };\n" <>
  "    PursString::from_ascii_bytes(bytes)\n" <>
  "}\n\n"
