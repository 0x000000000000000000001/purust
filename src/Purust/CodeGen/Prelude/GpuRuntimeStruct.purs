-- | Phase 9.5: VRAM-resident structural array operations (`slice`/`take`/`drop`,
-- | `reverse`, `concat`/`append`) preserving 4A `GpuResidentI32` and `GpuResidentWords`
-- | residency with zero CPU readback.
module Purust.CodeGen.Prelude.GpuRuntimeStruct
  ( gpuRuntimeStructLib
  ) where

import Prelude

gpuRuntimeStructLib :: String
gpuRuntimeStructLib =
  "\nfn enqueue_buffer_copies(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    copies: &[(&wgpu::Buffer, u64, &wgpu::Buffer, u64, u64)],\n" <>
  ") {\n" <>
  "    if copies.is_empty() {\n" <>
  "        return;\n" <>
  "    }\n" <>
  "    let mut guard = ctx.pending_enc.lock().unwrap();\n" <>
  "    let (enc, cnt) = guard.get_or_insert_with(|| (\n" <>
  "        ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor { label: Some(\"purust-gpu-batch\") }),\n" <>
  "        0,\n" <>
  "    ));\n" <>
  "    for &(src, src_off, dst, dst_off, bytes) in copies {\n" <>
  "        if bytes > 0 {\n" <>
  "            enc.copy_buffer_to_buffer(src, src_off, dst, dst_off, bytes);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    *cnt += 1;\n" <>
  "    if *cnt >= 32 {\n" <>
  "        let (enc_done, _) = guard.take().unwrap();\n" <>
  "        drop(guard);\n" <>
  "        ctx.queue.submit(Some(enc_done.finish()));\n" <>
  "        let rels: Vec<wgpu::Buffer> = ctx.pending_rel.lock().ok().map(|mut g| std::mem::take(&mut *g)).unwrap_or_default();\n" <>
  "        for b in rels {\n" <>
  "            release_storage_buffer_now(ctx, b);\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "const REVERSE_I32_WGSL: &str = concat!(\n" <>
  "    \"@group(0) @binding(0) var<storage, read> buf_in: array<i32>;\\n\",\n" <>
  "    \"@group(0) @binding(1) var<storage, read_write> buf_out: array<i32>;\\n\",\n" <>
  "    \"@compute @workgroup_size(256, 1, 1)\\n\",\n" <>
  "    \"fn main(@builtin(global_invocation_id) gid: vec3<u32>) {\\n\",\n" <>
  "    \"  let n: u32 = arrayLength(&buf_in);\\n\",\n" <>
  "    \"  let i: u32 = gid.x;\\n\",\n" <>
  "    \"  if (i >= n) { return; }\\n\",\n" <>
  "    \"  buf_out[i] = buf_in[(n - 1u) - i];\\n\",\n" <>
  "    \"}\\n\"\n" <>
  ");\n\n" <>
  "#[inline(always)]\n" <>
  "fn normalize_slice_bounds(len: usize, start: i64, end: i64) -> (usize, usize) {\n" <>
  "    let l = len as i64;\n" <>
  "    let norm = |i: i64| if i < 0 { (l + i).max(0) } else { i.min(l) } as usize;\n" <>
  "    let s = norm(start);\n" <>
  "    let e = norm(end).max(s);\n" <>
  "    (s, e)\n" <>
  "}\n\n" <>
  "fn slice_resident_i32_impl(gpu: &GpuResidentI32, start: i64, end: i64) -> Option<purust_core::Value> {\n" <>
  "    let (s, e) = normalize_slice_bounds(gpu.len, start, end);\n" <>
  "    let new_len = e - s;\n" <>
  "    if new_len == 0 {\n" <>
  "        return Some(purust_core::mk_int32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    let new_off = gpu.offset_elems + s;\n" <>
  "    let new_byte_off = (new_off as u64).checked_mul(4)?;\n" <>
  "    let new_byte_len = (new_len as u64).checked_mul(4)?;\n" <>
  "    if new_byte_off % 256 == 0 {\n" <>
  "        let arc = gpu.buf_arc();\n" <>
  "        if route_trace_enabled() {\n" <>
  "            eprintln!(\"[purust-route] tier=gpu-wgsl op=slice-resident-view len={} offset={}\", new_len, new_off);\n" <>
  "        }\n" <>
  "        return Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new_slice_view(new_off, new_len, arc)), new_len));\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    if new_byte_len > ctx.max_storage_bytes {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, new_byte_len);\n" <>
  "    enqueue_buffer_copies(ctx, &[(gpu.buf(), new_byte_off, &out_buf, 0, new_byte_len)]);\n" <>
  "    if let Some(start_t) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=slice-resident-dma len={} offset={} us={}\", new_len, new_off, start_t.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(new_len, out_buf)), new_len))\n" <>
  "}\n\n" <>
  "fn slice_resident_words_impl(gpu: &GpuResidentWords, start: i64, end: i64) -> Option<purust_core::Value> {\n" <>
  "    let (s, e) = normalize_slice_bounds(gpu.len, start, end);\n" <>
  "    let new_len = e - s;\n" <>
  "    if new_len == 0 {\n" <>
  "        return Some(purust_core::mk_array(Vec::new()));\n" <>
  "    }\n" <>
  "    let new_off = gpu.offset_elems + s;\n" <>
  "    let new_byte_off = (new_off as u64).checked_mul(gpu.stride_words as u64)?.checked_mul(4)?;\n" <>
  "    let new_byte_len = (new_len as u64).checked_mul(gpu.stride_words as u64)?.checked_mul(4)?;\n" <>
  "    if new_byte_off % 256 == 0 {\n" <>
  "        let arc = gpu.buf_arc();\n" <>
  "        if route_trace_enabled() {\n" <>
  "            eprintln!(\"[purust-route] tier=gpu-wgsl op=slice-words-view len={} stride={} offset={}\", new_len, gpu.stride_words, new_off);\n" <>
  "        }\n" <>
  "        return Some(purust_core::mk_lazy_values_array(Box::new(GpuResidentWords::new_slice_view(new_off, new_len, gpu.stride_words, gpu.layout_hash, arc, gpu.unpack)), new_len));\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    if new_byte_len > ctx.max_storage_bytes {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, new_byte_len);\n" <>
  "    enqueue_buffer_copies(ctx, &[(gpu.buf(), new_byte_off, &out_buf, 0, new_byte_len)]);\n" <>
  "    if let Some(start_t) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=slice-words-dma len={} stride={} offset={} us={}\", new_len, gpu.stride_words, new_off, start_t.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_values_array(Box::new(GpuResidentWords::new(new_len, gpu.stride_words, gpu.layout_hash, out_buf, gpu.unpack)), new_len))\n" <>
  "}\n\n" <>
  "fn reverse_resident_i32_impl(gpu: &GpuResidentI32) -> Option<purust_core::Value> {\n" <>
  "    let n = gpu.len;\n" <>
  "    if n == 0 {\n" <>
  "        return Some(purust_core::mk_int32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let byte_len = (n as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((n as u64) + 255) / 256;\n" <>
  "    if byte_len > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, \"__res_reverse_i32\", REVERSE_I32_WGSL)?;\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    dispatch_storage_buf_to_buf(ctx, &pipeline, gpu.buf(), gpu.byte_offset(), byte_len, &out_buf, byte_len, wg_u64 as u32, None);\n" <>
  "    if let Some(start_t) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=reverse-resident len={} wg={} us={}\", n, wg_u64, start_t.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(n, out_buf)), n))\n" <>
  "}\n\n" <>
  "fn concat_pair_resident_i32_impl(gpu: &GpuResidentI32, other: &purust_core::Value, self_is_left: bool) -> Option<purust_core::Value> {\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let (other_buf, other_len, other_res) = resolve_i32_value_buf(ctx, other)?;\n" <>
  "    let total_len = gpu.len.checked_add(other_len)?;\n" <>
  "    if total_len == 0 {\n" <>
  "        release_cap_buf(ctx, other_buf);\n" <>
  "        return Some(purust_core::mk_int32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    if other_len == 0 {\n" <>
  "        release_cap_buf(ctx, other_buf);\n" <>
  "        return Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new_slice_view(gpu.offset_elems, gpu.len, gpu.buf_arc())), gpu.len));\n" <>
  "    }\n" <>
  "    let total_bytes = (total_len as u64).checked_mul(4)?;\n" <>
  "    if total_bytes > ctx.max_storage_bytes {\n" <>
  "        release_cap_buf(ctx, other_buf);\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, total_bytes);\n" <>
  "    let self_bytes = (gpu.len as u64) * 4;\n" <>
  "    let other_bytes = (other_len as u64) * 4;\n" <>
  "    if self_is_left {\n" <>
  "        enqueue_buffer_copies(ctx, &[\n" <>
  "            (gpu.buf(), gpu.byte_offset(), &out_buf, 0, self_bytes),\n" <>
  "            (other_buf.as_buf(), other_buf.byte_offset(), &out_buf, self_bytes, other_bytes),\n" <>
  "        ]);\n" <>
  "    } else {\n" <>
  "        enqueue_buffer_copies(ctx, &[\n" <>
  "            (other_buf.as_buf(), other_buf.byte_offset(), &out_buf, 0, other_bytes),\n" <>
  "            (gpu.buf(), gpu.byte_offset(), &out_buf, other_bytes, self_bytes),\n" <>
  "        ]);\n" <>
  "    }\n" <>
  "    release_cap_buf(ctx, other_buf);\n" <>
  "    if let Some(start_t) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=concat-resident len={} parts=2 res_parts={} us={}\", total_len, if other_res { 2 } else { 1 }, start_t.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(total_len, out_buf)), total_len))\n" <>
  "}\n\n" <>
  "fn concat_many_resident_i32_impl(outer: &[purust_core::Value]) -> Option<purust_core::Value> {\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let mut resolved: Vec<(CapBuf<'_>, usize, bool)> = Vec::with_capacity(outer.len());\n" <>
  "    let mut total_len: usize = 0;\n" <>
  "    let mut res_parts: usize = 0;\n" <>
  "    for item in outer {\n" <>
  "        match resolve_i32_value_buf(ctx, item) {\n" <>
  "            Some((cb, n, is_res)) => {\n" <>
  "                if let Some(next) = total_len.checked_add(n) {\n" <>
  "                    total_len = next;\n" <>
  "                    if is_res && n > 0 { res_parts += 1; }\n" <>
  "                    resolved.push((cb, n, is_res));\n" <>
  "                } else {\n" <>
  "                    release_cap_buf(ctx, cb);\n" <>
  "                    for (b, _, _) in resolved { release_cap_buf(ctx, b); }\n" <>
  "                    return None;\n" <>
  "                }\n" <>
  "            }\n" <>
  "            None => {\n" <>
  "                for (b, _, _) in resolved { release_cap_buf(ctx, b); }\n" <>
  "                return None;\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    if total_len == 0 {\n" <>
  "        for (b, _, _) in resolved { release_cap_buf(ctx, b); }\n" <>
  "        return Some(purust_core::mk_int32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    let total_bytes = (total_len as u64).checked_mul(4)?;\n" <>
  "    if total_bytes > ctx.max_storage_bytes {\n" <>
  "        for (b, _, _) in resolved { release_cap_buf(ctx, b); }\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, total_bytes);\n" <>
  "    let mut copies: Vec<(&wgpu::Buffer, u64, &wgpu::Buffer, u64, u64)> = Vec::with_capacity(resolved.len());\n" <>
  "    let mut dst_off: u64 = 0;\n" <>
  "    for (cb, n, _) in &resolved {\n" <>
  "        if *n > 0 {\n" <>
  "            let bytes = (*n as u64) * 4;\n" <>
  "            copies.push((cb.as_buf(), cb.byte_offset(), &out_buf, dst_off, bytes));\n" <>
  "            dst_off += bytes;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    enqueue_buffer_copies(ctx, &copies);\n" <>
  "    for (b, _, _) in resolved { release_cap_buf(ctx, b); }\n" <>
  "    if let Some(start_t) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=concat-resident len={} parts={} res_parts={} us={}\", total_len, outer.len(), res_parts, start_t.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(total_len, out_buf)), total_len))\n" <>
  "}\n\n" <>
  "fn enqueue_compute_pass_2d(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    pipeline: &wgpu::ComputePipeline,\n" <>
  "    bind_group: &wgpu::BindGroup,\n" <>
  "    wx: u32,\n" <>
  "    wy: u32,\n" <>
  ") {\n" <>
  "    let mut guard = ctx.pending_enc.lock().unwrap();\n" <>
  "    let (enc, cnt) = guard.get_or_insert_with(|| (\n" <>
  "        ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor { label: Some(\"purust-gpu-batch\") }),\n" <>
  "        0,\n" <>
  "    ));\n" <>
  "    {\n" <>
  "        let mut pass = enc.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "        pass.set_pipeline(pipeline);\n" <>
  "        pass.set_bind_group(0, bind_group, &[]);\n" <>
  "        pass.dispatch_workgroups(wx, wy, 1);\n" <>
  "    }\n" <>
  "    *cnt += 1;\n" <>
  "    if *cnt >= 32 {\n" <>
  "        let (enc_done, _) = guard.take().unwrap();\n" <>
  "        drop(guard);\n" <>
  "        ctx.queue.submit(Some(enc_done.finish()));\n" <>
  "        let rels: Vec<wgpu::Buffer> = ctx.pending_rel.lock().ok().map(|mut g| std::mem::take(&mut *g)).unwrap_or_default();\n" <>
  "        for b in rels {\n" <>
  "            release_storage_buffer_now(ctx, b);\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_tiled_matmul_i32_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    m_i64: i64,\n" <>
  "    k_i64: i64,\n" <>
  "    n_i64: i64,\n" <>
  "    a_val: &purust_core::Value,\n" <>
  "    b_val: &purust_core::Value,\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    if m_i64 <= 0 || k_i64 <= 0 || n_i64 <= 0 || m_i64 > i32::MAX as i64 || k_i64 > i32::MAX as i64 || n_i64 > i32::MAX as i64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let m = m_i64 as usize;\n" <>
  "    let k_dim = k_i64 as usize;\n" <>
  "    let n = n_i64 as usize;\n" <>
  "    let out_len = m.checked_mul(n)?;\n" <>
  "    let out_bytes = (out_len as u64).checked_mul(4)?;\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let wx = ((n as u64) + 63) / 64;\n" <>
  "    let wy = ((m as u64) + 63) / 64;\n" <>
  "    if out_bytes > ctx.max_storage_bytes || wx == 0 || wy == 0 || wx > ctx.max_workgroups_x as u64 || wy > ctx.max_workgroups_x as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let (buf_a, len_a, res_a) = resolve_i32_value_buf(ctx, a_val)?;\n" <>
  "    let (buf_b, len_b, res_b) = match resolve_i32_value_buf(ctx, b_val) {\n" <>
  "        Some(v) => v,\n" <>
  "        None => { release_cap_buf(ctx, buf_a); return None; }\n" <>
  "    };\n" <>
  "    if len_a > u32::MAX as usize || len_b > u32::MAX as usize {\n" <>
  "        release_cap_buf(ctx, buf_a); release_cap_buf(ctx, buf_b); return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = match get_or_build_pipeline(ctx, kernel_id, wgsl) {\n" <>
  "        Some(p) => p,\n" <>
  "        None => { release_cap_buf(ctx, buf_a); release_cap_buf(ctx, buf_b); return None; }\n" <>
  "    };\n" <>
  "    let mut dims_raw = [0u8; 16];\n" <>
  "    dims_raw[0..4].copy_from_slice(&(m as u32).to_le_bytes());\n" <>
  "    dims_raw[4..8].copy_from_slice(&(k_dim as u32).to_le_bytes());\n" <>
  "    dims_raw[8..12].copy_from_slice(&(n as u32).to_le_bytes());\n" <>
  "    dims_raw[12..16].copy_from_slice(&(len_a as u32).to_le_bytes());\n" <>
  "    let mut lens_raw = [0u8; 16];\n" <>
  "    lens_raw[0..4].copy_from_slice(&(len_b as u32).to_le_bytes());\n" <>
  "    let u_dims = create_uniform_buf(ctx, &dims_raw);\n" <>
  "    let u_lens = create_uniform_buf(ctx, &lens_raw);\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, out_bytes);\n" <>
  "    let bg = ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "        label: Some(\"bg_tiled_mm\"),\n" <>
  "        layout: &pipeline.get_bind_group_layout(0),\n" <>
  "        entries: &[\n" <>
  "            wgpu::BindGroupEntry { binding: 0, resource: u_dims.as_entire_binding() },\n" <>
  "            wgpu::BindGroupEntry { binding: 1, resource: u_lens.as_entire_binding() },\n" <>
  "            wgpu::BindGroupEntry { binding: 2, resource: buf_a.binding() },\n" <>
  "            wgpu::BindGroupEntry { binding: 3, resource: buf_b.binding() },\n" <>
  "            wgpu::BindGroupEntry { binding: 4, resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &out_buf, offset: 0, size: std::num::NonZeroU64::new(out_bytes) }) },\n" <>
  "        ],\n" <>
  "    });\n" <>
  "    enqueue_compute_pass_2d(ctx, &pipeline, &bg, wx as u32, wy as u32);\n" <>
  "    release_cap_buf(ctx, buf_a);\n" <>
  "    release_cap_buf(ctx, buf_b);\n" <>
  "    if let Some(start_t) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=tiled-matmul-64x64 m={} k={} n={} res_a={} res_b={} wg={},{} us={}\", m, k_dim, n, res_a, res_b, wx, wy, start_t.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(out_len, out_buf)), out_len))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_histogram_i32_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    num_buckets: usize,\n" <>
  "    arr_val: &purust_core::Value,\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    if wg_size == 0 || num_buckets == 0 || num_buckets > 256 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let (buf_in, n, res_in) = resolve_i32_value_buf(ctx, arr_val)?;\n" <>
  "    if n == 0 {\n" <>
  "        release_cap_buf(ctx, buf_in);\n" <>
  "        return Some(purust_core::mk_int32_array(vec![0i32; num_buckets]));\n" <>
  "    }\n" <>
  "    let in_bytes = (n as u64).checked_mul(4)?;\n" <>
  "    let out_bytes = (num_buckets as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((n as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if in_bytes > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        release_cap_buf(ctx, buf_in);\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = match get_or_build_pipeline(ctx, kernel_id, wgsl) {\n" <>
  "        Some(p) => p,\n" <>
  "        None => { release_cap_buf(ctx, buf_in); return None; }\n" <>
  "    };\n" <>
  "    let mut cfg = [0u8; 16];\n" <>
  "    cfg[0..4].copy_from_slice(&(num_buckets as u32).to_le_bytes());\n" <>
  "    let u_hist = create_uniform_buf(ctx, &cfg);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let out_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"buf_hist_out\"),\n" <>
  "        size: out_bytes,\n" <>
  "        usage: wgpu::BufferUsages::STORAGE | wgpu::BufferUsages::COPY_DST | wgpu::BufferUsages::COPY_SRC,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let zeros = vec![0u8; out_bytes as usize];\n" <>
  "    ctx.queue.write_buffer(&out_buf, 0, &zeros);\n" <>
  "    let rb_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"readback_hist\"),\n" <>
  "        size: out_bytes,\n" <>
  "        usage: wgpu::BufferUsages::MAP_READ | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let b_in = buf_in.binding_sized(in_bytes);\n" <>
  "    let bg = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_hist\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: u_hist.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: pbuf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: b_in },\n" <>
  "                wgpu::BindGroupEntry { binding: 3, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_hist\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: u_hist.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: b_in },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    };\n" <>
  "    flush_pending_gpu(ctx);\n" <>
  "    let mut enc = ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor { label: Some(\"purust-gpu-hist\") });\n" <>
  "    {\n" <>
  "        let mut pass = enc.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "        pass.set_pipeline(&pipeline);\n" <>
  "        pass.set_bind_group(0, &bg, &[]);\n" <>
  "        pass.dispatch_workgroups(wg_u64 as u32, 1, 1);\n" <>
  "    }\n" <>
  "    enc.copy_buffer_to_buffer(&out_buf, 0, &rb_buf, 0, out_bytes);\n" <>
  "    ctx.queue.submit(Some(enc.finish()));\n" <>
  "    let out = readback_i32_vec(ctx, &rb_buf, num_buckets);\n" <>
  "    release_cap_buf(ctx, buf_in);\n" <>
  "    let out = out?;\n" <>
  "    if let Some(start_t) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=histogram-shared-atomic kernel={} len={} buckets={} res_in={} wg={} us={}\", kernel_id, n, num_buckets, res_in, wg_u64, start_t.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_int32_array(out))\n" <>
  "}\n"
