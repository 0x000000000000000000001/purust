-- | General flat-Int-record GPU runtime helpers appended to `purust_gpu`.
module Purust.CodeGen.Prelude.GpuRuntimeRecords
  ( gpuRuntimeRecordsLib
  ) where

import Prelude

gpuRuntimeRecordsLib :: String
gpuRuntimeRecordsLib =
  "\n#[inline(never)]\n" <>
  "pub fn try_map_i32_to_words(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    input: &[i32],\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    out_words: usize,\n" <>
  ") -> Option<Vec<i32>> {\n" <>
  "    let len = input.len();\n" <>
  "    if len == 0 {\n" <>
  "        return Some(Vec::new());\n" <>
  "    }\n" <>
  "    if wg_size == 0 || out_words == 0 || out_words > 64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let in_byte_len = (len as u64).checked_mul(4)?;\n" <>
  "    let total_words = len.checked_mul(out_words)?;\n" <>
  "    let out_byte_len = (total_words as u64).checked_mul(4)?;\n" <>
  "    if in_byte_len > ctx.max_storage_bytes || out_byte_len > ctx.max_storage_bytes {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let wg_u64 = ((len as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let in_bytes = slice_i32_as_le_bytes(input);\n" <>
  "    let rb = dispatch_storage_in_out(ctx, &pipeline, &in_bytes, out_byte_len, wg_u64 as u32, params);\n" <>
  "    let out = readback_i32_vec(ctx, &rb, total_words)?;\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-rec kernel={} len={} words={} wg={} us={}\", kernel_id, len, out_words, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(out)\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "fn apply_assoc_i32_tag(op_tag: u8, a: i32, b: i32) -> i32 {\n" <>
  "    match op_tag {\n" <>
  "        0 => a.wrapping_add(b),\n" <>
  "        1 => a.wrapping_mul(b),\n" <>
  "        2 => a & b,\n" <>
  "        3 => a | b,\n" <>
  "        4 => a ^ b,\n" <>
  "        5 => if a < b { a } else { b },\n" <>
  "        6 => if a > b { a } else { b },\n" <>
  "        _ => a,\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_fold_range_i32_vec(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    lo: i64,\n" <>
  "    hi: i64,\n" <>
  "    bidir: bool,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    init: &[i32],\n" <>
  "    ops: &[u8],\n" <>
  ") -> Option<Vec<i32>> {\n" <>
  "    let k = init.len();\n" <>
  "    if k == 0 || k > 64 || k != ops.len() || wg_size == 0 || lo < i32::MIN as i64 || lo > i32::MAX as i64 || hi < i32::MIN as i64 || hi > i32::MAX as i64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let (len_u64, step): (u64, i32) = if lo <= hi {\n" <>
  "        ((hi as i128 - lo as i128 + 1) as u64, 1)\n" <>
  "    } else if bidir {\n" <>
  "        ((lo as i128 - hi as i128 + 1) as u64, -1)\n" <>
  "    } else {\n" <>
  "        return Some(init.to_vec());\n" <>
  "    };\n" <>
  "    if len_u64 == 0 {\n" <>
  "        return Some(init.to_vec());\n" <>
  "    }\n" <>
  "    if len_u64 > i32::MAX as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let wg_u64 = (len_u64 + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let total_words = (wg_u64 as usize).checked_mul(k)?;\n" <>
  "    let out_byte_len = (total_words as u64).checked_mul(4)?;\n" <>
  "    if out_byte_len > ctx.max_storage_bytes {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let mut range_bytes = [0u8; 16];\n" <>
  "    range_bytes[0..4].copy_from_slice(&(lo as i32).to_le_bytes());\n" <>
  "    range_bytes[4..8].copy_from_slice(&step.to_le_bytes());\n" <>
  "    range_bytes[8..12].copy_from_slice(&(len_u64 as i32).to_le_bytes());\n" <>
  "    #[cfg(target_os = \"macos\")]\n" <>
  "    if wgsl_needs_strict_f32(wgsl) {\n" <>
  "        if let Some(partials) = strict_metal_f32::dispatch_range_i32_out(kernel_id, wgsl, wg_size, wg_u64, &range_bytes, params, total_words) {\n" <>
  "            let mut acc = init.to_vec();\n" <>
  "            for g in 0..(wg_u64 as usize) {\n" <>
  "                let base = g * k;\n" <>
  "                for j in 0..k {\n" <>
  "                    acc[j] = apply_assoc_i32_tag(ops[j], acc[j], partials[base + j]);\n" <>
  "                }\n" <>
  "            }\n" <>
  "            if let Some(start) = t0 {\n" <>
  "                eprintln!(\"[purust-route] tier=gpu-wgsl op=foldl-range-rec-strict-f32 kernel={} len={} words={} wg={} us={}\", kernel_id, len_u64, k, wg_u64, start.elapsed().as_micros());\n" <>
  "            }\n" <>
  "            return Some(acc);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let range_buf = create_uniform_buf(ctx, &range_bytes);\n" <>
  "    let out_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"buf_out\"),\n" <>
  "        size: out_byte_len,\n" <>
  "        usage: wgpu::BufferUsages::STORAGE | wgpu::BufferUsages::COPY_SRC,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let readback_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"readback\"),\n" <>
  "        size: out_byte_len,\n" <>
  "        usage: wgpu::BufferUsages::MAP_READ | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bind_group = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: range_buf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: pbuf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: range_buf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    };\n" <>
  "    flush_pending_gpu(ctx);\n" <>
  "    let mut encoder = ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor {\n" <>
  "        label: Some(\"purust-gpu-range-rec-enc\"),\n" <>
  "    });\n" <>
  "    {\n" <>
  "        let mut pass = encoder.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "        pass.set_pipeline(&pipeline);\n" <>
  "        pass.set_bind_group(0, &bind_group, &[]);\n" <>
  "        pass.dispatch_workgroups(wg_u64 as u32, 1, 1);\n" <>
  "    }\n" <>
  "    encoder.copy_buffer_to_buffer(&out_buf, 0, &readback_buf, 0, out_byte_len);\n" <>
  "    ctx.queue.submit(Some(encoder.finish()));\n" <>
  "    let partials = readback_i32_vec(ctx, &readback_buf, total_words)?;\n" <>
  "    let mut acc = init.to_vec();\n" <>
  "    for g in 0..(wg_u64 as usize) {\n" <>
  "        let base = g * k;\n" <>
  "        for j in 0..k {\n" <>
  "            acc[j] = apply_assoc_i32_tag(ops[j], acc[j], partials[base + j]);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=foldl-range-rec kernel={} len={} words={} wg={} us={}\", kernel_id, len_u64, k, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(acc)\n" <>
  "}\n\n" <>
  "pub struct GpuResidentWords {\n" <>
  "    pub offset_elems: usize,\n" <>
  "    pub len: usize,\n" <>
  "    pub stride_words: usize,\n" <>
  "    pub layout_hash: u64,\n" <>
  "    buf: Option<Arc<wgpu::Buffer>>,\n" <>
  "    cached: OnceLock<Vec<purust_core::Value>>,\n" <>
  "    unpack: fn(&[i32]) -> Vec<purust_core::Value>,\n" <>
  "}\n\n" <>
  "impl GpuResidentWords {\n" <>
  "    fn new(len: usize, stride_words: usize, layout_hash: u64, buf: wgpu::Buffer, unpack: fn(&[i32]) -> Vec<purust_core::Value>) -> Self {\n" <>
  "        Self { offset_elems: 0, len, stride_words, layout_hash, buf: Some(Arc::new(buf)), cached: OnceLock::new(), unpack }\n" <>
  "    }\n" <>
  "    fn new_slice_view(offset_elems: usize, len: usize, stride_words: usize, layout_hash: u64, buf: Arc<wgpu::Buffer>, unpack: fn(&[i32]) -> Vec<purust_core::Value>) -> Self {\n" <>
  "        Self { offset_elems, len, stride_words, layout_hash, buf: Some(buf), cached: OnceLock::new(), unpack }\n" <>
  "    }\n" <>
  "    #[inline] fn buf(&self) -> &wgpu::Buffer { self.buf.as_ref().expect(\"GpuResidentWords buffer dropped\") }\n" <>
  "    #[inline] fn buf_arc(&self) -> Arc<wgpu::Buffer> { Arc::clone(self.buf.as_ref().expect(\"GpuResidentWords buffer dropped\")) }\n" <>
  "    #[inline] fn byte_offset(&self) -> u64 { (self.offset_elems as u64) * (self.stride_words as u64) * 4 }\n" <>
  "    #[inline] fn byte_len(&self) -> u64 { (self.len as u64) * (self.stride_words as u64) * 4 }\n" <>
  "}\n\n" <>
  "impl Drop for GpuResidentWords {\n" <>
  "    fn drop(&mut self) {\n" <>
  "        if let Some(arc) = self.buf.take() {\n" <>
  "            if let Ok(buf) = Arc::try_unwrap(arc) {\n" <>
  "                if let Some(ctx) = gpu_context() {\n" <>
  "                    release_storage_buffer(ctx, buf);\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl purust_core::LazyValuesBacking for GpuResidentWords {\n" <>
  "    fn as_any(&self) -> &dyn std::any::Any { self }\n" <>
  "    fn try_slice(&self, start: i64, end: i64) -> Option<purust_core::Value> { slice_resident_words_impl(self, start, end) }\n" <>
  "    fn materialize(&self) -> &[purust_core::Value] {\n" <>
  "        self.cached.get_or_init(|| {\n" <>
  "            if self.len == 0 { return Vec::new(); }\n" <>
  "            let ctx = gpu_context().expect(\"GPU context missing during words materialize\");\n" <>
  "            flush_pending_gpu(ctx);\n" <>
  "            let total_words = self.len * self.stride_words;\n" <>
  "            let byte_len = (total_words as u64) * 4;\n" <>
  "            let rb = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "                label: Some(\"readback_words\"),\n" <>
  "                size: byte_len,\n" <>
  "                usage: wgpu::BufferUsages::MAP_READ | wgpu::BufferUsages::COPY_DST,\n" <>
  "                mapped_at_creation: false,\n" <>
  "            });\n" <>
  "            let mut enc = ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor { label: Some(\"purust-gpu-materialize-words\") });\n" <>
  "            enc.copy_buffer_to_buffer(self.buf(), self.byte_offset(), &rb, 0, byte_len);\n" <>
  "            ctx.queue.submit(Some(enc.finish()));\n" <>
  "            let words = readback_i32_vec(ctx, &rb, total_words).expect(\"GPU words readback failed\");\n" <>
  "            if route_trace_enabled() {\n" <>
  "                eprintln!(\"[purust-route] tier=gpu-wgsl op=materialize-words len={} stride={}\", self.len, self.stride_words);\n" <>
  "            }\n" <>
  "            (self.unpack)(&words)\n" <>
  "        })\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn is_gpu_resident_words(val: &purust_core::Value, layout_hash: u64) -> bool {\n" <>
  "    match purust_core::IntItemsRef::from(val) {\n" <>
  "        purust_core::IntItemsRef::Native(na) => {\n" <>
  "            na.lazy_values_any()\n" <>
  "                .and_then(|a| a.downcast_ref::<GpuResidentWords>())\n" <>
  "                .map(|g| g.layout_hash == layout_hash)\n" <>
  "                .unwrap_or(false)\n" <>
  "        }\n" <>
  "        _ => false,\n" <>
  "    }\n" <>
  "}\n\n" <>
  "fn resolve_words_value_buf<'a, P: Fn(&purust_core::Value) -> Option<Vec<i32>>>(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    val: &'a purust_core::Value,\n" <>
  "    stride_words: usize,\n" <>
  "    layout_hash: u64,\n" <>
  "    pack: P,\n" <>
  ") -> Option<(CapBuf<'a>, usize, bool)> {\n" <>
  "    if let purust_core::IntItemsRef::Native(na) = purust_core::IntItemsRef::from(val) {\n" <>
  "        if let Some(g) = na.lazy_values_any().and_then(|a| a.downcast_ref::<GpuResidentWords>()) {\n" <>
  "            if g.layout_hash == layout_hash && g.stride_words == stride_words {\n" <>
  "                if g.len == 0 {\n" <>
  "                    return Some((CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4), 0, true));\n" <>
  "                }\n" <>
  "                return Some((CapBuf::Resident(g.buf(), g.byte_offset(), g.byte_len()), g.len, true));\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    let words = pack(val)?;\n" <>
  "    if stride_words == 0 || words.len() % stride_words != 0 { return None; }\n" <>
  "    let len = words.len() / stride_words;\n" <>
  "    if len == 0 { return Some((CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4), 0, false)); }\n" <>
  "    let byte_len = (words.len() as u64).checked_mul(4)?;\n" <>
  "    if byte_len > ctx.max_storage_bytes { return None; }\n" <>
  "    let in_bytes = slice_i32_as_le_bytes(&words);\n" <>
  "    let buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    ctx.queue.write_buffer(&buf, 0, &in_bytes);\n" <>
  "    Some((CapBuf::Uploaded(buf, byte_len), len, false))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_i32_to_words_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    arr_val: &purust_core::Value,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    out_words: usize,\n" <>
  "    out_hash: u64,\n" <>
  "    unpack: fn(&[i32]) -> Vec<purust_core::Value>,\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    if wg_size == 0 || out_words == 0 || out_words > 64 { return None; }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let (buf_in, n, res_in) = resolve_i32_value_buf(ctx, arr_val)?;\n" <>
  "    if n == 0 { release_cap_buf(ctx, buf_in); return Some(purust_core::mk_array(Vec::new())); }\n" <>
  "    let in_bytes = (n as u64).checked_mul(4)?;\n" <>
  "    let out_bytes = (n as u64).checked_mul(out_words as u64)?.checked_mul(4)?;\n" <>
  "    let wg_u64 = ((n as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if in_bytes > ctx.max_storage_bytes || out_bytes > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        release_cap_buf(ctx, buf_in); return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = match get_or_build_pipeline(ctx, kernel_id, wgsl) { Some(p) => p, None => { release_cap_buf(ctx, buf_in); return None; } };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, out_bytes);\n" <>
  "    let in_bind = std::num::NonZeroU64::new(in_bytes);\n" <>
  "    let out_bind = std::num::NonZeroU64::new(out_bytes);\n" <>
  "    let b_in = buf_in.binding_sized(in_bytes);\n" <>
  "    let b_out = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &out_buf, offset: 0, size: out_bind });\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bg = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor { label: Some(\"bg_i32_words\"), layout: &pipeline.get_bind_group_layout(0), entries: &[\n" <>
  "            wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "            wgpu::BindGroupEntry { binding: 1, resource: b_in },\n" <>
  "            wgpu::BindGroupEntry { binding: 2, resource: b_out },\n" <>
  "        ] })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor { label: Some(\"bg_i32_words\"), layout: &pipeline.get_bind_group_layout(0), entries: &[\n" <>
  "            wgpu::BindGroupEntry { binding: 0, resource: b_in },\n" <>
  "            wgpu::BindGroupEntry { binding: 1, resource: b_out },\n" <>
  "        ] })\n" <>
  "    };\n" <>
  "    enqueue_compute_pass(ctx, &pipeline, &bg, wg_u64 as u32);\n" <>
  "    release_cap_buf(ctx, buf_in);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-i32-to-words-resident kernel={} len={} out_words={} res_in={} wg={} us={}\", kernel_id, n, out_words, res_in, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_values_array(Box::new(GpuResidentWords::new(n, out_words, out_hash, out_buf, unpack)), n))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_range_to_words_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    lo: i64,\n" <>
  "    hi: i64,\n" <>
  "    bidir: bool,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    out_words: usize,\n" <>
  "    out_hash: u64,\n" <>
  "    unpack: fn(&[i32]) -> Vec<purust_core::Value>,\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    if wg_size == 0 || out_words == 0 || out_words > 64 { return None; }\n" <>
  "    let (len_u64, step) = compute_range_len_step(lo, hi, bidir)?;\n" <>
  "    if len_u64 == 0 { return Some(purust_core::mk_array(Vec::new())); }\n" <>
  "    if len_u64 > i32::MAX as u64 { return None; }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let n = len_u64 as usize;\n" <>
  "    let out_bytes = len_u64.checked_mul(out_words as u64)?.checked_mul(4)?;\n" <>
  "    let wg_u64 = (len_u64 + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if out_bytes > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 { return None; }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let mut range_bytes = [0u8; 16];\n" <>
  "    range_bytes[0..4].copy_from_slice(&(lo as i32).to_le_bytes());\n" <>
  "    range_bytes[4..8].copy_from_slice(&step.to_le_bytes());\n" <>
  "    range_bytes[8..12].copy_from_slice(&(len_u64 as i32).to_le_bytes());\n" <>
  "    let range_buf = create_uniform_buf(ctx, &range_bytes);\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, out_bytes);\n" <>
  "    let out_bind = std::num::NonZeroU64::new(out_bytes);\n" <>
  "    let b_out = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &out_buf, offset: 0, size: out_bind });\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bg = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor { label: Some(\"bg_rg_words\"), layout: &pipeline.get_bind_group_layout(0), entries: &[\n" <>
  "            wgpu::BindGroupEntry { binding: 0, resource: range_buf.as_entire_binding() },\n" <>
  "            wgpu::BindGroupEntry { binding: 1, resource: pbuf.as_entire_binding() },\n" <>
  "            wgpu::BindGroupEntry { binding: 2, resource: b_out },\n" <>
  "        ] })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor { label: Some(\"bg_rg_words\"), layout: &pipeline.get_bind_group_layout(0), entries: &[\n" <>
  "            wgpu::BindGroupEntry { binding: 0, resource: range_buf.as_entire_binding() },\n" <>
  "            wgpu::BindGroupEntry { binding: 1, resource: b_out },\n" <>
  "        ] })\n" <>
  "    };\n" <>
  "    enqueue_compute_pass(ctx, &pipeline, &bg, wg_u64 as u32);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-range-to-words-resident kernel={} len={} out_words={} wg={} us={}\", kernel_id, n, out_words, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_values_array(Box::new(GpuResidentWords::new(n, out_words, out_hash, out_buf, unpack)), n))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_words_to_words_resident<P: Fn(&purust_core::Value) -> Option<Vec<i32>>>(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    arr_val: &purust_core::Value,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    in_words: usize,\n" <>
  "    in_hash: u64,\n" <>
  "    out_words: usize,\n" <>
  "    out_hash: u64,\n" <>
  "    pack: P,\n" <>
  "    unpack: fn(&[i32]) -> Vec<purust_core::Value>,\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    if wg_size == 0 || in_words == 0 || in_words > 16 || out_words == 0 || out_words > 16 { return None; }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let (buf_in, n, res_in) = resolve_words_value_buf(ctx, arr_val, in_words, in_hash, pack)?;\n" <>
  "    if n == 0 { release_cap_buf(ctx, buf_in); return Some(purust_core::mk_array(Vec::new())); }\n" <>
  "    let in_bytes = (n as u64).checked_mul(in_words as u64)?.checked_mul(4)?;\n" <>
  "    let out_bytes = (n as u64).checked_mul(out_words as u64)?.checked_mul(4)?;\n" <>
  "    let wg_u64 = ((n as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if in_bytes > ctx.max_storage_bytes || out_bytes > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        release_cap_buf(ctx, buf_in); return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = match get_or_build_pipeline(ctx, kernel_id, wgsl) { Some(p) => p, None => { release_cap_buf(ctx, buf_in); return None; } };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, out_bytes);\n" <>
  "    let in_bind = std::num::NonZeroU64::new(in_bytes);\n" <>
  "    let out_bind = std::num::NonZeroU64::new(out_bytes);\n" <>
  "    let b_in = buf_in.binding_sized(in_bytes);\n" <>
  "    let b_out = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &out_buf, offset: 0, size: out_bind });\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bg = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor { label: Some(\"bg_words_words\"), layout: &pipeline.get_bind_group_layout(0), entries: &[\n" <>
  "            wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "            wgpu::BindGroupEntry { binding: 1, resource: b_in },\n" <>
  "            wgpu::BindGroupEntry { binding: 2, resource: b_out },\n" <>
  "        ] })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor { label: Some(\"bg_words_words\"), layout: &pipeline.get_bind_group_layout(0), entries: &[\n" <>
  "            wgpu::BindGroupEntry { binding: 0, resource: b_in },\n" <>
  "            wgpu::BindGroupEntry { binding: 1, resource: b_out },\n" <>
  "        ] })\n" <>
  "    };\n" <>
  "    enqueue_compute_pass(ctx, &pipeline, &bg, wg_u64 as u32);\n" <>
  "    release_cap_buf(ctx, buf_in);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-words-resident kernel={} len={} in_words={} out_words={} res_in={} wg={} us={}\", kernel_id, n, in_words, out_words, res_in, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_values_array(Box::new(GpuResidentWords::new(n, out_words, out_hash, out_buf, unpack)), n))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_words_to_i32_resident<P: Fn(&purust_core::Value) -> Option<Vec<i32>>>(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    arr_val: &purust_core::Value,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    in_words: usize,\n" <>
  "    in_hash: u64,\n" <>
  "    pack: P,\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    if wg_size == 0 || in_words == 0 || in_words > 16 { return None; }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let (buf_in, n, res_in) = resolve_words_value_buf(ctx, arr_val, in_words, in_hash, pack)?;\n" <>
  "    if n == 0 { release_cap_buf(ctx, buf_in); return Some(purust_core::mk_int32_array(Vec::new())); }\n" <>
  "    let in_bytes = (n as u64).checked_mul(in_words as u64)?.checked_mul(4)?;\n" <>
  "    let out_bytes = (n as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((n as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if in_bytes > ctx.max_storage_bytes || out_bytes > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        release_cap_buf(ctx, buf_in); return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = match get_or_build_pipeline(ctx, kernel_id, wgsl) { Some(p) => p, None => { release_cap_buf(ctx, buf_in); return None; } };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, out_bytes);\n" <>
  "    let in_bind = std::num::NonZeroU64::new(in_bytes);\n" <>
  "    let out_bind = std::num::NonZeroU64::new(out_bytes);\n" <>
  "    let b_in = buf_in.binding_sized(in_bytes);\n" <>
  "    let b_out = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &out_buf, offset: 0, size: out_bind });\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bg = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor { label: Some(\"bg_words_i32\"), layout: &pipeline.get_bind_group_layout(0), entries: &[\n" <>
  "            wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "            wgpu::BindGroupEntry { binding: 1, resource: b_in },\n" <>
  "            wgpu::BindGroupEntry { binding: 2, resource: b_out },\n" <>
  "        ] })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor { label: Some(\"bg_words_i32\"), layout: &pipeline.get_bind_group_layout(0), entries: &[\n" <>
  "            wgpu::BindGroupEntry { binding: 0, resource: b_in },\n" <>
  "            wgpu::BindGroupEntry { binding: 1, resource: b_out },\n" <>
  "        ] })\n" <>
  "    };\n" <>
  "    enqueue_compute_pass(ctx, &pipeline, &bg, wg_u64 as u32);\n" <>
  "    release_cap_buf(ctx, buf_in);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-words-to-i32-resident kernel={} len={} in_words={} res_in={} wg={} us={}\", kernel_id, n, in_words, res_in, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(n, out_buf)), n))\n" <>
  "}\n"

