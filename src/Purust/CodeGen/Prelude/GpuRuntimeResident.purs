-- | Resident GPU `i32` array backing, lazy materialization, and chained dispatch helpers for `purust_gpu`.
module Purust.CodeGen.Prelude.GpuRuntimeResident
  ( gpuRuntimeResidentLib
  ) where

import Prelude

gpuRuntimeResidentLib :: String
gpuRuntimeResidentLib =
  "fn dispatch_fold_from_buf<C: Fn(i32, i32) -> i32>(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    pipeline: &wgpu::ComputePipeline,\n" <>
  "    in_buf: &wgpu::Buffer,\n" <>
  "    in_offset: u64,\n" <>
  "    len: usize,\n" <>
  "    wg_size: u32,\n" <>
  "    init: i32,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    combine: C,\n" <>
  ") -> Option<i32> {\n" <>
  "    if len == 0 {\n" <>
  "        return Some(init);\n" <>
  "    }\n" <>
  "    if wg_size == 0 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let wg_u64 = ((len as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let out_byte_len = wg_u64.checked_mul(4)?;\n" <>
  "    if out_byte_len > ctx.max_storage_bytes {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let out_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"buf_fold_out\"),\n" <>
  "        size: out_byte_len,\n" <>
  "        usage: wgpu::BufferUsages::STORAGE | wgpu::BufferUsages::COPY_SRC,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let readback_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"readback_fold\"),\n" <>
  "        size: out_byte_len,\n" <>
  "        usage: wgpu::BufferUsages::MAP_READ | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let in_res = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: in_buf, offset: in_offset, size: std::num::NonZeroU64::new((len as u64) * 4) });\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bind_group = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_fold_res\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: in_res },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_fold_res\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: in_res },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    };\n" <>
  "    flush_pending_gpu(ctx);\n" <>
  "    let mut encoder = ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor {\n" <>
  "        label: Some(\"purust-gpu-fold-res\"),\n" <>
  "    });\n" <>
  "    {\n" <>
  "        let mut pass = encoder.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "        pass.set_pipeline(pipeline);\n" <>
  "        pass.set_bind_group(0, &bind_group, &[]);\n" <>
  "        pass.dispatch_workgroups(wg_u64 as u32, 1, 1);\n" <>
  "    }\n" <>
  "    encoder.copy_buffer_to_buffer(&out_buf, 0, &readback_buf, 0, out_byte_len);\n" <>
  "    ctx.queue.submit(Some(encoder.finish()));\n" <>
  "    let partials = readback_i32_vec(ctx, &readback_buf, wg_u64 as usize)?;\n" <>
  "    let mut acc = init;\n" <>
  "    for p in partials {\n" <>
  "        acc = combine(acc, p);\n" <>
  "    }\n" <>
  "    Some(acc)\n" <>
  "}\n\n" <>
  "fn builtin_resident_fold_spec(op: u8) -> Option<(&'static str, &'static str, fn(i32, i32) -> i32)> {\n" <>
  "    match op {\n" <>
  "        0 => Some((\"__res_fold_add\", r##\"@group(0) @binding(0) var<storage, read> buf_in: array<i32>; @group(0) @binding(1) var<storage, read_write> buf_out: array<i32>; var<workgroup> wg_acc: array<i32, 256>; @compute @workgroup_size(256, 1, 1) fn main(@builtin(global_invocation_id) gid: vec3<u32>, @builtin(local_invocation_id) lid: vec3<u32>, @builtin(workgroup_id) wid: vec3<u32>) { let n = arrayLength(&buf_in); let i = gid.x; let l = lid.x; if (i < n) { wg_acc[l] = buf_in[i]; } else { wg_acc[l] = 0i; } workgroupBarrier(); var s = 128u; loop { if (s == 0u) { break; } if (l < s) { wg_acc[l] = wg_acc[l] + wg_acc[l + s]; } workgroupBarrier(); s = s >> 1u; } if (l == 0u) { buf_out[wid.x] = wg_acc[0u]; } }\"##, |a, b| a.wrapping_add(b))),\n" <>
  "        1 => Some((\"__res_fold_mul\", r##\"@group(0) @binding(0) var<storage, read> buf_in: array<i32>; @group(0) @binding(1) var<storage, read_write> buf_out: array<i32>; var<workgroup> wg_acc: array<i32, 256>; @compute @workgroup_size(256, 1, 1) fn main(@builtin(global_invocation_id) gid: vec3<u32>, @builtin(local_invocation_id) lid: vec3<u32>, @builtin(workgroup_id) wid: vec3<u32>) { let n = arrayLength(&buf_in); let i = gid.x; let l = lid.x; if (i < n) { wg_acc[l] = buf_in[i]; } else { wg_acc[l] = 1i; } workgroupBarrier(); var s = 128u; loop { if (s == 0u) { break; } if (l < s) { wg_acc[l] = wg_acc[l] * wg_acc[l + s]; } workgroupBarrier(); s = s >> 1u; } if (l == 0u) { buf_out[wid.x] = wg_acc[0u]; } }\"##, |a, b| a.wrapping_mul(b))),\n" <>
  "        2 => Some((\"__res_fold_and\", r##\"@group(0) @binding(0) var<storage, read> buf_in: array<i32>; @group(0) @binding(1) var<storage, read_write> buf_out: array<i32>; var<workgroup> wg_acc: array<i32, 256>; @compute @workgroup_size(256, 1, 1) fn main(@builtin(global_invocation_id) gid: vec3<u32>, @builtin(local_invocation_id) lid: vec3<u32>, @builtin(workgroup_id) wid: vec3<u32>) { let n = arrayLength(&buf_in); let i = gid.x; let l = lid.x; if (i < n) { wg_acc[l] = buf_in[i]; } else { wg_acc[l] = -1i; } workgroupBarrier(); var s = 128u; loop { if (s == 0u) { break; } if (l < s) { wg_acc[l] = wg_acc[l] & wg_acc[l + s]; } workgroupBarrier(); s = s >> 1u; } if (l == 0u) { buf_out[wid.x] = wg_acc[0u]; } }\"##, |a, b| a & b)),\n" <>
  "        3 => Some((\"__res_fold_or\", r##\"@group(0) @binding(0) var<storage, read> buf_in: array<i32>; @group(0) @binding(1) var<storage, read_write> buf_out: array<i32>; var<workgroup> wg_acc: array<i32, 256>; @compute @workgroup_size(256, 1, 1) fn main(@builtin(global_invocation_id) gid: vec3<u32>, @builtin(local_invocation_id) lid: vec3<u32>, @builtin(workgroup_id) wid: vec3<u32>) { let n = arrayLength(&buf_in); let i = gid.x; let l = lid.x; if (i < n) { wg_acc[l] = buf_in[i]; } else { wg_acc[l] = 0i; } workgroupBarrier(); var s = 128u; loop { if (s == 0u) { break; } if (l < s) { wg_acc[l] = wg_acc[l] | wg_acc[l + s]; } workgroupBarrier(); s = s >> 1u; } if (l == 0u) { buf_out[wid.x] = wg_acc[0u]; } }\"##, |a, b| a | b)),\n" <>
  "        4 => Some((\"__res_fold_xor\", r##\"@group(0) @binding(0) var<storage, read> buf_in: array<i32>; @group(0) @binding(1) var<storage, read_write> buf_out: array<i32>; var<workgroup> wg_acc: array<i32, 256>; @compute @workgroup_size(256, 1, 1) fn main(@builtin(global_invocation_id) gid: vec3<u32>, @builtin(local_invocation_id) lid: vec3<u32>, @builtin(workgroup_id) wid: vec3<u32>) { let n = arrayLength(&buf_in); let i = gid.x; let l = lid.x; if (i < n) { wg_acc[l] = buf_in[i]; } else { wg_acc[l] = 0i; } workgroupBarrier(); var s = 128u; loop { if (s == 0u) { break; } if (l < s) { wg_acc[l] = wg_acc[l] ^ wg_acc[l + s]; } workgroupBarrier(); s = s >> 1u; } if (l == 0u) { buf_out[wid.x] = wg_acc[0u]; } }\"##, |a, b| a ^ b)),\n" <>
  "        5 => Some((\"__res_fold_min\", r##\"@group(0) @binding(0) var<storage, read> buf_in: array<i32>; @group(0) @binding(1) var<storage, read_write> buf_out: array<i32>; var<workgroup> wg_acc: array<i32, 256>; @compute @workgroup_size(256, 1, 1) fn main(@builtin(global_invocation_id) gid: vec3<u32>, @builtin(local_invocation_id) lid: vec3<u32>, @builtin(workgroup_id) wid: vec3<u32>) { let n = arrayLength(&buf_in); let i = gid.x; let l = lid.x; if (i < n) { wg_acc[l] = buf_in[i]; } else { wg_acc[l] = 2147483647i; } workgroupBarrier(); var s = 128u; loop { if (s == 0u) { break; } if (l < s) { wg_acc[l] = min(wg_acc[l], wg_acc[l + s]); } workgroupBarrier(); s = s >> 1u; } if (l == 0u) { buf_out[wid.x] = wg_acc[0u]; } }\"##, |a, b| a.min(b))),\n" <>
  "        6 => Some((\"__res_fold_max\", r##\"@group(0) @binding(0) var<storage, read> buf_in: array<i32>; @group(0) @binding(1) var<storage, read_write> buf_out: array<i32>; var<workgroup> wg_acc: array<i32, 256>; @compute @workgroup_size(256, 1, 1) fn main(@builtin(global_invocation_id) gid: vec3<u32>, @builtin(local_invocation_id) lid: vec3<u32>, @builtin(workgroup_id) wid: vec3<u32>) { let n = arrayLength(&buf_in); let i = gid.x; let l = lid.x; if (i < n) { wg_acc[l] = buf_in[i]; } else { wg_acc[l] = bitcast<i32>(2147483648u); } workgroupBarrier(); var s = 128u; loop { if (s == 0u) { break; } if (l < s) { wg_acc[l] = max(wg_acc[l], wg_acc[l + s]); } workgroupBarrier(); s = s >> 1u; } if (l == 0u) { buf_out[wid.x] = wg_acc[0u]; } }\"##, |a, b| a.max(b))),\n" <>
  "        _ => None,\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct GpuResidentI32 {\n" <>
  "    offset_elems: usize,\n" <>
  "    len: usize,\n" <>
  "    buffer: Option<Arc<wgpu::Buffer>>,\n" <>
  "    host: OnceLock<Vec<i32>>,\n" <>
  "}\n\n" <>
  "impl GpuResidentI32 {\n" <>
  "    fn new(len: usize, buf: wgpu::Buffer) -> Self {\n" <>
  "        Self { offset_elems: 0, len, buffer: Some(Arc::new(buf)), host: OnceLock::new() }\n" <>
  "    }\n" <>
  "    fn new_slice_view(offset_elems: usize, len: usize, buf: Arc<wgpu::Buffer>) -> Self {\n" <>
  "        Self { offset_elems, len, buffer: Some(buf), host: OnceLock::new() }\n" <>
  "    }\n" <>
  "    #[inline(always)] fn buf(&self) -> &wgpu::Buffer { self.buffer.as_ref().expect(\"GpuResidentI32 buffer live\") }\n" <>
  "    #[inline(always)] fn buf_arc(&self) -> Arc<wgpu::Buffer> { Arc::clone(self.buffer.as_ref().expect(\"GpuResidentI32 buffer live\")) }\n" <>
  "    #[inline(always)] fn byte_offset(&self) -> u64 { (self.offset_elems as u64) * 4 }\n" <>
  "    #[inline(always)] fn byte_len(&self) -> u64 { (self.len as u64) * 4 }\n" <>
  "}\n\n" <>
  "impl Drop for GpuResidentI32 {\n" <>
  "    fn drop(&mut self) {\n" <>
  "        if let Some(arc) = self.buffer.take() {\n" <>
  "            if let Ok(buf) = Arc::try_unwrap(arc) {\n" <>
  "                if let Some(ctx) = gpu_context() {\n" <>
  "                    release_storage_buffer(ctx, buf);\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl purust_core::LazyInt32Backing for GpuResidentI32 {\n" <>
  "    fn as_any(&self) -> &dyn std::any::Any { self }\n" <>
  "    fn materialize(&self) -> &[i32] {\n" <>
  "        self.host.get_or_init(|| {\n" <>
  "            if self.len == 0 {\n" <>
  "                return Vec::new();\n" <>
  "            }\n" <>
  "            let ctx = gpu_context().expect(\"GpuResidentI32 requires active GPU context\");\n" <>
  "            let byte_len = (self.len as u64) * 4;\n" <>
  "            let rb = acquire_staging_buffer(ctx, byte_len);\n" <>
  "            let mut encoder = ctx.pending_enc.lock().ok().and_then(|mut g| g.take()).map(|(e, _)| e).unwrap_or_else(|| {\n" <>
  "                ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor {\n" <>
  "                    label: Some(\"purust-gpu-materialize\"),\n" <>
  "                })\n" <>
  "            });\n" <>
  "            encoder.copy_buffer_to_buffer(self.buf(), self.byte_offset(), &rb, 0, byte_len);\n" <>
  "            ctx.queue.submit(Some(encoder.finish()));\n" <>
  "            let rels: Vec<wgpu::Buffer> = ctx.pending_rel.lock().ok().map(|mut g| std::mem::take(&mut *g)).unwrap_or_default();\n" <>
  "            for b in rels { release_storage_buffer_now(ctx, b); }\n" <>
  "            if route_trace_enabled() {\n" <>
  "                eprintln!(\"[purust-route] tier=gpu-wgsl op=materialize len={}\", self.len);\n" <>
  "            }\n" <>
  "            let out = readback_i32_vec(ctx, &rb, self.len).expect(\"GPU readback failed\");\n" <>
  "            release_staging_buffer(ctx, rb);\n" <>
  "            out\n" <>
  "        }).as_slice()\n" <>
  "    }\n" <>
  "    fn try_fold_i32(&self, op: u8, init: i32) -> Option<i32> {\n" <>
  "        let ctx = gpu_context()?;\n" <>
  "        let (kid, wgsl, combine) = builtin_resident_fold_spec(op)?;\n" <>
  "        let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "        let pipeline = get_or_build_pipeline(ctx, kid, wgsl)?;\n" <>
  "        let acc = dispatch_fold_from_buf(ctx, &pipeline, self.buf(), self.byte_offset(), self.len, 256, init, None, combine)?;\n" <>
  "        if let Some(start) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=gpu-wgsl op=fold-resident kernel={} len={} us={}\", kid, self.len, start.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        Some(acc)\n" <>
  "    }\n" <>
  "    fn try_slice(&self, start: i64, end: i64) -> Option<purust_core::Value> { slice_resident_i32_impl(self, start, end) }\n" <>
  "    fn try_reverse(&self) -> Option<purust_core::Value> { reverse_resident_i32_impl(self) }\n" <>
  "    fn try_concat_pair(&self, other: &purust_core::Value, self_is_left: bool) -> Option<purust_core::Value> { concat_pair_resident_i32_impl(self, other, self_is_left) }\n" <>
  "    fn try_concat_many(&self, outer: &[purust_core::Value]) -> Option<purust_core::Value> { concat_many_resident_i32_impl(outer) }\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_i32_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    input: &[i32],\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<purust_core::UnknownType> {\n" <>
  "    let len = input.len();\n" <>
  "    if len == 0 || wg_size == 0 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let byte_len = (len as u64).checked_mul(4)?;\n" <>
  "    if byte_len > ctx.max_storage_bytes {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let wg_u64 = ((len as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let in_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let in_bytes = slice_i32_as_le_bytes(input);\n" <>
  "    ctx.queue.write_buffer(&in_buf, 0, &in_bytes);\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    dispatch_storage_buf_to_buf(ctx, &pipeline, &in_buf, 0, byte_len, &out_buf, byte_len, wg_u64 as u32, params);\n" <>
  "    release_storage_buffer(ctx, in_buf);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-resident-upload kernel={} len={} wg={} us={}\", kernel_id, len, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(len, out_buf)), len))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_i32_from_native(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    owner: &purust_core::NativeArrayOwner,\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<purust_core::UnknownType> {\n" <>
  "    let in_gpu = owner.lazy_i32_any()?.downcast_ref::<GpuResidentI32>()?;\n" <>
  "    let len = in_gpu.len;\n" <>
  "    if len == 0 || wg_size == 0 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let byte_len = (len as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((len as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    dispatch_storage_buf_to_buf(ctx, &pipeline, in_gpu.buf(), in_gpu.byte_offset(), byte_len, &out_buf, byte_len, wg_u64 as u32, params);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-resident-chain kernel={} len={} wg={} us={}\", kernel_id, len, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(len, out_buf)), len))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_fold_i32_from_native<C: Fn(i32, i32) -> i32>(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    init: i32,\n" <>
  "    owner: &purust_core::NativeArrayOwner,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    combine: C,\n" <>
  ") -> Option<i32> {\n" <>
  "    let in_gpu = owner.lazy_i32_any()?.downcast_ref::<GpuResidentI32>()?;\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let acc = dispatch_fold_from_buf(ctx, &pipeline, in_gpu.buf(), in_gpu.byte_offset(), in_gpu.len, wg_size, init, params, combine)?;\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=fold-resident-fused kernel={} len={} us={}\", kernel_id, in_gpu.len, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(acc)\n" <>
  "}\n"
