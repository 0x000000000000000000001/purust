-- | Phase 9 GPU runtime operations:
-- | 9.1: zero-copy resident `zipWith` (`i32 -> i32 -> i32|bool`) and fused `foldl (zipWith)`
-- | (extended cleanly in 9.2-9.6 with compaction, Blelloch scanl, resident words, structural VRAM ops).
module Purust.CodeGen.Prelude.GpuRuntimeOps
  ( gpuRuntimeOpsLib
  ) where

import Prelude

gpuRuntimeOpsLib :: String
gpuRuntimeOpsLib =
  "\nfn resolve_i32_value_buf<'a>(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    val: &'a purust_core::Value,\n" <>
  ") -> Option<(CapBuf<'a>, usize, bool)> {\n" <>
  "    match purust_core::IntItemsRef::from(val) {\n" <>
  "        purust_core::IntItemsRef::Native(na) => {\n" <>
  "            let gpu = na.lazy_i32_any()?.downcast_ref::<GpuResidentI32>()?;\n" <>
  "            if gpu.len == 0 {\n" <>
  "                Some((CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4), 0, true))\n" <>
  "            } else {\n" <>
  "                Some((CapBuf::Resident(gpu.buf(), gpu.byte_offset(), gpu.byte_len()), gpu.len, true))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        purust_core::IntItemsRef::Bytes(s) => {\n" <>
  "            if s.is_empty() {\n" <>
  "                Some((CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4), 0, false))\n" <>
  "            } else {\n" <>
  "                let byte_len = (s.len() as u64).checked_mul(4)?;\n" <>
  "                if byte_len > ctx.max_storage_bytes { return None; }\n" <>
  "                let packed: Vec<i32> = s.iter().map(|&x| x as i32).collect();\n" <>
  "                let buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "                ctx.queue.write_buffer(&buf, 0, &slice_i32_as_le_bytes(&packed));\n" <>
  "                Some((CapBuf::Uploaded(buf, byte_len), s.len(), false))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        purust_core::IntItemsRef::Ints32(s) => {\n" <>
  "            if s.is_empty() {\n" <>
  "                Some((CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4), 0, false))\n" <>
  "            } else {\n" <>
  "                let byte_len = (s.len() as u64).checked_mul(4)?;\n" <>
  "                if byte_len > ctx.max_storage_bytes {\n" <>
  "                    return None;\n" <>
  "                }\n" <>
  "                let in_bytes = slice_i32_as_le_bytes(s);\n" <>
  "                let buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "                ctx.queue.write_buffer(&buf, 0, &in_bytes);\n" <>
  "                Some((CapBuf::Uploaded(buf, byte_len), s.len(), false))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        purust_core::IntItemsRef::Ints(s) => {\n" <>
  "            if s.is_empty() {\n" <>
  "                Some((CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4), 0, false))\n" <>
  "            } else {\n" <>
  "                let byte_len = (s.len() as u64).checked_mul(4)?;\n" <>
  "                if byte_len > ctx.max_storage_bytes { return None; }\n" <>
  "                let mut packed = Vec::with_capacity(s.len());\n" <>
  "                for &x in s.iter() {\n" <>
  "                    if (x as i32) as i64 != x { return None; }\n" <>
  "                    packed.push(x as i32);\n" <>
  "                }\n" <>
  "                let buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "                ctx.queue.write_buffer(&buf, 0, &slice_i32_as_le_bytes(&packed));\n" <>
  "                Some((CapBuf::Uploaded(buf, byte_len), s.len(), false))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        purust_core::IntItemsRef::Boxed(s) if s.is_empty() => {\n" <>
  "            Some((CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4), 0, false))\n" <>
  "        }\n" <>
  "        _ => None,\n" <>
  "    }\n" <>
  "}\n\n" <>
  "fn release_cap_buf(ctx: &GpuContext, b: CapBuf<'_>) {\n" <>
  "    if let CapBuf::Uploaded(buf, _) = b {\n" <>
  "        release_storage_buffer(ctx, buf);\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn either_is_gpu_resident(a: &purust_core::Value, b: &purust_core::Value) -> bool {\n" <>
  "    any_cap_is_gpu_resident(&[a, b])\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_zip_with_i32_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    a_val: &purust_core::Value,\n" <>
  "    b_val: &purust_core::Value,\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    if wg_size == 0 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let (buf_a, len_a, res_a) = resolve_i32_value_buf(ctx, a_val)?;\n" <>
  "    let (buf_b, len_b, res_b) = match resolve_i32_value_buf(ctx, b_val) {\n" <>
  "        Some(v) => v,\n" <>
  "        None => {\n" <>
  "            release_cap_buf(ctx, buf_a);\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "    };\n" <>
  "    let n = len_a.min(len_b);\n" <>
  "    if n == 0 {\n" <>
  "        release_cap_buf(ctx, buf_a);\n" <>
  "        release_cap_buf(ctx, buf_b);\n" <>
  "        return Some(purust_core::mk_int32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    let byte_len = (n as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((n as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if byte_len > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        release_cap_buf(ctx, buf_a);\n" <>
  "        release_cap_buf(ctx, buf_b);\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = match get_or_build_pipeline(ctx, kernel_id, wgsl) {\n" <>
  "        Some(p) => p,\n" <>
  "        None => {\n" <>
  "            release_cap_buf(ctx, buf_a);\n" <>
  "            release_cap_buf(ctx, buf_b);\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "    };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let bind_sz = std::num::NonZeroU64::new(byte_len);\n" <>
  "    let res_binding_a = buf_a.binding_sized(byte_len);\n" <>
  "    let res_binding_b = buf_b.binding_sized(byte_len);\n" <>
  "    let res_binding_out = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &out_buf, offset: 0, size: bind_sz });\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bind_group = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_zip\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: res_binding_a },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: res_binding_b },\n" <>
  "                wgpu::BindGroupEntry { binding: 3, resource: res_binding_out },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_zip\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: res_binding_a },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: res_binding_b },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: res_binding_out },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    };\n" <>
  "    enqueue_compute_pass(ctx, &pipeline, &bind_group, wg_u64 as u32);\n" <>
  "    release_cap_buf(ctx, buf_a);\n" <>
  "    release_cap_buf(ctx, buf_b);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=zipWith-resident kernel={} len={} res_a={} res_b={} wg={} us={}\", kernel_id, n, res_a, res_b, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(n, out_buf)), n))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_zip_with_i32_to_bool(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    a_val: &purust_core::Value,\n" <>
  "    b_val: &purust_core::Value,\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<Vec<bool>> {\n" <>
  "    if wg_size == 0 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let (buf_a, len_a, res_a) = resolve_i32_value_buf(ctx, a_val)?;\n" <>
  "    let (buf_b, len_b, res_b) = match resolve_i32_value_buf(ctx, b_val) {\n" <>
  "        Some(v) => v,\n" <>
  "        None => {\n" <>
  "            release_cap_buf(ctx, buf_a);\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "    };\n" <>
  "    let n = len_a.min(len_b);\n" <>
  "    if n == 0 {\n" <>
  "        release_cap_buf(ctx, buf_a);\n" <>
  "        release_cap_buf(ctx, buf_b);\n" <>
  "        return Some(Vec::new());\n" <>
  "    }\n" <>
  "    let byte_len = (n as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((n as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if byte_len > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        release_cap_buf(ctx, buf_a);\n" <>
  "        release_cap_buf(ctx, buf_b);\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = match get_or_build_pipeline(ctx, kernel_id, wgsl) {\n" <>
  "        Some(p) => p,\n" <>
  "        None => {\n" <>
  "            release_cap_buf(ctx, buf_a);\n" <>
  "            release_cap_buf(ctx, buf_b);\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "    };\n" <>
  "    let out_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"buf_zip_bool_out\"),\n" <>
  "        size: byte_len,\n" <>
  "        usage: wgpu::BufferUsages::STORAGE | wgpu::BufferUsages::COPY_SRC,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let readback_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"readback_zip_bool\"),\n" <>
  "        size: byte_len,\n" <>
  "        usage: wgpu::BufferUsages::MAP_READ | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let bind_sz = std::num::NonZeroU64::new(byte_len);\n" <>
  "    let res_binding_a = buf_a.binding_sized(byte_len);\n" <>
  "    let res_binding_b = buf_b.binding_sized(byte_len);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bind_group = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_zip_bool\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: res_binding_a },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: res_binding_b },\n" <>
  "                wgpu::BindGroupEntry { binding: 3, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_zip_bool\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: res_binding_a },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: res_binding_b },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    };\n" <>
  "    flush_pending_gpu(ctx);\n" <>
  "    let mut encoder = ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor { label: Some(\"purust-gpu-zip-bool\") });\n" <>
  "    {\n" <>
  "        let mut pass = encoder.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "        pass.set_pipeline(&pipeline);\n" <>
  "        pass.set_bind_group(0, &bind_group, &[]);\n" <>
  "        pass.dispatch_workgroups(wg_u64 as u32, 1, 1);\n" <>
  "    }\n" <>
  "    encoder.copy_buffer_to_buffer(&out_buf, 0, &readback_buf, 0, byte_len);\n" <>
  "    ctx.queue.submit(Some(encoder.finish()));\n" <>
  "    let out = readback_u32_to_bool_vec(ctx, &readback_buf, n);\n" <>
  "    release_cap_buf(ctx, buf_a);\n" <>
  "    release_cap_buf(ctx, buf_b);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=zipWith-bool kernel={} len={} res_a={} res_b={} wg={} us={}\", kernel_id, n, res_a, res_b, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    out\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_zip_fold_i32<C: Fn(i32, i32) -> i32>(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    init: i32,\n" <>
  "    a_val: &purust_core::Value,\n" <>
  "    b_val: &purust_core::Value,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    combine: C,\n" <>
  ") -> Option<i32> {\n" <>
  "    if wg_size == 0 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let (buf_a, len_a, res_a) = resolve_i32_value_buf(ctx, a_val)?;\n" <>
  "    let (buf_b, len_b, res_b) = match resolve_i32_value_buf(ctx, b_val) {\n" <>
  "        Some(v) => v,\n" <>
  "        None => {\n" <>
  "            release_cap_buf(ctx, buf_a);\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "    };\n" <>
  "    let n = len_a.min(len_b);\n" <>
  "    if n == 0 {\n" <>
  "        release_cap_buf(ctx, buf_a);\n" <>
  "        release_cap_buf(ctx, buf_b);\n" <>
  "        return Some(init);\n" <>
  "    }\n" <>
  "    let byte_len = (n as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((n as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    let out_byte_len = wg_u64.checked_mul(4)?;\n" <>
  "    if byte_len > ctx.max_storage_bytes || out_byte_len > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        release_cap_buf(ctx, buf_a);\n" <>
  "        release_cap_buf(ctx, buf_b);\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = match get_or_build_pipeline(ctx, kernel_id, wgsl) {\n" <>
  "        Some(p) => p,\n" <>
  "        None => {\n" <>
  "            release_cap_buf(ctx, buf_a);\n" <>
  "            release_cap_buf(ctx, buf_b);\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "    };\n" <>
  "    let out_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"buf_zipfold_out\"),\n" <>
  "        size: out_byte_len,\n" <>
  "        usage: wgpu::BufferUsages::STORAGE | wgpu::BufferUsages::COPY_SRC,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let readback_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"readback_zipfold\"),\n" <>
  "        size: out_byte_len,\n" <>
  "        usage: wgpu::BufferUsages::MAP_READ | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let bind_sz = std::num::NonZeroU64::new(byte_len);\n" <>
  "    let res_binding_a = buf_a.binding_sized(byte_len);\n" <>
  "    let res_binding_b = buf_b.binding_sized(byte_len);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bind_group = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_zipfold\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: res_binding_a },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: res_binding_b },\n" <>
  "                wgpu::BindGroupEntry { binding: 3, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_zipfold\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: res_binding_a },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: res_binding_b },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    };\n" <>
  "    flush_pending_gpu(ctx);\n" <>
  "    let mut encoder = ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor { label: Some(\"purust-gpu-zipfold\") });\n" <>
  "    {\n" <>
  "        let mut pass = encoder.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "        pass.set_pipeline(&pipeline);\n" <>
  "        pass.set_bind_group(0, &bind_group, &[]);\n" <>
  "        pass.dispatch_workgroups(wg_u64 as u32, 1, 1);\n" <>
  "    }\n" <>
  "    encoder.copy_buffer_to_buffer(&out_buf, 0, &readback_buf, 0, out_byte_len);\n" <>
  "    ctx.queue.submit(Some(encoder.finish()));\n" <>
  "    let partials = readback_i32_vec(ctx, &readback_buf, wg_u64 as usize);\n" <>
  "    release_cap_buf(ctx, buf_a);\n" <>
  "    release_cap_buf(ctx, buf_b);\n" <>
  "    let partials = partials?;\n" <>
  "    let mut acc = init;\n" <>
  "    for p in partials {\n" <>
  "        acc = combine(acc, p);\n" <>
  "    }\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=zipFold kernel={} len={} res_a={} res_b={} wg={} us={}\", kernel_id, n, res_a, res_b, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(acc)\n" <>
  "}\n\n" <>
  "const COMPACT_SCATTER_WGSL: &str = concat!(\n" <>
  "    \"@group(0) @binding(0) var<storage, read> buf_src: array<i32>;\\n\",\n" <>
  "    \"@group(0) @binding(1) var<storage, read> buf_meta: array<u32>;\\n\",\n" <>
  "    \"@group(0) @binding(2) var<storage, read> buf_block_offsets: array<u32>;\\n\",\n" <>
  "    \"@group(0) @binding(3) var<storage, read_write> buf_out: array<i32>;\\n\",\n" <>
  "    \"@compute @workgroup_size(256)\\n\",\n" <>
  "    \"fn main(@builtin(global_invocation_id) gid: vec3<u32>, @builtin(workgroup_id) wid: vec3<u32>) {\\n\",\n" <>
  "    \"  let i: u32 = gid.x;\\n\",\n" <>
  "    \"  if (i >= arrayLength(&buf_meta)) { return; }\\n\",\n" <>
  "    \"  let m: u32 = buf_meta[i];\\n\",\n" <>
  "    \"  if ((m & 1u) != 0u) {\\n\",\n" <>
  "    \"    let dst: u32 = buf_block_offsets[wid.x] + (m >> 1u);\\n\",\n" <>
  "    \"    buf_out[dst] = buf_src[i];\\n\",\n" <>
  "    \"  }\\n\",\n" <>
  "    \"}\\n\"\n" <>
  ");\n\n" <>
  "#[inline]\n" <>
  "pub fn is_gpu_resident_i32(val: &purust_core::Value) -> bool {\n" <>
  "    any_cap_is_gpu_resident(&[val])\n" <>
  "}\n\n" <>
  "fn dispatch_compact_scatter(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    src_buf: &wgpu::Buffer,\n" <>
  "    src_offset: u64,\n" <>
  "    meta_buf: &wgpu::Buffer,\n" <>
  "    n: usize,\n" <>
  "    wg_u64: u64,\n" <>
  "    block_sums: &[i32],\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    let mut offsets: Vec<u32> = Vec::with_capacity(block_sums.len());\n" <>
  "    let mut total: u64 = 0;\n" <>
  "    for &cnt_i in block_sums {\n" <>
  "        offsets.push(total as u32);\n" <>
  "        total += cnt_i as u32 as u64;\n" <>
  "    }\n" <>
  "    if total == 0 {\n" <>
  "        return Some(purust_core::mk_int32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    let out_len = total as usize;\n" <>
  "    let out_bytes = total.checked_mul(4)?;\n" <>
  "    let n_bytes = (n as u64).checked_mul(4)?;\n" <>
  "    if out_bytes > ctx.max_storage_bytes {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let scatter_pipe = get_or_build_pipeline(ctx, \"__purust_compact_scatter\", COMPACT_SCATTER_WGSL)?;\n" <>
  "    let off_bytes_len = (offsets.len() as u64).checked_mul(4)?;\n" <>
  "    let off_buf = acquire_storage_buffer(ctx, off_bytes_len);\n" <>
  "    let mut off_raw: Vec<u8> = Vec::with_capacity(off_bytes_len as usize);\n" <>
  "    for &v in &offsets {\n" <>
  "        off_raw.extend_from_slice(&v.to_le_bytes());\n" <>
  "    }\n" <>
  "    ctx.queue.write_buffer(&off_buf, 0, &off_raw);\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, out_bytes);\n" <>
  "    let n_bind = std::num::NonZeroU64::new(n_bytes);\n" <>
  "    let off_bind = std::num::NonZeroU64::new(off_bytes_len);\n" <>
  "    let out_bind = std::num::NonZeroU64::new(out_bytes);\n" <>
  "    let bg = ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "        label: Some(\"bg_compact_scatter\"),\n" <>
  "        layout: &scatter_pipe.get_bind_group_layout(0),\n" <>
  "        entries: &[\n" <>
  "            wgpu::BindGroupEntry { binding: 0, resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: src_buf, offset: src_offset, size: n_bind }) },\n" <>
  "            wgpu::BindGroupEntry { binding: 1, resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: meta_buf, offset: 0, size: n_bind }) },\n" <>
  "            wgpu::BindGroupEntry { binding: 2, resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &off_buf, offset: 0, size: off_bind }) },\n" <>
  "            wgpu::BindGroupEntry { binding: 3, resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &out_buf, offset: 0, size: out_bind }) },\n" <>
  "        ],\n" <>
  "    });\n" <>
  "    enqueue_compute_pass(ctx, &scatter_pipe, &bg, wg_u64 as u32);\n" <>
  "    release_storage_buffer(ctx, off_buf);\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(out_len, out_buf)), out_len))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_filter_i32_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    arr_val: &purust_core::Value,\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    if wg_size != 256 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let (buf_in, n, res_in) = resolve_i32_value_buf(ctx, arr_val)?;\n" <>
  "    if n == 0 {\n" <>
  "        release_cap_buf(ctx, buf_in);\n" <>
  "        return Some(purust_core::mk_int32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    let byte_len = (n as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((n as u64) + 255) / 256;\n" <>
  "    let sums_bytes = wg_u64.checked_mul(4)?;\n" <>
  "    if byte_len > ctx.max_storage_bytes || sums_bytes > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        release_cap_buf(ctx, buf_in);\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = match get_or_build_pipeline(ctx, kernel_id, wgsl) {\n" <>
  "        Some(p) => p,\n" <>
  "        None => {\n" <>
  "            release_cap_buf(ctx, buf_in);\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "    };\n" <>
  "    let meta_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let sums_buf = acquire_storage_buffer(ctx, sums_bytes);\n" <>
  "    let readback_sums = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"readback_flt_sums\"),\n" <>
  "        size: sums_bytes,\n" <>
  "        usage: wgpu::BufferUsages::MAP_READ | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let n_bind = std::num::NonZeroU64::new(byte_len);\n" <>
  "    let s_bind = std::num::NonZeroU64::new(sums_bytes);\n" <>
  "    let b_in = buf_in.binding_sized(byte_len);\n" <>
  "    let b_meta = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &meta_buf, offset: 0, size: n_bind });\n" <>
  "    let b_sums = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &sums_buf, offset: 0, size: s_bind });\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bg = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_flt_scan\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: b_in },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: b_meta },\n" <>
  "                wgpu::BindGroupEntry { binding: 3, resource: b_sums },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_flt_scan\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: b_in },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: b_meta },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: b_sums },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    };\n" <>
  "    flush_pending_gpu(ctx);\n" <>
  "    let mut enc = ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor { label: Some(\"purust-gpu-filter-scan\") });\n" <>
  "    {\n" <>
  "        let mut pass = enc.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "        pass.set_pipeline(&pipeline);\n" <>
  "        pass.set_bind_group(0, &bg, &[]);\n" <>
  "        pass.dispatch_workgroups(wg_u64 as u32, 1, 1);\n" <>
  "    }\n" <>
  "    enc.copy_buffer_to_buffer(&sums_buf, 0, &readback_sums, 0, sums_bytes);\n" <>
  "    ctx.queue.submit(Some(enc.finish()));\n" <>
  "    let block_sums = readback_i32_vec(ctx, &readback_sums, wg_u64 as usize);\n" <>
  "    release_storage_buffer(ctx, sums_buf);\n" <>
  "    let out = match block_sums {\n" <>
  "        Some(ref bs) => dispatch_compact_scatter(ctx, buf_in.as_buf(), buf_in.byte_offset(), &meta_buf, n, wg_u64, bs),\n" <>
  "        None => None,\n" <>
  "    };\n" <>
  "    release_storage_buffer(ctx, meta_buf);\n" <>
  "    release_cap_buf(ctx, buf_in);\n" <>
  "    if let (Some(start), Some(ref v)) = (t0, &out) {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=filter-resident kernel={} len={} kept={} res_in={} wg={} us={}\", kernel_id, n, v.array_len(), res_in, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    out\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_maybe_i32_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    arr_val: &purust_core::Value,\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    if wg_size != 256 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let (buf_in, n, res_in) = resolve_i32_value_buf(ctx, arr_val)?;\n" <>
  "    if n == 0 {\n" <>
  "        release_cap_buf(ctx, buf_in);\n" <>
  "        return Some(purust_core::mk_int32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    let byte_len = (n as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((n as u64) + 255) / 256;\n" <>
  "    let sums_bytes = wg_u64.checked_mul(4)?;\n" <>
  "    if byte_len > ctx.max_storage_bytes || sums_bytes > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        release_cap_buf(ctx, buf_in);\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = match get_or_build_pipeline(ctx, kernel_id, wgsl) {\n" <>
  "        Some(p) => p,\n" <>
  "        None => {\n" <>
  "            release_cap_buf(ctx, buf_in);\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "    };\n" <>
  "    let vals_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let meta_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let sums_buf = acquire_storage_buffer(ctx, sums_bytes);\n" <>
  "    let readback_sums = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"readback_mm_sums\"),\n" <>
  "        size: sums_bytes,\n" <>
  "        usage: wgpu::BufferUsages::MAP_READ | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let n_bind = std::num::NonZeroU64::new(byte_len);\n" <>
  "    let s_bind = std::num::NonZeroU64::new(sums_bytes);\n" <>
  "    let b_in = buf_in.binding_sized(byte_len);\n" <>
  "    let b_vals = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &vals_buf, offset: 0, size: n_bind });\n" <>
  "    let b_meta = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &meta_buf, offset: 0, size: n_bind });\n" <>
  "    let b_sums = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &sums_buf, offset: 0, size: s_bind });\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bg = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_mm_scan\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: b_in },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: b_vals },\n" <>
  "                wgpu::BindGroupEntry { binding: 3, resource: b_meta },\n" <>
  "                wgpu::BindGroupEntry { binding: 4, resource: b_sums },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_mm_scan\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: b_in },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: b_vals },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: b_meta },\n" <>
  "                wgpu::BindGroupEntry { binding: 3, resource: b_sums },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    };\n" <>
  "    flush_pending_gpu(ctx);\n" <>
  "    let mut enc = ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor { label: Some(\"purust-gpu-mm-scan\") });\n" <>
  "    {\n" <>
  "        let mut pass = enc.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "        pass.set_pipeline(&pipeline);\n" <>
  "        pass.set_bind_group(0, &bg, &[]);\n" <>
  "        pass.dispatch_workgroups(wg_u64 as u32, 1, 1);\n" <>
  "    }\n" <>
  "    enc.copy_buffer_to_buffer(&sums_buf, 0, &readback_sums, 0, sums_bytes);\n" <>
  "    ctx.queue.submit(Some(enc.finish()));\n" <>
  "    let block_sums = readback_i32_vec(ctx, &readback_sums, wg_u64 as usize);\n" <>
  "    release_storage_buffer(ctx, sums_buf);\n" <>
  "    release_cap_buf(ctx, buf_in);\n" <>
  "    let out = match block_sums {\n" <>
  "        Some(ref bs) => dispatch_compact_scatter(ctx, &vals_buf, 0, &meta_buf, n, wg_u64, bs),\n" <>
  "        None => None,\n" <>
  "    };\n" <>
  "    release_storage_buffer(ctx, vals_buf);\n" <>
  "    release_storage_buffer(ctx, meta_buf);\n" <>
  "    if let (Some(start), Some(ref v)) = (t0, &out) {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=mapMaybe-resident kernel={} len={} kept={} res_in={} wg={} us={}\", kernel_id, n, v.array_len(), res_in, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    out\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_scanl_i32_resident<C: Fn(i32, i32) -> i32>(\n" <>
  "    p1_id: &'static str,\n" <>
  "    p1_wgsl: &'static str,\n" <>
  "    p2_id: &'static str,\n" <>
  "    p2_wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    init: i32,\n" <>
  "    arr_val: &purust_core::Value,\n" <>
  "    combine: C,\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    if wg_size != 256 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let (buf_in, n, res_in) = resolve_i32_value_buf(ctx, arr_val)?;\n" <>
  "    if n == 0 {\n" <>
  "        release_cap_buf(ctx, buf_in);\n" <>
  "        return Some(purust_core::mk_int32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    let byte_len = (n as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((n as u64) + 255) / 256;\n" <>
  "    let tot_bytes = wg_u64.checked_mul(4)?;\n" <>
  "    if byte_len > ctx.max_storage_bytes || tot_bytes > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        release_cap_buf(ctx, buf_in);\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipe1 = match get_or_build_pipeline(ctx, p1_id, p1_wgsl) {\n" <>
  "        Some(p) => p,\n" <>
  "        None => { release_cap_buf(ctx, buf_in); return None; }\n" <>
  "    };\n" <>
  "    let pipe2 = match get_or_build_pipeline(ctx, p2_id, p2_wgsl) {\n" <>
  "        Some(p) => p,\n" <>
  "        None => { release_cap_buf(ctx, buf_in); return None; }\n" <>
  "    };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let tot_buf = acquire_storage_buffer(ctx, tot_bytes);\n" <>
  "    let rb_tot = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"readback_scan_tot\"),\n" <>
  "        size: tot_bytes,\n" <>
  "        usage: wgpu::BufferUsages::MAP_READ | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let n_bind = std::num::NonZeroU64::new(byte_len);\n" <>
  "    let t_bind = std::num::NonZeroU64::new(tot_bytes);\n" <>
  "    let bg1 = ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "        label: Some(\"bg_scan_p1\"),\n" <>
  "        layout: &pipe1.get_bind_group_layout(0),\n" <>
  "        entries: &[\n" <>
  "            wgpu::BindGroupEntry { binding: 0, resource: buf_in.binding_sized(byte_len) },\n" <>
  "            wgpu::BindGroupEntry { binding: 1, resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &out_buf, offset: 0, size: n_bind }) },\n" <>
  "            wgpu::BindGroupEntry { binding: 2, resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &tot_buf, offset: 0, size: t_bind }) },\n" <>
  "        ],\n" <>
  "    });\n" <>
  "    flush_pending_gpu(ctx);\n" <>
  "    let mut enc = ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor { label: Some(\"purust-gpu-scan-p1\") });\n" <>
  "    {\n" <>
  "        let mut pass = enc.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "        pass.set_pipeline(&pipe1);\n" <>
  "        pass.set_bind_group(0, &bg1, &[]);\n" <>
  "        pass.dispatch_workgroups(wg_u64 as u32, 1, 1);\n" <>
  "    }\n" <>
  "    enc.copy_buffer_to_buffer(&tot_buf, 0, &rb_tot, 0, tot_bytes);\n" <>
  "    ctx.queue.submit(Some(enc.finish()));\n" <>
  "    let totals_opt = readback_i32_vec(ctx, &rb_tot, wg_u64 as usize);\n" <>
  "    release_cap_buf(ctx, buf_in);\n" <>
  "    let totals = match totals_opt {\n" <>
  "        Some(v) => v,\n" <>
  "        None => {\n" <>
  "            release_storage_buffer(ctx, tot_buf);\n" <>
  "            release_storage_buffer(ctx, out_buf);\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "    };\n" <>
  "    let mut pref_bytes: Vec<u8> = Vec::with_capacity(tot_bytes as usize);\n" <>
  "    let mut acc = init;\n" <>
  "    for t in totals {\n" <>
  "        pref_bytes.extend_from_slice(&acc.to_le_bytes());\n" <>
  "        acc = combine(acc, t);\n" <>
  "    }\n" <>
  "    ctx.queue.write_buffer(&tot_buf, 0, &pref_bytes);\n" <>
  "    let bg2 = ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "        label: Some(\"bg_scan_p2\"),\n" <>
  "        layout: &pipe2.get_bind_group_layout(0),\n" <>
  "        entries: &[\n" <>
  "            wgpu::BindGroupEntry { binding: 0, resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &tot_buf, offset: 0, size: t_bind }) },\n" <>
  "            wgpu::BindGroupEntry { binding: 1, resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &out_buf, offset: 0, size: n_bind }) },\n" <>
  "        ],\n" <>
  "    });\n" <>
  "    enqueue_compute_pass(ctx, &pipe2, &bg2, wg_u64 as u32);\n" <>
  "    release_storage_buffer(ctx, tot_buf);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=scanl-resident kernel={} len={} res_in={} wg={} us={}\", p1_id, n, res_in, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(n, out_buf)), n))\n" <>
  "}\n"
