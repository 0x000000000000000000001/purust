-- | Conditional `purust_gpu` runtime crate source (emitted only when a workspace contains GPU kernels).
module Purust.CodeGen.Prelude.GpuRuntime
  ( gpuRuntimeCrateCargo
  , gpuRuntimeCrateLib
  ) where

import Prelude
import Purust.CodeGen.Prelude.GpuRuntimeRecords (gpuRuntimeRecordsLib)
import Purust.CodeGen.Prelude.GpuRuntimeCaps (gpuRuntimeCapsLib)
import Purust.CodeGen.Prelude.GpuRuntimeOps (gpuRuntimeOpsLib)
import Purust.CodeGen.Prelude.GpuRuntimeStruct (gpuRuntimeStructLib)
import Purust.CodeGen.Prelude.GpuRuntimeFloat (gpuRuntimeFloatLib)

gpuRuntimeCrateCargo :: String
gpuRuntimeCrateCargo =
  "[package]\n" <>
  "name = \"purust_gpu\"\n" <>
  "version = \"0.1.0\"\n" <>
  "edition = \"2021\"\n\n" <>
  "[dependencies]\n" <>
  "purust_core = { path = \"../purust_core\" }\n" <>
  "wgpu = \"25\"\n" <>
  "pollster = \"0.4\"\n"

gpuRuntimeCrateLib :: String
gpuRuntimeCrateLib =
  "#![allow(warnings)]\n" <>
  "use std::collections::HashMap;\n" <>
  "use std::sync::{Arc, Mutex, OnceLock};\n" <>
  "use std::time::Instant;\n\n" <>
  "struct GpuContext {\n" <>
  "    device: wgpu::Device,\n" <>
  "    queue: wgpu::Queue,\n" <>
  "    max_storage_bytes: u64,\n" <>
  "    max_workgroups_x: u32,\n" <>
  "    has_shader_f64: bool,\n" <>
  "    is_discrete_gpu: bool,\n" <>
  "    pipelines: Mutex<HashMap<&'static str, Arc<wgpu::ComputePipeline>>>,\n" <>
  "    buffer_pool: Mutex<(HashMap<u64, Vec<wgpu::Buffer>>, u64)>,\n" <>
  "    staging_pool: Mutex<(HashMap<u64, Vec<wgpu::Buffer>>, u64)>,\n" <>
  "    pending_enc: Mutex<Option<(wgpu::CommandEncoder, usize)>>,\n" <>
  "    pending_rel: Mutex<Vec<wgpu::Buffer>>,\n" <>
  "}\n\n" <>
  "static GPU_CTX: OnceLock<Option<GpuContext>> = OnceLock::new();\n" <>
  "static ROUTE_TRACE: OnceLock<bool> = OnceLock::new();\n\n" <>
  "#[inline(always)]\n" <>
  "fn route_trace_enabled() -> bool {\n" <>
  "    *ROUTE_TRACE.get_or_init(|| {\n" <>
  "        matches!(std::env::var(\"PURUST_ROUTE_TRACE\").as_deref(), Ok(\"1\") | Ok(\"true\") | Ok(\"yes\"))\n" <>
  "    })\n" <>
  "}\n\n" <>
  "fn env_gpu_disabled() -> bool {\n" <>
  "    matches!(std::env::var(\"PURUST_NO_GPU\").as_deref(), Ok(\"1\") | Ok(\"true\") | Ok(\"yes\"))\n" <>
  "}\n\n" <>
  "fn gpu_context() -> Option<&'static GpuContext> {\n" <>
  "    if env_gpu_disabled() {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    GPU_CTX.get_or_init(|| {\n" <>
  "        if env_gpu_disabled() {\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "        let init = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {\n" <>
  "            pollster::block_on(async {\n" <>
  "                let instance = wgpu::Instance::default();\n" <>
  "                let adapter = instance\n" <>
  "                    .request_adapter(&wgpu::RequestAdapterOptions {\n" <>
  "                        power_preference: wgpu::PowerPreference::HighPerformance,\n" <>
  "                        compatible_surface: None,\n" <>
  "                        force_fallback_adapter: false,\n" <>
  "                    })\n" <>
  "                    .await\n" <>
  "                    .ok()?;\n" <>
  "                let has_shader_f64 = adapter.features().contains(wgpu::Features::SHADER_F64);\n" <>
  "                let required_features = if has_shader_f64 { wgpu::Features::SHADER_F64 } else { wgpu::Features::empty() };\n" <>
  "                let is_discrete_gpu = discrete_gpu_hint().unwrap_or_else(|| adapter.get_info().device_type == wgpu::DeviceType::DiscreteGpu);\n" <>
  "                let (device, queue) = adapter\n" <>
  "                    .request_device(&wgpu::DeviceDescriptor { required_features, ..Default::default() })\n" <>
  "                    .await\n" <>
  "                    .ok()?;\n" <>
  "                let limits = device.limits();\n" <>
  "                let max_storage_bytes = (limits.max_storage_buffer_binding_size as u64)\n" <>
  "                    .min(limits.max_buffer_size);\n" <>
  "                let max_workgroups_x = limits.max_compute_workgroups_per_dimension;\n" <>
  "                Some(GpuContext {\n" <>
  "                    device,\n" <>
  "                    queue,\n" <>
  "                    max_storage_bytes,\n" <>
  "                    max_workgroups_x,\n" <>
  "                    has_shader_f64,\n" <>
  "                    is_discrete_gpu,\n" <>
  "                    pipelines: Mutex::new(HashMap::new()),\n" <>
  "                    buffer_pool: Mutex::new((HashMap::new(), 0)),\n" <>
  "                    staging_pool: Mutex::new((HashMap::new(), 0)),\n" <>
  "                    pending_enc: Mutex::new(None),\n" <>
  "                    pending_rel: Mutex::new(Vec::new()),\n" <>
  "                })\n" <>
  "            })\n" <>
  "        }));\n" <>
  "        match init {\n" <>
  "            Ok(ctx) => ctx,\n" <>
  "            Err(_) => None,\n" <>
  "        }\n" <>
  "    }).as_ref()\n" <>
  "}\n\n" <>
  "fn get_or_build_pipeline(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  ") -> Option<Arc<wgpu::ComputePipeline>> {\n" <>
  "    {\n" <>
  "        let guard = ctx.pipelines.lock().ok()?;\n" <>
  "        if let Some(p) = guard.get(kernel_id) {\n" <>
  "            return Some(Arc::clone(p));\n" <>
  "        }\n" <>
  "    }\n" <>
  "    let built = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {\n" <>
  "        let shader = ctx.device.create_shader_module(wgpu::ShaderModuleDescriptor {\n" <>
  "            label: Some(kernel_id),\n" <>
  "            source: wgpu::ShaderSource::Wgsl(std::borrow::Cow::Borrowed(wgsl)),\n" <>
  "        });\n" <>
  "        Arc::new(ctx.device.create_compute_pipeline(&wgpu::ComputePipelineDescriptor {\n" <>
  "            label: Some(kernel_id),\n" <>
  "            layout: None,\n" <>
  "            module: &shader,\n" <>
  "            entry_point: Some(\"main\"),\n" <>
  "            compilation_options: Default::default(),\n" <>
  "            cache: None,\n" <>
  "        }))\n" <>
  "    })).ok()?;\n" <>
  "    let mut guard = ctx.pipelines.lock().ok()?;\n" <>
  "    let entry = guard.entry(kernel_id).or_insert_with(|| Arc::clone(&built));\n" <>
  "    Some(Arc::clone(entry))\n" <>
  "}\n\n" <>
  "fn create_uniform_buf(ctx: &GpuContext, bytes: &[u8]) -> wgpu::Buffer {\n" <>
  "    let padded_len = ((bytes.len().max(4) + 3) / 4) * 4;\n" <>
  "    let buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"u_params\"),\n" <>
  "        size: padded_len as u64,\n" <>
  "        usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    if bytes.len() == padded_len {\n" <>
  "        ctx.queue.write_buffer(&buf, 0, bytes);\n" <>
  "    } else {\n" <>
  "        let mut tmp = vec![0u8; padded_len];\n" <>
  "        tmp[..bytes.len()].copy_from_slice(bytes);\n" <>
  "        ctx.queue.write_buffer(&buf, 0, &tmp);\n" <>
  "    }\n" <>
  "    buf\n" <>
  "}\n\n" <>
  "fn readback_i32_vec(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    readback_buf: &wgpu::Buffer,\n" <>
  "    count: usize,\n" <>
  ") -> Option<Vec<i32>> {\n" <>
  "    let slice = readback_buf.slice(..);\n" <>
  "    let (tx, rx) = std::sync::mpsc::channel();\n" <>
  "    slice.map_async(wgpu::MapMode::Read, move |res| {\n" <>
  "        let _ = tx.send(res);\n" <>
  "    });\n" <>
  "    let _ = ctx.device.poll(wgpu::PollType::Wait);\n" <>
  "    rx.recv().ok()?.ok()?;\n" <>
  "    let data = slice.get_mapped_range();\n" <>
  "    let mut out = vec![0i32; count];\n" <>
  "    #[cfg(target_endian = \"little\")]\n" <>
  "    unsafe {\n" <>
  "        std::ptr::copy_nonoverlapping(data.as_ptr(), out.as_mut_ptr() as *mut u8, count * 4);\n" <>
  "    }\n" <>
  "    #[cfg(not(target_endian = \"little\"))]\n" <>
  "    {\n" <>
  "        for (dst, chunk) in out.iter_mut().zip(data.chunks_exact(4)) {\n" <>
  "            *dst = i32::from_le_bytes([chunk[0], chunk[1], chunk[2], chunk[3]]);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    drop(data);\n" <>
  "    readback_buf.unmap();\n" <>
  "    Some(out)\n" <>
  "}\n\n" <>
  "fn readback_u32_to_bool_vec(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    readback_buf: &wgpu::Buffer,\n" <>
  "    count: usize,\n" <>
  ") -> Option<Vec<bool>> {\n" <>
  "    let words = readback_i32_vec(ctx, readback_buf, count)?;\n" <>
  "    Some(words.into_iter().map(|w| w != 0).collect())\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "fn slice_i32_as_le_bytes(input: &[i32]) -> std::borrow::Cow<'_, [u8]> {\n" <>
  "    #[cfg(target_endian = \"little\")]\n" <>
  "    {\n" <>
  "        std::borrow::Cow::Borrowed(unsafe {\n" <>
  "            std::slice::from_raw_parts(input.as_ptr() as *const u8, input.len() * 4)\n" <>
  "        })\n" <>
  "    }\n" <>
  "    #[cfg(not(target_endian = \"little\"))]\n" <>
  "    {\n" <>
  "        let mut bytes = Vec::with_capacity(input.len() * 4);\n" <>
  "        for &x in input {\n" <>
  "            bytes.extend_from_slice(&x.to_le_bytes());\n" <>
  "        }\n" <>
  "        std::borrow::Cow::Owned(bytes)\n" <>
  "    }\n" <>
  "}\n\n" <>
  "fn dispatch_storage_in_out(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    pipeline: &wgpu::ComputePipeline,\n" <>
  "    in_bytes: &[u8],\n" <>
  "    out_bytes_len: u64,\n" <>
  "    workgroups: u32,\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> wgpu::Buffer {\n" <>
  "    let in_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"buf_in\"),\n" <>
  "        size: in_bytes.len() as u64,\n" <>
  "        usage: wgpu::BufferUsages::STORAGE | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    ctx.queue.write_buffer(&in_buf, 0, in_bytes);\n" <>
  "    let out_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"buf_out\"),\n" <>
  "        size: out_bytes_len,\n" <>
  "        usage: wgpu::BufferUsages::STORAGE | wgpu::BufferUsages::COPY_SRC,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let readback_buf = acquire_staging_buffer(ctx, out_bytes_len);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bind_group = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: in_buf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: in_buf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    };\n" <>
  "    flush_pending_gpu(ctx);\n" <>
  "    let mut encoder = ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor {\n" <>
  "        label: Some(\"purust-gpu-enc\"),\n" <>
  "    });\n" <>
  "    {\n" <>
  "        let mut pass = encoder.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "        pass.set_pipeline(pipeline);\n" <>
  "        pass.set_bind_group(0, &bind_group, &[]);\n" <>
  "        pass.dispatch_workgroups(workgroups, 1, 1);\n" <>
  "    }\n" <>
  "    encoder.copy_buffer_to_buffer(&out_buf, 0, &readback_buf, 0, out_bytes_len);\n" <>
  "    ctx.queue.submit(Some(encoder.finish()));\n" <>
  "    readback_buf\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_i32(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    input: &[i32],\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<Vec<i32>> {\n" <>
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
  "    let in_bytes = slice_i32_as_le_bytes(input);\n" <>
  "    let rb = dispatch_storage_in_out(ctx, &pipeline, &in_bytes, byte_len, wg_u64 as u32, params);\n" <>
  "    let out = readback_i32_vec(ctx, &rb, len);\n" <>
  "    release_staging_buffer(ctx, rb);\n" <>
  "    let out = out?;\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map kernel={} len={} wg={} us={}\", kernel_id, len, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(out)\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_i32_to_bool(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    input: &[i32],\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<Vec<bool>> {\n" <>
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
  "    let in_bytes = slice_i32_as_le_bytes(input);\n" <>
  "    let rb = dispatch_storage_in_out(ctx, &pipeline, &in_bytes, byte_len, wg_u64 as u32, params);\n" <>
  "    let out = readback_u32_to_bool_vec(ctx, &rb, len);\n" <>
  "    release_staging_buffer(ctx, rb);\n" <>
  "    let out = out?;\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-bool kernel={} len={} wg={} us={}\", kernel_id, len, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(out)\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_bool_to_i32(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    input: &[bool],\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<Vec<i32>> {\n" <>
  "    let packed: Vec<i32> = input.iter().map(|&b| if b { 1i32 } else { 0i32 }).collect();\n" <>
  "    try_map_i32(kernel_id, wgsl, wg_size, &packed, params)\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_fold_i32<C: Fn(i32, i32) -> i32>(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    init: i32,\n" <>
  "    input: &[i32],\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    combine: C,\n" <>
  ") -> Option<i32> {\n" <>
  "    let len = input.len();\n" <>
  "    if len == 0 || wg_size == 0 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let in_byte_len = (len as u64).checked_mul(4)?;\n" <>
  "    if in_byte_len > ctx.max_storage_bytes {\n" <>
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
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let in_bytes = slice_i32_as_le_bytes(input);\n" <>
  "    let rb = dispatch_storage_in_out(ctx, &pipeline, &in_bytes, out_byte_len, wg_u64 as u32, params);\n" <>
  "    let partials = readback_i32_vec(ctx, &rb, wg_u64 as usize);\n" <>
  "    release_staging_buffer(ctx, rb);\n" <>
  "    let partials = partials?;\n" <>
  "    let mut acc = init;\n" <>
  "    for p in partials {\n" <>
  "        acc = combine(acc, p);\n" <>
  "    }\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=foldl kernel={} len={} wg={} us={}\", kernel_id, len, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(acc)\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_fold_range_i32<C: Fn(i32, i32) -> i32>(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    init: i32,\n" <>
  "    lo: i64,\n" <>
  "    hi: i64,\n" <>
  "    bidir: bool,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    combine: C,\n" <>
  ") -> Option<i32> {\n" <>
  "    if wg_size == 0 || lo < i32::MIN as i64 || lo > i32::MAX as i64 || hi < i32::MIN as i64 || hi > i32::MAX as i64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let (len_u64, step): (u64, i32) = if lo <= hi {\n" <>
  "        ((hi as i128 - lo as i128 + 1) as u64, 1)\n" <>
  "    } else if bidir {\n" <>
  "        ((lo as i128 - hi as i128 + 1) as u64, -1)\n" <>
  "    } else {\n" <>
  "        return Some(init);\n" <>
  "    };\n" <>
  "    if len_u64 == 0 || len_u64 > i32::MAX as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let wg_u64 = (len_u64 + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let out_byte_len = wg_u64.checked_mul(4)?;\n" <>
  "    if out_byte_len > ctx.max_storage_bytes {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let mut range_bytes = [0u8; 16];\n" <>
  "    range_bytes[0..4].copy_from_slice(&(lo as i32).to_le_bytes());\n" <>
  "    range_bytes[4..8].copy_from_slice(&step.to_le_bytes());\n" <>
  "    range_bytes[8..12].copy_from_slice(&(len_u64 as i32).to_le_bytes());\n" <>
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
  "        label: Some(\"purust-gpu-range-enc\"),\n" <>
  "    });\n" <>
  "    {\n" <>
  "        let mut pass = encoder.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "        pass.set_pipeline(&pipeline);\n" <>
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
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=foldl-range kernel={} len={} wg={} us={}\", kernel_id, len_u64, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(acc)\n" <>
  "}\n\n" <>
  "const MAX_STORAGE_POOL_BYTES: u64 = 64 * 1024 * 1024;\n\n" <>
  "fn acquire_storage_buffer(ctx: &GpuContext, byte_len: u64) -> wgpu::Buffer {\n" <>
  "    if let Ok(mut guard) = ctx.buffer_pool.lock() {\n" <>
  "        let (ref mut pool, ref mut total_bytes) = *guard;\n" <>
  "        if let Some(bucket) = pool.get_mut(&byte_len) {\n" <>
  "            if let Some(buf) = bucket.pop() {\n" <>
  "                *total_bytes = total_bytes.saturating_sub(byte_len);\n" <>
  "                return buf;\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"buf_storage\"),\n" <>
  "        size: byte_len,\n" <>
  "        usage: wgpu::BufferUsages::STORAGE | wgpu::BufferUsages::COPY_SRC | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    })\n" <>
  "}\n\n" <>
  "fn release_storage_buffer_now(ctx: &GpuContext, buf: wgpu::Buffer) {\n" <>
  "    let sz = buf.size();\n" <>
  "    if sz < 65536 || sz > 32 * 1024 * 1024 { return; }\n" <>
  "    if let Ok(mut guard) = ctx.buffer_pool.lock() {\n" <>
  "        let (ref mut pool, ref mut total_bytes) = *guard;\n" <>
  "        if *total_bytes + sz <= MAX_STORAGE_POOL_BYTES {\n" <>
  "            let bucket = pool.entry(sz).or_default();\n" <>
  "            if bucket.len() < 4 { bucket.push(buf); *total_bytes += sz; }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "fn dispatch_storage_buf_to_buf(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    pipeline: &wgpu::ComputePipeline,\n" <>
  "    in_buf: &wgpu::Buffer,\n" <>
  "    in_offset: u64,\n" <>
  "    in_bytes: u64,\n" <>
  "    out_buf: &wgpu::Buffer,\n" <>
  "    out_bytes: u64,\n" <>
  "    workgroups: u32,\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") {\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let in_res = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: in_buf, offset: in_offset, size: std::num::NonZeroU64::new(in_bytes) });\n" <>
  "    let out_res = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: out_buf, offset: 0, size: std::num::NonZeroU64::new(out_bytes) });\n" <>
  "    let bind_group = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_res\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: in_res },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: out_res },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_res\"),\n" <>
  "            layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: in_res },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: out_res },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    };\n" <>
  "    enqueue_compute_pass(ctx, pipeline, &bind_group, workgroups);\n" <>
  "}\n\n" <>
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
  "}\n" <>
  gpuRuntimeRecordsLib <>
  gpuRuntimeCapsLib <>
  gpuRuntimeOpsLib <>
  gpuRuntimeStructLib <>
  gpuRuntimeFloatLib
