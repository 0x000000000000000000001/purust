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
import Purust.CodeGen.Prelude.GpuRuntimeResident (gpuRuntimeResidentLib)

gpuRuntimeCrateCargo :: String
gpuRuntimeCrateCargo =
  "[package]\n" <>
  "name = \"purust_gpu\"\n" <>
  "version = \"0.1.0\"\n" <>
  "edition = \"2021\"\n\n" <>
  "[dependencies]\n" <>
  "purust_core = { path = \"../purust_core\" }\n" <>
  "wgpu = \"25\"\n" <>
  "pollster = \"0.4\"\n\n" <>
  "[target.'cfg(target_os = \"macos\")'.dependencies]\n" <>
  "metal = \"0.31\"\n" <>
  "objc = \"0.2\"\n"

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
  "#[inline(always)]\n" <>
  "fn wgsl_needs_strict_f32(wgsl: &str) -> bool {\n" <>
  "    wgsl.contains(\"f32\")\n" <>
  "}\n\n" <>
  "#[cfg(target_os = \"macos\")]\n" <>
  "mod strict_metal_f32 {\n" <>
  "    use std::collections::{BTreeMap, HashMap};\n" <>
  "    use std::sync::{Mutex, OnceLock};\n" <>
  "    struct StrictMetalState {\n" <>
  "        device: metal::Device,\n" <>
  "        queue: metal::CommandQueue,\n" <>
  "        pipelines: HashMap<&'static str, (metal::ComputePipelineState, bool, Vec<u64>)>,\n" <>
  "    }\n" <>
  "    unsafe impl Send for StrictMetalState {}\n" <>
  "    static STRICT_METAL: OnceLock<Option<Mutex<StrictMetalState>>> = OnceLock::new();\n" <>
  "    fn strict_metal() -> Option<&'static Mutex<StrictMetalState>> {\n" <>
  "        if super::env_gpu_disabled() { return None; }\n" <>
  "        STRICT_METAL.get_or_init(|| {\n" <>
  "            if super::env_gpu_disabled() { return None; }\n" <>
  "            objc::rc::autoreleasepool(|| {\n" <>
  "                let device = metal::Device::system_default()?;\n" <>
  "                let queue = device.new_command_queue();\n" <>
  "                Some(Mutex::new(StrictMetalState { device, queue, pipelines: HashMap::new() }))\n" <>
  "            })\n" <>
  "        }).as_ref()\n" <>
  "    }\n" <>
  "    fn wgsl_to_strict_msl(wgsl: &str, max_bindings: u32) -> Option<(String, String, bool, Vec<u64>)> {\n" <>
  "        let module = wgpu::naga::front::wgsl::parse_str(wgsl).ok()?;\n" <>
  "        let mut validator = wgpu::naga::valid::Validator::new(\n" <>
  "            wgpu::naga::valid::ValidationFlags::all(),\n" <>
  "            wgpu::naga::valid::Capabilities::empty(),\n" <>
  "        );\n" <>
  "        let info = validator.validate(&module).ok()?;\n" <>
  "        let ep_info = info.get_entry_point(0);\n" <>
  "        let mut wg_mem_sizes = Vec::new();\n" <>
  "        for (var_handle, var) in module.global_variables.iter() {\n" <>
  "            if var.space == wgpu::naga::AddressSpace::WorkGroup && !ep_info[var_handle].is_empty() {\n" <>
  "                let sz = module.types[var.ty].inner.size(module.to_ctx()) as u64;\n" <>
  "                wg_mem_sizes.push(((sz.max(16) + 15) / 16) * 16);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        let mut res_map = wgpu::naga::back::msl::BindingMap::new();\n" <>
  "        for b in 0..max_bindings {\n" <>
  "            res_map.insert(\n" <>
  "                wgpu::naga::ResourceBinding { group: 0, binding: b },\n" <>
  "                wgpu::naga::back::msl::BindTarget { buffer: Some(b as u8), texture: None, sampler: None, mutable: false },\n" <>
  "            );\n" <>
  "        }\n" <>
  "        let mut ep_map = BTreeMap::new();\n" <>
  "        ep_map.insert(\"main\".to_string(), wgpu::naga::back::msl::EntryPointResources {\n" <>
  "            resources: res_map,\n" <>
  "            push_constant_buffer: None,\n" <>
  "            sizes_buffer: Some(30),\n" <>
  "        });\n" <>
  "        let msl_opts = wgpu::naga::back::msl::Options {\n" <>
  "            lang_version: (2, 1),\n" <>
  "            per_entry_point_map: ep_map,\n" <>
  "            zero_initialize_workgroup_memory: false,\n" <>
  "            force_loop_bounding: false,\n" <>
  "            ..Default::default()\n" <>
  "        };\n" <>
  "        let pipe_opts = wgpu::naga::back::msl::PipelineOptions::default();\n" <>
  "        let (raw_msl, trans) = wgpu::naga::back::msl::write_string(&module, &info, &msl_opts, &pipe_opts).ok()?;\n" <>
  "        let ep_name = trans.entry_point_names.first()?.as_ref().ok()?.clone();\n" <>
  "        let needs_sizes = raw_msl.contains(\"_buffer_sizes\");\n" <>
  "        let strict_msl = format!(\n" <>
  "            \"#pragma clang fp contract(off)\\n{}\",\n" <>
  "            raw_msl\n" <>
  "                .replace(\"metal::sqrt(\", \"metal::precise::sqrt(\")\n" <>
  "                .replace(\"metal::exp(\", \"metal::precise::exp(\")\n" <>
  "                .replace(\"metal::log(\", \"metal::precise::log(\")\n" <>
  "                .replace(\"metal::log2(\", \"metal::precise::log2(\")\n" <>
  "                .replace(\"metal::pow(\", \"metal::precise::pow(\")\n" <>
  "                .replace(\"metal::rsqrt(\", \"metal::precise::rsqrt(\")\n" <>
  "        );\n" <>
  "        Some((strict_msl, ep_name, needs_sizes, wg_mem_sizes))\n" <>
  "    }\n" <>
  "    pub fn dispatch_range_i32_out(\n" <>
  "        kernel_id: &'static str,\n" <>
  "        wgsl: &'static str,\n" <>
  "        wg_size: u32,\n" <>
  "        wg_count: u64,\n" <>
  "        range_bytes: &[u8; 16],\n" <>
  "        params: Option<&[u8]>,\n" <>
  "        out_words: usize,\n" <>
  "    ) -> Option<Vec<i32>> {\n" <>
  "        let mu = strict_metal()?;\n" <>
  "        let mut guard = mu.lock().ok()?;\n" <>
  "        objc::rc::autoreleasepool(|| {\n" <>
  "            if !guard.pipelines.contains_key(kernel_id) {\n" <>
  "                let (msl, ep_name, needs_sizes, wg_mem_sizes) = wgsl_to_strict_msl(wgsl, 8)?;\n" <>
  "                let opts = metal::CompileOptions::new();\n" <>
  "                opts.set_fast_math_enabled(false);\n" <>
  "                let lib = guard.device.new_library_with_source(&msl, &opts).ok()?;\n" <>
  "                let func = lib.get_function(&ep_name, None).ok()?;\n" <>
  "                let pso = guard.device.new_compute_pipeline_state_with_function(&func).ok()?;\n" <>
  "                guard.pipelines.insert(kernel_id, (pso, needs_sizes, wg_mem_sizes));\n" <>
  "            }\n" <>
  "            let (pso, needs_sizes, wg_mem_sizes) = {\n" <>
  "                let (p, ns, wgs) = guard.pipelines.get(kernel_id)?;\n" <>
  "                (p.clone(), *ns, wgs.clone())\n" <>
  "            };\n" <>
  "            let out_byte_len = (out_words as u64).checked_mul(4)?;\n" <>
  "            let rbuf = guard.device.new_buffer_with_data(\n" <>
  "                range_bytes.as_ptr() as *const std::ffi::c_void,\n" <>
  "                16,\n" <>
  "                metal::MTLResourceOptions::StorageModeShared,\n" <>
  "            );\n" <>
  "            let pbuf = params.map(|p| {\n" <>
  "                let plen = ((p.len().max(4) + 3) / 4) * 4;\n" <>
  "                let mut tmp = vec![0u8; plen];\n" <>
  "                tmp[..p.len()].copy_from_slice(p);\n" <>
  "                guard.device.new_buffer_with_data(\n" <>
  "                    tmp.as_ptr() as *const std::ffi::c_void,\n" <>
  "                    plen as u64,\n" <>
  "                    metal::MTLResourceOptions::StorageModeShared,\n" <>
  "                )\n" <>
  "            });\n" <>
  "            let obuf = guard.device.new_buffer(out_byte_len.max(4), metal::MTLResourceOptions::StorageModeShared);\n" <>
  "            let sbuf = if needs_sizes {\n" <>
  "                let sz_words = [out_byte_len as u32; 8];\n" <>
  "                Some(guard.device.new_buffer_with_data(\n" <>
  "                    sz_words.as_ptr() as *const std::ffi::c_void,\n" <>
  "                    32,\n" <>
  "                    metal::MTLResourceOptions::StorageModeShared,\n" <>
  "                ))\n" <>
  "            } else { None };\n" <>
  "            let cb = guard.queue.new_command_buffer();\n" <>
  "            let enc = cb.new_compute_command_encoder();\n" <>
  "            enc.set_compute_pipeline_state(&pso);\n" <>
  "            for (wg_idx, &wg_bytes) in wg_mem_sizes.iter().enumerate() {\n" <>
  "                enc.set_threadgroup_memory_length(wg_idx as u64, wg_bytes);\n" <>
  "            }\n" <>
  "            enc.set_buffer(0, Some(&rbuf), 0);\n" <>
  "            if let Some(ref pb) = pbuf {\n" <>
  "                enc.set_buffer(1, Some(pb), 0);\n" <>
  "                enc.set_buffer(2, Some(&obuf), 0);\n" <>
  "            } else {\n" <>
  "                enc.set_buffer(1, Some(&obuf), 0);\n" <>
  "            }\n" <>
  "            if let Some(ref sb) = sbuf {\n" <>
  "                enc.set_buffer(30, Some(sb), 0);\n" <>
  "            }\n" <>
  "            enc.dispatch_thread_groups(\n" <>
  "                metal::MTLSize::new(wg_count, 1, 1),\n" <>
  "                metal::MTLSize::new(wg_size as u64, 1, 1),\n" <>
  "            );\n" <>
  "            enc.end_encoding();\n" <>
  "            cb.commit();\n" <>
  "            cb.wait_until_completed();\n" <>
  "            let mut out = vec![0i32; out_words];\n" <>
  "            unsafe {\n" <>
  "                std::ptr::copy_nonoverlapping(obuf.contents() as *const i32, out.as_mut_ptr(), out_words);\n" <>
  "            }\n" <>
  "            Some(out)\n" <>
  "        })\n" <>
  "    }\n" <>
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
  "    let mut range_bytes = [0u8; 16];\n" <>
  "    range_bytes[0..4].copy_from_slice(&(lo as i32).to_le_bytes());\n" <>
  "    range_bytes[4..8].copy_from_slice(&step.to_le_bytes());\n" <>
  "    range_bytes[8..12].copy_from_slice(&(len_u64 as i32).to_le_bytes());\n" <>
  "    #[cfg(target_os = \"macos\")]\n" <>
  "    if wgsl_needs_strict_f32(wgsl) {\n" <>
  "        if let Some(partials) = strict_metal_f32::dispatch_range_i32_out(kernel_id, wgsl, wg_size, wg_u64, &range_bytes, params, wg_u64 as usize) {\n" <>
  "            let mut acc = init;\n" <>
  "            for p in partials {\n" <>
  "                acc = combine(acc, p);\n" <>
  "            }\n" <>
  "            if let Some(start) = t0 {\n" <>
  "                eprintln!(\"[purust-route] tier=gpu-wgsl op=foldl-range-strict-f32 kernel={} len={} wg={} us={}\", kernel_id, len_u64, wg_u64, start.elapsed().as_micros());\n" <>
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
  gpuRuntimeResidentLib <>
  gpuRuntimeRecordsLib <>
  gpuRuntimeCapsLib <>
  gpuRuntimeOpsLib <>
  gpuRuntimeStructLib <>
  gpuRuntimeFloatLib
