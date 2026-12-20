-- | Phase 11 GPU runtime helpers: bounded staging readback pool (32 MiB cap),
-- | dynamic hardware cost calibration (`effective_gpu_min_len`), conditional
-- | native `SHADER_F64` dispatchers, and explicit `Data.Float32` 3-tier /
-- | VRAM-resident (`GpuResidentF32`) / tiled 64x64 MatMul dispatchers.
module Purust.CodeGen.Prelude.GpuRuntimeFloat
  ( gpuRuntimeFloatLib
  ) where

import Prelude

gpuRuntimeFloatLib :: String
gpuRuntimeFloatLib =
  "\nconst MAX_STAGING_POOL_BYTES: u64 = 32 * 1024 * 1024;\n\n" <>
  "static DISCRETE_HINT: OnceLock<Option<bool>> = OnceLock::new();\n\n" <>
  "fn discrete_gpu_hint() -> Option<bool> {\n" <>
  "    *DISCRETE_HINT.get_or_init(|| match std::env::var(\"PURUST_GPU_DISCRETE_HINT\").ok().as_deref() {\n" <>
  "        Some(\"1\") | Some(\"true\") | Some(\"yes\") => Some(true),\n" <>
  "        Some(\"0\") | Some(\"false\") | Some(\"no\") => Some(false),\n" <>
  "        _ => None,\n" <>
  "    })\n" <>
  "}\n\n" <>
  "fn acquire_staging_buffer(ctx: &GpuContext, byte_len: u64) -> wgpu::Buffer {\n" <>
  "    if byte_len >= 65536 && byte_len <= 16 * 1024 * 1024 {\n" <>
  "        if let Ok(mut guard) = ctx.staging_pool.lock() {\n" <>
  "            let (ref mut pool, ref mut total_bytes) = *guard;\n" <>
  "            if let Some(bucket) = pool.get_mut(&byte_len) {\n" <>
  "                if let Some(buf) = bucket.pop() {\n" <>
  "                    *total_bytes = total_bytes.saturating_sub(byte_len);\n" <>
  "                    return buf;\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"readback_staging\"),\n" <>
  "        size: byte_len,\n" <>
  "        usage: wgpu::BufferUsages::MAP_READ | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    })\n" <>
  "}\n\n" <>
  "fn release_staging_buffer(ctx: &GpuContext, buf: wgpu::Buffer) {\n" <>
  "    let sz = buf.size();\n" <>
  "    if sz < 65536 || sz > 16 * 1024 * 1024 { return; }\n" <>
  "    if let Ok(mut guard) = ctx.staging_pool.lock() {\n" <>
  "        let (ref mut pool, ref mut total_bytes) = *guard;\n" <>
  "        if *total_bytes + sz <= MAX_STAGING_POOL_BYTES {\n" <>
  "            let bucket = pool.entry(sz).or_default();\n" <>
  "            if bucket.len() < 2 {\n" <>
  "                bucket.push(buf);\n" <>
  "                *total_bytes += sz;\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn has_shader_f64() -> bool {\n" <>
  "    #[cfg(target_os = \"macos\")]\n" <>
  "    { false }\n" <>
  "    #[cfg(not(target_os = \"macos\"))]\n" <>
  "    { gpu_context().map(|c| c.has_shader_f64).unwrap_or(false) }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn effective_gpu_min_len(base_min_len: usize, has_upload: bool) -> usize {\n" <>
  "    if base_min_len == 0 { return 0; }\n" <>
  "    let threads = purust_core::purust_par::configured_threads().max(1);\n" <>
  "    let lo_cap = (base_min_len / 3).max(4096);\n" <>
  "    let hi_cap = base_min_len.saturating_mul(3);\n" <>
  "    let mut eff = ((base_min_len as u128).saturating_mul(threads as u128) / 14u128) as usize;\n" <>
  "    eff = eff.clamp(lo_cap, hi_cap);\n" <>
  "    let discrete = match GPU_CTX.get().and_then(|o| o.as_ref()) {\n" <>
  "        Some(c) => c.is_discrete_gpu,\n" <>
  "        None => discrete_gpu_hint().unwrap_or(false),\n" <>
  "    };\n" <>
  "    if discrete {\n" <>
  "        eff = if has_upload { eff.saturating_mul(5) / 2 } else { eff.saturating_mul(5) / 4 };\n" <>
  "    }\n" <>
  "    eff\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "fn slice_f32_as_le_bytes(input: &[f32]) -> std::borrow::Cow<'_, [u8]> {\n" <>
  "    #[cfg(target_endian = \"little\")]\n" <>
  "    { std::borrow::Cow::Borrowed(unsafe { std::slice::from_raw_parts(input.as_ptr() as *const u8, input.len() * 4) }) }\n" <>
  "    #[cfg(not(target_endian = \"little\"))]\n" <>
  "    {\n" <>
  "        let mut bytes = Vec::with_capacity(input.len() * 4);\n" <>
  "        for &x in input { bytes.extend_from_slice(&x.to_le_bytes()); }\n" <>
  "        std::borrow::Cow::Owned(bytes)\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "fn slice_f64_as_le_bytes(input: &[f64]) -> std::borrow::Cow<'_, [u8]> {\n" <>
  "    #[cfg(target_endian = \"little\")]\n" <>
  "    { std::borrow::Cow::Borrowed(unsafe { std::slice::from_raw_parts(input.as_ptr() as *const u8, input.len() * 8) }) }\n" <>
  "    #[cfg(not(target_endian = \"little\"))]\n" <>
  "    {\n" <>
  "        let mut bytes = Vec::with_capacity(input.len() * 8);\n" <>
  "        for &x in input { bytes.extend_from_slice(&x.to_le_bytes()); }\n" <>
  "        std::borrow::Cow::Owned(bytes)\n" <>
  "    }\n" <>
  "}\n\n" <>
  "fn readback_f32_vec(ctx: &GpuContext, readback_buf: &wgpu::Buffer, count: usize) -> Option<Vec<f32>> {\n" <>
  "    let slice = readback_buf.slice(..);\n" <>
  "    let (tx, rx) = std::sync::mpsc::channel();\n" <>
  "    slice.map_async(wgpu::MapMode::Read, move |res| { let _ = tx.send(res); });\n" <>
  "    let _ = ctx.device.poll(wgpu::PollType::Wait);\n" <>
  "    rx.recv().ok()?.ok()?;\n" <>
  "    let data = slice.get_mapped_range();\n" <>
  "    let mut out = vec![0.0f32; count];\n" <>
  "    #[cfg(target_endian = \"little\")]\n" <>
  "    unsafe { std::ptr::copy_nonoverlapping(data.as_ptr(), out.as_mut_ptr() as *mut u8, count * 4); }\n" <>
  "    #[cfg(not(target_endian = \"little\"))]\n" <>
  "    for (dst, chunk) in out.iter_mut().zip(data.chunks_exact(4)) {\n" <>
  "        *dst = f32::from_le_bytes([chunk[0], chunk[1], chunk[2], chunk[3]]);\n" <>
  "    }\n" <>
  "    drop(data);\n" <>
  "    readback_buf.unmap();\n" <>
  "    Some(out)\n" <>
  "}\n\n" <>
  "fn readback_f64_vec(ctx: &GpuContext, readback_buf: &wgpu::Buffer, count: usize) -> Option<Vec<f64>> {\n" <>
  "    let slice = readback_buf.slice(..);\n" <>
  "    let (tx, rx) = std::sync::mpsc::channel();\n" <>
  "    slice.map_async(wgpu::MapMode::Read, move |res| { let _ = tx.send(res); });\n" <>
  "    let _ = ctx.device.poll(wgpu::PollType::Wait);\n" <>
  "    rx.recv().ok()?.ok()?;\n" <>
  "    let data = slice.get_mapped_range();\n" <>
  "    let mut out = vec![0.0f64; count];\n" <>
  "    #[cfg(target_endian = \"little\")]\n" <>
  "    unsafe { std::ptr::copy_nonoverlapping(data.as_ptr(), out.as_mut_ptr() as *mut u8, count * 8); }\n" <>
  "    #[cfg(not(target_endian = \"little\"))]\n" <>
  "    for (dst, chunk) in out.iter_mut().zip(data.chunks_exact(8)) {\n" <>
  "        *dst = f64::from_le_bytes([chunk[0], chunk[1], chunk[2], chunk[3], chunk[4], chunk[5], chunk[6], chunk[7]]);\n" <>
  "    }\n" <>
  "    drop(data);\n" <>
  "    readback_buf.unmap();\n" <>
  "    Some(out)\n" <>
  "}\n\n" <>
  "pub struct GpuResidentF32 {\n" <>
  "    len: usize,\n" <>
  "    buffer: Option<Arc<wgpu::Buffer>>,\n" <>
  "    host: OnceLock<Vec<f32>>,\n" <>
  "}\n\n" <>
  "impl GpuResidentF32 {\n" <>
  "    fn new(len: usize, buf: wgpu::Buffer) -> Self {\n" <>
  "        Self { len, buffer: Some(Arc::new(buf)), host: OnceLock::new() }\n" <>
  "    }\n" <>
  "    #[inline(always)] fn buf(&self) -> &wgpu::Buffer { self.buffer.as_ref().expect(\"GpuResidentF32 buffer live\") }\n" <>
  "    #[inline(always)] fn byte_len(&self) -> u64 { (self.len as u64) * 4 }\n" <>
  "}\n\n" <>
  "impl Drop for GpuResidentF32 {\n" <>
  "    fn drop(&mut self) {\n" <>
  "        if let Some(arc) = self.buffer.take() {\n" <>
  "            if let Ok(buf) = Arc::try_unwrap(arc) {\n" <>
  "                if let Some(ctx) = gpu_context() { release_storage_buffer(ctx, buf); }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl purust_core::LazyFloat32Backing for GpuResidentF32 {\n" <>
  "    fn as_any(&self) -> &dyn std::any::Any { self }\n" <>
  "    fn materialize(&self) -> &[f32] {\n" <>
  "        self.host.get_or_init(|| {\n" <>
  "            if self.len == 0 { return Vec::new(); }\n" <>
  "            let ctx = gpu_context().expect(\"GpuResidentF32 requires active GPU context\");\n" <>
  "            let byte_len = self.byte_len();\n" <>
  "            let rb = acquire_staging_buffer(ctx, byte_len);\n" <>
  "            let mut encoder = ctx.pending_enc.lock().ok().and_then(|mut g| g.take()).map(|(e, _)| e).unwrap_or_else(|| {\n" <>
  "                ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor { label: Some(\"purust-gpu-materialize-f32\") })\n" <>
  "            });\n" <>
  "            encoder.copy_buffer_to_buffer(self.buf(), 0, &rb, 0, byte_len);\n" <>
  "            ctx.queue.submit(Some(encoder.finish()));\n" <>
  "            let rels: Vec<wgpu::Buffer> = ctx.pending_rel.lock().ok().map(|mut g| std::mem::take(&mut *g)).unwrap_or_default();\n" <>
  "            for b in rels { release_storage_buffer_now(ctx, b); }\n" <>
  "            if route_trace_enabled() {\n" <>
  "                eprintln!(\"[purust-route] tier=gpu-wgsl op=materialize-f32 len={}\", self.len);\n" <>
  "            }\n" <>
  "            let out = readback_f32_vec(ctx, &rb, self.len).expect(\"GPU f32 readback failed\");\n" <>
  "            release_staging_buffer(ctx, rb);\n" <>
  "            out\n" <>
  "        }).as_slice()\n" <>
  "    }\n" <>
  "}\n\n" <>
  "fn dummy_f64_storage_buf(ctx: &GpuContext) -> wgpu::Buffer {\n" <>
  "    let buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"cap_empty_dummy_f64\"),\n" <>
  "        size: 8,\n" <>
  "        usage: wgpu::BufferUsages::STORAGE | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    ctx.queue.write_buffer(&buf, 0, &[0u8; 8]);\n" <>
  "    buf\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn any_mixed_cap_is_gpu_resident(caps: &[(&purust_core::Value, u8)]) -> bool {\n" <>
  "    caps.iter().any(|(val, _)| match purust_core::IntItemsRef::from(val) {\n" <>
  "        purust_core::IntItemsRef::Native(na) =>\n" <>
  "            na.lazy_i32_any().and_then(|a| a.downcast_ref::<GpuResidentI32>()).is_some()\n" <>
  "                || na.lazy_f32_any().and_then(|a| a.downcast_ref::<GpuResidentF32>()).is_some(),\n" <>
  "        _ => false,\n" <>
  "    })\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn either_f32_is_gpu_resident(a: &purust_core::Value, b: &purust_core::Value) -> bool {\n" <>
  "    any_mixed_cap_is_gpu_resident(&[(a, 1), (b, 1)])\n" <>
  "}\n\n" <>
  "fn resolve_f32_value_buf<'a>(ctx: &GpuContext, val: &'a purust_core::Value) -> Option<(CapBuf<'a>, usize, bool)> {\n" <>
  "    match purust_core::IntItemsRef::from(val) {\n" <>
  "        purust_core::IntItemsRef::Native(na) => {\n" <>
  "            let gpu = na.lazy_f32_any()?.downcast_ref::<GpuResidentF32>()?;\n" <>
  "            if gpu.len == 0 {\n" <>
  "                Some((CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4), 0, true))\n" <>
  "            } else {\n" <>
  "                Some((CapBuf::Resident(gpu.buf(), 0, gpu.byte_len()), gpu.len, true))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        purust_core::IntItemsRef::Float32s(s) => {\n" <>
  "            if s.is_empty() {\n" <>
  "                Some((CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4), 0, false))\n" <>
  "            } else {\n" <>
  "                let byte_len = (s.len() as u64).checked_mul(4)?;\n" <>
  "                if byte_len > ctx.max_storage_bytes { return None; }\n" <>
  "                let buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "                ctx.queue.write_buffer(&buf, 0, &slice_f32_as_le_bytes(s));\n" <>
  "                Some((CapBuf::Uploaded(buf, byte_len), s.len(), false))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        purust_core::IntItemsRef::Boxed(s) => {\n" <>
  "            if s.is_empty() {\n" <>
  "                Some((CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4), 0, false))\n" <>
  "            } else {\n" <>
  "                let byte_len = (s.len() as u64).checked_mul(4)?;\n" <>
  "                if byte_len > ctx.max_storage_bytes { return None; }\n" <>
  "                let mut packed = Vec::with_capacity(s.len());\n" <>
  "                for item in s.iter() {\n" <>
  "                    match item.resolve() {\n" <>
  "                        &purust_core::Value::Float32(f) => packed.push(f),\n" <>
  "                        _ => return None,\n" <>
  "                    }\n" <>
  "                }\n" <>
  "                let buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "                ctx.queue.write_buffer(&buf, 0, &slice_f32_as_le_bytes(&packed));\n" <>
  "                Some((CapBuf::Uploaded(buf, byte_len), s.len(), false))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        _ => None,\n" <>
  "    }\n" <>
  "}\n\n" <>
  "fn resolve_f64_value_buf<'a>(ctx: &GpuContext, val: &'a purust_core::Value) -> Option<(CapBuf<'a>, usize)> {\n" <>
  "    match purust_core::IntItemsRef::from(val) {\n" <>
  "        purust_core::IntItemsRef::Numbers(s) => {\n" <>
  "            if s.is_empty() {\n" <>
  "                Some((CapBuf::Uploaded(dummy_f64_storage_buf(ctx), 8), 0))\n" <>
  "            } else {\n" <>
  "                let byte_len = (s.len() as u64).checked_mul(8)?;\n" <>
  "                if byte_len > ctx.max_storage_bytes { return None; }\n" <>
  "                let buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "                ctx.queue.write_buffer(&buf, 0, &slice_f64_as_le_bytes(s));\n" <>
  "                Some((CapBuf::Uploaded(buf, byte_len), s.len()))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        purust_core::IntItemsRef::Boxed(s) if s.is_empty() => {\n" <>
  "            Some((CapBuf::Uploaded(dummy_f64_storage_buf(ctx), 8), 0))\n" <>
  "        }\n" <>
  "        _ => None,\n" <>
  "    }\n" <>
  "}\n\n" <>
  "fn resolve_mixed_caps<'a>(ctx: &GpuContext, caps: &'a [(&'a purust_core::Value, u8)]) -> Option<ResolvedCaps<'a>> {\n" <>
  "    if caps.len() > 4 { return None; }\n" <>
  "    let mut bufs: Vec<CapBuf<'a>> = Vec::with_capacity(caps.len());\n" <>
  "    let mut lens: [i32; 4] = [0i32; 4];\n" <>
  "    let mut resident_count: usize = 0;\n" <>
  "    for (idx, &(val, kind)) in caps.iter().enumerate() {\n" <>
  "        let item = if kind == 1 {\n" <>
  "            resolve_f32_value_buf(ctx, val)\n" <>
  "        } else if kind == 2 {\n" <>
  "            resolve_f64_value_buf(ctx, val).map(|(b, n)| (b, n, false))\n" <>
  "        } else {\n" <>
  "            resolve_i32_value_buf(ctx, val)\n" <>
  "        };\n" <>
  "        match item {\n" <>
  "            Some((cb, n, is_res)) if n <= i32::MAX as usize => {\n" <>
  "                lens[idx] = n as i32;\n" <>
  "                if is_res { resident_count += 1; }\n" <>
  "                bufs.push(cb);\n" <>
  "            }\n" <>
  "            other => {\n" <>
  "                if let Some((cb, _, _)) = other { release_cap_buf(ctx, cb); }\n" <>
  "                for b in bufs { release_cap_buf(ctx, b); }\n" <>
  "                return None;\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    Some(ResolvedCaps { bufs, lens, resident_count })\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_f32_resident_with_caps(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    input: &[f32],\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    caps: &[(&purust_core::Value, u8)],\n" <>
  ") -> Option<purust_core::UnknownType> {\n" <>
  "    let len = input.len();\n" <>
  "    if len == 0 || wg_size == 0 { return None; }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let byte_len = (len as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((len as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if byte_len > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 { return None; }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let resolved = resolve_mixed_caps(ctx, caps)?;\n" <>
  "    let in_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    ctx.queue.write_buffer(&in_buf, 0, &slice_f32_as_le_bytes(input));\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let lens_buf = if caps.is_empty() { None } else { Some(make_cap_lens_uniform(ctx, resolved.lens)) };\n" <>
  "    dispatch_with_caps(ctx, &pipeline, None, params_buf.as_ref(), lens_buf.as_ref(), Some((&in_buf, 0, byte_len)), &resolved.bufs, (&out_buf, byte_len), None, wg_u64 as u32);\n" <>
  "    release_storage_buffer(ctx, in_buf);\n" <>
  "    release_resolved_caps(ctx, resolved);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-f32-resident kernel={} len={} caps={} wg={} us={}\", kernel_id, len, caps.len(), wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_float32_array(Box::new(GpuResidentF32::new(len, out_buf)), len))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_f32_from_native_with_caps(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    owner: &purust_core::NativeArrayOwner,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    caps: &[(&purust_core::Value, u8)],\n" <>
  ") -> Option<purust_core::UnknownType> {\n" <>
  "    let in_gpu = owner.lazy_f32_any()?.downcast_ref::<GpuResidentF32>()?;\n" <>
  "    let len = in_gpu.len;\n" <>
  "    if len == 0 || wg_size == 0 { return None; }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let byte_len = (len as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((len as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 { return None; }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let resolved = resolve_mixed_caps(ctx, caps)?;\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let lens_buf = if caps.is_empty() { None } else { Some(make_cap_lens_uniform(ctx, resolved.lens)) };\n" <>
  "    dispatch_with_caps(ctx, &pipeline, None, params_buf.as_ref(), lens_buf.as_ref(), Some((in_gpu.buf(), 0, byte_len)), &resolved.bufs, (&out_buf, byte_len), None, wg_u64 as u32);\n" <>
  "    release_resolved_caps(ctx, resolved);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-f32-chain kernel={} len={} caps={} wg={} us={}\", kernel_id, len, caps.len(), wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_float32_array(Box::new(GpuResidentF32::new(len, out_buf)), len))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_f32_to_i32_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    input: &[f32],\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    caps: &[(&purust_core::Value, u8)],\n" <>
  ") -> Option<purust_core::UnknownType> {\n" <>
  "    let len = input.len();\n" <>
  "    if len == 0 || wg_size == 0 { return None; }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let byte_len = (len as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((len as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if byte_len > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 { return None; }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let resolved = resolve_mixed_caps(ctx, caps)?;\n" <>
  "    let in_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    ctx.queue.write_buffer(&in_buf, 0, &slice_f32_as_le_bytes(input));\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let lens_buf = if caps.is_empty() { None } else { Some(make_cap_lens_uniform(ctx, resolved.lens)) };\n" <>
  "    dispatch_with_caps(ctx, &pipeline, None, params_buf.as_ref(), lens_buf.as_ref(), Some((&in_buf, 0, byte_len)), &resolved.bufs, (&out_buf, byte_len), None, wg_u64 as u32);\n" <>
  "    release_storage_buffer(ctx, in_buf);\n" <>
  "    release_resolved_caps(ctx, resolved);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-f32-to-i32 kernel={} len={} caps={} wg={} us={}\", kernel_id, len, caps.len(), wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(len, out_buf)), len))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_range_mixed_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    lo: i64,\n" <>
  "    hi: i64,\n" <>
  "    bidir: bool,\n" <>
  "    out_is_f32: bool,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    caps: &[(&purust_core::Value, u8)],\n" <>
  ") -> Option<purust_core::UnknownType> {\n" <>
  "    if wg_size == 0 { return None; }\n" <>
  "    let (len_u64, step) = compute_range_len_step(lo, hi, bidir)?;\n" <>
  "    if len_u64 == 0 {\n" <>
  "        return Some(if out_is_f32 { purust_core::mk_float32_array(Vec::new()) } else { purust_core::mk_int32_array(Vec::new()) });\n" <>
  "    }\n" <>
  "    if len_u64 > i32::MAX as u64 { return None; }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let byte_len = len_u64.checked_mul(4)?;\n" <>
  "    let wg_u64 = (len_u64 + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if byte_len > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 { return None; }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let resolved = resolve_mixed_caps(ctx, caps)?;\n" <>
  "    let res_cnt = resolved.resident_count;\n" <>
  "    let range_buf = make_range_uniform(ctx, lo as i32, step, len_u64 as i32);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let lens_buf = if caps.is_empty() { None } else { Some(make_cap_lens_uniform(ctx, resolved.lens)) };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    dispatch_with_caps(ctx, &pipeline, Some(&range_buf), params_buf.as_ref(), lens_buf.as_ref(), None, &resolved.bufs, (&out_buf, byte_len), None, wg_u64 as u32);\n" <>
  "    release_resolved_caps(ctx, resolved);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-range-f32 kernel={} len={} out_f32={} caps={} res_caps={} wg={} us={}\", kernel_id, len_u64, out_is_f32, caps.len(), res_cnt, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    let n = len_u64 as usize;\n" <>
  "    if out_is_f32 {\n" <>
  "        Some(purust_core::mk_lazy_float32_array(Box::new(GpuResidentF32::new(n, out_buf)), n))\n" <>
  "    } else {\n" <>
  "        Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(n, out_buf)), n))\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_zip_with_f32_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    a_val: &purust_core::Value,\n" <>
  "    b_val: &purust_core::Value,\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    if wg_size == 0 { return None; }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let (buf_a, len_a, res_a) = resolve_f32_value_buf(ctx, a_val)?;\n" <>
  "    let (buf_b, len_b, res_b) = match resolve_f32_value_buf(ctx, b_val) {\n" <>
  "        Some(v) => v,\n" <>
  "        None => { release_cap_buf(ctx, buf_a); return None; }\n" <>
  "    };\n" <>
  "    let n = len_a.min(len_b);\n" <>
  "    if n == 0 {\n" <>
  "        release_cap_buf(ctx, buf_a); release_cap_buf(ctx, buf_b);\n" <>
  "        return Some(purust_core::mk_float32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    let byte_len = (n as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((n as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if byte_len > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        release_cap_buf(ctx, buf_a); release_cap_buf(ctx, buf_b); return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = match get_or_build_pipeline(ctx, kernel_id, wgsl) {\n" <>
  "        Some(p) => p,\n" <>
  "        None => { release_cap_buf(ctx, buf_a); release_cap_buf(ctx, buf_b); return None; }\n" <>
  "    };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let bind_sz = std::num::NonZeroU64::new(byte_len);\n" <>
  "    let ba = buf_a.binding_sized(byte_len);\n" <>
  "    let bb = buf_b.binding_sized(byte_len);\n" <>
  "    let bo = wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &out_buf, offset: 0, size: bind_sz });\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bg = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_zip_f32\"), layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: ba },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: bb },\n" <>
  "                wgpu::BindGroupEntry { binding: 3, resource: bo },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_zip_f32\"), layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: ba },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: bb },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: bo },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    };\n" <>
  "    enqueue_compute_pass(ctx, &pipeline, &bg, wg_u64 as u32);\n" <>
  "    release_cap_buf(ctx, buf_a);\n" <>
  "    release_cap_buf(ctx, buf_b);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=zipWith-f32-resident kernel={} len={} res_a={} res_b={} wg={} us={}\", kernel_id, n, res_a, res_b, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_float32_array(Box::new(GpuResidentF32::new(n, out_buf)), n))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_tiled_matmul_f32_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    m_i64: i64,\n" <>
  "    k_i64: i64,\n" <>
  "    n_i64: i64,\n" <>
  "    a_val: &purust_core::Value,\n" <>
  "    b_val: &purust_core::Value,\n" <>
  ") -> Option<purust_core::Value> {\n" <>
  "    if m_i64 <= 0 || k_i64 <= 0 || n_i64 <= 0 || m_i64 > i32::MAX as i64 || k_i64 > i32::MAX as i64 || n_i64 > i32::MAX as i64 { return None; }\n" <>
  "    let m = m_i64 as usize;\n" <>
  "    let k_dim = k_i64 as usize;\n" <>
  "    let n = n_i64 as usize;\n" <>
  "    let out_len = m.checked_mul(n)?;\n" <>
  "    let out_bytes = (out_len as u64).checked_mul(4)?;\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let wx = ((n as u64) + 63) / 64;\n" <>
  "    let wy = ((m as u64) + 63) / 64;\n" <>
  "    if out_bytes > ctx.max_storage_bytes || wx == 0 || wy == 0 || wx > ctx.max_workgroups_x as u64 || wy > ctx.max_workgroups_x as u64 { return None; }\n" <>
  "    let (buf_a, len_a, res_a) = resolve_f32_value_buf(ctx, a_val)?;\n" <>
  "    let (buf_b, len_b, res_b) = match resolve_f32_value_buf(ctx, b_val) {\n" <>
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
  "        label: Some(\"bg_tiled_mm_f32\"), layout: &pipeline.get_bind_group_layout(0),\n" <>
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
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=tiled-matmul-f32-64x64 m={} k={} n={} res_a={} res_b={} wg={},{} us={}\", m, k_dim, n, res_a, res_b, wx, wy, start_t.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_float32_array(Box::new(GpuResidentF32::new(out_len, out_buf)), out_len))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_f64_to_f64(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    input: &[f64],\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<Vec<f64>> {\n" <>
  "    let len = input.len();\n" <>
  "    if len == 0 || wg_size == 0 { return None; }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    if !ctx.has_shader_f64 { return None; }\n" <>
  "    let byte_len = (len as u64).checked_mul(8)?;\n" <>
  "    let wg_u64 = ((len as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if byte_len > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 { return None; }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let in_bytes = slice_f64_as_le_bytes(input);\n" <>
  "    let rb = dispatch_storage_in_out(ctx, &pipeline, &in_bytes, byte_len, wg_u64 as u32, params);\n" <>
  "    let out = readback_f64_vec(ctx, &rb, len);\n" <>
  "    release_staging_buffer(ctx, rb);\n" <>
  "    let out = out?;\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-f64-native kernel={} len={} wg={} us={}\", kernel_id, len, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(out)\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_range_f64(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    lo: i64,\n" <>
  "    hi: i64,\n" <>
  "    bidir: bool,\n" <>
  "    out_is_f64: bool,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    caps: &[(&purust_core::Value, u8)],\n" <>
  ") -> Option<purust_core::UnknownType> {\n" <>
  "    if wg_size == 0 { return None; }\n" <>
  "    let (len_u64, step) = compute_range_len_step(lo, hi, bidir)?;\n" <>
  "    if len_u64 == 0 {\n" <>
  "        return Some(if out_is_f64 { purust_core::mk_number_array(Vec::new()) } else { purust_core::mk_int32_array(Vec::new()) });\n" <>
  "    }\n" <>
  "    if len_u64 > i32::MAX as u64 { return None; }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    if !ctx.has_shader_f64 { return None; }\n" <>
  "    let elem_sz: u64 = if out_is_f64 { 8 } else { 4 };\n" <>
  "    let byte_len = len_u64.checked_mul(elem_sz)?;\n" <>
  "    let wg_u64 = (len_u64 + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if byte_len > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 { return None; }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let resolved = resolve_mixed_caps(ctx, caps)?;\n" <>
  "    let range_buf = make_range_uniform(ctx, lo as i32, step, len_u64 as i32);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let lens_buf = if caps.is_empty() { None } else { Some(make_cap_lens_uniform(ctx, resolved.lens)) };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let rb = acquire_staging_buffer(ctx, byte_len);\n" <>
  "    dispatch_with_caps(ctx, &pipeline, Some(&range_buf), params_buf.as_ref(), lens_buf.as_ref(), None, &resolved.bufs, (&out_buf, byte_len), Some((&rb, byte_len)), wg_u64 as u32);\n" <>
  "    release_resolved_caps(ctx, resolved);\n" <>
  "    release_storage_buffer(ctx, out_buf);\n" <>
  "    let res = if out_is_f64 {\n" <>
  "        readback_f64_vec(ctx, &rb, len_u64 as usize).map(purust_core::mk_number_array)\n" <>
  "    } else {\n" <>
  "        readback_i32_vec(ctx, &rb, len_u64 as usize).map(purust_core::mk_int32_array)\n" <>
  "    };\n" <>
  "    release_staging_buffer(ctx, rb);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-range-f64-native kernel={} len={} out_f64={} wg={} us={}\", kernel_id, len_u64, out_is_f64, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    res\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_zip_with_f64(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    a: &[f64],\n" <>
  "    b: &[f64],\n" <>
  "    params: Option<&[u8]>,\n" <>
  ") -> Option<Vec<f64>> {\n" <>
  "    let n = a.len().min(b.len());\n" <>
  "    if n == 0 || wg_size == 0 { return None; }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    if !ctx.has_shader_f64 { return None; }\n" <>
  "    let byte_len = (n as u64).checked_mul(8)?;\n" <>
  "    let wg_u64 = ((n as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if byte_len > ctx.max_storage_bytes || wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 { return None; }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let buf_a = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let buf_b = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let rb = acquire_staging_buffer(ctx, byte_len);\n" <>
  "    ctx.queue.write_buffer(&buf_a, 0, &slice_f64_as_le_bytes(&a[..n]));\n" <>
  "    ctx.queue.write_buffer(&buf_b, 0, &slice_f64_as_le_bytes(&b[..n]));\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let bg = if let Some(ref pbuf) = params_buf {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_zip_f64\"), layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: pbuf.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: buf_a.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: buf_b.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 3, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    } else {\n" <>
  "        ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "            label: Some(\"bg_zip_f64\"), layout: &pipeline.get_bind_group_layout(0),\n" <>
  "            entries: &[\n" <>
  "                wgpu::BindGroupEntry { binding: 0, resource: buf_a.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 1, resource: buf_b.as_entire_binding() },\n" <>
  "                wgpu::BindGroupEntry { binding: 2, resource: out_buf.as_entire_binding() },\n" <>
  "            ],\n" <>
  "        })\n" <>
  "    };\n" <>
  "    flush_pending_gpu(ctx);\n" <>
  "    let mut enc = ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor { label: Some(\"purust-gpu-zip-f64\") });\n" <>
  "    {\n" <>
  "        let mut pass = enc.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "        pass.set_pipeline(&pipeline);\n" <>
  "        pass.set_bind_group(0, &bg, &[]);\n" <>
  "        pass.dispatch_workgroups(wg_u64 as u32, 1, 1);\n" <>
  "    }\n" <>
  "    enc.copy_buffer_to_buffer(&out_buf, 0, &rb, 0, byte_len);\n" <>
  "    ctx.queue.submit(Some(enc.finish()));\n" <>
  "    let out = readback_f64_vec(ctx, &rb, n);\n" <>
  "    release_staging_buffer(ctx, rb);\n" <>
  "    release_storage_buffer(ctx, buf_a);\n" <>
  "    release_storage_buffer(ctx, buf_b);\n" <>
  "    release_storage_buffer(ctx, out_buf);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=zipWith-f64-native kernel={} len={} wg={} us={}\", kernel_id, n, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    out\n" <>
  "}\n"
