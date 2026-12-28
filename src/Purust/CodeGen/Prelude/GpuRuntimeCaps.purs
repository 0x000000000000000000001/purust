-- | Phase 6 GPU runtime helpers: zero-upload `map (range)` + read-only `Array Int`
-- | capture bindings (with zero-copy 4A `GpuResidentI32` VRAM reuse).
module Purust.CodeGen.Prelude.GpuRuntimeCaps
  ( gpuRuntimeCapsLib
  ) where

import Prelude

gpuRuntimeCapsLib :: String
gpuRuntimeCapsLib =
  "\nfn flush_pending_gpu(ctx: &GpuContext) {\n" <>
  "    let enc_opt = ctx.pending_enc.lock().ok().and_then(|mut g| g.take());\n" <>
  "    if let Some((enc, _)) = enc_opt {\n" <>
  "        ctx.queue.submit(Some(enc.finish()));\n" <>
  "    }\n" <>
  "    let rels: Vec<wgpu::Buffer> = ctx.pending_rel.lock().ok().map(|mut g| std::mem::take(&mut *g)).unwrap_or_default();\n" <>
  "    for b in rels {\n" <>
  "        release_storage_buffer_now(ctx, b);\n" <>
  "    }\n" <>
  "}\n\n" <>
  "fn enqueue_compute_pass(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    pipeline: &wgpu::ComputePipeline,\n" <>
  "    bind_group: &wgpu::BindGroup,\n" <>
  "    workgroups: u32,\n" <>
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
  "        pass.dispatch_workgroups(workgroups, 1, 1);\n" <>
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
  "fn release_storage_buffer(ctx: &GpuContext, buf: wgpu::Buffer) {\n" <>
  "    if ctx.pending_enc.lock().map(|g| g.is_some()).unwrap_or(false) {\n" <>
  "        if let Ok(mut g) = ctx.pending_rel.lock() {\n" <>
  "            g.push(buf);\n" <>
  "            return;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    release_storage_buffer_now(ctx, buf);\n" <>
  "}\n\n" <>
  "enum CapBuf<'a> {\n" <>
  "    Resident(&'a wgpu::Buffer, u64, u64),\n" <>
  "    Uploaded(wgpu::Buffer, u64),\n" <>
  "}\n\n" <>
  "impl<'a> CapBuf<'a> {\n" <>
  "    #[inline(always)] fn as_buf(&self) -> &wgpu::Buffer { match self { Self::Resident(b, _, _) => b, Self::Uploaded(b, _) => b } }\n" <>
  "    #[inline(always)] fn byte_offset(&self) -> u64 { match self { Self::Resident(_, off, _) => *off, Self::Uploaded(_, _) => 0 } }\n" <>
  "    #[inline(always)] fn byte_len(&self) -> u64 { match self { Self::Resident(_, _, sz) => *sz, Self::Uploaded(_, sz) => *sz } }\n" <>
  "    #[inline(always)] fn binding(&self) -> wgpu::BindingResource<'_> { wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: self.as_buf(), offset: self.byte_offset(), size: std::num::NonZeroU64::new(self.byte_len().max(4)) }) }\n" <>
  "    #[inline(always)] fn binding_sized(&self, bytes: u64) -> wgpu::BindingResource<'_> { wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: self.as_buf(), offset: self.byte_offset(), size: std::num::NonZeroU64::new(bytes.max(4)) }) }\n" <>
  "}\n\n" <>
  "struct ResolvedCaps<'a> {\n" <>
  "    bufs: Vec<CapBuf<'a>>,\n" <>
  "    lens: [i32; 4],\n" <>
  "    resident_count: usize,\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "fn dummy_i32_storage_buf(ctx: &GpuContext) -> wgpu::Buffer {\n" <>
  "    let buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"cap_empty_dummy\"),\n" <>
  "        size: 4,\n" <>
  "        usage: wgpu::BufferUsages::STORAGE | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    ctx.queue.write_buffer(&buf, 0, &[0u8; 4]);\n" <>
  "    buf\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn any_cap_is_gpu_resident(caps: &[&purust_core::Value]) -> bool {\n" <>
  "    caps.iter().any(|val| {\n" <>
  "        matches!(\n" <>
  "            purust_core::IntItemsRef::from(val),\n" <>
  "            purust_core::IntItemsRef::Native(na)\n" <>
  "                if na.lazy_i32_any().and_then(|a| a.downcast_ref::<GpuResidentI32>()).is_some()\n" <>
  "        )\n" <>
  "    })\n" <>
  "}\n\n" <>
  "fn resolve_i32_caps<'a>(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    caps: &'a [&'a purust_core::Value],\n" <>
  ") -> Option<ResolvedCaps<'a>> {\n" <>
  "    if caps.len() > 4 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let mut bufs: Vec<CapBuf<'a>> = Vec::with_capacity(caps.len());\n" <>
  "    let mut lens: [i32; 4] = [0i32; 4];\n" <>
  "    let mut resident_count: usize = 0;\n" <>
  "    for (idx, val) in caps.iter().enumerate() {\n" <>
  "        match purust_core::IntItemsRef::from(val) {\n" <>
  "            purust_core::IntItemsRef::Native(na) => {\n" <>
  "                if let Some(gpu) = na.lazy_i32_any().and_then(|a| a.downcast_ref::<GpuResidentI32>()) {\n" <>
  "                    if gpu.len > i32::MAX as usize {\n" <>
  "                        return None;\n" <>
  "                    }\n" <>
  "                    resident_count += 1;\n" <>
  "                    lens[idx] = gpu.len as i32;\n" <>
  "                    if gpu.len == 0 {\n" <>
  "                        bufs.push(CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4));\n" <>
  "                    } else {\n" <>
  "                        bufs.push(CapBuf::Resident(gpu.buf(), gpu.byte_offset(), gpu.byte_len()));\n" <>
  "                    }\n" <>
  "                } else if na.len() == 0 {\n" <>
  "                    lens[idx] = 0;\n" <>
  "                    bufs.push(CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4));\n" <>
  "                } else {\n" <>
  "                    return None;\n" <>
  "                }\n" <>
  "            }\n" <>
  "            purust_core::IntItemsRef::Bytes(v) => {\n" <>
  "                let n = v.len();\n" <>
  "                if n > i32::MAX as usize {\n" <>
  "                    return None;\n" <>
  "                }\n" <>
  "                lens[idx] = n as i32;\n" <>
  "                if n == 0 {\n" <>
  "                    bufs.push(CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4));\n" <>
  "                } else {\n" <>
  "                    let bytes = (n as u64).checked_mul(4)?;\n" <>
  "                    if bytes > ctx.max_storage_bytes {\n" <>
  "                        return None;\n" <>
  "                    }\n" <>
  "                    let packed: Vec<i32> = v.iter().map(|&x| x as i32).collect();\n" <>
  "                    let buf = acquire_storage_buffer(ctx, bytes);\n" <>
  "                    ctx.queue.write_buffer(&buf, 0, &slice_i32_as_le_bytes(&packed));\n" <>
  "                    bufs.push(CapBuf::Uploaded(buf, bytes));\n" <>
  "                }\n" <>
  "            }\n" <>
  "            purust_core::IntItemsRef::Ints32(v) => {\n" <>
  "                let n = v.len();\n" <>
  "                if n > i32::MAX as usize {\n" <>
  "                    return None;\n" <>
  "                }\n" <>
  "                lens[idx] = n as i32;\n" <>
  "                if n == 0 {\n" <>
  "                    bufs.push(CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4));\n" <>
  "                } else {\n" <>
  "                    let bytes = (n as u64).checked_mul(4)?;\n" <>
  "                    if bytes > ctx.max_storage_bytes {\n" <>
  "                        return None;\n" <>
  "                    }\n" <>
  "                    let buf = acquire_storage_buffer(ctx, bytes);\n" <>
  "                    ctx.queue.write_buffer(&buf, 0, &slice_i32_as_le_bytes(v));\n" <>
  "                    bufs.push(CapBuf::Uploaded(buf, bytes));\n" <>
  "                }\n" <>
  "            }\n" <>
  "            purust_core::IntItemsRef::Ints(v) => {\n" <>
  "                let n = v.len();\n" <>
  "                if n > i32::MAX as usize {\n" <>
  "                    return None;\n" <>
  "                }\n" <>
  "                lens[idx] = n as i32;\n" <>
  "                if n == 0 {\n" <>
  "                    bufs.push(CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4));\n" <>
  "                } else {\n" <>
  "                    let bytes = (n as u64).checked_mul(4)?;\n" <>
  "                    if bytes > ctx.max_storage_bytes {\n" <>
  "                        return None;\n" <>
  "                    }\n" <>
  "                    let mut packed = Vec::with_capacity(n);\n" <>
  "                    for &x in v.iter() {\n" <>
  "                        if (x as i32) as i64 != x {\n" <>
  "                            return None;\n" <>
  "                        }\n" <>
  "                        packed.push(x as i32);\n" <>
  "                    }\n" <>
  "                    let buf = acquire_storage_buffer(ctx, bytes);\n" <>
  "                    ctx.queue.write_buffer(&buf, 0, &slice_i32_as_le_bytes(&packed));\n" <>
  "                    bufs.push(CapBuf::Uploaded(buf, bytes));\n" <>
  "                }\n" <>
  "            }\n" <>
  "            purust_core::IntItemsRef::Boxed(v) => {\n" <>
  "                let n = v.len();\n" <>
  "                if n > i32::MAX as usize {\n" <>
  "                    return None;\n" <>
  "                }\n" <>
  "                lens[idx] = n as i32;\n" <>
  "                if n == 0 {\n" <>
  "                    bufs.push(CapBuf::Uploaded(dummy_i32_storage_buf(ctx), 4));\n" <>
  "                } else {\n" <>
  "                    let bytes = (n as u64).checked_mul(4)?;\n" <>
  "                    if bytes > ctx.max_storage_bytes {\n" <>
  "                        return None;\n" <>
  "                    }\n" <>
  "                    let mut packed = Vec::with_capacity(n);\n" <>
  "                    for item in v.iter() {\n" <>
  "                        match item.resolve() {\n" <>
  "                            &purust_core::Value::Int(x) if (x as i32) as i64 == x => packed.push(x as i32),\n" <>
  "                            _ => return None,\n" <>
  "                        }\n" <>
  "                    }\n" <>
  "                    let buf = acquire_storage_buffer(ctx, bytes);\n" <>
  "                    ctx.queue.write_buffer(&buf, 0, &slice_i32_as_le_bytes(&packed));\n" <>
  "                    bufs.push(CapBuf::Uploaded(buf, bytes));\n" <>
  "                }\n" <>
  "            }\n" <>
  "            purust_core::IntItemsRef::Numbers(_) | purust_core::IntItemsRef::Float32s(_) => return None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    Some(ResolvedCaps { bufs, lens, resident_count })\n" <>
  "}\n\n" <>
  "fn release_resolved_caps(ctx: &GpuContext, resolved: ResolvedCaps<'_>) {\n" <>
  "    for cb in resolved.bufs {\n" <>
  "        if let CapBuf::Uploaded(buf, _) = cb {\n" <>
  "            release_storage_buffer(ctx, buf);\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "fn make_cap_lens_uniform(ctx: &GpuContext, lens: [i32; 4]) -> wgpu::Buffer {\n" <>
  "    let mut bytes = [0u8; 16];\n" <>
  "    for i in 0..4 {\n" <>
  "        bytes[i * 4..(i + 1) * 4].copy_from_slice(&lens[i].to_le_bytes());\n" <>
  "    }\n" <>
  "    create_uniform_buf(ctx, &bytes)\n" <>
  "}\n\n" <>
  "fn make_range_uniform(ctx: &GpuContext, lo: i32, step: i32, len: i32) -> wgpu::Buffer {\n" <>
  "    let mut bytes = [0u8; 16];\n" <>
  "    bytes[0..4].copy_from_slice(&lo.to_le_bytes());\n" <>
  "    bytes[4..8].copy_from_slice(&step.to_le_bytes());\n" <>
  "    bytes[8..12].copy_from_slice(&len.to_le_bytes());\n" <>
  "    create_uniform_buf(ctx, &bytes)\n" <>
  "}\n\n" <>
  "fn dispatch_with_caps(\n" <>
  "    ctx: &GpuContext,\n" <>
  "    pipeline: &wgpu::ComputePipeline,\n" <>
  "    range_buf: Option<&wgpu::Buffer>,\n" <>
  "    params_buf: Option<&wgpu::Buffer>,\n" <>
  "    cap_lens_buf: Option<&wgpu::Buffer>,\n" <>
  "    in_buf: Option<(&wgpu::Buffer, u64, u64)>,\n" <>
  "    cap_bufs: &[CapBuf<'_>],\n" <>
  "    out_buf: (&wgpu::Buffer, u64),\n" <>
  "    readback: Option<(&wgpu::Buffer, u64)>,\n" <>
  "    workgroups: u32,\n" <>
  ") {\n" <>
  "    let mut entries: Vec<wgpu::BindGroupEntry<'_>> = Vec::with_capacity(8);\n" <>
  "    let mut b: u32 = 0;\n" <>
  "    if let Some(rb) = range_buf {\n" <>
  "        entries.push(wgpu::BindGroupEntry { binding: b, resource: rb.as_entire_binding() });\n" <>
  "        b += 1;\n" <>
  "    }\n" <>
  "    if let Some(pb) = params_buf {\n" <>
  "        entries.push(wgpu::BindGroupEntry { binding: b, resource: pb.as_entire_binding() });\n" <>
  "        b += 1;\n" <>
  "    }\n" <>
  "    if let Some(lb) = cap_lens_buf {\n" <>
  "        entries.push(wgpu::BindGroupEntry { binding: b, resource: lb.as_entire_binding() });\n" <>
  "        b += 1;\n" <>
  "    }\n" <>
  "    if let Some((ib, ioff, isz)) = in_buf {\n" <>
  "        entries.push(wgpu::BindGroupEntry { binding: b, resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: ib, offset: ioff, size: std::num::NonZeroU64::new(isz) }) });\n" <>
  "        b += 1;\n" <>
  "    }\n" <>
  "    for cb in cap_bufs {\n" <>
  "        entries.push(wgpu::BindGroupEntry { binding: b, resource: cb.binding() });\n" <>
  "        b += 1;\n" <>
  "    }\n" <>
  "    entries.push(wgpu::BindGroupEntry { binding: b, resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: out_buf.0, offset: 0, size: std::num::NonZeroU64::new(out_buf.1) }) });\n" <>
  "    let bind_group = ctx.device.create_bind_group(&wgpu::BindGroupDescriptor {\n" <>
  "        label: Some(\"bg_caps\"),\n" <>
  "        layout: &pipeline.get_bind_group_layout(0),\n" <>
  "        entries: &entries,\n" <>
  "    });\n" <>
  "    if let Some((rb_buf, rb_bytes)) = readback {\n" <>
  "        flush_pending_gpu(ctx);\n" <>
  "        let mut encoder = ctx.device.create_command_encoder(&wgpu::CommandEncoderDescriptor {\n" <>
  "            label: Some(\"purust-gpu-caps-enc\"),\n" <>
  "        });\n" <>
  "        {\n" <>
  "            let mut pass = encoder.begin_compute_pass(&wgpu::ComputePassDescriptor::default());\n" <>
  "            pass.set_pipeline(pipeline);\n" <>
  "            pass.set_bind_group(0, &bind_group, &[]);\n" <>
  "            pass.dispatch_workgroups(workgroups, 1, 1);\n" <>
  "        }\n" <>
  "        encoder.copy_buffer_to_buffer(out_buf.0, 0, rb_buf, 0, rb_bytes);\n" <>
  "        ctx.queue.submit(Some(encoder.finish()));\n" <>
  "    } else {\n" <>
  "        enqueue_compute_pass(ctx, pipeline, &bind_group, workgroups);\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "fn compute_range_len_step(lo: i64, hi: i64, bidir: bool) -> Option<(u64, i32)> {\n" <>
  "    if lo < i32::MIN as i64 || lo > i32::MAX as i64 || hi < i32::MIN as i64 || hi > i32::MAX as i64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    if lo <= hi {\n" <>
  "        Some(((hi as i128 - lo as i128 + 1) as u64, 1))\n" <>
  "    } else if bidir {\n" <>
  "        Some(((lo as i128 - hi as i128 + 1) as u64, -1))\n" <>
  "    } else {\n" <>
  "        Some((0, 1))\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_range_i32_resident(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    lo: i64,\n" <>
  "    hi: i64,\n" <>
  "    bidir: bool,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    caps: &[&purust_core::Value],\n" <>
  ") -> Option<purust_core::UnknownType> {\n" <>
  "    if wg_size == 0 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let (len_u64, step) = compute_range_len_step(lo, hi, bidir)?;\n" <>
  "    if len_u64 == 0 {\n" <>
  "        return Some(purust_core::mk_int32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    if len_u64 > i32::MAX as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let byte_len = len_u64.checked_mul(4)?;\n" <>
  "    if byte_len > ctx.max_storage_bytes {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let wg_u64 = (len_u64 + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let resolved = resolve_i32_caps(ctx, caps)?;\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let range_buf = make_range_uniform(ctx, lo as i32, step, len_u64 as i32);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let cap_lens_buf = if !caps.is_empty() { Some(make_cap_lens_uniform(ctx, resolved.lens)) } else { None };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let res_cnt = resolved.resident_count;\n" <>
  "    dispatch_with_caps(\n" <>
  "        ctx, &pipeline, Some(&range_buf), params_buf.as_ref(), cap_lens_buf.as_ref(),\n" <>
  "        None, &resolved.bufs, (&out_buf, byte_len), None, wg_u64 as u32,\n" <>
  "    );\n" <>
  "    release_resolved_caps(ctx, resolved);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-range-resident kernel={} len={} caps={} res_caps={} wg={} us={}\", kernel_id, len_u64, caps.len(), res_cnt, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    let len = len_u64 as usize;\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(len, out_buf)), len))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_range_i32_to_words(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    lo: i64,\n" <>
  "    hi: i64,\n" <>
  "    bidir: bool,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    caps: &[&purust_core::Value],\n" <>
  "    out_words: usize,\n" <>
  ") -> Option<Vec<i32>> {\n" <>
  "    if wg_size == 0 || out_words == 0 || out_words > 16 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let (len_u64, step) = compute_range_len_step(lo, hi, bidir)?;\n" <>
  "    if len_u64 == 0 {\n" <>
  "        return Some(Vec::new());\n" <>
  "    }\n" <>
  "    if len_u64 > i32::MAX as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let total_words = (len_u64 as usize).checked_mul(out_words)?;\n" <>
  "    let out_byte_len = (total_words as u64).checked_mul(4)?;\n" <>
  "    if out_byte_len > ctx.max_storage_bytes {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let wg_u64 = (len_u64 + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let resolved = resolve_i32_caps(ctx, caps)?;\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let range_buf = make_range_uniform(ctx, lo as i32, step, len_u64 as i32);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let cap_lens_buf = if !caps.is_empty() { Some(make_cap_lens_uniform(ctx, resolved.lens)) } else { None };\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, out_byte_len);\n" <>
  "    let rb_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"readback_range_words\"),\n" <>
  "        size: out_byte_len,\n" <>
  "        usage: wgpu::BufferUsages::MAP_READ | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    dispatch_with_caps(\n" <>
  "        ctx, &pipeline, Some(&range_buf), params_buf.as_ref(), cap_lens_buf.as_ref(),\n" <>
  "        None, &resolved.bufs, (&out_buf, out_byte_len), Some((&rb_buf, out_byte_len)), wg_u64 as u32,\n" <>
  "    );\n" <>
  "    release_resolved_caps(ctx, resolved);\n" <>
  "    let out = readback_i32_vec(ctx, &rb_buf, total_words)?;\n" <>
  "    release_storage_buffer(ctx, out_buf);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-range-rec kernel={} len={} words={} caps={} wg={} us={}\", kernel_id, len_u64, out_words, caps.len(), wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(out)\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_range_i32_to_bool(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    lo: i64,\n" <>
  "    hi: i64,\n" <>
  "    bidir: bool,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    caps: &[&purust_core::Value],\n" <>
  ") -> Option<Vec<bool>> {\n" <>
  "    let words = try_map_range_i32_to_words(kernel_id, wgsl, wg_size, lo, hi, bidir, params, caps, 1)?;\n" <>
  "    Some(words.into_iter().map(|w| w != 0).collect())\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_i32_resident_with_caps(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    input: &[i32],\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    caps: &[&purust_core::Value],\n" <>
  ") -> Option<purust_core::UnknownType> {\n" <>
  "    let len = input.len();\n" <>
  "    if len == 0 {\n" <>
  "        return Some(purust_core::mk_int32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    if wg_size == 0 {\n" <>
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
  "    let resolved = resolve_i32_caps(ctx, caps)?;\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let in_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    ctx.queue.write_buffer(&in_buf, 0, &slice_i32_as_le_bytes(input));\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let cap_lens_buf = if !caps.is_empty() { Some(make_cap_lens_uniform(ctx, resolved.lens)) } else { None };\n" <>
  "    let res_cnt = resolved.resident_count;\n" <>
  "    dispatch_with_caps(\n" <>
  "        ctx, &pipeline, None, params_buf.as_ref(), cap_lens_buf.as_ref(),\n" <>
  "        Some((&in_buf, 0, byte_len)), &resolved.bufs, (&out_buf, byte_len), None, wg_u64 as u32,\n" <>
  "    );\n" <>
  "    release_storage_buffer(ctx, in_buf);\n" <>
  "    release_resolved_caps(ctx, resolved);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-resident-caps kernel={} len={} caps={} res_caps={} wg={} us={}\", kernel_id, len, caps.len(), res_cnt, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(len, out_buf)), len))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_i32_from_native_with_caps(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    owner: &purust_core::NativeArrayOwner,\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    caps: &[&purust_core::Value],\n" <>
  ") -> Option<purust_core::UnknownType> {\n" <>
  "    let in_gpu = owner.lazy_i32_any()?.downcast_ref::<GpuResidentI32>()?;\n" <>
  "    let len = in_gpu.len;\n" <>
  "    if len == 0 {\n" <>
  "        return Some(purust_core::mk_int32_array(Vec::new()));\n" <>
  "    }\n" <>
  "    if wg_size == 0 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let ctx = gpu_context()?;\n" <>
  "    let byte_len = (len as u64).checked_mul(4)?;\n" <>
  "    let wg_u64 = ((len as u64) + (wg_size as u64) - 1) / (wg_size as u64);\n" <>
  "    if wg_u64 == 0 || wg_u64 > ctx.max_workgroups_x as u64 {\n" <>
  "        return None;\n" <>
  "    }\n" <>
  "    let t0 = if route_trace_enabled() { Some(Instant::now()) } else { None };\n" <>
  "    let resolved = resolve_i32_caps(ctx, caps)?;\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, byte_len);\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let cap_lens_buf = if !caps.is_empty() { Some(make_cap_lens_uniform(ctx, resolved.lens)) } else { None };\n" <>
  "    let res_cnt = resolved.resident_count;\n" <>
  "    dispatch_with_caps(\n" <>
  "        ctx, &pipeline, None, params_buf.as_ref(), cap_lens_buf.as_ref(),\n" <>
  "        Some((in_gpu.buf(), in_gpu.byte_offset(), byte_len)), &resolved.bufs, (&out_buf, byte_len), None, wg_u64 as u32,\n" <>
  "    );\n" <>
  "    release_resolved_caps(ctx, resolved);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-resident-chain-caps kernel={} len={} caps={} res_caps={} wg={} us={}\", kernel_id, len, caps.len(), res_cnt, wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(purust_core::mk_lazy_int32_array(Box::new(GpuResidentI32::new(len, out_buf)), len))\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_i32_to_words_with_caps(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    input: &[i32],\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    caps: &[&purust_core::Value],\n" <>
  "    out_words: usize,\n" <>
  ") -> Option<Vec<i32>> {\n" <>
  "    let len = input.len();\n" <>
  "    if len == 0 {\n" <>
  "        return Some(Vec::new());\n" <>
  "    }\n" <>
  "    if wg_size == 0 || out_words == 0 || out_words > 16 {\n" <>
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
  "    let resolved = resolve_i32_caps(ctx, caps)?;\n" <>
  "    let pipeline = get_or_build_pipeline(ctx, kernel_id, wgsl)?;\n" <>
  "    let in_buf = acquire_storage_buffer(ctx, in_byte_len);\n" <>
  "    ctx.queue.write_buffer(&in_buf, 0, &slice_i32_as_le_bytes(input));\n" <>
  "    let out_buf = acquire_storage_buffer(ctx, out_byte_len);\n" <>
  "    let rb_buf = ctx.device.create_buffer(&wgpu::BufferDescriptor {\n" <>
  "        label: Some(\"readback_map_words_caps\"),\n" <>
  "        size: out_byte_len,\n" <>
  "        usage: wgpu::BufferUsages::MAP_READ | wgpu::BufferUsages::COPY_DST,\n" <>
  "        mapped_at_creation: false,\n" <>
  "    });\n" <>
  "    let params_buf = params.map(|p| create_uniform_buf(ctx, p));\n" <>
  "    let cap_lens_buf = if !caps.is_empty() { Some(make_cap_lens_uniform(ctx, resolved.lens)) } else { None };\n" <>
  "    dispatch_with_caps(\n" <>
  "        ctx, &pipeline, None, params_buf.as_ref(), cap_lens_buf.as_ref(),\n" <>
  "        Some((&in_buf, 0, in_byte_len)), &resolved.bufs, (&out_buf, out_byte_len), Some((&rb_buf, out_byte_len)), wg_u64 as u32,\n" <>
  "    );\n" <>
  "    release_storage_buffer(ctx, in_buf);\n" <>
  "    release_resolved_caps(ctx, resolved);\n" <>
  "    let out = readback_i32_vec(ctx, &rb_buf, total_words)?;\n" <>
  "    release_storage_buffer(ctx, out_buf);\n" <>
  "    if let Some(start) = t0 {\n" <>
  "        eprintln!(\"[purust-route] tier=gpu-wgsl op=map-rec-caps kernel={} len={} words={} caps={} wg={} us={}\", kernel_id, len, out_words, caps.len(), wg_u64, start.elapsed().as_micros());\n" <>
  "    }\n" <>
  "    Some(out)\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn try_map_i32_to_bool_with_caps(\n" <>
  "    kernel_id: &'static str,\n" <>
  "    wgsl: &'static str,\n" <>
  "    wg_size: u32,\n" <>
  "    input: &[i32],\n" <>
  "    params: Option<&[u8]>,\n" <>
  "    caps: &[&purust_core::Value],\n" <>
  ") -> Option<Vec<bool>> {\n" <>
  "    let words = try_map_i32_to_words_with_caps(kernel_id, wgsl, wg_size, input, params, caps, 1)?;\n" <>
  "    Some(words.into_iter().map(|w| w != 0).collect())\n" <>
  "}\n"
