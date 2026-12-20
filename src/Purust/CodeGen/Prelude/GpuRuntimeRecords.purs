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
  "    if k == 0 || k > 16 || k != ops.len() || wg_size == 0 || lo < i32::MIN as i64 || lo > i32::MAX as i64 || hi < i32::MIN as i64 || hi > i32::MAX as i64 {\n" <>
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
  "}\n"

