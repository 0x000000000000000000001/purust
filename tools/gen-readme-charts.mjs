#!/usr/bin/env node
// Generate dark and light SVG bar charts for purust README.md.
// All numbers come from the official altbak.pub benchmark baselines (14 matched core tests, 58 compile projects).
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));
const OUT_DIR = join(ROOT, "docs/assets");
mkdirSync(OUT_DIR, { recursive: true });

const PALETTE = {
  green: { dark: ["#34d399", "#16a34a"], light: ["#22c55e", "#15803d"] },
  lime: { dark: ["#a3e635", "#65a30d"], light: ["#84cc16", "#4d7c0f"] },
  yellow: { dark: ["#facc15", "#ca8a04"], light: ["#eab308", "#a16207"] },
  orange: { dark: ["#fb923c", "#ea580c"], light: ["#f97316", "#c2410c"] },
  red: { dark: ["#f87171", "#dc2626"], light: ["#ef4444", "#b91c1c"] },
};

const THEMES = {
  dark: {
    bg: "#0d1117",
    border: "#30363d",
    track: "#161b22",
    grid: "#21262d",
    axisText: "#8b949e",
    label: "#c9d1d9",
    labelBold: "#f0f6fc",
    value: "#f0f6fc",
    valueMuted: "#b1bac4",
    refLine: "#ffffff",
    refLineOpacity: "0.95",
    refHalo: "#0d1117",
    refText: "#ffffff",
  },
  light: {
    bg: "#ffffff",
    border: "#d0d7de",
    track: "#f3f4f6",
    grid: "#e5e9ef",
    axisText: "#656d76",
    label: "#424a53",
    labelBold: "#1f2328",
    value: "#1f2328",
    valueMuted: "#424a53",
    refLine: "#1f2328",
    refLineOpacity: "0.9",
    refHalo: "#ffffff",
    refText: "#1f2328",
  },
};

const CHARTS = [
  {
    id: "bench-runtime",
    caption: "14/106 tests (WIP)",
    ariaLabel: "Runtime comparison (14 core tests): purust vs C, Rust FFI, and JavaScript (lower is better)",
    unit: "ms",
    maxVal: 140,
    ticks: [0, 20, 40, 60, 80, 100, 120, 140],
    rows: [
      { label: "C -O3", value: 3.67, color: "green", bold: false },
      { label: "purust (WIP)", value: 8.54, color: "green", bold: true },
      { label: "Rust FFI (imp.)", value: 28.31, color: "lime", bold: false },
      { label: "JS FFI", value: 30.54, color: "lime", bold: false },
      { label: "Rust FFI (FP)", value: 53.73, color: "yellow", bold: false },
      { label: "backend-es", value: 66.89, color: "orange", bold: false },
      { label: "purs JS", value: 111.88, color: "red", bold: false },
    ],
  },
  {
    id: "bench-runtime-ratio-c",
    caption: "14/106 tests (WIP)",
    ariaLabel: "Runtime comparison ratio vs C (-O3): purust vs C, Rust FFI, and JavaScript (lower is better)",
    unit: "x",
    title: "Ratio /C",
    refValue: 1,
    refLabel: "1× C",
    maxVal: 35,
    ticks: [0, 5, 10, 15, 20, 25, 30, 35],
    rows: [
      { label: "C -O3", value: 1.0, display: "1.00x", color: "green", bold: false },
      { label: "purust (WIP)", value: 2.32, display: "2.32x", color: "green", bold: true },
      { label: "Rust FFI (imp.)", value: 7.7, display: "7.70x", color: "lime", bold: false },
      { label: "JS FFI", value: 8.31, display: "8.31x", color: "lime", bold: false },
      { label: "Rust FFI (FP)", value: 14.62, display: "14.62x", color: "yellow", bold: false },
      { label: "backend-es", value: 18.2, display: "18.20x", color: "orange", bold: false },
      { label: "purs JS", value: 30.45, display: "30.45x", color: "red", bold: false },
    ],
  },
  {
    id: "bench-runtime-ratio-js",
    caption: "14/106 tests (WIP)",
    ariaLabel: "Runtime comparison ratio vs purs JS: purust vs C, Rust FFI, and JavaScript (lower is better)",
    unit: "x",
    title: "Ratio /JS",
    refValue: 1,
    refLabel: "1× JS",
    maxVal: 1.2,
    ticks: [0, 0.2, 0.4, 0.6, 0.8, 1, 1.2],
    rows: [
      { label: "C -O3", value: 0.033, display: "0.033x", color: "green", bold: false },
      { label: "purust (WIP)", value: 0.076, display: "0.076x", color: "green", bold: true },
      { label: "Rust FFI (imp.)", value: 0.25, display: "0.25x", color: "lime", bold: false },
      { label: "JS FFI", value: 0.27, display: "0.27x", color: "lime", bold: false },
      { label: "Rust FFI (FP)", value: 0.48, display: "0.48x", color: "yellow", bold: false },
      { label: "backend-es", value: 0.6, display: "0.60x", color: "orange", bold: false },
      { label: "purs JS", value: 1.0, display: "1.00x", color: "red", bold: false },
    ],
  },
  {
    id: "bench-compile",
    caption: "58 projects (WIP)",
    ariaLabel: "Cold backend compilation across 58 projects: purust Rust host vs JS host (lower is better)",
    unit: "s",
    maxVal: 450,
    ticks: [0, 100, 200, 300, 400, 450],
    rows: [
      { label: "purust Rust (WIP)", value: 140.73, color: "green", bold: true },
      { label: "purust JS (WIP)", value: 348.34, color: "red", bold: false },
    ],
  },
  {
    id: "bench-compile-ratio-js",
    caption: "58 projects (WIP)",
    ariaLabel: "Cold backend compilation ratio vs JS host across 58 projects (lower is better)",
    unit: "x",
    title: "Ratio /JS",
    refValue: 1,
    refLabel: "1× JS",
    maxVal: 1.2,
    ticks: [0, 0.2, 0.4, 0.6, 0.8, 1, 1.2],
    rows: [
      { label: "purust Rust (WIP)", value: 0.4, display: "0.40x", color: "green", bold: true },
      { label: "purust JS (WIP)", value: 1.0, display: "1.00x", color: "red", bold: false },
    ],
  },
];

const esc = (s) => s.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;");

function renderSvg(chart, mode) {
  const th = THEMES[mode];
  const isRatio = chart.unit === "x";
  const width = 860;
  const padTop = chart.title ? 36 : 24;
  const padBottom = 38;
  const rowPitch = 40;
  const barHeight = 24;
  const plotLeft = 176;
  const plotWidth = 656;
  const rowsHeight = chart.rows.length * rowPitch;
  const height = padTop + rowsHeight + padBottom;
  const axisY = padTop + rowsHeight + 4;

  const font = `-apple-system, BlinkMacSystemFont, 'Segoe UI', Helvetica, Arial, sans-serif`;
  const mono = `ui-monospace, SFMono-Regular, SF Mono, Menlo, Consolas, monospace`;

  const defs = [];
  const usedColors = [...new Set(chart.rows.map((r) => r.color))];
  for (const c of usedColors) {
    const [c0, c1] = PALETTE[c][mode];
    defs.push(
      `    <linearGradient id="grad-${c}" x1="0%" y1="0%" x2="100%" y2="0%">`,
      `      <stop offset="0%" stop-color="${c0}"/>`,
      `      <stop offset="100%" stop-color="${c1}"/>`,
      `    </linearGradient>`,
    );
  }

  const unitSuffix = isRatio ? "x" : ` ${chart.unit}`;
  const gridLines = [];
  for (let idx = 0; idx < chart.ticks.length; idx++) {
    const tick = chart.ticks[idx];
    const isLast = idx === chart.ticks.length - 1;
    const x = plotLeft + (tick / chart.maxVal) * plotWidth;
    const anchor = isLast && tick === chart.maxVal ? "end" : "middle";
    const tickLabel = `${tick}${isLast ? unitSuffix : ""}`;
    gridLines.push(
      `  <line x1="${x.toFixed(1)}" y1="${padTop - 4}" x2="${x.toFixed(1)}" y2="${axisY}" stroke="${th.grid}" stroke-width="1"${tick > 0 ? ' stroke-dasharray="3 4"' : ""}/>`,
      `  <text x="${x.toFixed(1)}" y="${axisY + 18}" text-anchor="${anchor}" font-family="${font}" font-size="11.5" fill="${th.axisText}">${tickLabel}</text>`,
    );
  }

  if (chart.caption) {
    gridLines.push(
      `  <text x="${plotLeft - 14}" y="${axisY + 18}" text-anchor="end" font-family="${font}" font-size="11" fill="${th.axisText}">${esc(chart.caption)}</text>`,
    );
  }

  const headerAndRef = [];
  if (chart.title) {
    headerAndRef.push(
      `  <text x="${plotLeft - 14}" y="22" text-anchor="end" font-family="${font}" font-size="12" font-weight="600" fill="${th.labelBold}">${esc(chart.title)}</text>`,
    );
  }

  const refOverlay = [];
  let refX = null;
  if (chart.refValue != null && chart.refLabel) {
    const refRelX = (chart.refValue / chart.maxVal) * plotWidth;
    if (refRelX >= 12 && refRelX <= plotWidth + 0.5) {
      refX = plotLeft + refRelX;
      const refAnchor = refRelX < 24 ? "start" : refRelX > plotWidth - 36 ? "end" : "middle";
      refOverlay.push(
        `  <line x1="${refX.toFixed(1)}" y1="${padTop - 6}" x2="${refX.toFixed(1)}" y2="${axisY}" stroke="${th.refHalo}" stroke-opacity="0.45" stroke-width="3" stroke-dasharray="4 3"/>`,
        `  <line x1="${refX.toFixed(1)}" y1="${padTop - 6}" x2="${refX.toFixed(1)}" y2="${axisY}" stroke="${th.refLine}" stroke-opacity="${th.refLineOpacity}" stroke-width="1.5" stroke-dasharray="4 3"/>`,
        `  <text x="${refX.toFixed(1)}" y="22" text-anchor="${refAnchor}" font-family="${font}" font-size="11.5" font-weight="600" fill="${th.refText}">${esc(chart.refLabel)}</text>`,
      );
    }
  }

  const bars = [];
  const rowTexts = [];
  chart.rows.forEach((row, i) => {
    const isBold = Boolean(row.bold);
    const rowTop = padTop + i * rowPitch;
    const barY = rowTop + (rowPitch - barHeight) / 2;
    const textY = barY + barHeight / 2 + 4.5;
    const rawW = (row.value / chart.maxVal) * plotWidth;
    const barW = Math.max(rawW, 8);
    const valX = plotLeft + barW + 10;
    const valStr = row.display || `${row.value.toFixed(2)} ${chart.unit}`;

    const labelEl = `  <text x="${plotLeft - 14}" y="${textY.toFixed(1)}" text-anchor="end" font-family="${font}" font-size="13" font-weight="${isBold ? "600" : "400"}" fill="${isBold ? th.labelBold : th.label}">${esc(row.label)}</text>`;
    const trackEl = `  <rect x="${plotLeft}" y="${barY.toFixed(1)}" width="${plotWidth}" height="${barHeight}" rx="6" fill="${th.track}"/>`;
    const fillEl = `  <rect x="${plotLeft}" y="${barY.toFixed(1)}" width="${barW.toFixed(1)}" height="${barHeight}" rx="6" fill="url(#grad-${row.color})"/>`;
    const valEl = `  <text x="${valX.toFixed(1)}" y="${textY.toFixed(1)}" text-anchor="start" font-family="${mono}" font-size="12.5" font-weight="${isBold ? "600" : "500"}" fill="${isBold ? th.value : th.valueMuted}">${esc(valStr)}</text>`;

    if (refOverlay.length > 0) {
      bars.push(trackEl, fillEl);
      rowTexts.push(labelEl);
      const valW = valStr.length * 7.6;
      if (refX !== null && refX >= valX - 4 && refX <= valX + valW + 4) {
        const bgX = valX - 3;
        const bgW = Math.min(plotLeft + plotWidth - bgX, valW + 6);
        rowTexts.push(
          `  <rect x="${bgX.toFixed(1)}" y="${(barY + 2).toFixed(1)}" width="${bgW.toFixed(1)}" height="${barHeight - 4}" rx="3" fill="${th.track}"/>`,
        );
      }
      rowTexts.push(valEl);
    } else {
      bars.push(labelEl, trackEl, fillEl, valEl);
    }
  });

  return [
    `<svg xmlns="http://www.w3.org/2000/svg" width="${width}" height="${height}" viewBox="0 0 ${width} ${height}" role="img" aria-label="${esc(chart.ariaLabel)}">`,
    `  <defs>`,
    ...defs,
    `  </defs>`,
    `  <rect x="0.5" y="0.5" width="${width - 1}" height="${height - 1}" rx="12" fill="${th.bg}" stroke="${th.border}"/>`,
    ...gridLines,
    ...headerAndRef,
    ...bars,
    ...refOverlay,
    ...rowTexts,
    `</svg>`,
    "",
  ].join("\n");
}

for (const chart of CHARTS) {
  for (const mode of ["dark", "light"]) {
    const outPath = join(OUT_DIR, `${chart.id}-${mode}.svg`);
    writeFileSync(outPath, renderSvg(chart, mode));
  }
}
console.log(`Generated ${CHARTS.length * 2} SVGs in ${OUT_DIR}`);
