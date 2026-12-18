#!/usr/bin/env node
// Generate dark and light SVG bar charts for purust README.md.
// All numbers come from the official altbak.pub benchmark baselines (full-suite runtime and b8x 2,711-module compilation).
import { createHash } from "node:crypto";
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));
const README_PATH = join(ROOT, "README.md");
const OUT_DIR = join(ROOT, "docs/assets");
const checkOnly = process.argv.includes("--check");
if (!checkOnly) mkdirSync(OUT_DIR, { recursive: true });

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
    ariaLabel: "Runtime comparison: purust vs gopurs, C, Rust FFI, F#→Fable, and JavaScript (lower is better)",
    unit: "ms",
    maxVal: 400,
    ticks: [0, 80, 160, 240, 320, 400],
    rows: [
      { label: "purust", value: 15.35, bold: true },
      { label: "gopurs", value: 23.24, bold: false },
      { label: "C -O3", value: 25.03, bold: false },
      { label: "Rust FFI (imp.)", value: 51.62, bold: false },
      { label: "Rust FFI (FP)", value: 102.95, bold: false },
      { label: "F#→Fable", value: 181.89, bold: false },
      { label: "purs JS", value: 340.71, bold: false },
    ],
  },
  {
    id: "bench-runtime-ratio-c",
    ariaLabel: "Runtime comparison ratio vs C (-O3): purust vs gopurs, C, Rust FFI, F#→Fable, and JavaScript (lower is better)",
    unit: "x",
    title: "Ratio /C",
    refValue: 1,
    refLabel: "1× C",
    maxVal: 16,
    ticks: [0, 2, 4, 6, 8, 10, 12, 14, 16],
    rows: [
      { label: "purust", value: 0.61, display: "0.61x", bold: true },
      { label: "gopurs", value: 0.93, display: "0.93x", bold: false },
      { label: "C -O3", value: 1.0, display: "1.00x", bold: false },
      { label: "Rust FFI (imp.)", value: 2.06, display: "2.06x", bold: false },
      { label: "Rust FFI (FP)", value: 4.11, display: "4.11x", bold: false },
      { label: "F#→Fable", value: 7.27, display: "7.27x", bold: false },
      { label: "purs JS", value: 13.61, display: "13.61x", bold: false },
    ],
  },
  {
    id: "bench-runtime-ratio-js",
    ariaLabel: "Runtime comparison ratio vs purs JS: purust vs gopurs, C, Rust FFI, F#→Fable, and JavaScript (lower is better)",
    unit: "x",
    title: "Ratio /JS",
    refValue: 1,
    refLabel: "1× JS",
    maxVal: 1.2,
    ticks: [0, 0.2, 0.4, 0.6, 0.8, 1, 1.2],
    rows: [
      { label: "purust", value: 0.045, display: "0.045x", bold: true },
      { label: "gopurs", value: 0.068, display: "0.068x", bold: false },
      { label: "C -O3", value: 0.073, display: "0.073x", bold: false },
      { label: "Rust FFI (imp.)", value: 0.15, display: "0.15x", bold: false },
      { label: "Rust FFI (FP)", value: 0.30, display: "0.30x", bold: false },
      { label: "F#→Fable", value: 0.53, display: "0.53x", bold: false },
      { label: "purs JS", value: 1.0, display: "1.00x", bold: false },
    ],
  },
  {
    id: "bench-b8x",
    ariaLabel: "End-to-end b8x compilation: PS to IR (mu), JS (iris, purs), and Rust (purust) (lower is better)",
    unit: "s",
    maxVal: 200,
    ticks: [0, 50, 100, 150, 200],
    caption: "2,711 mod. · cold + 3 inc",
    plotLeft: 200,
    rows: [
      { label: "PS → IR, mu", value: 2.68, bold: false },
      { label: "PS → JS, iris", value: 9.79, bold: false },
      { label: "PS → Rust, purust --dev", value: 27.11, bold: true },
      { label: "PS → JS, purs", value: 48.21, bold: false },
      { label: "PS → Rust, purust", value: 158.66, bold: true },
    ],
  },
  {
    id: "bench-b8x-ratio-js",
    ariaLabel: "End-to-end b8x compilation ratio vs purs JS: PS to IR (mu), JS (iris, purs), and Rust (purust) (lower is better)",
    unit: "x",
    title: "Ratio /JS",
    refValue: 1,
    refLabel: "1× JS",
    maxVal: 4,
    ticks: [0, 1, 2, 3, 4],
    caption: "2,711 mod. · cold + 3 inc",
    plotLeft: 200,
    rows: [
      { label: "PS → IR, mu", value: 0.06, display: "0.06x", bold: false },
      { label: "PS → JS, iris", value: 0.20, display: "0.20x", bold: false },
      { label: "PS → Rust, purust --dev", value: 0.56, display: "0.56x", bold: true },
      { label: "PS → JS, purs", value: 1.0, display: "1.00x", bold: false },
      { label: "PS → Rust, purust", value: 3.29, display: "3.29x", bold: true },
    ],
  },
  {
    id: "bench-b8x-inc-literal",
    ariaLabel:
      "Incremental b8x compilation (entry literal edit in Test.Main across 2,711 modules): PS to IR (mu), JS (iris, purs), and Rust (purust) (lower is better)",
    unit: "s",
    title: "Inc: entry literal",
    caption: "Test.Main (2,711 mod.)",
    maxVal: 3,
    ticks: [0, 0.5, 1, 1.5, 2, 2.5, 3],
    plotLeft: 200,
    rows: [
      { label: "PS → IR, mu", value: 0.12, bold: false },
      { label: "PS → JS, purs", value: 1.13, bold: false },
      { label: "PS → Rust, purust --dev", value: 1.22, bold: true },
      { label: "PS → Rust, purust", value: 1.77, bold: true },
      { label: "PS → JS, iris", value: 2.39, bold: false },
    ],
  },
  {
    id: "bench-b8x-inc-structural",
    ariaLabel:
      "Incremental b8x compilation (entry structural export edit in Test.Main across 2,711 modules): PS to IR (mu), JS (iris, purs), and Rust (purust) (lower is better)",
    unit: "s",
    title: "Inc: entry structural",
    caption: "Test.Main (2,711 mod.)",
    maxVal: 3,
    ticks: [0, 0.5, 1, 1.5, 2, 2.5, 3],
    plotLeft: 200,
    rows: [
      { label: "PS → IR, mu", value: 0.12, bold: false },
      { label: "PS → JS, purs", value: 1.14, bold: false },
      { label: "PS → Rust, purust --dev", value: 1.23, bold: true },
      { label: "PS → Rust, purust", value: 1.76, bold: true },
      { label: "PS → JS, iris", value: 2.33, bold: false },
    ],
  },
  {
    id: "bench-b8x-inc-shared",
    ariaLabel:
      "Incremental b8x compilation (shared utility edit in Util.Json.String across 2,711 modules): PS to IR (mu), JS (iris, purs), and Rust (purust) (lower is better)",
    unit: "s",
    title: "Inc: shared utility",
    caption: "Util.Json.String (2,711 mod.)",
    maxVal: 60,
    ticks: [0, 10, 20, 30, 40, 50, 60],
    plotLeft: 200,
    rows: [
      { label: "PS → IR, mu", value: 0.11, bold: false },
      { label: "PS → JS, iris", value: 2.35, bold: false },
      { label: "PS → Rust, purust --dev", value: 3.54, bold: true },
      { label: "PS → JS, purs", value: 20.02, bold: false },
      { label: "PS → Rust, purust", value: 45.96, bold: true },
    ],
  },
];

const esc = (s) => s.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;");

function assignColor(v, minVal, maxVal, isLog = false) {
  if (maxVal <= minVal || maxVal <= 0) return "green";
  const span = (maxVal - minVal) / maxVal;
  const t =
    isLog && minVal > 0 && v > 0
      ? ((Math.log10(v) - Math.log10(minVal)) / (Math.log10(maxVal) - Math.log10(minVal))) * span
      : (v - minVal) / maxVal;
  if (t < 0.2) return "green";
  if (t < 0.4) return "lime";
  if (t < 0.6) return "yellow";
  if (t < 0.8) return "orange";
  return "red";
}

function renderSvg(chart, mode) {
  const th = THEMES[mode];
  const isRatio = chart.unit === "x";
  const minVal = Math.min(...chart.rows.map((r) => r.value));
  const maxVal = Math.max(...chart.rows.map((r) => r.value));
  const coloredRows = chart.rows.map((r) => ({
    ...r,
    color: assignColor(r.value, minVal, maxVal, Boolean(chart.isLog)),
  }));
  const width = 860;
  const padTop = chart.title ? 36 : 24;
  const padBottom = 38;
  const rowPitch = 40;
  const barHeight = 24;
  const plotLeft = chart.plotLeft ?? 176;
  const plotWidth = width - plotLeft - 28;
  const rowsHeight = coloredRows.length * rowPitch;
  const height = padTop + rowsHeight + padBottom;
  const axisY = padTop + rowsHeight + 4;

  const font = `-apple-system, BlinkMacSystemFont, 'Segoe UI', Helvetica, Arial, sans-serif`;
  const mono = `ui-monospace, SFMono-Regular, SF Mono, Menlo, Consolas, monospace`;

  const defs = [];
  const usedColors = [...new Set(coloredRows.map((r) => r.color))];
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
  coloredRows.forEach((row, i) => {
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

const EXTERNAL_URL = /^(?:[a-z][a-z0-9+.-]*:|\/\/)/i;

function stampSvgReferences(markdown, readmePath, renderedSvgs) {
  const baseDir = dirname(readmePath);
  const hashCache = new Map();

  const sha8For = (absPath) => {
    if (hashCache.has(absPath)) return hashCache.get(absPath);
    let data = renderedSvgs.get(absPath);
    if (data === undefined) {
      if (!existsSync(absPath)) return null;
      data = readFileSync(absPath);
    }
    const sha8 = createHash("sha256").update(data).digest("hex").slice(0, 8);
    hashCache.set(absPath, sha8);
    return sha8;
  };

  const stampUrl = (rawUrl) => {
    if (!rawUrl || EXTERNAL_URL.test(rawUrl)) return rawUrl;
    const hashIdx = rawUrl.indexOf("#");
    const beforeHash = hashIdx >= 0 ? rawUrl.slice(0, hashIdx) : rawUrl;
    const hashPart = hashIdx >= 0 ? rawUrl.slice(hashIdx) : "";
    const queryIdx = beforeHash.indexOf("?");
    const cleanPath = queryIdx >= 0 ? beforeHash.slice(0, queryIdx) : beforeHash;
    const queryPart = queryIdx >= 0 ? beforeHash.slice(queryIdx + 1) : "";
    if (!/\.svg$/i.test(cleanPath)) return rawUrl;
    let decodedPath;
    try {
      decodedPath = decodeURIComponent(cleanPath);
    } catch {
      return rawUrl;
    }
    const absPath = decodedPath.startsWith("/") ? join(ROOT, decodedPath.slice(1)) : resolve(baseDir, decodedPath);
    const sha8 = sha8For(absPath);
    if (!sha8) return rawUrl;
    const params = queryPart ? queryPart.split("&").filter((p) => p && !p.startsWith("v=")) : [];
    params.push(`v=${sha8}`);
    return `${cleanPath}?${params.join("&")}${hashPart}`;
  };

  const stampHtmlAttr = (tag, attrRe, isSrcset) =>
    tag.replace(attrRe, (full, prefix, quote, value) => {
      if (isSrcset) {
        const updated = value
          .split(",")
          .map((entry) =>
            entry.replace(/^(\s*)(\S+)([\s\S]*)$/, (_, lead, url, rest) => `${lead}${stampUrl(url)}${rest}`),
          )
          .join(",");
        return `${prefix}${quote}${updated}${quote}`;
      }
      return `${prefix}${quote}${stampUrl(value)}${quote}`;
    });

  const stampProse = (text) =>
    text
      .replace(/<source\b[^>]*>/gi, (tag) => stampHtmlAttr(tag, /(\bsrcset\s*=\s*)(["'])([^"']+)\2/gi, true))
      .replace(/<img\b[^>]*>/gi, (tag) => stampHtmlAttr(tag, /(\bsrc\s*=\s*)(["'])([^"']+)\2/gi, false))
      .replace(
        /(!\[[^\]]*\]\(\s*)(<)?([^)\s>]+)(>?)((?:\s+(?:"[^"]*"|'[^']*'))?\s*\))/g,
        (full, pre, open, url, close, post) => {
          const next = stampUrl(url);
          return next === url ? full : `${pre}${open || ""}${next}${close || ""}${post}`;
        },
      );

  const codePattern = /(^[ \t]*(`{3,}|~{3,})[^\n]*\n[\s\S]*?^[ \t]*\2[ \t]*(?:\n|$)|(`+)[^\n`]*?\3)/gm;
  let result = "";
  let lastIndex = 0;
  for (const match of markdown.matchAll(codePattern)) {
    result += stampProse(markdown.slice(lastIndex, match.index)) + match[0];
    lastIndex = match.index + match[0].length;
  }
  result += stampProse(markdown.slice(lastIndex));
  return result;
}

const renderedSvgs = new Map();
const staleSvgs = [];
for (const chart of CHARTS) {
  for (const mode of ["dark", "light"]) {
    const fileName = `${chart.id}-${mode}.svg`;
    const outPath = join(OUT_DIR, fileName);
    const rendered = renderSvg(chart, mode);
    renderedSvgs.set(resolve(outPath), rendered);
    if (checkOnly) {
      const current = existsSync(outPath) ? readFileSync(outPath, "utf8") : "";
      if (current !== rendered) staleSvgs.push(fileName);
    } else {
      const current = existsSync(outPath) ? readFileSync(outPath, "utf8") : null;
      if (current !== rendered) writeFileSync(outPath, rendered);
    }
  }
}

const currentReadme = readFileSync(README_PATH, "utf8");
const stampedReadme = stampSvgReferences(currentReadme, README_PATH, renderedSvgs);
if (checkOnly) {
  const readmeDrifted = stampedReadme !== currentReadme;
  if (staleSvgs.length > 0 || readmeDrifted) {
    if (staleSvgs.length > 0) {
      console.error(`README chart SVG drift detected (${staleSvgs.join(", ")}); run node tools/gen-readme-charts.mjs`);
    }
    if (readmeDrifted) {
      console.error("README.md SVG cache-busting query params (?v=<sha8>) are out of sync; run node tools/gen-readme-charts.mjs");
    }
    process.exit(1);
  }
  console.log(`README charts: ${CHARTS.length * 2} SVGs and README.md cache-busting refs up to date.`);
} else {
  if (stampedReadme !== currentReadme) writeFileSync(README_PATH, stampedReadme);
  console.log(`Generated ${CHARTS.length * 2} SVGs in ${OUT_DIR} and synced README.md cache-busting refs`);
}
