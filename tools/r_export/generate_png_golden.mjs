#!/usr/bin/env node
// tools/r_export/generate_png_golden.mjs
// Renders representative PNG snapshots from golden/docs/ using preview/render_snapshot.mjs
// (all generator modes: match, round, hub, next-hub, scorers, goalkeepers, standings)
// without leaving stale files mixed in, and writes golden/png_manifest.json with sha256 hashes.

import { execFileSync } from 'node:child_process';
import crypto from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const PROJECT = path.resolve(__dirname, '../..');
const RENDERER = path.join(PROJECT, 'preview', 'render_snapshot.mjs');
const PREVIEW_OUT = path.join(PROJECT, 'preview', 'out');
const GOLDEN_DOCS = path.join(PROJECT, 'golden', 'docs');
const GOLDEN_PNG_DIR = path.join(PROJECT, 'golden', 'png');
const MANIFEST_PATH = path.join(PROJECT, 'golden', 'png_manifest.json');

function sha256File(p) {
  return crypto.createHash('sha256').update(fs.readFileSync(p)).digest('hex');
}

function findFirstExisting(candidates) {
  for (const rel of candidates) {
    const full = path.join(GOLDEN_DOCS, rel);
    if (fs.existsSync(full)) return rel;
  }
  return null;
}

function findNextRoundIndex(hubRelPath) {
  const html = fs.readFileSync(path.join(GOLDEN_DOCS, hubRelPath), 'utf8');
  const m = html.match(/<script[^>]*id="competition-hub-data"[^>]*>([\s\S]*?)<\/script>/);
  if (!m) return null;
  const hub = JSON.parse(m[1]);
  const jornadas = hub.jornadas_data || [];
  for (let i = 0; i < jornadas.length; i++) {
    const ps = jornadas[i].partidos || [];
    if (ps.some((p) => p.es_programado && !p.es_cancelado)) return i;
  }
  return null;
}

function runRender(label, args) {
  // Snapshot existing files in preview/out with mtimes before running
  fs.mkdirSync(PREVIEW_OUT, { recursive: true });
  const before = new Map();
  for (const f of fs.readdirSync(PREVIEW_OUT)) {
    if (!f.endsWith('.png')) continue;
    const st = fs.statSync(path.join(PREVIEW_OUT, f));
    before.set(f, st.mtimeMs);
  }
  const t0 = Date.now();
  const stdout = execFileSync(process.execPath, [RENDERER, ...args], {
    cwd: PROJECT,
    encoding: 'utf8',
  });
  const dt = Date.now() - t0;
  // Parse lines "✓ preview/out/<file>.png"
  const produced = [];
  for (const line of stdout.split('\n')) {
    const m = line.match(/✓\s+(.+\.png)\s*$/);
    if (m) produced.push(path.resolve(PROJECT, m[1].trim()));
  }
  const entries = [];
  const subDir = path.join(GOLDEN_PNG_DIR, label);
  fs.mkdirSync(subDir, { recursive: true });
  for (const p of produced) {
    const bn = path.basename(p);
    const dst = path.join(subDir, bn);
    fs.copyFileSync(p, dst);
    entries.push({
      file: `${label}/${bn}`,
      bytes: fs.statSync(dst).size,
      sha256: sha256File(dst),
    });
  }
  console.log(`[png-golden] ${label}: ${entries.length} PNG(s) in ${dt}ms`);
  return { label, args, count: entries.length, elapsed_ms: dt, files: entries };
}

// Pick representative pages that exist in golden/docs
const tasks = [
  ['examples_default', []],
  ['round_examples', ['--round']],
];

// Match pages: normal league, official result with referee note (6019930), penalty cup match (12237793), cadet/youth
for (const [label, rel] of [
  ['match_prva', 'natprevari/1002364.html'],
  ['match_official_note', 'natprevari/6019930.html'],
  ['match_penalties', 'natprevari/12237793.html'],
  ['match_cadet', 'natprevari/7071562.html'],
]) {
  if (fs.existsSync(path.join(GOLDEN_DOCS, rel))) {
    tasks.push([label, ['--page', path.join('golden', 'docs', rel)]]);
  }
}

// Hubs
for (const [label, rel] of [
  ['hub_prva_25_26', 'natprevaruvanja/prva_liga_25_26.html'],
  ['hub_prva_26_27', 'natprevaruvanja/prva_liga_26_27.html'],
  ['hub_vtora_25_26', 'natprevaruvanja/vtora_liga_25_26.html'],
  ['hub_kup_25_26', 'natprevaruvanja/kup_na_rm_25_26.html'],
  ['hub_mladinska_25_26', 'natprevaruvanja/mladinska_liga_25_26.html'],
  ['hub_kadetska_25_26', 'natprevaruvanja/kadetska_liga_25_26.html'],
]) {
  if (fs.existsSync(path.join(GOLDEN_DOCS, rel))) {
    tasks.push([label, ['--hub', path.join('golden', 'docs', rel)]]);
  }
}

// Next-round hub (find a 26/27 hub with scheduled matches)
for (const rel of [
  'natprevaruvanja/prva_liga_26_27.html',
  'natprevaruvanja/vtora_liga_26_27.html',
  'natprevaruvanja/mladinska_liga_26_27.html',
]) {
  if (fs.existsSync(path.join(GOLDEN_DOCS, rel))) {
    const idx = findNextRoundIndex(rel);
    if (idx !== null) {
      const slug = path.basename(rel, '.html');
      tasks.push([`next_hub_${slug}_r${idx}`, ['--next-hub', path.join('golden', 'docs', rel), String(idx)]]);
    }
  }
}

// Scorers, goalkeepers, standings
for (const [label, flag, rel] of [
  ['scorers_prva_25_26', '--scorers-page', 'natprevaruvanja/prva_liga_25_26_strelci.html'],
  ['scorers_vtora_25_26', '--scorers-page', 'natprevaruvanja/vtora_liga_25_26_strelci.html'],
  ['scorers_prva_26_27', '--scorers-page', 'natprevaruvanja/prva_liga_26_27_strelci.html'],
  ['gk_prva_25_26', '--goalkeepers-page', 'natprevaruvanja/prva_liga_25_26_golmanki.html'],
  ['gk_vtora_25_26', '--goalkeepers-page', 'natprevaruvanja/vtora_liga_25_26_golmanki.html'],
  ['gk_prva_26_27', '--goalkeepers-page', 'natprevaruvanja/prva_liga_26_27_golmanki.html'],
  ['standings_prva_25_26', '--standings-page', 'natprevaruvanja/prva_liga_25_26_tabela.html'],
  ['standings_vtora_25_26', '--standings-page', 'natprevaruvanja/vtora_liga_25_26_tabela.html'],
  ['standings_prva_26_27', '--standings-page', 'natprevaruvanja/prva_liga_26_27_tabela.html'],
  ['standings_mladinska_25_26', '--standings-page', 'natprevaruvanja/mladinska_liga_25_26_tabela.html'],
]) {
  if (fs.existsSync(path.join(GOLDEN_DOCS, rel))) {
    tasks.push([label, [flag, path.join('golden', 'docs', rel)]]);
  }
}

if (fs.existsSync(GOLDEN_PNG_DIR)) {
  fs.rmSync(GOLDEN_PNG_DIR, { recursive: true, force: true });
}
fs.mkdirSync(GOLDEN_PNG_DIR, { recursive: true });

const results = [];
for (const [label, args] of tasks) {
  results.push(runRender(label, args));
}

const totalPngs = results.reduce((s, r) => s + r.count, 0);
const manifest = {
  generated_at: new Date().toISOString(),
  total_tasks: results.length,
  total_pngs: totalPngs,
  tasks: results,
};
fs.writeFileSync(MANIFEST_PATH, JSON.stringify(manifest, null, 2), 'utf8');
console.log(`[png-golden] DONE: ${totalPngs} PNGs hashed into ${path.relative(PROJECT, MANIFEST_PATH)}`);
