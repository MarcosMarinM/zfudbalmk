#!/usr/bin/env node
// scripts/verify_png_parity.mjs
// Renders all 108 PNGs from golden/png_manifest.json against a Python-generated docs/ directory
// using preview/render_snapshot.mjs and asserts 100% bit-for-bit SHA-256 parity.

import { execFileSync } from 'node:child_process';
import crypto from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const PROJECT = path.resolve(__dirname, '..');
const RENDERER = path.join(PROJECT, 'preview', 'render_snapshot.mjs');
const MANIFEST_PATH = path.join(PROJECT, 'golden', 'png_manifest.json');

const targetDocs = path.resolve(process.argv[2] || path.join(PROJECT, 'docs'));
if (!fs.existsSync(targetDocs)) {
  console.error(`Target docs directory not found: ${targetDocs}`);
  process.exit(1);
}
if (!fs.existsSync(MANIFEST_PATH)) {
  console.error(`Golden PNG manifest not found: ${MANIFEST_PATH}`);
  process.exit(1);
}

function sha256File(p) {
  return crypto.createHash('sha256').update(fs.readFileSync(p)).digest('hex');
}

const manifest = JSON.parse(fs.readFileSync(MANIFEST_PATH, 'utf8'));
let total = 0;
let matched = 0;
const mismatches = [];

for (const task of manifest.tasks) {
  // Rewrite golden/docs/... arguments to point at targetDocs/...
  const args = task.args.map((a) => {
    if (a.startsWith('golden/docs/')) {
      return path.join(targetDocs, a.slice('golden/docs/'.length));
    }
    return a;
  });

  const stdout = execFileSync(process.execPath, [RENDERER, ...args], {
    cwd: PROJECT,
    encoding: 'utf8',
  });
  const producedByName = new Map();
  for (const line of stdout.split('\n')) {
    const m = line.match(/✓\s+(.+\.png)\s*$/);
    if (m) {
      const full = path.resolve(PROJECT, m[1].trim());
      producedByName.set(path.basename(full), full);
    }
  }

  for (const expected of task.files) {
    total += 1;
    const bn = path.basename(expected.file);
    const actualPath = producedByName.get(bn);
    if (!actualPath || !fs.existsSync(actualPath)) {
      mismatches.push({ file: expected.file, reason: 'missing_output' });
      continue;
    }
    const actualSha = sha256File(actualPath);
    if (actualSha === expected.sha256) {
      matched += 1;
    } else {
      mismatches.push({
        file: expected.file,
        expected_sha256: expected.sha256,
        actual_sha256: actualSha,
      });
    }
  }
}

console.log(`[png-parity] target=${targetDocs} matched=${matched}/${total} mismatches=${mismatches.length}`);
if (mismatches.length > 0) {
  console.error(JSON.stringify(mismatches.slice(0, 10), null, 2));
  process.exit(1);
}
