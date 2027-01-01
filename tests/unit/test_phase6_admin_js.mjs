#!/usr/bin/env node
/**
 * Phase 6 JS test suite (executed via `node` from pytest and standalone):
 * 1. Byte-for-byte round-trip of all 6 real repository .txt files in serializers.js.
 * 2. Client-side validators (official, penalty, override, manual match, sanction, withdrawal).
 * 3. Web Crypto AES-256-GCM + PBKDF2-SHA256 (600,000 iterations) encrypt/decrypt/wrong-pass.
 * 4. GitHubAdapter e2e mock Git Data API: atomic multi-file commit, file deletion (sha: null),
 *    simulated HTTP 422 concurrent commit retry with non-clobbering intent replay, and ConflictError.
 */

import assert from "node:assert/strict";
import fs from "node:fs";
import { createRequire } from "node:module";
import path from "node:path";
import { fileURLToPath } from "node:url";

const require = createRequire(import.meta.url);
const __dirname = path.dirname(fileURLToPath(import.meta.url));
const REPO_ROOT = path.resolve(__dirname, "..", "..");
const S = require(path.join(REPO_ROOT, "admin", "serializers.js"));
const V = require(path.join(REPO_ROOT, "admin", "validators.js"));
const CryptoMod = require(path.join(REPO_ROOT, "admin", "crypto.js"));
const { GitHubAdapter, ConflictError } = require(path.join(REPO_ROOT, "admin", "github_adapter.js"));
const Editor = require(path.join(REPO_ROOT, "admin", "match_editor.js"));

async function testRoundTripAllSixTxtFiles() {
  const cases = [
    ["official_results.txt", S.parseOfficialResults, S.renderOfficialResults],
    ["penalty_results.txt", S.parsePenaltyResults, S.renderPenaltyResults],
    ["referee_notes.txt", S.parseRefereeNotes, S.renderRefereeNotes],
    ["cancelled_matches.txt", S.parseCancelledMatches, S.renderCancelledMatches],
    ["cancelled_competitions.txt", S.parseCancelledCompetitions, S.renderCancelledCompetitions],
    ["sanctions.txt", S.parseSanctions, S.renderSanctions],
    ["conversions.txt", S.parseConversions, S.renderConversions],
    ["name_corrections.txt", S.parseNameCorrections, S.renderNameCorrections],
    ["entity_corrections.txt", S.parseEntityCorrections, S.renderEntityCorrections],
    ["rangos_ids.txt", S.parseRangosIds, S.renderRangosIds],
    ["stadium_coords.txt", S.parseStadiumCoords, S.renderStadiumCoords],
    ["health_ignored.txt", S.parseHealthIgnored, S.renderHealthIgnored],
  ];
  for (const [fname, parseFn, renderFn] of cases) {
    const raw = fs.readFileSync(path.join(REPO_ROOT, fname), "utf8");
    const rendered = renderFn(parseFn(raw));
    assert.equal(rendered, raw, `JS round-trip byte mismatch on ${fname}`);
  }

  // Test dictionary intent mutations (including creating person_links_exclude.txt from null)
  const pleCreated = S.applyIntentToText("person_links_exclude.txt", null, {
    op: "upsert",
    nombre_mk: "Тест Име",
    pair_type: "player_staff",
  });
  assert.equal(pleCreated, "nombre_mk,pair_type\nТест Име,player_staff\n");
  const pleDeleted = S.applyIntentToText("person_links_exclude.txt", pleCreated, {
    op: "delete",
    nombre_mk: "Тест Име",
    pair_type: "player_staff",
  });
  assert.equal(pleDeleted, "nombre_mk,pair_type\n");

  const convUpdated = S.applyIntentToText("conversions.txt", 'original,corregido\n"A","B"\n', {
    op: "upsert",
    original: "A",
    corregido: "C",
  });
  assert.equal(convUpdated, 'original,corregido\n"A","C"\n');

  const rngAdded = S.applyIntentToText("rangos_ids.txt", "# 26/27\n100,110\n", {
    op: "add_range",
    start: 200,
    end: 210,
    comment: "Copa 26/27",
  });
  assert.equal(rngAdded, "# 26/27\n100,110\n# Copa 26/27\n200,210\n");

  const scAdded = S.applyIntentToText("stadium_coords.txt", 'estadio_mk,lat,lng\n"Тест",41.000000,21.000000\n', {
    op: "upsert",
    estadio_mk: "Игралиште „Павел Шатев“ во Ќумурно (Битола)",
    lat: 41.020283,
    lng: 21.337786,
  });
  assert.equal(
    scAdded,
    'estadio_mk,lat,lng\n"Тест",41.000000,21.000000\n"Игралиште „Павел Шатев“ во Ќумурно (Битола)",41.020283,21.337786\n'
  );
  const scDeleted = S.applyIntentToText("stadium_coords.txt", scAdded, {
    op: "delete",
    estadio_mk: "Тест",
  });
  assert.equal(
    scDeleted,
    'estadio_mk,lat,lng\n"Игралиште „Павел Шатев“ во Ќумурно (Битола)",41.020283,21.337786\n'
  );

  // Multilingual referee_notes.txt: 2-col MK-only, 5-col partial/full translations, and delete
  const rnMkOnly = S.applyIntentToText("referee_notes.txt", '100,"Оригинал"\n', {
    op: "upsert",
    id_partido: "200",
    note: "Само МК",
  });
  assert.equal(rnMkOnly, '100,"Оригинал"\n200,"Само МК"\n');

  const rnPartial = S.applyIntentToText("referee_notes.txt", rnMkOnly, {
    op: "upsert",
    id_partido: "200",
    note: "Само МК",
    note_es: "Nota en español",
  });
  assert.equal(rnPartial, '100,"Оригинал"\n200,"Само МК","","Nota en español",""\n');

  const rnFull = S.applyIntentToText("referee_notes.txt", rnPartial, {
    op: "upsert",
    id_partido: "200",
    note: "Оригинал МК",
    note_sq: "Shqip",
    note_es: "Español",
    note_en: "English",
  });
  assert.equal(rnFull, '100,"Оригинал"\n200,"Оригинал МК","Shqip","Español","English"\n');

  const rnShrunk = S.applyIntentToText("referee_notes.txt", rnFull, {
    op: "upsert",
    id_partido: "200",
    note: "Оригинал МК",
  });
  assert.equal(rnShrunk, '100,"Оригинал"\n200,"Оригинал МК"\n');

  const rnDeleted = S.applyIntentToText("referee_notes.txt", rnShrunk, {
    op: "delete",
    id_partido: "200",
  });
  assert.equal(rnDeleted, '100,"Оригинал"\n');

  // health_ignored.txt: create from null, batch upsert, update reason, delete
  const hiCreated = S.applyIntentToText("health_ignored.txt", null, {
    op: "upsert",
    id_partido: "9950256",
    kind: "cards",
    reason: "Pos-partido",
  });
  assert.equal(hiCreated, 'id_partido,kind,reason\n9950256,cards,"Pos-partido"\n');
  const hiSecond = S.applyIntentToText("health_ignored.txt", hiCreated, {
    op: "upsert",
    id_partido: "8613597",
    kind: "cards",
    reason: "Pos-partido",
  });
  assert.equal(
    hiSecond,
    'id_partido,kind,reason\n9950256,cards,"Pos-partido"\n8613597,cards,"Pos-partido"\n'
  );
  const hiRestored = S.applyIntentToText("health_ignored.txt", hiSecond, {
    op: "delete",
    id_partido: "9950256",
    kind: "cards",
  });
  assert.equal(hiRestored, 'id_partido,kind,reason\n8613597,cards,"Pos-partido"\n');
  const hiShootout = S.applyIntentToText("health_ignored.txt", hiRestored, {
    op: "upsert",
    id_partido: "12237793",
    kind: "shootout",
    reason: "Sin datos en COMET",
  });
  assert.equal(
    hiShootout,
    'id_partido,kind,reason\n8613597,cards,"Pos-partido"\n12237793,shootout,"Sin datos en COMET"\n'
  );
}

async function testValidators() {
  // Official conflict with override score
  const r1 = V.validateOfficialResult(
    { id_partido: "6961904", goles_local: 0, goles_visitante: 3 },
    { existingMatchOverride: { score: { goles_local: 1, goles_visitante: 1 } } }
  );
  assert.equal(r1.ok, false);
  assert.ok(r1.errors[0].includes("Conflicto"));

  // Official valid without SQLite entry -> ok with warning
  const r2 = V.validateOfficialResult(
    { id_partido: "99999999", goles_local: 3, goles_visitante: 0 },
    { knownMatchIds: new Set(["1000"]) }
  );
  assert.equal(r2.ok, true);
  assert.equal(r2.warnings.length, 1);

  // Penalty equal shootout rejected
  const p1 = V.validatePenaltyResult({ id_partido: "123", penales_local: 4, penales_visitante: 4 });
  assert.equal(p1.ok, false);

  // Match override duplicate dorsal rejected & bad minute rejected
  const ovBad = V.validateMatchOverride({
    schema: 1,
    id_partido: 1002364,
    reason: "Test",
    lineups: {
      mode: "replace",
      items: [
        { side: "L", nombre: "A", dorsal: 10, rol: "Titular" },
        { side: "L", nombre: "B", dorsal: 10, rol: "Titular" },
      ],
    },
    goals: {
      mode: "replace",
      items: [{ side: "L", jugadora: "A", minuto: "45++", tipo: "Normal" }],
    },
  });
  assert.equal(ovBad.ok, false);
  assert.ok(ovBad.errors.some((e) => e.includes("Dorsal duplicado")));
  assert.ok(ovBad.errors.some((e) => e.includes("minuto")));

  // Match override valid + score coherence warning
  const ovWarn = V.validateMatchOverride({
    schema: 1,
    id_partido: 1002364,
    reason: "Fix",
    score: { goles_local: 2, goles_visitante: 0 },
    goals: {
      mode: "replace",
      items: [{ side: "L", jugadora: "A", minuto: "90+2", tipo: "Normal" }],
    },
  });
  assert.equal(ovWarn.ok, true);
  assert.equal(ovWarn.warnings.length, 1);

  // Special card phases (BM, DB/HT, DPS/PSO, AM) accepted for cards and rejected for goals
  const ovAmCard = V.validateMatchOverride({
    schema: 1,
    id_partido: 9950256,
    reason: "Special phase cards",
    cards: {
      mode: "replace",
      items: [
        { side: "L", jugadora: "Хава Мустафа", minuto: "BM", tipo: "Amarilla" },
        { side: "V", jugadora: "Драгана Костова", minuto: "DB", tipo: "Amarilla" },
        { side: "L", jugadora: "Хава Мустафа", minuto: "DPS", tipo: "Roja" },
        { side: "V", jugadora: "Драгана Костова", minuto: "AM", tipo: "Roja" },
      ],
    },
  });
  assert.equal(ovAmCard.ok, true);

  const ovAmGoal = V.validateMatchOverride({
    schema: 1,
    id_partido: 9950256,
    reason: "Invalid special phase goal",
    goals: {
      mode: "replace",
      items: [{ side: "L", jugadora: "A", minuto: "DPS", tipo: "Normal" }],
    },
  });
  assert.equal(ovAmGoal.ok, false);

  const builtAm = Editor.buildMatchOverridePayload({
    id_partido: 9950256,
    reason: "Special phase cards",
    initial: {
      cards: [
        { side: "L", jugadora: "Хава Мустафа", minuto: "", dorsal: 7, tipo: "Roja" },
        { side: "V", jugadora: "Драгана Костова", minuto: "", dorsal: 9, tipo: "Amarilla" },
        { side: "L", jugadora: "Тест 3", minuto: "", dorsal: 4, tipo: "Amarilla" },
        { side: "V", jugadora: "Тест 4", minuto: "", dorsal: 5, tipo: "Roja" },
      ],
    },
    current: {
      cards: [
        { side: "L", jugadora: "Хава Мустафа", minuto: "am", dorsal: 7, tipo: "Roja" },
        { side: "V", jugadora: "Драгана Костова", minuto: "ht", dorsal: 9, tipo: "Amarilla" },
        { side: "L", jugadora: "Тест 3", minuto: "bm", dorsal: 4, tipo: "Amarilla" },
        { side: "V", jugadora: "Тест 4", minuto: "pso", dorsal: 5, tipo: "Roja" },
      ],
    },
  });
  assert.equal(builtAm.payload.cards.items[0].minuto, "AM");
  assert.equal(builtAm.payload.cards.items[1].minuto, "DB");
  assert.equal(builtAm.payload.cards.items[2].minuto, "BM");
  assert.equal(builtAm.payload.cards.items[3].minuto, "DPS");

  // COMET `events` JSON shootout parser (real `matchRole` + `displayMinute` shape) + visual override builder
  const cometJson = JSON.stringify([
    { id: 6243235, matchPhaseId: 103, type: { id: 38, name: "Промашил" }, orderNumber: 18, matchRole: { name: "Слаѓана,Ѓорѓиева", shortName: "С. Ѓорѓиева" }, displayMinute: "DPS", home: false },
    { id: 6243204, matchPhaseId: 103, type: { id: 37, name: "Погодил" }, orderNumber: 16, matchRole: { name: "Сара,Евтинџиоска", shortName: "С. Евтинџиоска" }, displayMinute: "DPS", home: true },
    { id: 6243184, matchPhaseId: 103, type: { id: 37, name: "Погодил" }, orderNumber: 10, matchRole: { name: "Катерина,Милеска", shortName: "К. Милеска" }, displayMinute: "DPS", home: true },
    { id: 6243246, matchPhase: {}, type: { id: 4, name: "Жолт картон", fcdName: "YELLOW" }, orderNumber: 9, matchRole: { name: "Викторија,Панчурова", shortName: "В. Панчурова" }, displayMinute: "DPS", home: false },
  ]);
  const parsedSho = Editor.parseCometShootoutEvents(cometJson, {
    lineups: [
      { side: "L", nombre: "Катерина Милеска", dorsal: 10, rol: "Titular" },
      { side: "L", nombre: "Сара Евтинџиоска", dorsal: 7, rol: "Titular" },
      { side: "V", nombre: "Слаѓана Ѓорѓиева", dorsal: 9, rol: "Titular" },
    ],
  });
  assert.equal(parsedSho.items.length, 3);
  assert.equal(parsedSho.dpsCardsCount, 1);
  assert.equal(parsedSho.homeGoals, 2);
  assert.equal(parsedSho.awayGoals, 0);
  assert.equal(parsedSho.items[0].jugadora, "Катерина Милеска");
  assert.equal(parsedSho.items[0].side, "L");
  assert.equal(parsedSho.items[0].dorsal, 10);
  assert.equal(parsedSho.items[0].resultado, "Gol");
  assert.equal(parsedSho.items[2].jugadora, "Слаѓана Ѓорѓиева");
  assert.equal(parsedSho.items[2].side, "V");
  assert.equal(parsedSho.items[2].resultado, "Fallado");

  const builtPen = Editor.buildMatchOverridePayload({
    id_partido: 6056169,
    reason: "Add shootout kickers from COMET",
    initial: { penalties: [] },
    current: { penalties: parsedSho.items },
  });
  assert.equal(builtPen.payload.penalties.mode, "replace");
  assert.equal(builtPen.payload.penalties.items.length, 3);
  assert.equal(V.validateMatchOverride(builtPen.payload).ok, true);

  // Manual match ID < 900000000 rejected
  const mmBad = V.validateManualMatch({
    schema: 1,
    id_partido: 12345,
    reason: "Test",
    competicion_nombre: "Прва лига",
    competicion_temporada: "26/27",
    jornada: "1",
    local: "Љуботен",
    visitante: "Љуботен",
  });
  assert.equal(mmBad.ok, false);
  assert.ok(mmBad.errors.some((e) => e.includes("900000000")));
  assert.ok(mmBad.errors.some((e) => e.includes("mismo club")));

  // New dictionary & range validators
  assert.equal(V.validateConversion({ original: "A", corregido: "B" }).ok, true);
  assert.equal(V.validateConversion({ original: "", corregido: "B" }).ok, false);
  assert.equal(
    V.validateNameCorrection({ original_mk: "А", latin_sq: "A", latin_es: "A", latin_en: "A" }).ok,
    true
  );
  assert.equal(V.validateIdRange({ start: 500, end: 400 }).ok, false);
  assert.equal(V.validateIdRange({ start: 500, end: 520 }).ok, true);
  assert.equal(V.validatePersonLinkExclude({ nombre_mk: "Тест", pair_type: "referee_staff" }).ok, true);
  assert.equal(V.validatePersonLinkExclude({ nombre_mk: "Тест", pair_type: "invalid" }).ok, false);
  assert.equal(V.validateStadiumCoord({ estadio_mk: "Стадион", lat: 41.020283, lng: 21.337786 }).ok, true);
  assert.equal(V.validateStadiumCoord({ estadio_mk: "Стадион", lat: 120, lng: 21.33 }).ok, false);
}

async function testWebCryptoAesGcm() {
  const secret = "github_pat_11TESTSECRETTOKEN_987654321";
  const enc = await CryptoMod.encryptToken(secret, "correct-horse-battery");
  assert.equal(enc.v, 1);
  assert.equal(enc.alg, "AES-GCM");
  assert.equal(enc.kdf, "PBKDF2-SHA256");
  assert.equal(enc.iterations, 600000);
  assert.ok(!JSON.stringify(enc).includes("TESTSECRETTOKEN"));

  const dec = await CryptoMod.decryptToken(enc, "correct-horse-battery");
  assert.equal(dec, secret);

  await assert.rejects(() => CryptoMod.decryptToken(enc, "wrong-passphrase"), /incorrecta/);
}

function createMockGitHubApi(initialFiles) {
  let seq = 1;
  const blobs = new Map();
  const trees = new Map();
  const commits = new Map();
  const filesByCommit = new Map();

  let headSha = "c0_initial";
  trees.set("t0_initial", new Map(Object.entries(initialFiles)));
  commits.set(headSha, { sha: headSha, tree: { sha: "t0_initial" }, parents: [] });
  filesByCommit.set(headSha, new Map(Object.entries(initialFiles)));

  let injectConcurrentCommitBeforeFirstPatch = null;

  function applyExternalCommit(mutator) {
    const prevMap = new Map(filesByCommit.get(headSha));
    mutator(prevMap);
    const newSha = `c_ext_${seq++}`;
    const newTree = `t_ext_${seq++}`;
    trees.set(newTree, prevMap);
    commits.set(newSha, { sha: newSha, tree: { sha: newTree }, parents: [headSha] });
    filesByCommit.set(newSha, prevMap);
    headSha = newSha;
    return newSha;
  }

  async function mockFetch(url, opts = {}) {
    const method = (opts.method || "GET").toUpperCase();
    const u = new URL(url);
    const p = u.pathname;
    const body = opts.body ? JSON.parse(opts.body) : null;

    const jsonRes = (status, data) => ({
      status,
      text: async () => JSON.stringify(data),
    });

    if (method === "GET" && p.endsWith("/git/ref/heads/main")) {
      return jsonRes(200, { object: { sha: headSha } });
    }
    if (method === "GET" && p.includes("/git/commits/")) {
      const sha = p.split("/git/commits/")[1];
      const c = commits.get(sha);
      return c ? jsonRes(200, c) : jsonRes(404, { message: "Not Found" });
    }
    if (method === "GET" && p.includes("/contents/")) {
      const filePath = decodeURIComponent(p.split("/contents/")[1]);
      const ref = u.searchParams.get("ref") || headSha;
      const fMap = filesByCommit.get(ref);
      if (!fMap || !fMap.has(filePath)) return jsonRes(404, { message: "Not Found" });
      return jsonRes(200, {
        content: Buffer.from(fMap.get(filePath), "utf8").toString("base64"),
      });
    }
    if (method === "POST" && p.endsWith("/git/blobs")) {
      const bSha = `b_${seq++}`;
      blobs.set(bSha, body.content);
      return jsonRes(201, { sha: bSha });
    }
    if (method === "POST" && p.endsWith("/git/trees")) {
      const base = new Map(trees.get(body.base_tree));
      for (const entry of body.tree) {
        if (entry.sha === null) {
          base.delete(entry.path);
        } else {
          base.set(entry.path, blobs.get(entry.sha));
        }
      }
      const tSha = `t_${seq++}`;
      trees.set(tSha, base);
      return jsonRes(201, { sha: tSha });
    }
    if (method === "POST" && p.endsWith("/git/commits")) {
      const cSha = `c_${seq++}`;
      const cObj = { sha: cSha, tree: { sha: body.tree }, parents: body.parents, message: body.message };
      commits.set(cSha, cObj);
      filesByCommit.set(cSha, new Map(trees.get(body.tree)));
      return jsonRes(201, cObj);
    }
    if (method === "PATCH" && p.endsWith("/git/refs/heads/main")) {
      if (injectConcurrentCommitBeforeFirstPatch) {
        const fn = injectConcurrentCommitBeforeFirstPatch;
        injectConcurrentCommitBeforeFirstPatch = null;
        applyExternalCommit(fn);
      }
      const targetCommit = commits.get(body.sha);
      if (!body.force && targetCommit.parents[0] !== headSha) {
        return jsonRes(422, { message: "Update is not a fast forward" });
      }
      headSha = body.sha;
      return jsonRes(200, { object: { sha: headSha } });
    }
    if (method === "GET" && p.endsWith("/actions/runs")) {
      return jsonRes(200, {
        workflow_runs: [
          {
            id: 901,
            name: "Scrape, build and deploy (Python + SQLite)",
            status: "completed",
            conclusion: "success",
            html_url: "https://github.com/MarcosMarinM/zfudbalmk/actions/runs/901",
          },
        ],
      });
    }
    return jsonRes(404, { message: `Unhandled mock route: ${method} ${p}` });
  }

  return {
    mockFetch,
    getFiles: () => filesByCommit.get(headSha),
    getHead: () => headSha,
    scheduleConcurrentCommit: (fn) => {
      injectConcurrentCommitBeforeFirstPatch = fn;
    },
  };
}

async function testGitHubAdapterAtomicCommitAnd422Retry() {
  const api = createMockGitHubApi({
    "official_results.txt": "id_partido,goles_local,goles_visitante\n1000,3,0\n",
    "referee_notes.txt": '1000,"Nota inicial"\n',
  });

  const adapter = new GitHubAdapter({
    owner: "MarcosMarinM",
    repo: "zfudbalmk",
    branch: "main",
    token: "test-token",
    fetchImpl: api.mockFetch,
  });

  // 1. Atomic multi-file commit (official + referee note + override file)
  const r1 = await adapter.commitIntents(
    [
      { path: "official_results.txt", intent: { op: "upsert", id_partido: "2000", goles_local: 0, goles_visitante: 3 } },
      { path: "referee_notes.txt", intent: { op: "upsert", id_partido: "2000", note: "Incomparecencia" } },
      {
        path: "overrides/matches/3000.json",
        intent: { op: "upsert", payload: { schema: 1, id_partido: 3000, reason: "Fix stadium" } },
      },
    ],
    "admin: oficial 2000 0-3*"
  );
  assert.equal(r1.attempts, 1);
  assert.equal(r1.changedPaths.length, 3);
  assert.ok(api.getFiles().get("official_results.txt").includes("2000,0,3"));
  assert.ok(api.getFiles().get("referee_notes.txt").includes('2000,"Incomparecencia"'));
  assert.ok(api.getFiles().has("overrides/matches/3000.json"));

  // 2. Simulated concurrent commit causing HTTP 422 -> re-reads HEAD, replays intent, preserves BOTH changes!
  api.scheduleConcurrentCommit((files) => {
    files.set("official_results.txt", files.get("official_results.txt") + "5555,3,0\n");
  });
  const r2 = await adapter.commitIntents(
    [{ path: "official_results.txt", intent: { op: "upsert", id_partido: "6666", goles_local: 0, goles_visitante: 3 } }],
    "admin: oficial 6666 0-3*"
  );
  assert.equal(r2.attempts, 2, "Expected retry after HTTP 422");
  const finalOfficial = api.getFiles().get("official_results.txt");
  assert.ok(finalOfficial.includes("5555,3,0"), "Concurrent commit must not be clobbered");
  assert.ok(finalOfficial.includes("6666,0,3"), "Replayed intent must be present");

  // 3. Atomic file deletion (overrides/matches/3000.json -> sha: null)
  const r3 = await adapter.commitIntents(
    [{ path: "overrides/matches/3000.json", intent: { op: "delete" } }],
    "admin: eliminar parche 3000"
  );
  assert.equal(r3.attempts, 1);
  assert.equal(api.getFiles().has("overrides/matches/3000.json"), false);

  // 4. Unapplicable intent conflict (deleting already-deleted entry)
  await assert.rejects(
    () =>
      adapter.commitIntents(
        [{ path: "overrides/matches/3000.json", intent: { op: "delete" } }],
        "admin: delete missing"
      ),
    ConflictError
  );

  // 5. Actions monitor
  const runs = await adapter.fetchWorkflowRuns(r3.commitSha);
  assert.equal(runs.available, true);
  assert.equal(runs.runs[0].conclusion, "success");
}

async function testVisualMatchEditorDiffAndPayloads() {
  const initial = Editor.normalizeEditorState({
    match: {
      fecha: "12.04.2026",
      hora: "14:00",
      estadio: "Тетово",
      local: "Љуботен",
      visitante: "Каменица Саса",
      jornada: "15",
      es_programado: false,
      es_cancelado: false,
    },
    score: { goles_local: 2, goles_visitante: 1, penales_local: null, penales_visitante: null },
    goals: [
      { side: "L", jugadora: "Ана Стојанова", minuto: "22", dorsal: 9, tipo: "Normal" },
      { side: "L", jugadora: "Марија Петрова", minuto: "90+2", dorsal: 10, tipo: "Penal" },
      { side: "V", jugadora: "Елена Илиева", minuto: "51", dorsal: 7, tipo: "Normal" },
    ],
    cards: [{ side: "V", jugadora: "Елена Илиева", minuto: "70", dorsal: 7, tipo: "Amarilla" }],
    lineups: [
      { side: "L", nombre: "Ана Стојанова", dorsal: 9, rol: "Titular", es_portera: false, es_capitana: true },
      { side: "V", nombre: "Елена Илиева", dorsal: 7, rol: "Titular", es_portera: false, es_capitana: false },
    ],
    substitutions: [
      { side: "L", minuto: "65", entra_nombre: "Сара Николова", entra_dorsal: 16, sale_nombre: "Ана Стојанова", sale_dorsal: 9 },
    ],
    referees: { arbitro_principal_nombre: "Ивана Пројковска" },
    staff: [{ side: "L", rol: "head_coach", nombre: "Тренер 1" }],
  });

  // 1. Unmodified -> zero changed sections
  const unchanged = Editor.buildMatchOverridePayload({
    id_partido: 1002364,
    reason: "No change",
    base_payload_hash: "abc123",
    initial,
    current: Editor.deepClone(initial),
    existingOverride: null,
    hasOfficialResult: false,
  });
  assert.deepEqual(unchanged.changedSections, []);
  assert.equal(unchanged.payload.goals, undefined);
  assert.equal(unchanged.payload.lineups, undefined);

  // 2. Edit ONLY one goal minute + add referee assistant -> emits ONLY goals and referees (minimal diff!)
  const edited = Editor.deepClone(initial);
  edited.goals[0].minuto = "25";
  edited.referees.arbitro_asist_1_nombre = "Елена Соклевска";
  const built = Editor.buildMatchOverridePayload({
    id_partido: 1002364,
    reason: "Fix goal minute and assistant ref",
    base_payload_hash: "abc123",
    initial,
    current: edited,
    existingOverride: null,
    hasOfficialResult: false,
  });
  assert.equal(built.payload.schema, 1);
  assert.equal(built.payload.base_payload_hash, "sha256:abc123");
  assert.ok(built.payload.goals && built.payload.goals.mode === "replace");
  assert.equal(built.payload.goals.items[0].minuto, "25");
  assert.ok(built.payload.referees && built.payload.referees.arbitro_asist_1_nombre === "Елена Соклевска");
  assert.ok(Array.isArray(built.payload.referees.oficiales_delegacion));
  assert.equal(built.payload.referees.oficiales_delegacion.length, 2);
  // Untouched sections MUST remain omitted
  assert.equal(built.payload.lineups, undefined);
  assert.equal(built.payload.cards, undefined);
  assert.equal(built.payload.substitutions, undefined);
  assert.equal(built.payload.staff, undefined);
  assert.equal(V.validateMatchOverride(built.payload).ok, true);

  // 3. Manual match payload builder produces valid schema
  const mm = Editor.buildManualMatchPayload({
    id_partido: 900000001,
    reason: "Missing Comet report",
    competicion_nombre: "Прва лига",
    competicion_temporada: "26/27",
    current: edited,
  });
  assert.equal(mm.id_partido, 900000001);
  assert.equal(mm.goals.length, 3);
  assert.equal(mm.lineups.length, 2);
  assert.equal(mm.substitutions.length, 1);
  assert.equal(V.validateManualMatch(mm).ok, true);
}

(async () => {
  await testRoundTripAllSixTxtFiles();
  await testValidators();
  await testWebCryptoAesGcm();
  await testGitHubAdapterAtomicCommitAnd422Retry();
  await testVisualMatchEditorDiffAndPayloads();
  console.log("ALL PHASE 6 JS TESTS PASSED");
})().catch((err) => {
  console.error(err);
  process.exit(1);
});
