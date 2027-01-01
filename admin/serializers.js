/* Format-preserving serializers and intent mutators for the 6 editable .txt files.
 * Exact byte-for-byte mirror of src/zfudbalmk/dictionaries/writers.py.
 * Runs cleanly in both browser (<script src="serializers.js">) and Node.js tests.
 */

(function (root, factory) {
  const api = factory();
  if (typeof module === "object" && module.exports) {
    module.exports = api;
  } else {
    root.ZfAdminSerializers = api;
  }
})(typeof globalThis !== "undefined" ? globalThis : this, function () {
  "use strict";

  function countTrailingNewlines(text) {
    let n = 0;
    while (n < text.length && text[text.length - 1 - n] === "\n") {
      n += 1;
    }
    return n;
  }

  function splitLinesPython(raw) {
    if (!raw) return [];
    const normalized = raw.replace(/\r\n/g, "\n").replace(/\r/g, "\n");
    const lines = normalized.split("\n");
    if (lines.length > 0 && lines[lines.length - 1] === "") {
      lines.pop();
    }
    return lines;
  }

  function parseCsvRow(line) {
    const out = [];
    let cur = "";
    let inQuotes = false;
    for (let i = 0; i < line.length; i += 1) {
      const ch = line[i];
      if (inQuotes) {
        if (ch === '"') {
          if (i + 1 < line.length && line[i + 1] === '"') {
            cur += '"';
            i += 1;
          } else {
            inQuotes = false;
          }
        } else {
          cur += ch;
        }
      } else if (ch === '"') {
        inQuotes = true;
      } else if (ch === ",") {
        out.push(cur);
        cur = "";
      } else {
        cur += ch;
      }
    }
    out.push(cur);
    return out;
  }

  function csvQuoteAlways(val) {
    return '"' + String(val).replace(/"/g, '""') + '"';
  }

  function csvQuoteMinimal(val) {
    const s = String(val);
    if (/[,"\n\r]/.test(s)) return csvQuoteAlways(s);
    return s;
  }

  function fmtNum(val) {
    if (val === null || val === undefined || val === "") return "";
    const n = Number(val);
    if (Number.isFinite(n) && Number.isInteger(n)) return String(n);
    return String(val);
  }

  function joinLinesWithTrailingNl(lines, trailingNewlines) {
    const body = lines.join("\n");
    if (trailingNewlines > 0) return body + "\n".repeat(trailingNewlines);
    return body;
  }

  /* 1. official_results.txt */
  function parseOfficialResults(raw) {
    const tnl = countTrailingNewlines(raw);
    const lines = splitLinesPython(raw);
    const entries = [];
    for (let i = 1; i < lines.length; i += 1) {
      const row = parseCsvRow(lines[i]);
      if (!row.length || !row.some((c) => c.trim())) continue;
      entries.push({
        id_partido: row[0].trim(),
        goles_local: Number(row[1].trim()),
        goles_visitante: Number(row[2].trim()),
      });
    }
    return { entries, trailingNewlines: raw ? tnl : 1 };
  }

  function renderOfficialResults(doc) {
    const lines = ["id_partido,goles_local,goles_visitante"];
    for (const e of doc.entries) {
      lines.push(`${e.id_partido},${fmtNum(e.goles_local)},${fmtNum(e.goles_visitante)}`);
    }
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applyOfficialResultIntent(raw, intent) {
    const doc = parseOfficialResults(raw || "");
    const mid = String(intent.id_partido).trim();
    const op = intent.op || "upsert";
    const existed = doc.entries.some((e) => e.id_partido === mid);
    if (op === "delete" && !existed) {
      throw new Error(`Conflicto: el partido ${mid} ya no existe en official_results.txt.`);
    }
    doc.entries = doc.entries.filter((e) => e.id_partido !== mid);
    if (op === "upsert") {
      doc.entries.push({
        id_partido: mid,
        goles_local: Number(intent.goles_local),
        goles_visitante: Number(intent.goles_visitante),
      });
    }
    return renderOfficialResults(doc);
  }

  /* 2. penalty_results.txt */
  function parsePenaltyResults(raw) {
    const tnl = countTrailingNewlines(raw);
    const lines = splitLinesPython(raw);
    const entries = [];
    for (let i = 1; i < lines.length; i += 1) {
      const row = parseCsvRow(lines[i]);
      if (!row.length || !row.some((c) => c.trim())) continue;
      entries.push({
        id_partido: row[0].trim(),
        goles_local: row[1] && row[1].trim() !== "" ? Number(row[1].trim()) : null,
        goles_visitante: row[2] && row[2].trim() !== "" ? Number(row[2].trim()) : null,
        penales_local: parseInt(row[3].trim(), 10),
        penales_visitante: parseInt(row[4].trim(), 10),
      });
    }
    return { entries, trailingNewlines: raw ? tnl : 1 };
  }

  function renderPenaltyResults(doc) {
    const lines = ["id_partido,goles_local,goles_visitante,penales_local,penales_visitante"];
    for (const e of doc.entries) {
      lines.push(
        `${e.id_partido},${fmtNum(e.goles_local)},${fmtNum(e.goles_visitante)},` +
          `${e.penales_local},${e.penales_visitante}`
      );
    }
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applyPenaltyResultIntent(raw, intent) {
    const doc = parsePenaltyResults(raw || "");
    const mid = String(intent.id_partido).trim();
    const op = intent.op || "upsert";
    const existed = doc.entries.some((e) => e.id_partido === mid);
    if (op === "delete" && !existed) {
      throw new Error(`Conflicto: el partido ${mid} ya no existe en penalty_results.txt.`);
    }
    doc.entries = doc.entries.filter((e) => e.id_partido !== mid);
    if (op === "upsert") {
      doc.entries.push({
        id_partido: mid,
        goles_local:
          intent.goles_local === null || intent.goles_local === undefined || intent.goles_local === ""
            ? null
            : Number(intent.goles_local),
        goles_visitante:
          intent.goles_visitante === null ||
          intent.goles_visitante === undefined ||
          intent.goles_visitante === ""
            ? null
            : Number(intent.goles_visitante),
        penales_local: parseInt(String(intent.penales_local), 10),
        penales_visitante: parseInt(String(intent.penales_visitante), 10),
      });
    }
    return renderPenaltyResults(doc);
  }

  /* 3. referee_notes.txt (2-col legacy `id,"mk"` or 5-col `id,"mk","sq","es","en"`) */
  function parseRefereeNotes(raw) {
    const tnl = countTrailingNewlines(raw);
    const lines = splitLinesPython(raw);
    const entries = [];
    for (const ln of lines) {
      const row = parseCsvRow(ln);
      if (!row.length || !row.some((c) => c.trim())) continue;
      entries.push({
        id_partido: row[0].trim(),
        note: row.length > 1 ? row[1] : "",
        note_sq: row.length > 2 ? row[2] : "",
        note_es: row.length > 3 ? row[3] : "",
        note_en: row.length > 4 ? row[4] : "",
      });
    }
    return { entries, trailingNewlines: raw ? tnl : 1 };
  }

  function renderRefereeNotes(doc) {
    const lines = doc.entries.map((e) => {
      const sq = e.note_sq || "";
      const es = e.note_es || "";
      const en = e.note_en || "";
      if (sq || es || en) {
        return `${e.id_partido},${csvQuoteAlways(e.note)},${csvQuoteAlways(sq)},${csvQuoteAlways(es)},${csvQuoteAlways(en)}`;
      }
      return `${e.id_partido},${csvQuoteAlways(e.note)}`;
    });
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applyRefereeNoteIntent(raw, intent) {
    const doc = parseRefereeNotes(raw || "");
    const mid = String(intent.id_partido).trim();
    const op = intent.op || "upsert";
    const existed = doc.entries.some((e) => e.id_partido === mid);
    if (op === "delete" && !existed) {
      throw new Error(`Conflicto: no existe nota arbitral para ${mid}.`);
    }
    doc.entries = doc.entries.filter((e) => e.id_partido !== mid);
    if (op === "upsert") {
      const note = String(intent.note || "").trim();
      if (!note) throw new Error("La nota del árbitro (MK) no puede estar vacía.");
      doc.entries.push({
        id_partido: mid,
        note,
        note_sq: String(intent.note_sq || "").trim(),
        note_es: String(intent.note_es || "").trim(),
        note_en: String(intent.note_en || "").trim(),
      });
    }
    return renderRefereeNotes(doc);
  }

  /* 4. cancelled_matches.txt */
  function parseCancelledMatches(raw) {
    const tnl = countTrailingNewlines(raw);
    const body = tnl > 0 ? raw.slice(0, raw.length - tnl) : raw;
    const items = [];
    if (body) {
      for (const line of body.split("\n")) {
        const stripped = line.trim();
        if (!stripped || stripped.startsWith("#")) {
          items.push({ kind: "raw", text: line });
        } else if (stripped.includes(",")) {
          const parts = stripped.split(",").map((p) => p.trim());
          if (parts.length >= 3 && /^\d+$/.test(parts[2])) {
            items.push({
              kind: "rule",
              club: parts[0],
              competicion: parts[1],
              jornada_inicio: parseInt(parts[2], 10),
            });
          } else {
            items.push({ kind: "raw", text: line });
          }
        } else {
          items.push({ kind: "id", id_partido: stripped });
        }
      }
    }
    return { items, trailingNewlines: raw ? tnl : 1 };
  }

  function renderCancelledMatches(doc) {
    const lines = doc.items.map((it) => {
      if (it.kind === "rule") return `${it.club},${it.competicion},${it.jornada_inicio}`;
      if (it.kind === "id") return it.id_partido;
      return it.text;
    });
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applyCancelledMatchIntent(raw, intent) {
    const doc = parseCancelledMatches(raw || "");
    const op = intent.op;
    if (op === "add_id" || op === "delete_id") {
      const mid = String(intent.id_partido).trim();
      const existed = doc.items.some((it) => it.kind === "id" && it.id_partido === mid);
      if (op === "delete_id" && !existed) {
        throw new Error(`Conflicto: el ID cancelado ${mid} ya no está en cancelled_matches.txt.`);
      }
      doc.items = doc.items.filter((it) => !(it.kind === "id" && it.id_partido === mid));
      if (op === "add_id") {
        doc.items.push({ kind: "id", id_partido: mid });
      }
      return renderCancelledMatches(doc);
    }
    if (op === "add_rule" || op === "delete_rule") {
      const club = String(intent.club).trim();
      const comp = String(intent.competicion).trim();
      const j = parseInt(String(intent.jornada_inicio), 10);
      const eqRule = (it) =>
        it.kind === "rule" && it.club === club && it.competicion === comp && it.jornada_inicio === j;
      if (op === "delete_rule" && !doc.items.some(eqRule)) {
        throw new Error(`Conflicto: la regla ${club},${comp},${j} ya no existe.`);
      }
      doc.items = doc.items.filter((it) => !eqRule(it));
      if (op === "add_rule") {
        doc.items.push({ kind: "rule", club, competicion: comp, jornada_inicio: j });
      }
      return renderCancelledMatches(doc);
    }
    throw new Error(`Operación no soportada para cancelled_matches.txt: ${op}`);
  }

  /* 5. cancelled_competitions.txt */
  function parseCancelledCompetitions(raw) {
    const tnl = countTrailingNewlines(raw);
    const body = tnl > 0 ? raw.slice(0, raw.length - tnl) : raw;
    const lines = body ? body.split("\n") : [];
    return { lines, trailingNewlines: raw ? tnl : 1 };
  }

  function renderCancelledCompetitions(doc) {
    return joinLinesWithTrailingNl(doc.lines, doc.trailingNewlines);
  }

  function applyCancelledCompetitionIntent(raw, intent) {
    const doc = parseCancelledCompetitions(raw || "");
    const cid = String(intent.competicion_id).trim();
    const op = intent.op || "add";
    const existed = doc.lines.some((ln) => ln.trim() === cid);
    if (op === "delete" && !existed) {
      throw new Error(`Conflicto: ${cid} ya no figura en cancelled_competitions.txt.`);
    }
    doc.lines = doc.lines.filter((ln) => ln.trim() !== cid);
    if (op === "add") {
      doc.lines.push(cid);
    }
    return renderCancelledCompetitions(doc);
  }

  /* 6. sanctions.txt */
  function parseSanctions(raw) {
    const tnl = countTrailingNewlines(raw);
    const lines = splitLinesPython(raw);
    const entries = [];
    for (let i = 1; i < lines.length; i += 1) {
      const row = parseCsvRow(lines[i]);
      if (!row.length || !row.some((c) => c.trim())) continue;
      entries.push({
        competicion_nombre: row[0],
        competicion_temporada: row[1],
        equipo: row[2],
        puntos_deducidos: Number(row[3]),
        motivo: row.length > 4 ? row[4] : "",
      });
    }
    return { entries, trailingNewlines: raw ? tnl : 0 };
  }

  function renderSanctions(doc) {
    const lines = ["competicion_nombre,competicion_temporada,equipo,puntos_deducidos,motivo"];
    for (const e of doc.entries) {
      lines.push(
        `${csvQuoteAlways(e.competicion_nombre)},` +
          `${csvQuoteMinimal(e.competicion_temporada)},` +
          `${csvQuoteMinimal(e.equipo)},` +
          `${fmtNum(e.puntos_deducidos)},` +
          `${csvQuoteAlways(e.motivo)}`
      );
    }
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applySanctionIntent(raw, intent) {
    const doc = parseSanctions(raw || "");
    const op = intent.op || "upsert";
    const cn = String(intent.competicion_nombre).trim();
    const ct = String(intent.competicion_temporada).trim();
    const eq = String(intent.equipo).trim();
    const matchFn = (e) =>
      e.competicion_nombre === cn && e.competicion_temporada === ct && e.equipo === eq;
    if (op === "delete" && !doc.entries.some(matchFn)) {
      throw new Error(`Conflicto: la sanción de ${eq} (${cn} ${ct}) ya no existe.`);
    }
    doc.entries = doc.entries.filter((e) => !matchFn(e));
    if (op === "upsert") {
      doc.entries.push({
        competicion_nombre: cn,
        competicion_temporada: ct,
        equipo: eq,
        puntos_deducidos: Number(intent.puntos_deducidos),
        motivo: String(intent.motivo || ".").trim() || ".",
      });
    }
    return renderSanctions(doc);
  }

  /* 7. conversions.txt */
  function parseConversions(raw) {
    const tnl = countTrailingNewlines(raw);
    const lines = splitLinesPython(raw);
    const entries = [];
    for (let i = 1; i < lines.length; i += 1) {
      const row = parseCsvRow(lines[i]);
      if (!row.length || !row.some((c) => c.trim())) continue;
      entries.push({
        original: row[0],
        corregido: row.length > 1 ? row[1] : "",
      });
    }
    return { entries, trailingNewlines: raw ? tnl : 1 };
  }

  function renderConversions(doc) {
    const lines = ["original,corregido"];
    for (const e of doc.entries) {
      lines.push(`${csvQuoteAlways(e.original)},${csvQuoteAlways(e.corregido)}`);
    }
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applyConversionIntent(raw, intent) {
    const doc = parseConversions(raw || "");
    const orig = String(intent.original || "").trim();
    if (!orig) throw new Error("El campo 'original' no puede estar vacío.");
    const op = intent.op || "upsert";
    const existed = doc.entries.some((e) => e.original === orig);
    if (op === "delete") {
      if (!existed) throw new Error(`Conflicto: '${orig}' ya no existe en conversions.txt.`);
      doc.entries = doc.entries.filter((e) => e.original !== orig);
    } else if (op === "upsert") {
      const corr = String(intent.corregido || "").trim();
      if (!corr) throw new Error("El campo 'corregido' no puede estar vacío.");
      let updated = false;
      const next = [];
      for (const e of doc.entries) {
        if (e.original === orig) {
          if (!updated) {
            next.push({ original: orig, corregido: corr });
            updated = true;
          }
        } else {
          next.push(e);
        }
      }
      if (!updated) next.push({ original: orig, corregido: corr });
      doc.entries = next;
    } else {
      throw new Error(`Operación no soportada para conversions.txt: ${op}`);
    }
    return renderConversions(doc);
  }

  /* 8. name_corrections.txt & 9. entity_corrections.txt */
  function parseQuadCorrections(raw, defaultTnl) {
    const tnl = countTrailingNewlines(raw);
    const lines = splitLinesPython(raw);
    const entries = [];
    for (let i = 1; i < lines.length; i += 1) {
      const row = parseCsvRow(lines[i]);
      if (!row.length || !row.some((c) => c.trim())) continue;
      entries.push({
        original_mk: row[0],
        latin_sq: row.length > 1 ? row[1] : "",
        latin_es: row.length > 2 ? row[2] : "",
        latin_en: row.length > 3 ? row[3] : "",
      });
    }
    return { entries, trailingNewlines: raw ? tnl : defaultTnl };
  }

  function parseNameCorrections(raw) {
    return parseQuadCorrections(raw, 0);
  }

  function renderNameCorrections(doc) {
    const lines = ["original_mk,latin_sq,latin_es,latin_en"];
    for (const e of doc.entries) {
      lines.push(
        `${csvQuoteMinimal(e.original_mk)},${csvQuoteMinimal(e.latin_sq)},` +
          `${csvQuoteMinimal(e.latin_es)},${csvQuoteMinimal(e.latin_en)}`
      );
    }
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function parseEntityCorrections(raw) {
    return parseQuadCorrections(raw, 1);
  }

  function renderEntityCorrections(doc) {
    const lines = ["original_mk,latin_sq,latin_es,latin_en"];
    for (const e of doc.entries) {
      lines.push(
        `${csvQuoteAlways(e.original_mk)},${csvQuoteAlways(e.latin_sq)},` +
          `${csvQuoteAlways(e.latin_es)},${csvQuoteAlways(e.latin_en)}`
      );
    }
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applyQuadCorrectionIntent(raw, intent, { isEntity }) {
    const doc = isEntity ? parseEntityCorrections(raw || "") : parseNameCorrections(raw || "");
    const fname = isEntity ? "entity_corrections.txt" : "name_corrections.txt";
    const mk = String(intent.original_mk || "").trim();
    if (!mk) throw new Error("El campo 'original_mk' no puede estar vacío.");
    const op = intent.op || "upsert";
    const existed = doc.entries.some((e) => e.original_mk === mk);
    if (op === "delete") {
      if (!existed) throw new Error(`Conflicto: '${mk}' ya no existe en ${fname}.`);
      doc.entries = doc.entries.filter((e) => e.original_mk !== mk);
    } else if (op === "upsert") {
      const sq = String(intent.latin_sq || "").trim();
      const es = String(intent.latin_es || "").trim();
      const en = String(intent.latin_en || "").trim();
      if (!sq || !es || !en) throw new Error("Debes rellenar latin_sq, latin_es y latin_en.");
      let updated = false;
      const next = [];
      for (const e of doc.entries) {
        if (e.original_mk === mk) {
          if (!updated) {
            next.push({ original_mk: mk, latin_sq: sq, latin_es: es, latin_en: en });
            updated = true;
          }
        } else {
          next.push(e);
        }
      }
      if (!updated) next.push({ original_mk: mk, latin_sq: sq, latin_es: es, latin_en: en });
      doc.entries = next;
    } else {
      throw new Error(`Operación no soportada para ${fname}: ${op}`);
    }
    return isEntity ? renderEntityCorrections(doc) : renderNameCorrections(doc);
  }

  function applyNameCorrectionIntent(raw, intent) {
    return applyQuadCorrectionIntent(raw, intent, { isEntity: false });
  }

  function applyEntityCorrectionIntent(raw, intent) {
    return applyQuadCorrectionIntent(raw, intent, { isEntity: true });
  }

  /* 10. rangos_ids.txt */
  function parseRangosIds(raw) {
    const tnl = countTrailingNewlines(raw);
    const body = tnl > 0 ? raw.slice(0, raw.length - tnl) : raw;
    const items = [];
    if (body) {
      for (const line of body.split("\n")) {
        const stripped = line.trim();
        if (!stripped || stripped.startsWith("#")) {
          items.push({ kind: "raw", text: line });
        } else {
          const m = /^(\d+)\s*,\s*(\d+)$/.exec(stripped);
          if (m) {
            items.push({ kind: "range", start: parseInt(m[1], 10), end: parseInt(m[2], 10) });
          } else {
            items.push({ kind: "raw", text: line });
          }
        }
      }
    }
    return { items, trailingNewlines: raw ? tnl : 1 };
  }

  function renderRangosIds(doc) {
    const lines = doc.items.map((it) => (it.kind === "range" ? `${it.start},${it.end}` : it.text));
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applyRangosIdsIntent(raw, intent) {
    const doc = parseRangosIds(raw || "");
    const op = intent.op || "add_range";
    const start = parseInt(String(intent.start), 10);
    const end = parseInt(String(intent.end), 10);
    if (!Number.isInteger(start) || !Number.isInteger(end) || start <= 0 || end <= 0 || start > end) {
      throw new Error("Rango no válido (debe cumplir 0 < inicio <= fin).");
    }
    const eqRange = (it) => it.kind === "range" && it.start === start && it.end === end;
    if (op === "delete_range") {
      if (!doc.items.some(eqRange)) {
        throw new Error(`Conflicto: el rango ${start},${end} ya no existe en rangos_ids.txt.`);
      }
      doc.items = doc.items.filter((it) => !eqRange(it));
    } else if (op === "add_range") {
      if (!doc.items.some(eqRange)) {
        const comment = String(intent.comment || "").trim().replace(/^#+\s*/, "");
        if (comment) {
          doc.items.push({ kind: "raw", text: `# ${comment}` });
        }
        doc.items.push({ kind: "range", start, end });
      }
    } else {
      throw new Error(`Operación no soportada para rangos_ids.txt: ${op}`);
    }
    return renderRangosIds(doc);
  }

  /* 11. person_links_exclude.txt */
  const VALID_PERSON_LINK_PAIRS = new Set(["all", "player_staff", "player_referee", "referee_staff"]);

  function parsePersonLinksExclude(raw) {
    const tnl = countTrailingNewlines(raw);
    const body = tnl > 0 ? raw.slice(0, raw.length - tnl) : raw;
    const items = [];
    if (body) {
      for (const line of body.split("\n")) {
        const stripped = line.trim();
        if (!stripped || stripped.startsWith("#")) {
          items.push({ kind: "raw", text: line });
          continue;
        }
        const row = parseCsvRow(stripped);
        const nm = (row[0] || "").trim();
        const pt = (row[1] || "all").trim().toLowerCase() || "all";
        if (!nm || ["nombre", "name", "nombre_mk"].includes(nm.toLowerCase())) {
          items.push({ kind: "raw", text: line });
        } else {
          items.push({ kind: "entry", nombre_mk: nm, pair_type: pt });
        }
      }
    }
    return { items, trailingNewlines: raw ? tnl : 1 };
  }

  function renderPersonLinksExclude(doc) {
    const lines = doc.items.map((it) =>
      it.kind === "entry" ? `${csvQuoteMinimal(it.nombre_mk)},${it.pair_type}` : it.text
    );
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applyPersonLinksExcludeIntent(raw, intent) {
    const doc = parsePersonLinksExclude(raw || "nombre_mk,pair_type\n");
    const nm = String(intent.nombre_mk || "").trim();
    const pt = String(intent.pair_type || "all").trim().toLowerCase();
    if (!nm) throw new Error("El campo 'nombre_mk' no puede estar vacío.");
    if (!VALID_PERSON_LINK_PAIRS.has(pt)) {
      throw new Error(`Tipo de cruce no válido: ${pt}`);
    }
    const op = intent.op || "upsert";
    const eqItem = (it) => it.kind === "entry" && it.nombre_mk === nm && it.pair_type === pt;
    if (op === "delete" && !doc.items.some(eqItem)) {
      throw new Error(`Conflicto: la exclusión (${nm}, ${pt}) ya no existe.`);
    }
    doc.items = doc.items.filter((it) => !eqItem(it));
    if (op === "upsert") {
      if (!doc.items.length) doc.items.push({ kind: "raw", text: "nombre_mk,pair_type" });
      doc.items.push({ kind: "entry", nombre_mk: nm, pair_type: pt });
    } else if (op !== "delete") {
      throw new Error(`Operación no soportada para person_links_exclude.txt: ${op}`);
    }
    return renderPersonLinksExclude(doc);
  }

  /* 12. gradovi.txt */
  function parseGradovi(raw) {
    const tnl = countTrailingNewlines(raw);
    const lines = splitLinesPython(raw);
    const entries = [];
    for (let i = 1; i < lines.length; i += 1) {
      const row = parseCsvRow(lines[i]);
      if (!row.length || !row[0].trim()) continue;
      const mk = row[0].trim();
      entries.push({
        mk,
        sq: row.length > 1 && row[1].trim() ? row[1].trim() : mk,
        es: row.length > 2 && row[2].trim() ? row[2].trim() : mk,
        en: row.length > 3 && row[3].trim() ? row[3].trim() : mk,
      });
    }
    return { entries, trailingNewlines: raw ? tnl : 0 };
  }

  function renderGradovi(doc) {
    const lines = ["mk,sq,es,en"];
    for (const e of doc.entries) {
      lines.push(
        `${csvQuoteMinimal(e.mk)},${csvQuoteMinimal(e.sq)},${csvQuoteMinimal(e.es)},${csvQuoteMinimal(e.en)}`
      );
    }
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applyGradoviIntent(raw, intent) {
    const doc = parseGradovi(raw || "mk,sq,es,en\n");
    const mk = String(intent.mk || "").trim();
    if (!mk) throw new Error("El campo 'mk' no puede estar vacío.");
    const op = intent.op || "upsert";
    const existed = doc.entries.some((e) => e.mk === mk);
    if (op === "delete") {
      if (!existed) throw new Error(`Conflicto: '${mk}' ya no existe en gradovi.txt.`);
      doc.entries = doc.entries.filter((e) => e.mk !== mk);
    } else if (op === "upsert") {
      const sq = String(intent.sq || "").trim();
      const es = String(intent.es || "").trim();
      const en = String(intent.en || "").trim();
      if (!sq || !es || !en) throw new Error("Debes rellenar sq, es y en.");
      let updated = false;
      const next = [];
      for (const e of doc.entries) {
        if (e.mk === mk) {
          if (!updated) {
            next.push({ mk, sq, es, en });
            updated = true;
          }
        } else {
          next.push(e);
        }
      }
      if (!updated) next.push({ mk, sq, es, en });
      doc.entries = next;
    } else {
      throw new Error(`Operación no soportada para gradovi.txt: ${op}`);
    }
    return renderGradovi(doc);
  }

  /* 13. club_continuity.txt */
  function parseClubContinuity(raw) {
    const tnl = countTrailingNewlines(raw);
    const lines = splitLinesPython(raw);
    const entries = [];
    for (let i = 1; i < lines.length; i += 1) {
      const trimmed = lines[i].trim();
      if (!trimmed || trimmed.startsWith("#")) continue;
      const row = parseCsvRow(lines[i]);
      if (row.length >= 3 && row[0].trim() && row[1].trim()) {
        entries.push({
          old_name: row[0].trim(),
          new_name: row[1].trim(),
          season_from: row[2].trim(),
        });
      }
    }
    return { entries, trailingNewlines: raw ? tnl : 0 };
  }

  function renderClubContinuity(doc) {
    const lines = ["old_name,new_name,season_from"];
    for (const e of doc.entries) {
      lines.push(
        `${csvQuoteAlways(e.old_name)},${csvQuoteAlways(e.new_name)},${csvQuoteAlways(e.season_from)}`
      );
    }
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applyClubContinuityIntent(raw, intent) {
    const doc = parseClubContinuity(raw || "old_name,new_name,season_from\n");
    const oldNm = String(intent.old_name || "").trim();
    if (!oldNm) throw new Error("El campo 'old_name' no puede estar vacío.");
    const op = intent.op || "upsert";
    const existed = doc.entries.some((e) => e.old_name === oldNm);
    if (op === "delete") {
      if (!existed) throw new Error(`Conflicto: '${oldNm}' ya no existe en club_continuity.txt.`);
      doc.entries = doc.entries.filter((e) => e.old_name !== oldNm);
    } else if (op === "upsert") {
      const newNm = String(intent.new_name || "").trim();
      const sFrom = String(intent.season_from || "").trim();
      if (!newNm || !sFrom) throw new Error("Debes indicar club nuevo y temporada.");
      let updated = false;
      const next = [];
      for (const e of doc.entries) {
        if (e.old_name === oldNm) {
          if (!updated) {
            next.push({ old_name: oldNm, new_name: newNm, season_from: sFrom });
            updated = true;
          }
        } else {
          next.push(e);
        }
      }
      if (!updated) next.push({ old_name: oldNm, new_name: newNm, season_from: sFrom });
      doc.entries = next;
    } else {
      throw new Error(`Operación no soportada para club_continuity.txt: ${op}`);
    }
    return renderClubContinuity(doc);
  }

  /* 14. classification_styles.txt */
  function parseClassificationStyles(raw) {
    const tnl = countTrailingNewlines(raw);
    const lines = splitLinesPython(raw);
    const sections = [];
    let cur = null;
    for (const line of lines) {
      const s = line.trim();
      if (!s || s.startsWith("#")) continue;
      if (s.startsWith("[COMPETICION:") && s.endsWith("]")) {
        if (cur) sections.push(cur);
        cur = { competicion: s.slice("[COMPETICION:".length, -1).trim(), rules: [] };
      } else if (cur) {
        const parts = s.split(",").map((p) => p.trim());
        if (parts.length >= 3 && /^\d+$/.test(parts[0])) {
          cur.rules.push({ puesto: parseInt(parts[0], 10), color: parts[1], texto_key: parts[2] });
        }
      }
    }
    if (cur) sections.push(cur);
    return { sections, trailingNewlines: raw ? tnl : 0 };
  }

  function renderClassificationStyles(doc) {
    const blocks = [];
    for (const sec of doc.sections) {
      if (!sec.rules || !sec.rules.length) continue;
      const sorted = sec.rules.slice().sort((a, b) => a.puesto - b.puesto);
      const lines = [`[COMPETICION: ${sec.competicion}]`];
      for (const r of sorted) {
        lines.push(`${r.puesto},${r.color},${r.texto_key}`);
      }
      blocks.push(lines.join("\n"));
    }
    const body = blocks.join("\n\n");
    return doc.trailingNewlines > 0 ? body + "\n".repeat(doc.trailingNewlines) : body;
  }

  function applyClassificationStylesIntent(raw, intent) {
    const doc = parseClassificationStyles(raw || "");
    const comp = String(intent.competicion || "").trim();
    const pos = parseInt(String(intent.puesto), 10);
    if (!comp || !Number.isInteger(pos) || pos < 1) {
      throw new Error("Competición y puesto (>= 1) son obligatorios.");
    }
    const op = intent.op || "upsert";
    let found = false;
    const nextSections = [];
    for (const sec of doc.sections) {
      if (sec.competicion === comp) {
        found = true;
        const existed = sec.rules.some((r) => r.puesto === pos);
        if (op === "delete" && !existed) {
          throw new Error(`Conflicto: el puesto ${pos} en '${comp}' ya no existe.`);
        }
        const filtered = sec.rules.filter((r) => r.puesto !== pos);
        if (op === "upsert") {
          const color = String(intent.color || "").trim();
          const tkey = String(intent.texto_key || "").trim();
          if (!color || !tkey) throw new Error("Color y clave de leyenda son obligatorios.");
          filtered.push({ puesto: pos, color, texto_key: tkey });
        }
        if (filtered.length) {
          nextSections.push({ competicion: comp, rules: filtered });
        }
      } else {
        nextSections.push(sec);
      }
    }
    if (!found) {
      if (op === "delete") {
        throw new Error(`Conflicto: la sección '${comp}' ya no existe.`);
      }
      const color = String(intent.color || "").trim();
      const tkey = String(intent.texto_key || "").trim();
      if (!color || !tkey) throw new Error("Color y clave de leyenda son obligatorios.");
      nextSections.push({ competicion: comp, rules: [{ puesto: pos, color, texto_key: tkey }] });
    }
    doc.sections = nextSections;
    return renderClassificationStyles(doc);
  }

  /* 15. stadium_coords.txt */
  function parseStadiumCoords(raw) {
    const tnl = countTrailingNewlines(raw);
    const lines = splitLinesPython(raw);
    const entries = [];
    for (let i = 1; i < lines.length; i += 1) {
      const trimmed = lines[i].trim();
      if (!trimmed || trimmed.startsWith("#")) continue;
      const row = parseCsvRow(lines[i]);
      if (row.length >= 3 && row[0].trim()) {
        const lat = Number(row[1].trim());
        const lng = Number(row[2].trim());
        if (Number.isFinite(lat) && Number.isFinite(lng) && lat >= -90 && lat <= 90 && lng >= -180 && lng <= 180) {
          entries.push({ estadio_mk: row[0].trim(), lat, lng });
        }
      }
    }
    return { entries, trailingNewlines: raw ? tnl : 1 };
  }

  function renderStadiumCoords(doc) {
    const lines = ["estadio_mk,lat,lng"];
    for (const e of doc.entries) {
      lines.push(`${csvQuoteAlways(e.estadio_mk)},${Number(e.lat).toFixed(6)},${Number(e.lng).toFixed(6)}`);
    }
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applyStadiumCoordIntent(raw, intent) {
    const doc = parseStadiumCoords(raw || "estadio_mk,lat,lng\n");
    const estMk = String(intent.estadio_mk || "").trim();
    if (!estMk) throw new Error("El campo 'estadio_mk' no puede estar vacío.");
    const op = intent.op || "upsert";
    const existed = doc.entries.some((e) => e.estadio_mk === estMk);
    if (op === "delete") {
      if (!existed) throw new Error(`Conflicto: '${estMk}' ya no existe en stadium_coords.txt.`);
      doc.entries = doc.entries.filter((e) => e.estadio_mk !== estMk);
    } else if (op === "upsert") {
      const lat = Number(intent.lat);
      const lng = Number(intent.lng);
      if (!Number.isFinite(lat) || !Number.isFinite(lng) || lat < -90 || lat > 90 || lng < -180 || lng > 180) {
        throw new Error("Coordenadas fuera de rango (latitud -90..90, longitud -180..180).");
      }
      let updated = false;
      const next = [];
      for (const e of doc.entries) {
        if (e.estadio_mk === estMk) {
          if (!updated) {
            next.push({ estadio_mk: estMk, lat, lng });
            updated = true;
          }
        } else {
          next.push(e);
        }
      }
      if (!updated) next.push({ estadio_mk: estMk, lat, lng });
      doc.entries = next;
    } else {
      throw new Error(`Operación no soportada para stadium_coords.txt: ${op}`);
    }
    return renderStadiumCoords(doc);
  }

  /* 16. health_ignored.txt */
  const VALID_HEALTH_IGNORE_KINDS = new Set(["cards", "goals", "all", "shootout"]);

  function parseHealthIgnored(raw) {
    const tnl = countTrailingNewlines(raw);
    const lines = splitLinesPython(raw);
    const entries = [];
    for (const ln of lines.slice(1)) {
      if (!ln.trim() || ln.trim().startsWith("#")) continue;
      const row = parseCsvRow(ln);
      if (row.length >= 2 && row[0].trim()) {
        const kind = row[1].trim().toLowerCase();
        if (VALID_HEALTH_IGNORE_KINDS.has(kind)) {
          entries.push({
            id_partido: row[0].trim(),
            kind,
            reason: row.length > 2 ? row[2].trim() : "",
          });
        }
      }
    }
    return { entries, trailingNewlines: raw ? tnl : 1 };
  }

  function renderHealthIgnored(doc) {
    const lines = ["id_partido,kind,reason"];
    for (const e of doc.entries) {
      lines.push(`${e.id_partido},${e.kind},${csvQuoteAlways(e.reason || "")}`);
    }
    return joinLinesWithTrailingNl(lines, doc.trailingNewlines);
  }

  function applyHealthIgnoredIntent(raw, intent) {
    const doc = parseHealthIgnored(raw || "id_partido,kind,reason\n");
    const mid = String(intent.id_partido || "").trim();
    if (!mid) throw new Error("El campo 'id_partido' no puede estar vacío.");
    const kind = String(intent.kind || intent.ignore_kind || "cards").trim().toLowerCase();
    if (!VALID_HEALTH_IGNORE_KINDS.has(kind)) {
      throw new Error(`Tipo de exclusión no válido: ${kind}`);
    }
    const op = intent.op || "upsert";
    const existed = doc.entries.some((e) => e.id_partido === mid && e.kind === kind);
    if (op === "delete") {
      if (!existed) throw new Error(`Conflicto: el aviso (${mid}, ${kind}) ya no está en health_ignored.txt.`);
      doc.entries = doc.entries.filter((e) => !(e.id_partido === mid && e.kind === kind));
    } else if (op === "upsert") {
      const reason = String(intent.reason || "").trim() || "Pos-partido";
      doc.entries = doc.entries.filter((e) => !(e.id_partido === mid && e.kind === kind));
      doc.entries.push({ id_partido: mid, kind, reason });
    } else {
      throw new Error(`Operación no soportada para health_ignored.txt: ${op}`);
    }
    return renderHealthIgnored(doc);
  }

  function applyIntentToText(path, currentText, intent) {
    if (path === "official_results.txt") return applyOfficialResultIntent(currentText, intent);
    if (path === "penalty_results.txt") return applyPenaltyResultIntent(currentText, intent);
    if (path === "referee_notes.txt") return applyRefereeNoteIntent(currentText, intent);
    if (path === "cancelled_matches.txt") return applyCancelledMatchIntent(currentText, intent);
    if (path === "cancelled_competitions.txt") return applyCancelledCompetitionIntent(currentText, intent);
    if (path === "sanctions.txt") return applySanctionIntent(currentText, intent);
    if (path === "conversions.txt") return applyConversionIntent(currentText, intent);
    if (path === "name_corrections.txt") return applyNameCorrectionIntent(currentText, intent);
    if (path === "entity_corrections.txt") return applyEntityCorrectionIntent(currentText, intent);
    if (path === "rangos_ids.txt") return applyRangosIdsIntent(currentText, intent);
    if (path === "person_links_exclude.txt") return applyPersonLinksExcludeIntent(currentText, intent);
    if (path === "gradovi.txt") return applyGradoviIntent(currentText, intent);
    if (path === "club_continuity.txt") return applyClubContinuityIntent(currentText, intent);
    if (path === "classification_styles.txt") return applyClassificationStylesIntent(currentText, intent);
    if (path === "stadium_coords.txt") return applyStadiumCoordIntent(currentText, intent);
    if (path === "health_ignored.txt") return applyHealthIgnoredIntent(currentText, intent);
    if (path.startsWith("overrides/matches/") || path.startsWith("overrides/manual_matches/")) {
      if (intent.op === "delete") {
        if (currentText === null) {
          throw new Error(`Conflicto: ${path} ya fue eliminado.`);
        }
        return null;
      }
      return JSON.stringify(intent.payload, null, 2) + "\n";
    }
    throw new Error(`Ruta no permitida para mutación: ${path}`);
  }

  return {
    parseOfficialResults,
    renderOfficialResults,
    applyOfficialResultIntent,
    parsePenaltyResults,
    renderPenaltyResults,
    applyPenaltyResultIntent,
    parseRefereeNotes,
    renderRefereeNotes,
    applyRefereeNoteIntent,
    parseCancelledMatches,
    renderCancelledMatches,
    applyCancelledMatchIntent,
    parseCancelledCompetitions,
    renderCancelledCompetitions,
    applyCancelledCompetitionIntent,
    parseSanctions,
    renderSanctions,
    applySanctionIntent,
    parseConversions,
    renderConversions,
    applyConversionIntent,
    parseNameCorrections,
    renderNameCorrections,
    applyNameCorrectionIntent,
    parseEntityCorrections,
    renderEntityCorrections,
    applyEntityCorrectionIntent,
    parseRangosIds,
    renderRangosIds,
    applyRangosIdsIntent,
    parsePersonLinksExclude,
    renderPersonLinksExclude,
    applyPersonLinksExcludeIntent,
    parseGradovi,
    renderGradovi,
    applyGradoviIntent,
    parseClubContinuity,
    renderClubContinuity,
    applyClubContinuityIntent,
    parseClassificationStyles,
    renderClassificationStyles,
    applyClassificationStylesIntent,
    parseStadiumCoords,
    renderStadiumCoords,
    applyStadiumCoordIntent,
    parseHealthIgnored,
    renderHealthIgnored,
    applyHealthIgnoredIntent,
    applyIntentToText,
  };
});
