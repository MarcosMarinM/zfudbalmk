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

  /* 3. referee_notes.txt */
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
      });
    }
    return { entries, trailingNewlines: raw ? tnl : 1 };
  }

  function renderRefereeNotes(doc) {
    const lines = doc.entries.map((e) => `${e.id_partido},${csvQuoteAlways(e.note)}`);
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
      if (!note) throw new Error("La nota del árbitro no puede estar vacía.");
      doc.entries.push({ id_partido: mid, note });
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

  function applyIntentToText(path, currentText, intent) {
    if (path === "official_results.txt") return applyOfficialResultIntent(currentText, intent);
    if (path === "penalty_results.txt") return applyPenaltyResultIntent(currentText, intent);
    if (path === "referee_notes.txt") return applyRefereeNoteIntent(currentText, intent);
    if (path === "cancelled_matches.txt") return applyCancelledMatchIntent(currentText, intent);
    if (path === "cancelled_competitions.txt") return applyCancelledCompetitionIntent(currentText, intent);
    if (path === "sanctions.txt") return applySanctionIntent(currentText, intent);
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
    applyIntentToText,
  };
});
