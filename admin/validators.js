/* Client-side schema and domain rules validator for zfudbalmk /admin/ (§6.2 & §6.4).
 * Runs in both browser and Node.js tests.
 */

(function (root, factory) {
  const api = factory();
  if (typeof module === "object" && module.exports) {
    module.exports = api;
  } else {
    root.ZfAdminValidators = api;
  }
})(typeof globalThis !== "undefined" ? globalThis : this, function () {
  "use strict";

  const RE_DATE = /^\d{2}\.\d{2}\.\d{4}$/;
  const RE_TIME = /^\d{1,2}:\d{2}(?::\d{2})?$/;
  const RE_MINUTE = /^\d{1,3}(?:\+\d{1,2})?$/;

  function isIntInRange(val, min, max) {
    if (val === null || val === undefined || val === "") return false;
    const n = Number(val);
    return Number.isInteger(n) && n >= min && n <= max;
  }

  function validateOfficialResult(data, ctx) {
    const errors = [];
    const warnings = [];
    const mid = String(data.id_partido || "").trim();
    if (!/^[1-9]\d*$/.test(mid)) {
      errors.push("El ID de partido debe ser un entero positivo.");
    }
    if (!isIntInRange(data.goles_local, 0, 99) || !isIntInRange(data.goles_visitante, 0, 99)) {
      errors.push("Los goles del resultado oficial deben ser enteros entre 0 y 99.");
    }
    if (ctx && ctx.existingMatchOverride && ctx.existingMatchOverride.score) {
      errors.push(
        `Conflicto: el partido ${mid} define 'score' en overrides/matches/${mid}.json. ` +
          "Elimina 'score' del parche antes de fijar resultado oficial."
      );
    }
    if (ctx && ctx.knownMatchIds && !ctx.knownMatchIds.has(mid)) {
      warnings.push(
        `El ID ${mid} no figura todavía en SQLite (permitido para partidos sin izvestaj en Comet).`
      );
    }
    return { ok: errors.length === 0, errors, warnings };
  }

  function validatePenaltyResult(data, ctx) {
    const errors = [];
    const warnings = [];
    const mid = String(data.id_partido || "").trim();
    if (!/^[1-9]\d*$/.test(mid)) {
      errors.push("El ID de partido debe ser un entero positivo.");
    }
    if (!isIntInRange(data.penales_local, 0, 50) || !isIntInRange(data.penales_visitante, 0, 50)) {
      errors.push("Los goles de la tanda de penaltis deben ser enteros entre 0 y 50.");
    } else if (Number(data.penales_local) === Number(data.penales_visitante)) {
      errors.push("Los penaltis de local y visitante deben ser distintos entre sí.");
    }
    const hasGl = data.goles_local !== null && data.goles_local !== undefined && data.goles_local !== "";
    const hasGv = data.goles_visitante !== null && data.goles_visitante !== undefined && data.goles_visitante !== "";
    if (hasGl !== hasGv) {
      errors.push("Si indicas goles en penalty_results.txt, rellena tanto local como visitante.");
    } else if (hasGl && hasGv) {
      if (!isIntInRange(data.goles_local, 0, 99) || !isIntInRange(data.goles_visitante, 0, 99)) {
        errors.push("Los goles deben ser enteros entre 0 y 99.");
      } else if (Number(data.goles_local) !== Number(data.goles_visitante)) {
        warnings.push("Los goles reglamentarios no están empatados; confirma si hubo tanda de penaltis.");
      }
    }
    if (ctx && ctx.officialIds && ctx.officialIds.has(mid) && hasGl) {
      warnings.push(
        `El partido ${mid} también figura en official_results.txt; penalty_results prevalece en los goles.`
      );
    }
    return { ok: errors.length === 0, errors, warnings };
  }

  function validateEventsAndLineups(payload, errors, warnings) {
    // Lineups unique dorsal per side
    const checkLineups = (items) => {
      const seen = { L: new Set(), V: new Set() };
      for (const item of items) {
        if (!item.nombre || !String(item.nombre).trim()) {
          errors.push("Todas las jugadoras en alineación deben tener nombre.");
        }
        if (item.side !== "L" && item.side !== "V") {
          errors.push(`Side no válido en alineación: ${item.side}`);
          continue;
        }
        if (item.dorsal !== null && item.dorsal !== undefined && item.dorsal !== "") {
          if (!isIntInRange(item.dorsal, 0, 99)) {
            errors.push(`Dorsal fuera de rango (0-99): ${item.dorsal}`);
          } else {
            const d = Number(item.dorsal);
            if (seen[item.side].has(d)) {
              errors.push(`Dorsal duplicado (${d}) en el equipo ${item.side === "L" ? "local" : "visitante"}.`);
            }
            seen[item.side].add(d);
          }
        }
      }
    };

    const checkGoals = (items) => {
      let cL = 0;
      let cV = 0;
      for (const g of items) {
        if (!g.jugadora || !String(g.jugadora).trim()) {
          errors.push("Todos los goles deben indicar jugadora.");
        }
        if (g.minuto !== null && g.minuto !== undefined && String(g.minuto).trim() !== "") {
          const m = String(g.minuto).trim().replace(/'$/, "");
          if (!RE_MINUTE.test(m)) {
            errors.push(`Formato de minuto no válido en gol: '${g.minuto}' (usa p. ej. 34 o 90+2).`);
          }
        }
        if (!["Normal", "Penal", "Autogol"].includes(g.tipo || "Normal")) {
          errors.push(`Tipo de gol no válido: ${g.tipo}`);
        }
        const isOg = g.tipo === "Autogol";
        if (g.side === "L") {
          if (isOg) cV += 1;
          else cL += 1;
        } else if (g.side === "V") {
          if (isOg) cL += 1;
          else cV += 1;
        }
      }
      return { cL, cV };
    };

    const checkCards = (items) => {
      for (const c of items) {
        if (!c.jugadora || !String(c.jugadora).trim()) {
          errors.push("Todas las tarjetas deben indicar jugadora.");
        }
        if (c.minuto !== null && c.minuto !== undefined && String(c.minuto).trim() !== "") {
          const m = String(c.minuto).trim().replace(/'$/, "");
          const up = m.toUpperCase();
          if (up !== "BM" && up !== "DB" && up !== "HT" && up !== "DPS" && up !== "PSO" && up !== "AM" && !RE_MINUTE.test(m)) {
            errors.push(`Formato de minuto no válido en tarjeta: '${c.minuto}' (usa p. ej. 55, 90+1, BM, DB, DPS o AM).`);
          }
        }
        if (!["Amarilla", "Roja", "Doble Amarilla"].includes(c.tipo)) {
          errors.push(`Tipo de tarjeta no válido: ${c.tipo}`);
        }
      }
    };

    const checkSubs = (items) => {
      for (const s of items) {
        if (s.minuto !== null && s.minuto !== undefined && String(s.minuto).trim() !== "") {
          const m = String(s.minuto).trim().replace(/'$/, "");
          if (!RE_MINUTE.test(m)) {
            errors.push(`Formato de minuto no válido en cambio: '${s.minuto}'.`);
          }
        }
      }
    };

    const checkPenalties = (items) => {
      let pL = 0;
      let pV = 0;
      for (const p of items) {
        if (!p.jugadora || !String(p.jugadora).trim()) {
          errors.push("Todos los lanzamientos de tanda deben indicar jugadora.");
        }
        if (p.side !== "L" && p.side !== "V") {
          errors.push(`Equipo no válido en tanda de penaltis: ${p.side}`);
        }
        if (!["Gol", "Fallado"].includes(p.resultado || "Gol")) {
          errors.push(`Resultado no válido en tanda de penaltis: ${p.resultado}`);
        }
        if ((p.resultado || "Gol") === "Gol") {
          if (p.side === "L") pL += 1;
          else if (p.side === "V") pV += 1;
        }
      }
      return { pL, pV };
    };

    if (Array.isArray(payload.lineups)) {
      checkLineups(payload.lineups);
    } else if (payload.lineups && payload.lineups.mode === "replace" && Array.isArray(payload.lineups.items)) {
      checkLineups(payload.lineups.items);
    } else if (payload.lineups && Array.isArray(payload.lineups.add)) {
      checkLineups(payload.lineups.add);
    }

    let goalCounts = null;
    if (Array.isArray(payload.goals)) {
      goalCounts = checkGoals(payload.goals);
    } else if (payload.goals && payload.goals.mode === "replace" && Array.isArray(payload.goals.items)) {
      goalCounts = checkGoals(payload.goals.items);
    } else if (payload.goals && Array.isArray(payload.goals.add)) {
      checkGoals(payload.goals.add);
    }

    if (Array.isArray(payload.cards)) {
      checkCards(payload.cards);
    } else if (payload.cards && payload.cards.mode === "replace" && Array.isArray(payload.cards.items)) {
      checkCards(payload.cards.items);
    } else if (payload.cards && Array.isArray(payload.cards.add)) {
      checkCards(payload.cards.add);
    }

    if (Array.isArray(payload.substitutions)) {
      checkSubs(payload.substitutions);
    } else if (
      payload.substitutions &&
      payload.substitutions.mode === "replace" &&
      Array.isArray(payload.substitutions.items)
    ) {
      checkSubs(payload.substitutions.items);
    }

    if (Array.isArray(payload.penalties)) {
      checkPenalties(payload.penalties);
    } else if (payload.penalties && payload.penalties.mode === "replace" && Array.isArray(payload.penalties.items)) {
      checkPenalties(payload.penalties.items);
    }

    // Score vs goals coherence warning
    const gl = payload.score ? payload.score.goles_local : payload.goles_local;
    const gv = payload.score ? payload.score.goles_visitante : payload.goles_visitante;
    if (
      goalCounts &&
      gl !== null &&
      gl !== undefined &&
      gv !== null &&
      gv !== undefined &&
      (goalCounts.cL !== Number(gl) || goalCounts.cV !== Number(gv))
    ) {
      warnings.push(
        `Coherencia de goles: el marcador indica ${gl}-${gv} pero los goles declarados suman ${goalCounts.cL}-${goalCounts.cV}.`
      );
    }
  }

  function validateMatchOverride(payload, ctx) {
    const errors = [];
    const warnings = [];
    if (!payload || typeof payload !== "object") {
      return { ok: false, errors: ["Parche vacío o no válido."], warnings };
    }
    if (payload.schema !== 1) errors.push("El campo 'schema' debe ser 1.");
    if (!isIntInRange(payload.id_partido, 1, 9999999999)) {
      errors.push("El campo 'id_partido' debe ser un entero positivo.");
    }
    if (!payload.reason || !String(payload.reason).trim()) {
      errors.push("Debes indicar el motivo ('reason') de la corrección.");
    }
    if (payload.match) {
      if (payload.match.fecha && !RE_DATE.test(payload.match.fecha)) {
        errors.push("La fecha debe tener formato dd.mm.yyyy.");
      }
      if (payload.match.hora && !RE_TIME.test(payload.match.hora)) {
        errors.push("La hora debe tener formato HH:MM.");
      }
    }
    if (payload.score) {
      const mid = String(payload.id_partido);
      if (ctx && ctx.officialIds && ctx.officialIds.has(mid)) {
        errors.push(
          `Conflicto: el partido ${mid} figura en official_results.txt; no puedes definir 'score' también en overrides/matches/${mid}.json.`
        );
      }
      for (const k of ["goles_local", "goles_visitante", "penales_local", "penales_visitante"]) {
        if (payload.score[k] !== null && payload.score[k] !== undefined && !isIntInRange(payload.score[k], 0, 99)) {
          errors.push(`Valor no válido en score.${k}: ${payload.score[k]}`);
        }
      }
    }
    validateEventsAndLineups(payload, errors, warnings);
    return { ok: errors.length === 0, errors, warnings };
  }

  function validateManualMatch(payload, ctx) {
    const errors = [];
    const warnings = [];
    if (!payload || typeof payload !== "object") {
      return { ok: false, errors: ["Payload de partido manual no válido."], warnings };
    }
    if (payload.schema !== 1) errors.push("El campo 'schema' debe ser 1.");
    if (!isIntInRange(payload.id_partido, 900000000, 9999999999)) {
      errors.push("El ID sintético de un partido manual debe ser >= 900000000.");
    }
    if (!payload.reason || !String(payload.reason).trim()) {
      errors.push("Debes indicar el motivo ('reason') del alta manual.");
    }
    for (const req of ["competicion_nombre", "competicion_temporada", "jornada", "local", "visitante"]) {
      if (!payload[req] || !String(payload[req]).trim()) {
        errors.push(`El campo '${req}' es obligatorio.`);
      }
    }
    if (payload.local && payload.visitante && payload.local.trim() === payload.visitante.trim()) {
      errors.push("El equipo local y el visitante no pueden ser el mismo club.");
    }
    if (payload.fecha && !RE_DATE.test(payload.fecha)) {
      errors.push("La fecha debe tener formato dd.mm.yyyy.");
    }
    if (payload.hora && !RE_TIME.test(payload.hora)) {
      errors.push("La hora debe tener formato HH:MM.");
    }
    if (ctx && ctx.knownClubs && payload.local && !ctx.knownClubs.has(payload.local)) {
      warnings.push(`El club local '${payload.local}' no figura entre los clubes canónicos conocidos.`);
    }
    if (ctx && ctx.knownClubs && payload.visitante && !ctx.knownClubs.has(payload.visitante)) {
      warnings.push(`El club visitante '${payload.visitante}' no figura entre los clubes canónicos conocidos.`);
    }
    validateEventsAndLineups(payload, errors, warnings);
    return { ok: errors.length === 0, errors, warnings };
  }

  function validateSanction(data, ctx) {
    const errors = [];
    const warnings = [];
    if (!data.competicion_nombre || !String(data.competicion_nombre).trim()) {
      errors.push("Indica la competición.");
    }
    if (!data.competicion_temporada || !/^\d{2}\/\d{2}$/.test(String(data.competicion_temporada).trim())) {
      errors.push("La temporada debe tener formato AA/AA (p. ej. 26/27).");
    }
    if (!data.equipo || !String(data.equipo).trim()) {
      errors.push("Indica el equipo sancionado.");
    } else if (ctx && ctx.knownClubs && !ctx.knownClubs.has(data.equipo.trim())) {
      warnings.push(`El club '${data.equipo}' no coincide exactamente con un nombre canónico.`);
    }
    if (!isIntInRange(data.puntos_deducidos, 1, 99)) {
      errors.push("Los puntos deducidos deben ser un entero positivo (1-99).");
    }
    return { ok: errors.length === 0, errors, warnings };
  }

  function validateWithdrawalRule(data) {
    const errors = [];
    const warnings = [];
    if (!data.club || !String(data.club).trim()) errors.push("Indica el club retirado.");
    if (!data.competicion || !String(data.competicion).trim()) {
      errors.push("Indica la competición (tal como aparece en los partidos, p. ej. 'Прва ЖФЛ 26/27').");
    }
    if (!isIntInRange(data.jornada_inicio, 1, 60)) {
      errors.push("La jornada de inicio debe ser un entero >= 1.");
    }
    return { ok: errors.length === 0, errors, warnings };
  }

  function validateCancelledCompetition(data, ctx) {
    const errors = [];
    const warnings = [];
    const cid = String(data.competicion_id || "").trim();
    if (!cid) {
      errors.push("Selecciona un competicion_id.");
    } else if (ctx && ctx.knownCompIds && !ctx.knownCompIds.has(cid)) {
      errors.push(`El competicion_id '${cid}' no existe en el catálogo actual.`);
    }
    return { ok: errors.length === 0, errors, warnings };
  }

  function validateConversion(data) {
    const errors = [];
    const warnings = [];
    const orig = String(data.original || "").trim();
    const corr = String(data.corregido || "").trim();
    if (!orig) errors.push("Indica el texto original.");
    if (!corr) errors.push("Indica el texto corregido.");
    if (orig && corr && orig === corr) {
      warnings.push("El valor original y el corregido son idénticos.");
    }
    return { ok: errors.length === 0, errors, warnings };
  }

  function validateQuadCorrection(data) {
    const errors = [];
    const warnings = [];
    if (!String(data.original_mk || "").trim()) errors.push("Indica el nombre original en macedonio (original_mk).");
    if (!String(data.latin_sq || "").trim()) errors.push("Indica la forma en albanés (latin_sq).");
    if (!String(data.latin_es || "").trim()) errors.push("Indica la forma en español (latin_es).");
    if (!String(data.latin_en || "").trim()) errors.push("Indica la forma en inglés (latin_en).");
    return { ok: errors.length === 0, errors, warnings };
  }

  function validateIdRange(data, ctx) {
    const errors = [];
    const warnings = [];
    const start = Number(data.start);
    const end = Number(data.end);
    if (!Number.isInteger(start) || start <= 0) {
      errors.push("El ID inicial debe ser un entero positivo.");
    }
    if (!Number.isInteger(end) || end <= 0) {
      errors.push("El ID final debe ser un entero positivo.");
    }
    if (Number.isInteger(start) && Number.isInteger(end) && start > end) {
      errors.push("El ID inicial no puede ser mayor que el ID final.");
    }
    if (Number.isInteger(start) && Number.isInteger(end) && end >= start && end - start > 1000) {
      warnings.push(`El rango cubre ${end - start + 1} IDs; confirma que no haya un dígito de más.`);
    }
    if (ctx && Array.isArray(ctx.existingRanges)) {
      if (ctx.existingRanges.some((r) => r.start === start && r.end === end)) {
        warnings.push(`El rango ${start},${end} ya existe en rangos_ids.txt.`);
      }
    }
    return { ok: errors.length === 0, errors, warnings };
  }

  function validatePersonLinkExclude(data) {
    const errors = [];
    const warnings = [];
    const nm = String(data.nombre_mk || "").trim();
    const pt = String(data.pair_type || "all").trim().toLowerCase();
    if (!nm) errors.push("Indica el nombre completo en macedonio (nombre_mk).");
    if (!["all", "player_staff", "player_referee", "referee_staff"].includes(pt)) {
      errors.push(`Tipo de cruce no válido: ${pt}`);
    }
    return { ok: errors.length === 0, errors, warnings };
  }

  function validateCity(data) {
    const errors = [];
    const warnings = [];
    if (!String(data.mk || "").trim()) errors.push("Indica el nombre en macedonio (mk).");
    if (!String(data.sq || "").trim()) errors.push("Indica el nombre en albanés (sq).");
    if (!String(data.es || "").trim()) errors.push("Indica el nombre en español (es).");
    if (!String(data.en || "").trim()) errors.push("Indica el nombre en inglés (en).");
    return { ok: errors.length === 0, errors, warnings };
  }

  function validateClubContinuity(data) {
    const errors = [];
    const warnings = [];
    const oldNm = String(data.old_name || "").trim();
    const newNm = String(data.new_name || "").trim();
    const sFrom = String(data.season_from || "").trim();
    if (!oldNm) errors.push("Indica el nombre anterior del club.");
    if (!newNm) errors.push("Indica el nombre nuevo del club.");
    if (oldNm && newNm && oldNm === newNm) errors.push("El nombre anterior y el nuevo no pueden coincidir.");
    if (!/^\d{2}\/\d{2}$/.test(sFrom)) errors.push("La temporada debe tener formato AA/AA (p. ej. 24/25).");
    return { ok: errors.length === 0, errors, warnings };
  }

  function validateClassificationStyle(data) {
    const errors = [];
    const warnings = [];
    if (!String(data.competicion || "").trim()) errors.push("Indica la competición y temporada (ej. Прва ЖФЛ 26/27).");
    if (!isIntInRange(data.puesto, 1, 30)) errors.push("El puesto debe ser un entero entre 1 y 30.");
    if (!/^#[0-9a-fA-F]{6}$/.test(String(data.color || "").trim())) {
      errors.push("El color debe ser hexadecimal #RRGGBB (ej. #008000).");
    }
    if (!String(data.texto_key || "").trim()) errors.push("Indica la clave de leyenda (ej. legend_champions_league).");
    return { ok: errors.length === 0, errors, warnings };
  }

  function validateStadiumCoord(data) {
    const errors = [];
    const warnings = [];
    if (!String(data.estadio_mk || "").trim()) {
      errors.push("Indica el nombre canónico del estadio en macedonio (estadio_mk).");
    }
    const lat = Number(data.lat);
    const lng = Number(data.lng);
    if (data.lat === "" || data.lat === null || data.lat === undefined || !Number.isFinite(lat) || lat < -90 || lat > 90) {
      errors.push("La latitud debe ser un número válido entre -90 y 90 (ej. 41.020283).");
    }
    if (data.lng === "" || data.lng === null || data.lng === undefined || !Number.isFinite(lng) || lng < -180 || lng > 180) {
      errors.push("La longitud debe ser un número válido entre -180 y 180 (ej. 21.337786).");
    }
    if (Number.isFinite(lat) && Number.isFinite(lng) && (lat < 40.5 || lat > 42.6 || lng < 20.2 || lng > 23.2)) {
      warnings.push("Las coordenadas quedan fuera del rectángulo habitual de Macedonia; comprueba latitud y longitud.");
    }
    return { ok: errors.length === 0, errors, warnings };
  }

  return {
    RE_DATE,
    RE_TIME,
    RE_MINUTE,
    validateOfficialResult,
    validatePenaltyResult,
    validateMatchOverride,
    validateManualMatch,
    validateSanction,
    validateWithdrawalRule,
    validateCancelledCompetition,
    validateConversion,
    validateNameCorrection: validateQuadCorrection,
    validateEntityCorrection: validateQuadCorrection,
    validateIdRange,
    validatePersonLinkExclude,
    validateCity,
    validateClubContinuity,
    validateClassificationStyle,
    validateStadiumCoord,
  };
});
