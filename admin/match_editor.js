/* Visual form-based match editor & smart MatchOverride / ManualMatch builder.
 * Zero third-party dependencies, strict CSP safe (no inline JS/CSS), works in browser and Node.js.
 */

(function (root, factory) {
  const api = factory();
  if (typeof module === "object" && module.exports) {
    module.exports = api;
  } else {
    root.ZfMatchEditor = api;
  }
})(typeof globalThis !== "undefined" ? globalThis : this, function () {
  "use strict";

  const REFEREE_FIELDS = [
    { key: "arbitro_principal_nombre", label: "Árbitro principal", roleMk: "Главен судија" },
    { key: "arbitro_asist_1_nombre", label: "Asistente 1", roleMk: "1. асистент судија" },
    { key: "arbitro_asist_2_nombre", label: "Asistente 2", roleMk: "2. асистент судија" },
    { key: "arbitro_asist_4_nombre", label: "4.º árbitro", roleMk: "Четврти судија" },
    { key: "delegado_nombre", label: "Delegado", roleMk: "Делегат" },
    { key: "kontrolor", label: "Observador (kontrolor)", roleMk: "Контролор" },
    { key: "var_1_nombre", label: "VAR 1", roleMk: "ВАР 1" },
    { key: "var_2_nombre", label: "VAR 2", roleMk: "ВАР 2" },
    { key: "var_3_nombre", label: "VAR 3", roleMk: "ВАР 3" },
  ];

  const STAFF_ROLES = [
    { value: "head_coach", label: "Entrenador/a principal (head_coach)" },
    { value: "assistant_coach", label: "Entrenador/a asistente (assistant_coach)" },
    { value: "goalkeeper_coach", label: "Entrenador/a de porteras (goalkeeper_coach)" },
    { value: "fitness_coach", label: "Preparador/a físico (fitness_coach)" },
    { value: "doctor", label: "Médico (doctor)" },
    { value: "physiotherapist", label: "Fisioterapeuta (physiotherapist)" },
    { value: "representative", label: "Representante (representative)" },
  ];

  function deepClone(obj) {
    return JSON.parse(JSON.stringify(obj));
  }

  function toOptInt(val) {
    if (val === null || val === undefined || val === "") return null;
    const n = Number(val);
    return Number.isInteger(n) ? n : null;
  }

  function cleanStr(val) {
    return val === null || val === undefined ? "" : String(val).trim();
  }

  function createEmptyEditorState() {
    const refs = {};
    for (const f of REFEREE_FIELDS) refs[f.key] = "";
    return {
      match: {
        fecha: "",
        hora: "",
        estadio: "",
        local: "",
        visitante: "",
        jornada: "",
        es_programado: false,
        es_cancelado: false,
      },
      score: {
        goles_local: null,
        goles_visitante: null,
        penales_local: null,
        penales_visitante: null,
      },
      goals: [],
      cards: [],
      lineups: [],
      substitutions: [],
      referees: refs,
      staff: [],
    };
  }

  function normalizeEditorState(src) {
    const base = createEmptyEditorState();
    if (!src || typeof src !== "object") return base;
    if (src.match) {
      base.match = {
        fecha: cleanStr(src.match.fecha),
        hora: cleanStr(src.match.hora),
        estadio: cleanStr(src.match.estadio),
        local: cleanStr(src.match.local),
        visitante: cleanStr(src.match.visitante),
        jornada: cleanStr(src.match.jornada),
        es_programado: Boolean(src.match.es_programado),
        es_cancelado: Boolean(src.match.es_cancelado),
      };
    }
    if (src.score) {
      base.score = {
        goles_local: toOptInt(src.score.goles_local),
        goles_visitante: toOptInt(src.score.goles_visitante),
        penales_local: toOptInt(src.score.penales_local),
        penales_visitante: toOptInt(src.score.penales_visitante),
      };
    }
    base.goals = (src.goals || []).map((g) => ({
      side: g.side === "V" ? "V" : "L",
      jugadora: cleanStr(g.jugadora),
      minuto: cleanStr(g.minuto),
      dorsal: toOptInt(g.dorsal),
      tipo: ["Normal", "Penal", "Autogol"].includes(g.tipo) ? g.tipo : "Normal",
    }));
    base.cards = (src.cards || []).map((c) => {
      const mRaw = cleanStr(c.minuto);
      const mUp = mRaw.toUpperCase();
      const normMin = mUp === "AM" ? "AM" : mUp === "DB" || mUp === "HT" ? "DB" : mRaw;
      return {
        side: c.side === "V" ? "V" : "L",
        jugadora: cleanStr(c.jugadora),
        minuto: normMin,
        dorsal: toOptInt(c.dorsal),
        tipo: ["Amarilla", "Roja", "Doble Amarilla"].includes(c.tipo) ? c.tipo : "Amarilla",
      };
    });
    base.lineups = (src.lineups || []).map((l) => ({
      side: l.side === "V" ? "V" : "L",
      nombre: cleanStr(l.nombre),
      dorsal: toOptInt(l.dorsal),
      rol: l.rol === "Suplente" ? "Suplente" : "Titular",
      es_portera: Boolean(l.es_portera),
      es_capitana: Boolean(l.es_capitana),
    }));
    base.substitutions = (src.substitutions || []).map((s) => ({
      side: s.side === "V" ? "V" : "L",
      minuto: cleanStr(s.minuto),
      entra_nombre: cleanStr(s.entra_nombre),
      entra_dorsal: toOptInt(s.entra_dorsal),
      sale_nombre: cleanStr(s.sale_nombre),
      sale_dorsal: toOptInt(s.sale_dorsal),
    }));
    for (const f of REFEREE_FIELDS) {
      base.referees[f.key] = cleanStr(src.referees && src.referees[f.key]);
    }
    base.staff = (src.staff || []).map((st) => ({
      side: st.side === "V" ? "V" : "L",
      rol: cleanStr(st.rol) || "head_coach",
      nombre: cleanStr(st.nombre),
    }));
    return base;
  }

  function _cleanGoalItem(g) {
    const out = { side: g.side, jugadora: cleanStr(g.jugadora), tipo: g.tipo || "Normal" };
    if (cleanStr(g.minuto)) out.minuto = cleanStr(g.minuto);
    if (toOptInt(g.dorsal) !== null) out.dorsal = toOptInt(g.dorsal);
    return out;
  }

  function _cleanCardItem(c) {
    const out = { side: c.side, jugadora: cleanStr(c.jugadora), tipo: c.tipo || "Amarilla" };
    const m = cleanStr(c.minuto);
    if (m) {
      const up = m.toUpperCase();
      out.minuto = up === "AM" ? "AM" : up === "DB" || up === "HT" ? "DB" : m;
    }
    if (toOptInt(c.dorsal) !== null) out.dorsal = toOptInt(c.dorsal);
    return out;
  }

  function _cleanLineupItem(l) {
    const out = {
      side: l.side,
      nombre: cleanStr(l.nombre),
      rol: l.rol === "Suplente" ? "Suplente" : "Titular",
      es_portera: Boolean(l.es_portera),
      es_capitana: Boolean(l.es_capitana),
    };
    if (toOptInt(l.dorsal) !== null) out.dorsal = toOptInt(l.dorsal);
    return out;
  }

  function _cleanSubItem(s) {
    const out = { side: s.side };
    if (cleanStr(s.minuto)) out.minuto = cleanStr(s.minuto);
    if (cleanStr(s.entra_nombre)) out.entra_nombre = cleanStr(s.entra_nombre);
    if (toOptInt(s.entra_dorsal) !== null) out.entra_dorsal = toOptInt(s.entra_dorsal);
    if (cleanStr(s.sale_nombre)) out.sale_nombre = cleanStr(s.sale_nombre);
    if (toOptInt(s.sale_dorsal) !== null) out.sale_dorsal = toOptInt(s.sale_dorsal);
    return out;
  }

  function _cleanStaffItem(st) {
    return { side: st.side, rol: cleanStr(st.rol) || "head_coach", nombre: cleanStr(st.nombre) };
  }

  function _buildRefereesObject(refs) {
    const out = {};
    const deleg = [];
    for (const f of REFEREE_FIELDS) {
      const val = cleanStr(refs && refs[f.key]);
      if (val) {
        out[f.key] = val;
        deleg.push({ rol: f.roleMk, nombre: val });
      }
    }
    if (deleg.length) out.oficiales_delegacion = deleg;
    return Object.keys(out).length ? out : null;
  }

  /**
   * Build a minimal, schema-valid MatchOverride containing ONLY sections modified
   * relative to `initial` (or already present in `existingOverride`).
   */
  function buildMatchOverridePayload({
    id_partido,
    reason,
    base_payload_hash,
    initial,
    current,
    existingOverride,
    hasOfficialResult,
  }) {
    const init = normalizeEditorState(initial);
    const cur = normalizeEditorState(current);
    const prev = existingOverride || {};
    const changedSections = [];

    const payload = {
      schema: 1,
      id_partido: Number(id_partido),
      reason: cleanStr(reason),
    };
    if (base_payload_hash) {
      payload.base_payload_hash = base_payload_hash.startsWith("sha256:")
        ? base_payload_hash
        : `sha256:${base_payload_hash}`;
    }

    // 1. Match metadata fields
    const matchPatch = {};
    const prevMatch = prev.match || {};
    for (const k of ["fecha", "hora", "estadio", "local", "visitante", "jornada"]) {
      if (cur.match[k] !== init.match[k] || prevMatch[k] !== undefined) {
        if (cur.match[k] !== "") matchPatch[k] = cur.match[k];
      }
    }
    for (const bk of ["es_programado", "es_cancelado"]) {
      if (cur.match[bk] !== init.match[bk] || prevMatch[bk] !== undefined) {
        matchPatch[bk] = Boolean(cur.match[bk]);
      }
    }
    if (Object.keys(matchPatch).length) {
      payload.match = matchPatch;
      changedSections.push("Datos del partido");
    }

    // 2. Score fields (guarded when official_results.txt owns the score)
    const scorePatch = {};
    const prevScore = prev.score || {};
    for (const k of ["goles_local", "goles_visitante", "penales_local", "penales_visitante"]) {
      const changed = cur.score[k] !== init.score[k];
      if ((changed || prevScore[k] !== undefined) && cur.score[k] !== null) {
        if (hasOfficialResult && !changed && prevScore[k] === undefined) continue;
        scorePatch[k] = cur.score[k];
      }
    }
    if (Object.keys(scorePatch).length) {
      payload.score = scorePatch;
      changedSections.push("Marcador");
    }

    // 3. Goals
    const goalsChanged = JSON.stringify(cur.goals) !== JSON.stringify(init.goals);
    if (goalsChanged || prev.goals) {
      payload.goals = { mode: "replace", items: cur.goals.map(_cleanGoalItem) };
      changedSections.push(`Goles (${cur.goals.length})`);
    }

    // 4. Cards
    const cardsChanged = JSON.stringify(cur.cards) !== JSON.stringify(init.cards);
    if (cardsChanged || prev.cards) {
      payload.cards = { mode: "replace", items: cur.cards.map(_cleanCardItem) };
      changedSections.push(`Tarjetas (${cur.cards.length})`);
    }

    // 5. Lineups
    const lineupsChanged = JSON.stringify(cur.lineups) !== JSON.stringify(init.lineups);
    if (lineupsChanged || prev.lineups) {
      payload.lineups = { mode: "replace", items: cur.lineups.map(_cleanLineupItem) };
      changedSections.push(`Alineaciones (${cur.lineups.length})`);
    }

    // 6. Substitutions
    const subsChanged = JSON.stringify(cur.substitutions) !== JSON.stringify(init.substitutions);
    if (subsChanged || prev.substitutions) {
      payload.substitutions = { mode: "replace", items: cur.substitutions.map(_cleanSubItem) };
      changedSections.push(`Cambios (${cur.substitutions.length})`);
    }

    // 7. Referees
    const refsChanged = JSON.stringify(cur.referees) !== JSON.stringify(init.referees);
    if (refsChanged || prev.referees) {
      const refObj = _buildRefereesObject(cur.referees);
      if (refObj) {
        payload.referees = refObj;
        changedSections.push("Árbitros");
      }
    }

    // 8. Staff
    const staffChanged = JSON.stringify(cur.staff) !== JSON.stringify(init.staff);
    if (staffChanged || prev.staff) {
      payload.staff = { mode: "replace", items: cur.staff.map(_cleanStaffItem) };
      changedSections.push(`Cuerpo técnico (${cur.staff.length})`);
    }

    return { payload, changedSections };
  }

  function buildManualMatchPayload({
    id_partido,
    reason,
    competicion_nombre,
    competicion_temporada,
    current,
  }) {
    const cur = normalizeEditorState(current);
    const payload = {
      schema: 1,
      id_partido: Number(id_partido),
      reason: cleanStr(reason),
      competicion_nombre: cleanStr(competicion_nombre),
      competicion_temporada: cleanStr(competicion_temporada),
      jornada: cur.match.jornada,
      local: cur.match.local,
      visitante: cur.match.visitante,
      es_programado: Boolean(cur.match.es_programado),
      es_cancelado: Boolean(cur.match.es_cancelado),
    };
    if (cur.match.fecha) payload.fecha = cur.match.fecha;
    if (cur.match.hora) payload.hora = cur.match.hora;
    if (cur.match.estadio) payload.estadio = cur.match.estadio;
    if (cur.score.goles_local !== null) payload.goles_local = cur.score.goles_local;
    if (cur.score.goles_visitante !== null) payload.goles_visitante = cur.score.goles_visitante;
    if (cur.score.penales_local !== null) payload.penales_local = cur.score.penales_local;
    if (cur.score.penales_visitante !== null) payload.penales_visitante = cur.score.penales_visitante;
    if (cur.goals.length) payload.goals = cur.goals.map(_cleanGoalItem);
    if (cur.cards.length) payload.cards = cur.cards.map(_cleanCardItem);
    if (cur.lineups.length) payload.lineups = cur.lineups.map(_cleanLineupItem);
    if (cur.substitutions.length) payload.substitutions = cur.substitutions.map(_cleanSubItem);
    const refObj = _buildRefereesObject(cur.referees);
    if (refObj) payload.referees = refObj;
    if (cur.staff.length) payload.staff = cur.staff.map(_cleanStaffItem);
    return payload;
  }

  /* -----------------------------------------------------------------------
   * DOM helpers for browser rendering (100% CSP safe, zero innerHTML)
   * ----------------------------------------------------------------------- */
  function _el(tag, attrs, children) {
    const node = document.createElement(tag);
    if (attrs) {
      for (const [k, v] of Object.entries(attrs)) {
        if (k === "class") node.className = v;
        else if (k === "text") node.textContent = v;
        else if (k === "checked") node.checked = Boolean(v);
        else if (v !== undefined && v !== null) node.setAttribute(k, String(v));
      }
    }
    if (children) {
      for (const c of children) {
        if (c === null || c === undefined) continue;
        node.appendChild(typeof c === "string" ? document.createTextNode(c) : c);
      }
    }
    return node;
  }

  function _clear(node) {
    while (node.firstChild) node.removeChild(node.firstChild);
  }

  function _sideSelect(value, localName, awayName, onChange) {
    const sel = _el("select", { class: "ed-select-side" }, [
      _el("option", { value: "L", text: localName ? `Local (${localName})` : "Local" }),
      _el("option", { value: "V", text: awayName ? `Visitante (${awayName})` : "Visitante" }),
    ]);
    sel.value = value === "V" ? "V" : "L";
    sel.addEventListener("change", () => onChange(sel.value));
    return sel;
  }

  function _lookupDorsal(lineups, side, name) {
    const needle = cleanStr(name).toLowerCase();
    if (!needle) return null;
    const hit = (lineups || []).find(
      (l) => l.side === side && cleanStr(l.nombre).toLowerCase() === needle && l.dorsal !== null
    );
    return hit ? hit.dorsal : null;
  }

  function _syncLineupDatalists(prefix, state, allPlayers) {
    const sides = ["L", "V"];
    for (const side of sides) {
      const id = `${prefix}-dl-${side}`;
      let dl = document.getElementById(id);
      if (!dl) {
        dl = _el("datalist", { id });
        document.body.appendChild(dl);
      }
      _clear(dl);
      const seen = new Set();
      for (const l of state.lineups || []) {
        if (l.side === side && l.nombre && !seen.has(l.nombre)) {
          seen.add(l.nombre);
          dl.appendChild(_el("option", { value: l.nombre }));
        }
      }
      for (const p of allPlayers || []) {
        if (p.name && !seen.has(p.name)) {
          seen.add(p.name);
          dl.appendChild(_el("option", { value: p.name }));
        }
      }
    }
  }

  function renderGoalsEditor(container, { state, prefix, allPlayers, onChange }) {
    _clear(container);
    _syncLineupDatalists(prefix, state, allPlayers);
    const localNm = state.match.local || "Local";
    const awayNm = state.match.visitante || "Visitante";

    // Live tally vs score bar
    let gL = 0;
    let gV = 0;
    for (const g of state.goals) {
      const isOg = g.tipo === "Autogol";
      if (g.side === "L") {
        if (isOg) gV += 1;
        else gL += 1;
      } else {
        if (isOg) gL += 1;
        else gV += 1;
      }
    }
    const sL = state.score.goles_local;
    const sV = state.score.goles_visitante;
    const hasScore = sL !== null && sV !== null;
    const matchesScore = hasScore && gL === Number(sL) && gV === Number(sV);
    const tallyText = hasScore
      ? `Goles en lista: ${gL}–${gV} · Marcador actual: ${sL}–${sV}${matchesScore ? " (coincide)" : " (no coincide)"}`
      : `Goles en lista: ${gL}–${gV}`;

    container.appendChild(
      _el("div", { class: `ed-summary-bar ${hasScore && !matchesScore ? "is-warn" : ""}` }, [
        _el("span", { text: tallyText }),
        (() => {
          const btn = _el("button", { type: "button", class: "btn btn-primary btn-sm", text: "+ Añadir gol" });
          btn.addEventListener("click", () => {
            state.goals.push({ side: "L", jugadora: "", minuto: "", dorsal: null, tipo: "Normal" });
            renderGoalsEditor(container, { state, prefix, allPlayers, onChange });
            onChange();
          });
          return btn;
        })(),
      ])
    );

    if (!state.goals.length) {
      container.appendChild(_el("p", { class: "muted", text: "Sin goles registrados. Pulsa «+ Añadir gol» para añadir uno." }));
      return;
    }

    const tbody = _el("tbody");
    state.goals.forEach((g, idx) => {
      const inpPlayer = _el("input", {
        type: "text",
        value: g.jugadora || "",
        list: `${prefix}-dl-${g.side}`,
        placeholder: "Nombre de la jugadora",
        class: "ed-input-name",
      });
      const inpMin = _el("input", {
        type: "text",
        value: g.minuto || "",
        placeholder: "34 o 90+2",
        class: "ed-input-xs",
      });
      const inpDorsal = _el("input", {
        type: "number",
        min: "0",
        max: "99",
        value: g.dorsal !== null && g.dorsal !== undefined ? String(g.dorsal) : "",
        placeholder: "#",
        class: "ed-input-xs",
      });
      const selTipo = _el("select", null, [
        _el("option", { value: "Normal", text: "Normal" }),
        _el("option", { value: "Penal", text: "Penalti" }),
        _el("option", { value: "Autogol", text: "En propia puerta" }),
      ]);
      selTipo.value = g.tipo || "Normal";

      const selSide = _sideSelect(g.side, localNm, awayNm, (val) => {
        g.side = val;
        inpPlayer.setAttribute("list", `${prefix}-dl-${val}`);
        renderGoalsEditor(container, { state, prefix, allPlayers, onChange });
        onChange();
      });

      inpPlayer.addEventListener("input", () => {
        g.jugadora = inpPlayer.value;
        const foundDorsal = _lookupDorsal(state.lineups, g.side, g.jugadora);
        if (foundDorsal !== null && inpDorsal.value === "") {
          g.dorsal = foundDorsal;
          inpDorsal.value = String(foundDorsal);
        }
        onChange();
      });
      inpMin.addEventListener("input", () => {
        g.minuto = inpMin.value;
        onChange();
      });
      inpDorsal.addEventListener("input", () => {
        g.dorsal = toOptInt(inpDorsal.value);
        onChange();
      });
      selTipo.addEventListener("change", () => {
        g.tipo = selTipo.value;
        renderGoalsEditor(container, { state, prefix, allPlayers, onChange });
        onChange();
      });

      const btnDel = _el("button", { type: "button", class: "btn btn-danger btn-sm", text: "×", title: "Eliminar gol" });
      btnDel.addEventListener("click", () => {
        state.goals.splice(idx, 1);
        renderGoalsEditor(container, { state, prefix, allPlayers, onChange });
        onChange();
      });

      tbody.appendChild(
        _el("tr", null, [
          _el("td", null, [selSide]),
          _el("td", null, [inpPlayer]),
          _el("td", null, [inpMin]),
          _el("td", null, [inpDorsal]),
          _el("td", null, [selTipo]),
          _el("td", null, [btnDel]),
        ])
      );
    });

    container.appendChild(
      _el("div", { class: "table-wrap" }, [
        _el("table", null, [
          _el("thead", null, [
            _el("tr", null, [
              _el("th", { text: "Equipo de la jugadora" }),
              _el("th", { text: "Goleadora" }),
              _el("th", { text: "Min." }),
              _el("th", { text: "Dorsal" }),
              _el("th", { text: "Tipo" }),
              _el("th", { text: "" }),
            ]),
          ]),
          tbody,
        ]),
      ])
    );
  }

  function renderCardsEditor(container, { state, prefix, allPlayers, onChange }) {
    _clear(container);
    _syncLineupDatalists(prefix, state, allPlayers);
    const localNm = state.match.local || "Local";
    const awayNm = state.match.visitante || "Visitante";

    container.appendChild(
      _el("div", { class: "ed-summary-bar" }, [
        _el("span", { text: `Total tarjetas: ${state.cards.length}` }),
        (() => {
          const btn = _el("button", { type: "button", class: "btn btn-primary btn-sm", text: "+ Añadir tarjeta" });
          btn.addEventListener("click", () => {
            state.cards.push({ side: "L", jugadora: "", minuto: "", dorsal: null, tipo: "Amarilla" });
            renderCardsEditor(container, { state, prefix, allPlayers, onChange });
            onChange();
          });
          return btn;
        })(),
      ])
    );

    if (!state.cards.length) {
      container.appendChild(_el("p", { class: "muted", text: "Sin tarjetas registradas." }));
      return;
    }

    const tbody = _el("tbody");
    state.cards.forEach((c, idx) => {
      const inpPlayer = _el("input", {
        type: "text",
        value: c.jugadora || "",
        list: `${prefix}-dl-${c.side}`,
        placeholder: "Nombre de la jugadora",
        class: "ed-input-name",
      });
      const mUp = cleanStr(c.minuto).toUpperCase();
      const isDb = mUp === "DB" || mUp === "HT";
      const isAm = mUp === "AM";
      const inpMin = _el("input", {
        type: "text",
        value: isDb ? "DB" : isAm ? "AM" : c.minuto || "",
        placeholder: "55, DB o AM",
        class: "ed-input-xs",
      });
      const btnDb = _el("button", {
        type: "button",
        class: `btn btn-sm btn-am${isDb ? " is-active" : ""}`,
        text: "DB",
        title: "En el descanso (During Break)",
      });
      const btnAm = _el("button", {
        type: "button",
        class: `btn btn-sm btn-am${isAm ? " is-active" : ""}`,
        text: "AM",
        title: "Después del partido (After Match)",
      });
      const inpDorsal = _el("input", {
        type: "number",
        min: "0",
        max: "99",
        value: c.dorsal !== null && c.dorsal !== undefined ? String(c.dorsal) : "",
        placeholder: "#",
        class: "ed-input-xs",
      });
      const selTipo = _el("select", null, [
        _el("option", { value: "Amarilla", text: "Amarilla" }),
        _el("option", { value: "Doble Amarilla", text: "Doble amarilla" }),
        _el("option", { value: "Roja", text: "Roja directa" }),
      ]);
      selTipo.value = c.tipo || "Amarilla";

      const selSide = _sideSelect(c.side, localNm, awayNm, (val) => {
        c.side = val;
        inpPlayer.setAttribute("list", `${prefix}-dl-${val}`);
        onChange();
      });

      inpPlayer.addEventListener("input", () => {
        c.jugadora = inpPlayer.value;
        const foundDorsal = _lookupDorsal(state.lineups, c.side, c.jugadora);
        if (foundDorsal !== null && inpDorsal.value === "") {
          c.dorsal = foundDorsal;
          inpDorsal.value = String(foundDorsal);
        }
        onChange();
      });
      inpMin.addEventListener("input", () => {
        const val = inpMin.value.trim();
        const up = val.toUpperCase();
        c.minuto = up === "AM" ? "AM" : up === "DB" || up === "HT" ? "DB" : inpMin.value;
        btnDb.classList.toggle("is-active", up === "DB" || up === "HT");
        btnAm.classList.toggle("is-active", up === "AM");
        onChange();
      });
      btnDb.addEventListener("click", () => {
        const curUp = cleanStr(c.minuto).toUpperCase();
        const active = curUp === "DB" || curUp === "HT";
        c.minuto = active ? "" : "DB";
        inpMin.value = c.minuto;
        btnDb.classList.toggle("is-active", !active);
        btnAm.classList.remove("is-active");
        onChange();
      });
      btnAm.addEventListener("click", () => {
        const active = cleanStr(c.minuto).toUpperCase() === "AM";
        c.minuto = active ? "" : "AM";
        inpMin.value = c.minuto;
        btnAm.classList.toggle("is-active", !active);
        btnDb.classList.remove("is-active");
        onChange();
      });
      inpDorsal.addEventListener("input", () => {
        c.dorsal = toOptInt(inpDorsal.value);
        onChange();
      });
      selTipo.addEventListener("change", () => {
        c.tipo = selTipo.value;
        onChange();
      });

      const btnDel = _el("button", { type: "button", class: "btn btn-danger btn-sm", text: "×", title: "Eliminar tarjeta" });
      btnDel.addEventListener("click", () => {
        state.cards.splice(idx, 1);
        renderCardsEditor(container, { state, prefix, allPlayers, onChange });
        onChange();
      });

      tbody.appendChild(
        _el("tr", null, [
          _el("td", null, [selSide]),
          _el("td", null, [inpPlayer]),
          _el("td", null, [_el("div", { class: "ed-min-wrap" }, [inpMin, btnDb, btnAm])]),
          _el("td", null, [inpDorsal]),
          _el("td", null, [selTipo]),
          _el("td", null, [btnDel]),
        ])
      );
    });

    container.appendChild(
      _el("div", { class: "table-wrap" }, [
        _el("table", null, [
          _el("thead", null, [
            _el("tr", null, [
              _el("th", { text: "Equipo" }),
              _el("th", { text: "Jugadora" }),
              _el("th", { text: "Min." }),
              _el("th", { text: "Dorsal" }),
              _el("th", { text: "Tarjeta" }),
              _el("th", { text: "" }),
            ]),
          ]),
          tbody,
        ]),
      ])
    );
  }

  function renderLineupsEditor(container, { state, prefix, allPlayers, onChange }) {
    _clear(container);
    const localNm = state.match.local || "Local";
    const awayNm = state.match.visitante || "Visitante";

    const buildTeamColumn = (side, teamTitle) => {
      const col = _el("div", { class: "ed-lineup-col" });
      const teamRows = state.lineups
        .map((item, idx) => ({ item, idx }))
        .filter((x) => x.item.side === side);
      const starters = teamRows.filter((x) => x.item.rol === "Titular").length;
      const subs = teamRows.length - starters;

      // Detect duplicate dorsals within this side
      const dorsalCounts = new Map();
      for (const { item } of teamRows) {
        if (item.dorsal !== null && item.dorsal !== undefined) {
          dorsalCounts.set(item.dorsal, (dorsalCounts.get(item.dorsal) || 0) + 1);
        }
      }

      col.appendChild(
        _el("div", { class: "ed-summary-bar" }, [
          _el("span", { text: `${teamTitle}: ${starters} tit. · ${subs} sup.` }),
          (() => {
            const btn = _el("button", { type: "button", class: "btn btn-primary btn-sm", text: "+ Jugadora" });
            btn.addEventListener("click", () => {
              state.lineups.push({
                side,
                nombre: "",
                dorsal: null,
                rol: starters < 11 ? "Titular" : "Suplente",
                es_portera: false,
                es_capitana: false,
              });
              renderLineupsEditor(container, { state, prefix, allPlayers, onChange });
              onChange();
            });
            return btn;
          })(),
        ])
      );

      if (!teamRows.length) {
        col.appendChild(_el("p", { class: "muted", text: "Sin alineación registrada." }));
        return col;
      }

      const tbody = _el("tbody");
      for (const { item, idx } of teamRows) {
        const isDup = item.dorsal !== null && (dorsalCounts.get(item.dorsal) || 0) > 1;
        const inpDorsal = _el("input", {
          type: "number",
          min: "0",
          max: "99",
          value: item.dorsal !== null && item.dorsal !== undefined ? String(item.dorsal) : "",
          placeholder: "#",
          class: `ed-input-xs${isDup ? " is-invalid" : ""}`,
        });
        const inpName = _el("input", {
          type: "text",
          value: item.nombre || "",
          list: "dl-players",
          placeholder: "Nombre completo",
          class: "ed-input-name",
        });
        const selRol = _el("select", null, [
          _el("option", { value: "Titular", text: "Tit." }),
          _el("option", { value: "Suplente", text: "Sup." }),
        ]);
        selRol.value = item.rol === "Suplente" ? "Suplente" : "Titular";

        const chkGk = _el("input", { type: "checkbox", checked: item.es_portera, title: "Portera" });
        const chkCap = _el("input", { type: "checkbox", checked: item.es_capitana, title: "Capitana" });

        inpDorsal.addEventListener("input", () => {
          item.dorsal = toOptInt(inpDorsal.value);
          onChange();
        });
        inpName.addEventListener("input", () => {
          item.nombre = inpName.value;
          _syncLineupDatalists(prefix, state, allPlayers);
          onChange();
        });
        selRol.addEventListener("change", () => {
          item.rol = selRol.value;
          renderLineupsEditor(container, { state, prefix, allPlayers, onChange });
          onChange();
        });
        chkGk.addEventListener("change", () => {
          item.es_portera = chkGk.checked;
          onChange();
        });
        chkCap.addEventListener("change", () => {
          item.es_capitana = chkCap.checked;
          onChange();
        });

        const btnDel = _el("button", { type: "button", class: "btn btn-danger btn-sm", text: "×", title: "Quitar jugadora" });
        btnDel.addEventListener("click", () => {
          state.lineups.splice(idx, 1);
          renderLineupsEditor(container, { state, prefix, allPlayers, onChange });
          onChange();
        });

        tbody.appendChild(
          _el("tr", null, [
            _el("td", null, [inpDorsal]),
            _el("td", null, [inpName]),
            _el("td", null, [selRol]),
            _el("td", { class: "ed-center" }, [chkGk]),
            _el("td", { class: "ed-center" }, [chkCap]),
            _el("td", null, [btnDel]),
          ])
        );
      }

      col.appendChild(
        _el("div", { class: "table-wrap" }, [
          _el("table", null, [
            _el("thead", null, [
              _el("tr", null, [
                _el("th", { text: "#" }),
                _el("th", { text: "Jugadora" }),
                _el("th", { text: "Rol" }),
                _el("th", { text: "POR", title: "Portera" }),
                _el("th", { text: "CAP", title: "Capitana" }),
                _el("th", { text: "" }),
              ]),
            ]),
            tbody,
          ]),
        ])
      );
      return col;
    };

    const grid = _el("div", { class: "split-grid" }, [
      buildTeamColumn("L", localNm),
      buildTeamColumn("V", awayNm),
    ]);
    container.appendChild(grid);
  }

  function renderSubsEditor(container, { state, prefix, allPlayers, onChange }) {
    _clear(container);
    _syncLineupDatalists(prefix, state, allPlayers);
    const localNm = state.match.local || "Local";
    const awayNm = state.match.visitante || "Visitante";

    container.appendChild(
      _el("div", { class: "ed-summary-bar" }, [
        _el("span", { text: `Total cambios: ${state.substitutions.length}` }),
        (() => {
          const btn = _el("button", { type: "button", class: "btn btn-primary btn-sm", text: "+ Añadir cambio" });
          btn.addEventListener("click", () => {
            state.substitutions.push({
              side: "L",
              minuto: "",
              entra_nombre: "",
              entra_dorsal: null,
              sale_nombre: "",
              sale_dorsal: null,
            });
            renderSubsEditor(container, { state, prefix, allPlayers, onChange });
            onChange();
          });
          return btn;
        })(),
      ])
    );

    if (!state.substitutions.length) {
      container.appendChild(_el("p", { class: "muted", text: "Sin cambios registrados." }));
      return;
    }

    const tbody = _el("tbody");
    state.substitutions.forEach((s, idx) => {
      const inpMin = _el("input", {
        type: "text",
        value: s.minuto || "",
        placeholder: "60",
        class: "ed-input-xs",
      });
      const inpIn = _el("input", {
        type: "text",
        value: s.entra_nombre || "",
        list: `${prefix}-dl-${s.side}`,
        placeholder: "Jugadora que entra",
        class: "ed-input-name",
      });
      const inpInD = _el("input", {
        type: "number",
        min: "0",
        max: "99",
        value: s.entra_dorsal !== null && s.entra_dorsal !== undefined ? String(s.entra_dorsal) : "",
        placeholder: "#",
        class: "ed-input-xs",
      });
      const inpOut = _el("input", {
        type: "text",
        value: s.sale_nombre || "",
        list: `${prefix}-dl-${s.side}`,
        placeholder: "Jugadora que sale",
        class: "ed-input-name",
      });
      const inpOutD = _el("input", {
        type: "number",
        min: "0",
        max: "99",
        value: s.sale_dorsal !== null && s.sale_dorsal !== undefined ? String(s.sale_dorsal) : "",
        placeholder: "#",
        class: "ed-input-xs",
      });

      const selSide = _sideSelect(s.side, localNm, awayNm, (val) => {
        s.side = val;
        inpIn.setAttribute("list", `${prefix}-dl-${val}`);
        inpOut.setAttribute("list", `${prefix}-dl-${val}`);
        onChange();
      });

      inpMin.addEventListener("input", () => {
        s.minuto = inpMin.value;
        onChange();
      });
      inpIn.addEventListener("input", () => {
        s.entra_nombre = inpIn.value;
        const d = _lookupDorsal(state.lineups, s.side, s.entra_nombre);
        if (d !== null && inpInD.value === "") {
          s.entra_dorsal = d;
          inpInD.value = String(d);
        }
        onChange();
      });
      inpInD.addEventListener("input", () => {
        s.entra_dorsal = toOptInt(inpInD.value);
        onChange();
      });
      inpOut.addEventListener("input", () => {
        s.sale_nombre = inpOut.value;
        const d = _lookupDorsal(state.lineups, s.side, s.sale_nombre);
        if (d !== null && inpOutD.value === "") {
          s.sale_dorsal = d;
          inpOutD.value = String(d);
        }
        onChange();
      });
      inpOutD.addEventListener("input", () => {
        s.sale_dorsal = toOptInt(inpOutD.value);
        onChange();
      });

      const btnDel = _el("button", { type: "button", class: "btn btn-danger btn-sm", text: "×", title: "Eliminar cambio" });
      btnDel.addEventListener("click", () => {
        state.substitutions.splice(idx, 1);
        renderSubsEditor(container, { state, prefix, allPlayers, onChange });
        onChange();
      });

      tbody.appendChild(
        _el("tr", null, [
          _el("td", null, [selSide]),
          _el("td", null, [inpMin]),
          _el("td", null, [inpIn]),
          _el("td", null, [inpInD]),
          _el("td", null, [inpOut]),
          _el("td", null, [inpOutD]),
          _el("td", null, [btnDel]),
        ])
      );
    });

    container.appendChild(
      _el("div", { class: "table-wrap" }, [
        _el("table", null, [
          _el("thead", null, [
            _el("tr", null, [
              _el("th", { text: "Equipo" }),
              _el("th", { text: "Min." }),
              _el("th", { text: "Entra" }),
              _el("th", { text: "#" }),
              _el("th", { text: "Sale" }),
              _el("th", { text: "#" }),
              _el("th", { text: "" }),
            ]),
          ]),
          tbody,
        ]),
      ])
    );
  }

  function renderRefsAndStaffEditor(container, { state, onChange }) {
    _clear(container);
    const localNm = state.match.local || "Local";
    const awayNm = state.match.visitante || "Visitante";

    // 1. Referees grid
    container.appendChild(_el("h3", { text: "Equipo arbitral y delegación" }));
    const refGrid = _el("div", { class: "form-grid" });
    for (const f of REFEREE_FIELDS) {
      const inp = _el("input", {
        type: "text",
        list: "dl-referees",
        value: state.referees[f.key] || "",
        placeholder: f.roleMk,
      });
      inp.addEventListener("input", () => {
        state.referees[f.key] = inp.value;
        onChange();
      });
      refGrid.appendChild(_el("div", { class: "field" }, [_el("label", { text: f.label }), inp]));
    }
    container.appendChild(refGrid);

    // 2. Staff table
    container.appendChild(
      _el("div", { class: "ed-summary-bar" }, [
        _el("strong", { text: `Cuerpo técnico (${state.staff.length})` }),
        (() => {
          const btn = _el("button", { type: "button", class: "btn btn-primary btn-sm", text: "+ Añadir miembro" });
          btn.addEventListener("click", () => {
            state.staff.push({ side: "L", rol: "head_coach", nombre: "" });
            renderRefsAndStaffEditor(container, { state, onChange });
            onChange();
          });
          return btn;
        })(),
      ])
    );

    if (!state.staff.length) {
      container.appendChild(_el("p", { class: "muted", text: "Sin cuerpo técnico registrado." }));
      return;
    }

    const tbody = _el("tbody");
    state.staff.forEach((st, idx) => {
      const selSide = _sideSelect(st.side, localNm, awayNm, (val) => {
        st.side = val;
        onChange();
      });
      const selRol = _el("select");
      let matched = false;
      for (const r of STAFF_ROLES) {
        if (r.value === st.rol) matched = true;
        selRol.appendChild(_el("option", { value: r.value, text: r.label }));
      }
      if (!matched && st.rol) {
        selRol.appendChild(_el("option", { value: st.rol, text: st.rol }));
      }
      selRol.value = st.rol || "head_coach";
      selRol.addEventListener("change", () => {
        st.rol = selRol.value;
        onChange();
      });

      const inpName = _el("input", {
        type: "text",
        list: "dl-staff",
        value: st.nombre || "",
        placeholder: "Nombre completo",
        class: "ed-input-name",
      });
      inpName.addEventListener("input", () => {
        st.nombre = inpName.value;
        onChange();
      });

      const btnDel = _el("button", { type: "button", class: "btn btn-danger btn-sm", text: "×", title: "Eliminar miembro" });
      btnDel.addEventListener("click", () => {
        state.staff.splice(idx, 1);
        renderRefsAndStaffEditor(container, { state, onChange });
        onChange();
      });

      tbody.appendChild(
        _el("tr", null, [
          _el("td", null, [selSide]),
          _el("td", null, [selRol]),
          _el("td", null, [inpName]),
          _el("td", null, [btnDel]),
        ])
      );
    });

    container.appendChild(
      _el("div", { class: "table-wrap" }, [
        _el("table", null, [
          _el("thead", null, [
            _el("tr", null, [
              _el("th", { text: "Equipo" }),
              _el("th", { text: "Rol" }),
              _el("th", { text: "Nombre" }),
              _el("th", { text: "" }),
            ]),
          ]),
          tbody,
        ]),
      ])
    );
  }

  return {
    REFEREE_FIELDS,
    STAFF_ROLES,
    deepClone,
    createEmptyEditorState,
    normalizeEditorState,
    buildMatchOverridePayload,
    buildManualMatchPayload,
    renderGoalsEditor,
    renderCardsEditor,
    renderLineupsEditor,
    renderSubsEditor,
    renderRefsAndStaffEditor,
  };
});
