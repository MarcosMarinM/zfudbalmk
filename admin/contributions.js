/* ==========================================================================
 * Admin moderation module for community player bio contributions
 * - Authenticates owner (zfudbalmk@gmail.com) via Firebase Auth Google Sign-In
 * - Reads/writes private Firestore collections:
 *     - `player_submissions` (public write-only inbox, admin read/update/delete)
 *     - `player_bio_approved` (strictly private approved bios, incl. under-16)
 * - Groups pending submissions by `player_id` so multiple submissions for the
 *   same player are immediately visible side-by-side before approval.
 * ========================================================================== */
(function () {
  "use strict";

  const POSITIONS = [
    { code: "SC", x: 50, y: 12 },
    { code: "AML", x: 18, y: 26 },
    { code: "AMC", x: 50, y: 26 },
    { code: "AMR", x: 82, y: 26 },
    { code: "ML", x: 18, y: 44 },
    { code: "MC", x: 50, y: 44 },
    { code: "MR", x: 82, y: 44 },
    { code: "WBL", x: 14, y: 60 },
    { code: "DM", x: 50, y: 60 },
    { code: "WBR", x: 86, y: 60 },
    { code: "DL", x: 18, y: 76 },
    { code: "DC", x: 50, y: 76 },
    { code: "DR", x: 82, y: 76 },
    { code: "GK", x: 50, y: 90 },
  ];

  const POS_LABELS = {
    GK: "Portera",
    DL: "Lateral izq.",
    DC: "Central",
    DR: "Lateral der.",
    WBL: "Carrilera izq.",
    WBR: "Carrilera der.",
    DM: "Pivote",
    ML: "Interior izq.",
    MC: "Centrocampista",
    MR: "Interior der.",
    AML: "Extremo izq.",
    AMC: "Mediapunta",
    AMR: "Extremo der.",
    SC: "Delantera",
  };

  const cState = {
    config: null,
    auth: null,
    user: null,
    meta: null,
    playerNameById: new Map(),
    knownCitiesMk: new Set(),
    pendingSubs: [],
    approvedById: new Map(),
    subtab: "pending", // 'pending' | 'approved'
    onlyDuplicates: false,
    searchQuery: "",
    editingApprovedId: null,
    showBanner: null,
    triggerRebuildCb: null,
  };

  function $(id) {
    return document.getElementById(id);
  }

  function el(tag, attrs, children) {
    const node = document.createElement(tag);
    if (attrs) {
      for (const [k, v] of Object.entries(attrs)) {
        if (v === null || v === undefined) continue;
        if (k === "text") node.textContent = String(v);
        else if (k === "class") node.className = String(v);
        else node.setAttribute(k, String(v));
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

  function clearNode(node) {
    while (node && node.firstChild) node.removeChild(node.firstChild);
  }

  function notify(msg, kind) {
    if (typeof cState.showBanner === "function") {
      cState.showBanner(msg, kind);
    }
  }

  /* -----------------------------------------------------------------------
   * Exact calendar date + leap-year Feb 29 + Under-16 helpers
   * ----------------------------------------------------------------------- */
  function isLeapYear(y) {
    return (y % 4 === 0 && y % 100 !== 0) || y % 400 === 0;
  }

  function daysInMonth(year, month) {
    if (!month) return 31;
    if (month === 2) return !year || isLeapYear(year) ? 29 : 28;
    if (month === 4 || month === 6 || month === 9 || month === 11) return 30;
    return 31;
  }

  function parseIsoDate(iso) {
    const s = String(iso || "").trim();
    const m = /^(\d{4})-(\d{2})-(\d{2})$/.exec(s);
    if (!m) return null;
    const y = Number(m[1]);
    const mo = Number(m[2]);
    const d = Number(m[3]);
    if (mo < 1 || mo > 12) return null;
    const maxD = mo === 2 ? (isLeapYear(y) ? 29 : 28) : daysInMonth(y, mo);
    if (d < 1 || d > maxD) return null;
    return { y, m: mo, d };
  }

  function formatDmy(iso) {
    const p = parseIsoDate(iso);
    if (!p) return "—";
    return `${String(p.d).padStart(2, "0")}/${String(p.m).padStart(2, "0")}/${p.y}`;
  }

  function exactAgeToday(iso) {
    const p = parseIsoDate(iso);
    if (!p) return null;
    const now = new Date();
    const ty = now.getFullYear();
    const tm = now.getMonth() + 1;
    const td = now.getDate();
    let age = ty - p.y;
    if (tm < p.m || (tm === p.m && td < p.d)) age -= 1;
    return age;
  }

  function isUnder16(iso) {
    const age = exactAgeToday(iso);
    return age !== null && age < 16;
  }

  /* -----------------------------------------------------------------------
   * Firestore REST client (authenticated with Firebase ID token)
   * ----------------------------------------------------------------------- */
  function decodeFsVal(v) {
    if (!v || typeof v !== "object") return null;
    if ("stringValue" in v) return v.stringValue;
    if ("integerValue" in v) return Number(v.integerValue);
    if ("doubleValue" in v) return Number(v.doubleValue);
    if ("booleanValue" in v) return Boolean(v.booleanValue);
    if ("timestampValue" in v) return v.timestampValue;
    if ("nullValue" in v) return null;
    if ("arrayValue" in v) return (v.arrayValue.values || []).map(decodeFsVal);
    if ("mapValue" in v) {
      const o = {};
      for (const [k, val] of Object.entries(v.mapValue.fields || {})) {
        o[k] = decodeFsVal(val);
      }
      return o;
    }
    return null;
  }

  function decodeFsDoc(doc) {
    const name = String(doc.name || "");
    const id = name.includes("/") ? name.slice(name.lastIndexOf("/") + 1) : "";
    const out = { _docId: id, _docName: name };
    for (const [k, v] of Object.entries(doc.fields || {})) {
      out[k] = decodeFsVal(v);
    }
    return out;
  }

  function fsBase() {
    const pid = (cState.config && cState.config.projectId) || "zfudbalmk-mmm";
    return `https://firestore.googleapis.com/v1/projects/${pid}/databases/(default)/documents`;
  }

  function fsDocPath(collection, docId) {
    const pid = (cState.config && cState.config.projectId) || "zfudbalmk-mmm";
    return `projects/${pid}/databases/(default)/documents/${collection}/${encodeURIComponent(docId)}`;
  }

  async function getIdToken() {
    if (!cState.user) throw new Error("No has iniciado sesión en Firebase.");
    return cState.user.getIdToken();
  }

  async function fsListCollection(collection) {
    const token = await getIdToken();
    const docs = [];
    let pageToken = "";
    while (true) {
      const qs = new URLSearchParams({ pageSize: "300" });
      if (pageToken) qs.set("pageToken", pageToken);
      const res = await fetch(`${fsBase()}/${collection}?${qs.toString()}`, {
        headers: { Authorization: `Bearer ${token}`, Accept: "application/json" },
      });
      if (res.status === 404) break;
      if (!res.ok) {
        const txt = await res.text();
        throw new Error(`Firestore GET ${collection} HTTP ${res.status}: ${txt.slice(0, 200)}`);
      }
      const data = await res.json();
      for (const d of data.documents || []) docs.push(decodeFsDoc(d));
      if (!data.nextPageToken) break;
      pageToken = data.nextPageToken;
    }
    return docs;
  }

  async function fsCommit(writes) {
    const token = await getIdToken();
    const res = await fetch(`${fsBase()}:commit`, {
      method: "POST",
      headers: {
        Authorization: `Bearer ${token}`,
        "Content-Type": "application/json",
      },
      body: JSON.stringify({ writes }),
    });
    if (!res.ok) {
      const txt = await res.text();
      throw new Error(`Firestore commit HTTP ${res.status}: ${txt.slice(0, 260)}`);
    }
    return res.json();
  }

  async function fsDeleteDoc(collection, docId) {
    const token = await getIdToken();
    const res = await fetch(`${fsBase()}/${collection}/${encodeURIComponent(docId)}`, {
      method: "DELETE",
      headers: { Authorization: `Bearer ${token}` },
    });
    if (!res.ok && res.status !== 404) {
      const txt = await res.text();
      throw new Error(`Firestore DELETE HTTP ${res.status}: ${txt.slice(0, 200)}`);
    }
  }

  /* -----------------------------------------------------------------------
   * Reusable DD/MM/YYYY dropdown widget + 14-position interactive mini-pitch
   * ----------------------------------------------------------------------- */
  function createDatePicker(initialIso, onChange) {
    const wrap = el("div", { class: "contrib-date-wrap" });
    const selDay = el("select", { "aria-label": "Día" });
    const selMonth = el("select", { "aria-label": "Mes" });
    const selYear = el("select", { "aria-label": "Año" });
    const ageHint = el("span", { class: "contrib-age-hint" });

    selMonth.appendChild(el("option", { value: "", text: "Mes" }));
    for (let m = 1; m <= 12; m++) {
      selMonth.appendChild(el("option", { value: String(m), text: String(m).padStart(2, "0") }));
    }
    const maxY = new Date().getFullYear();
    selYear.appendChild(el("option", { value: "", text: "Año" }));
    for (let y = maxY; y >= 1950; y--) {
      selYear.appendChild(el("option", { value: String(y), text: String(y) }));
    }

    function refreshDays(preferredDay) {
      const y = Number(selYear.value) || 0;
      const m = Number(selMonth.value) || 0;
      const maxD = daysInMonth(y, m);
      const keep = preferredDay !== undefined ? preferredDay : Number(selDay.value) || 0;
      clearNode(selDay);
      selDay.appendChild(el("option", { value: "", text: "Día" }));
      for (let d = 1; d <= maxD; d++) {
        selDay.appendChild(el("option", { value: String(d), text: String(d).padStart(2, "0") }));
      }
      if (keep >= 1 && keep <= maxD) selDay.value = String(keep);
    }

    function getValue() {
      if (!selDay.value || !selMonth.value || !selYear.value) return "";
      const y = Number(selYear.value);
      const m = Number(selMonth.value);
      const d = Number(selDay.value);
      const iso = `${String(y).padStart(4, "0")}-${String(m).padStart(2, "0")}-${String(d).padStart(2, "0")}`;
      return parseIsoDate(iso) ? iso : "";
    }

    function updateHint() {
      const iso = getValue();
      if (!iso) {
        if (selDay.value || selMonth.value || selYear.value) {
          ageHint.textContent = "Fecha incompleta";
          ageHint.className = "contrib-age-hint warn";
        } else {
          ageHint.textContent = "Sin fecha";
          ageHint.className = "contrib-age-hint";
        }
        return;
      }
      const age = exactAgeToday(iso);
      if (age !== null && age < 16) {
        ageHint.textContent = `${age} años · MENOR DE 16 (privado, oculto en web)`;
        ageHint.className = "contrib-age-hint minor";
      } else if (age !== null) {
        ageHint.textContent = `${age} años · público`;
        ageHint.className = "contrib-age-hint ok";
      }
    }

    const parsed = parseIsoDate(initialIso);
    if (parsed) {
      selYear.value = String(parsed.y);
      selMonth.value = String(parsed.m);
      refreshDays(parsed.d);
    } else {
      refreshDays(0);
    }
    updateHint();

    const onAnyChange = () => {
      refreshDays();
      updateHint();
      if (onChange) onChange();
    };
    selDay.addEventListener("change", () => {
      updateHint();
      if (onChange) onChange();
    });
    selMonth.addEventListener("change", onAnyChange);
    selYear.addEventListener("change", onAnyChange);

    const row = el("div", { class: "contrib-date-row" }, [selDay, selMonth, selYear]);
    wrap.appendChild(row);
    wrap.appendChild(ageHint);

    return {
      el: wrap,
      setValue(iso) {
        const p = parseIsoDate(iso);
        if (p) {
          selYear.value = String(p.y);
          selMonth.value = String(p.m);
          refreshDays(p.d);
        } else {
          selYear.value = "";
          selMonth.value = "";
          refreshDays(0);
        }
        updateHint();
      },
      hasPartial() {
        const filled = [selDay.value, selMonth.value, selYear.value].filter(Boolean).length;
        return filled > 0 && filled < 3;
      },
      getValue,
    };
  }

  function createAdminPitch(initialPrimary, initialSecondaries) {
    const pState = {
      mode: initialPrimary ? "secondary" : "primary",
      primary: initialPrimary || "",
      secondaries: new Set((initialSecondaries || []).filter((c) => c && c !== initialPrimary)),
    };

    const wrap = el("div", { class: "adm-pitch-wrap" });
    const modeBar = el("div", { class: "adm-pitch-modes" });
    const btnP = el("button", { type: "button", class: "btn btn-sm", text: "Principal (1)" });
    const btnS = el("button", { type: "button", class: "btn btn-sm", text: "Secundarias" });
    const btnC = el("button", { type: "button", class: "btn btn-sm", text: "Limpiar" });
    modeBar.appendChild(btnP);
    modeBar.appendChild(btnS);
    modeBar.appendChild(btnC);

    const board = el("div", { class: "adm-pitch-board" });
    const svgNS = "http://www.w3.org/2000/svg";
    const svg = document.createElementNS(svgNS, "svg");
    svg.setAttribute("viewBox", "0 0 100 104");
    svg.setAttribute("class", "adm-pitch-svg");
    for (const [t, a] of [
      ["rect", { x: "3", y: "3", width: "94", height: "98", rx: "2", fill: "none", stroke: "currentColor", "stroke-width": "0.9" }],
      ["line", { x1: "3", y1: "52", x2: "97", y2: "52", stroke: "currentColor", "stroke-width": "0.7" }],
      ["circle", { cx: "50", cy: "52", r: "10", fill: "none", stroke: "currentColor", "stroke-width": "0.7" }],
      ["rect", { x: "24", y: "3", width: "52", height: "16", fill: "none", stroke: "currentColor", "stroke-width": "0.7" }],
      ["rect", { x: "24", y: "85", width: "52", height: "16", fill: "none", stroke: "currentColor", "stroke-width": "0.7" }],
    ]) {
      const s = document.createElementNS(svgNS, t);
      for (const [k, v] of Object.entries(a)) s.setAttribute(k, v);
      svg.appendChild(s);
    }
    board.appendChild(svg);

    const btnMap = new Map();
    for (const pos of POSITIONS) {
      const b = el("button", {
        type: "button",
        class: "adm-pos-dot",
        title: `${pos.code} — ${POS_LABELS[pos.code] || pos.code}`,
        text: pos.code,
      });
      b.style.left = `${pos.x}%`;
      b.style.top = `${pos.y}%`;
      b.addEventListener("click", () => {
        if (pState.mode === "primary") {
          if (pState.primary === pos.code) {
            pState.primary = "";
          } else {
            pState.primary = pos.code;
            pState.secondaries.delete(pos.code);
            pState.mode = "secondary";
          }
        } else {
          if (pState.primary === pos.code) {
            pState.primary = "";
          } else if (pState.secondaries.has(pos.code)) {
            pState.secondaries.delete(pos.code);
          } else {
            pState.secondaries.add(pos.code);
          }
        }
        paint();
      });
      btnMap.set(pos.code, b);
      board.appendChild(b);
    }

    const summary = el("div", { class: "muted adm-pitch-summary" });

    function paint() {
      btnP.classList.toggle("btn-primary", pState.mode === "primary");
      btnS.classList.toggle("btn-primary", pState.mode === "secondary");
      for (const [code, b] of btnMap.entries()) {
        b.classList.toggle("is-primary", pState.primary === code);
        b.classList.toggle("is-secondary", pState.secondaries.has(code));
      }
      const secList = POSITIONS.map((p) => p.code).filter((c) => pState.secondaries.has(c));
      summary.textContent = `Principal: ${pState.primary || "—"} · Secundarias: ${secList.length ? secList.join(", ") : "—"}`;
    }

    btnP.addEventListener("click", () => {
      pState.mode = "primary";
      paint();
    });
    btnS.addEventListener("click", () => {
      pState.mode = "secondary";
      paint();
    });
    btnC.addEventListener("click", () => {
      pState.primary = "";
      pState.secondaries.clear();
      pState.mode = "primary";
      paint();
    });

    paint();
    wrap.appendChild(modeBar);
    wrap.appendChild(board);
    wrap.appendChild(summary);

    return {
      el: wrap,
      setValue(prim, secs) {
        pState.primary = prim || "";
        pState.secondaries = new Set((secs || []).filter((c) => c && c !== pState.primary));
        pState.mode = pState.primary ? "secondary" : "primary";
        paint();
      },
      getValue() {
        const primary = pState.primary || "";
        const secondary = POSITIONS.map((p) => p.code).filter(
          (c) => pState.secondaries.has(c) && c !== primary
        );
        return { primary, secondary };
      },
    };
  }

  /* -----------------------------------------------------------------------
   * Data loading & rendering (Grouped by player_id!)
   * ----------------------------------------------------------------------- */
  async function refreshFirestoreData() {
    if (!cState.user) return;
    const statusEl = $("contrib-fb-status");
    if (statusEl) statusEl.textContent = "Cargando cola de Firestore...";
    try {
      const [subs, approved] = await Promise.all([
        fsListCollection("player_submissions"),
        fsListCollection("player_bio_approved"),
      ]);
      cState.pendingSubs = subs
        .filter((s) => (s.status || "pending") === "pending")
        .sort((a, b) => String(a.created_at || "").localeCompare(String(b.created_at || "")));

      cState.approvedById = new Map();
      for (const a of approved) {
        const pid = a.player_id || a._docId;
        if (pid) cState.approvedById.set(pid, a);
      }

      updateBadge();
      renderView();
      if (statusEl) {
        statusEl.textContent = `Conectado como ${cState.user.email} · ${cState.pendingSubs.length} pendientes · ${cState.approvedById.size} aprobadas en almacén privado.`;
      }
    } catch (err) {
      notify(`Error leyendo Firestore: ${err.message}`, "err");
      if (statusEl) statusEl.textContent = `Error: ${err.message}`;
    }
  }

  function updateBadge() {
    const badge = $("contrib-badge");
    if (!badge) return;
    const n = cState.pendingSubs.length;
    badge.textContent = String(n);
    badge.classList.toggle("hidden", n === 0);
  }

  function playerLabel(pid, fallbackName) {
    return cState.playerNameById.get(pid) || fallbackName || pid;
  }

  function renderView() {
    const pendingBox = $("contrib-pending-view");
    const approvedBox = $("contrib-approved-view");
    if (!pendingBox || !approvedBox) return;

    const btnTabP = $("btn-csub-pending");
    const btnTabA = $("btn-csub-approved");
    if (btnTabP) {
      btnTabP.classList.toggle("active", cState.subtab === "pending");
      btnTabP.textContent = `Pendientes (${cState.pendingSubs.length})`;
    }
    if (btnTabA) {
      btnTabA.classList.toggle("active", cState.subtab === "approved");
      btnTabA.textContent = `Almacén privado aprobado (${cState.approvedById.size})`;
    }

    pendingBox.classList.toggle("hidden", cState.subtab !== "pending");
    approvedBox.classList.toggle("hidden", cState.subtab !== "approved");

    if (cState.subtab === "pending") renderPendingGroups();
    else renderApprovedTable();
  }

  function renderPendingGroups() {
    const container = $("contrib-groups-list");
    if (!container) return;
    clearNode(container);

    // Group pending submissions by player_id
    const byPlayer = new Map();
    for (const sub of cState.pendingSubs) {
      const pid = String(sub.player_id || "").trim();
      if (!pid) continue;
      if (!byPlayer.has(pid)) byPlayer.set(pid, []);
      byPlayer.get(pid).push(sub);
    }

    const q = cState.searchQuery.trim().toLowerCase();
    let groups = Array.from(byPlayer.entries()).map(([pid, items]) => ({
      playerId: pid,
      playerName: playerLabel(pid, items[0].player_name_mk),
      items,
      hasDuplicates: items.length > 1,
    }));

    const dupPlayersCount = groups.filter((g) => g.hasDuplicates).length;
    const summaryEl = $("contrib-summary");
    if (summaryEl) {
      summaryEl.textContent =
        groups.length === 0
          ? "No hay propuestas pendientes."
          : `${cState.pendingSubs.length} propuestas pendientes de ${groups.length} jugadora(s)` +
            (dupPlayersCount > 0 ? ` · ${dupPlayersCount} jugadora(s) con múltiples propuestas` : "");
    }

    if (cState.onlyDuplicates) {
      groups = groups.filter((g) => g.hasDuplicates);
    }
    if (q) {
      groups = groups.filter(
        (g) =>
          g.playerId.toLowerCase().includes(q) ||
          g.playerName.toLowerCase().includes(q) ||
          g.items.some((it) =>
            `${it.birth_place_city_mk || ""} ${it.birth_place_custom || ""} ${it.note || ""}`
              .toLowerCase()
              .includes(q)
          )
      );
    }

    // Sort: multi-submission players FIRST so owner NEVER misses duplicate submissions!
    groups.sort((a, b) => {
      if (a.items.length !== b.items.length) return b.items.length - a.items.length;
      return a.playerName.localeCompare(b.playerName);
    });

    if (groups.length === 0) {
      container.appendChild(
        el("p", { class: "muted", text: "No hay propuestas pendientes con los filtros actuales." })
      );
      return;
    }

    for (const grp of groups) {
      container.appendChild(buildPlayerReviewCard(grp));
    }
  }

  function buildPlayerReviewCard(grp) {
    const existing = cState.approvedById.get(grp.playerId) || null;
    const card = el("div", {
      class: `contrib-card${grp.hasDuplicates ? " has-duplicates" : ""}`,
    });

    // Header row
    const profileLink = el("a", {
      href: `https://zfudbalmk.web.app/igracki/${encodeURIComponent(grp.playerId)}.html`,
      target: "_blank",
      rel: "noopener noreferrer",
      class: "contrib-player-link",
      text: grp.playerName,
    });
    const badges = el("div", { class: "row-inline" });
    if (grp.hasDuplicates) {
      badges.appendChild(
        el("span", {
          class: "tag tag-dup",
          text: `${grp.items.length} propuestas pendientes (revisar juntas)`,
        })
      );
    } else {
      badges.appendChild(el("span", { class: "tag", text: "1 propuesta" }));
    }
    if (existing) {
      badges.appendChild(el("span", { class: "tag tag-override", text: "Ya tiene bio privada" }));
      if (isUnder16(existing.birth_date)) {
        badges.appendChild(el("span", { class: "tag tag-minor", text: "< 16 años (privado)" }));
      }
    }

    card.appendChild(
      el("div", { class: "contrib-card-head" }, [
        el("div", null, [
          profileLink,
          el("span", { class: "muted contrib-pid", text: ` (${grp.playerId})` }),
        ]),
        badges,
      ])
    );

    // Current approved private summary (if any)
    if (existing) {
      const curPos = [
        existing.primary_position || "",
        ...(existing.secondary_positions || []),
      ].filter(Boolean);
      card.appendChild(
        el("div", {
          class: "contrib-current-box",
          text:
            `Aprobado actual: Fecha ${formatDmy(existing.birth_date)}` +
            (isUnder16(existing.birth_date) ? " [<16 oculto]" : "") +
            ` · Lugar: ${existing.birth_place || "—"}` +
            ` · Posiciones: ${curPos.length ? curPos.join(", ") : "—"}`,
        })
      );
    }

    // Initial merged editor defaults: start from existing approved bio, fill gaps from newest proposal
    const newest = grp.items[grp.items.length - 1];
    const initDob = (newest.birth_date || "") || (existing && existing.birth_date) || "";
    const newestPlace = newest.birth_place_city_mk || newest.birth_place_custom || "";
    const initPlace = newestPlace || (existing && existing.birth_place) || "";
    const initPrim = (newest.primary_position || "") || (existing && existing.primary_position) || "";
    const initSecs =
      (newest.primary_position || (newest.secondary_positions && newest.secondary_positions.length))
        ? (newest.secondary_positions || [])
        : ((existing && existing.secondary_positions) || []);

    const datePicker = createDatePicker(initDob);
    const placeInput = el("input", {
      type: "text",
      list: "dl-cities",
      value: initPlace,
      maxlength: "120",
      placeholder: "Ciudad de gradovi.txt o texto libre...",
    });
    const pitchWidget = createAdminPitch(initPrim, initSecs);

    // List ALL pending submissions for this player side-by-side / stacked
    const subsList = el("div", { class: "contrib-subs-list" });
    grp.items.forEach((sub, idx) => {
      const subPlace = sub.birth_place_city_mk
        ? `${sub.birth_place_city_mk} (lista gradovi)`
        : sub.birth_place_custom
        ? `${sub.birth_place_custom} (Otro — texto libre)`
        : "—";
      const subSecs = Array.isArray(sub.secondary_positions) ? sub.secondary_positions : [];
      const subPos =
        (sub.primary_position ? `Principal: ${sub.primary_position}` : "") +
        (subSecs.length ? `${sub.primary_position ? " · " : ""}Sec.: ${subSecs.join(", ")}` : "") ||
        "—";
      const tsStr = sub.created_at ? String(sub.created_at).replace("T", " ").slice(0, 16) + " UTC" : "";
      const dobBadge = sub.birth_date
        ? `${formatDmy(sub.birth_date)}${isUnder16(sub.birth_date) ? " [<16 PRIVADO]" : ""}`
        : "—";

      const btnUse = el("button", {
        type: "button",
        class: "btn btn-sm",
        text: "Cargar en editor",
      });
      btnUse.addEventListener("click", () => {
        if (sub.birth_date) datePicker.setValue(sub.birth_date);
        const pVal = sub.birth_place_city_mk || sub.birth_place_custom || "";
        if (pVal) placeInput.value = pVal;
        if (sub.primary_position || subSecs.length) {
          pitchWidget.setValue(sub.primary_position || "", subSecs);
        }
      });

      const btnRejOne = el("button", {
        type: "button",
        class: "btn btn-sm",
        text: "Rechazar esta",
      });
      btnRejOne.addEventListener("click", async () => {
        btnRejOne.disabled = true;
        try {
          await markSubmissionsStatus([sub._docId], "rejected");
          notify(`Propuesta #${idx + 1} de ${grp.playerName} rechazada.`, "ok");
          await refreshFirestoreData();
        } catch (err) {
          notify(err.message, "err");
          btnRejOne.disabled = false;
        }
      });

      const itemRow = el("div", { class: "contrib-sub-item" }, [
        el("div", { class: "contrib-sub-meta" }, [
          el("strong", { text: `Propuesta #${idx + 1}` }),
          el("span", { class: "muted", text: ` · ${tsStr} · idioma: ${sub.lang || "?"}` }),
        ]),
        el("div", { class: "contrib-sub-fields" }, [
          el("span", null, [el("strong", { text: "Fecha: " }), dobBadge]),
          el("span", null, [el("strong", { text: "Lugar: " }), subPlace]),
          el("span", null, [el("strong", { text: "Posición: " }), subPos]),
          sub.note ? el("span", null, [el("strong", { text: "Nota: " }), sub.note]) : null,
        ]),
        el("div", { class: "row-inline" }, [btnUse, btnRejOne]),
      ]);
      subsList.appendChild(itemRow);
    });
    card.appendChild(subsList);

    // Editable Approval Panel
    const btnApprove = el("button", {
      type: "button",
      class: "btn btn-primary",
      text:
        grp.items.length > 1
          ? `Aprobar y cerrar las ${grp.items.length} propuestas`
          : "Aprobar y guardar en almacén privado",
    });
    const btnRejAll = el("button", {
      type: "button",
      class: "btn",
      text: grp.items.length > 1 ? `Rechazar las ${grp.items.length}` : "Rechazar",
    });
    const btnDelAll = el("button", {
      type: "button",
      class: "btn btn-danger",
      text: "Borrar envío(s)",
    });

    btnApprove.addEventListener("click", async () => {
      if (datePicker.hasPartial()) {
        notify("La fecha de nacimiento está incompleta (elige día, mes y año o déjala vacía).", "err");
        return;
      }
      const birthDate = datePicker.getValue();
      const birthPlace = placeInput.value.trim().slice(0, 120);
      const { primary, secondary } = pitchWidget.getValue();
      if (!birthDate && !birthPlace && !primary && secondary.length === 0) {
        notify("No hay ningún dato que aprobar. Usa Rechazar o Borrar si quieres descartar.", "err");
        return;
      }
      btnApprove.disabled = true;
      try {
        await approvePlayerBio(
          grp.playerId,
          {
            birth_date: birthDate,
            birth_place: birthPlace,
            primary_position: primary,
            secondary_positions: secondary,
          },
          grp.items.map((it) => it._docId)
        );
        const minorNote = isUnder16(birthDate)
          ? " (menor de 16: fecha/lugar guardados en privado, ocultos en la web)"
          : "";
        notify(`Bio de ${grp.playerName} aprobada${minorNote}. Se aplicará en el próximo build.`, "ok");
        await refreshFirestoreData();
      } catch (err) {
        notify(err.message, "err");
        btnApprove.disabled = false;
      }
    });

    btnRejAll.addEventListener("click", async () => {
      btnRejAll.disabled = true;
      try {
        await markSubmissionsStatus(
          grp.items.map((it) => it._docId),
          "rejected"
        );
        notify(`Propuestas de ${grp.playerName} rechazadas.`, "ok");
        await refreshFirestoreData();
      } catch (err) {
        notify(err.message, "err");
        btnRejAll.disabled = false;
      }
    });

    btnDelAll.addEventListener("click", async () => {
      if (!window.confirm(`¿Borrar definitivamente ${grp.items.length} envío(s) de ${grp.playerName}?`)) {
        return;
      }
      btnDelAll.disabled = true;
      try {
        for (const it of grp.items) {
          await fsDeleteDoc("player_submissions", it._docId);
        }
        notify(`Envíos de ${grp.playerName} borrados definitivamente.`, "ok");
        await refreshFirestoreData();
      } catch (err) {
        notify(err.message, "err");
        btnDelAll.disabled = false;
      }
    });

    const editGrid = el("div", { class: "contrib-edit-grid" }, [
      el("div", { class: "contrib-edit-col" }, [
        el("div", { class: "field" }, [
          el("label", { text: "Fecha de nacimiento a guardar (DD/MM/AAAA)" }),
          datePicker.el,
        ]),
        el("div", { class: "field" }, [
          el("label", { text: "Lugar de nacimiento (editable: elige de gradovi.txt o deja texto libre)" }),
          placeInput,
        ]),
        el("div", { class: "row-inline contrib-card-actions" }, [btnApprove, btnRejAll, btnDelAll]),
      ]),
      el("div", { class: "contrib-edit-col" }, [
        el("div", { class: "field" }, [
          el("label", { text: "Posición principal y secundarias" }),
          pitchWidget.el,
        ]),
      ]),
    ]);

    card.appendChild(editGrid);
    return card;
  }

  function renderApprovedTable() {
    const tbody = $("contrib-approved-tbody");
    const editContainer = $("contrib-approved-editor");
    if (!tbody || !editContainer) return;
    clearNode(tbody);

    const q = cState.searchQuery.trim().toLowerCase();
    const rows = Array.from(cState.approvedById.values())
      .map((a) => ({
        ...a,
        playerId: a.player_id || a._docId,
        playerName: playerLabel(a.player_id || a._docId, a.player_id || a._docId),
      }))
      .filter((r) => {
        if (!q) return true;
        return (
          r.playerId.toLowerCase().includes(q) ||
          r.playerName.toLowerCase().includes(q) ||
          String(r.birth_place || "").toLowerCase().includes(q)
        );
      })
      .sort((a, b) => a.playerName.localeCompare(b.playerName));

    for (const r of rows) {
      const minor = isUnder16(r.birth_date);
      const secs = Array.isArray(r.secondary_positions) ? r.secondary_positions : [];
      const posTxt = [r.primary_position || "", ...secs].filter(Boolean).join(", ") || "—";

      const btnEdit = el("button", { type: "button", class: "btn btn-sm", text: "Editar" });
      btnEdit.addEventListener("click", () => openApprovedEditor(r));

      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Borrar" });
      btnDel.addEventListener("click", async () => {
        if (!window.confirm(`¿Borrar definitivamente la bio privada de ${r.playerName}?`)) return;
        try {
          await fsDeleteDoc("player_bio_approved", r.playerId);
          notify(`Bio privada de ${r.playerName} borrada.`, "ok");
          await refreshFirestoreData();
        } catch (err) {
          notify(err.message, "err");
        }
      });

      tbody.appendChild(
        el("tr", null, [
          el("td", { text: r.playerName }),
          el("td", { class: "num", text: formatDmy(r.birth_date) }),
          el("td", null, [
            minor
              ? el("span", { class: "tag tag-minor", text: "< 16 (oculto)" })
              : el("span", { class: "tag", text: "Público" }),
          ]),
          el("td", { text: r.birth_place || "—" }),
          el("td", { text: posTxt }),
          el("td", { class: "row-inline" }, [btnEdit, btnDel]),
        ])
      );
    }

    if (rows.length === 0) {
      tbody.appendChild(
        el("tr", null, [el("td", { class: "muted", text: "No hay bios aprobadas todavía." })])
      );
    }
  }

  function openApprovedEditor(rec) {
    const box = $("contrib-approved-editor");
    if (!box) return;
    clearNode(box);
    box.classList.remove("hidden");

    const datePicker = createDatePicker(rec.birth_date || "");
    const placeInput = el("input", {
      type: "text",
      list: "dl-cities",
      value: rec.birth_place || "",
      maxlength: "120",
    });
    const pitchWidget = createAdminPitch(rec.primary_position || "", rec.secondary_positions || []);

    const btnSave = el("button", { type: "button", class: "btn btn-primary", text: "Guardar cambios" });
    const btnClose = el("button", { type: "button", class: "btn", text: "Cerrar" });

    btnClose.addEventListener("click", () => {
      clearNode(box);
      box.classList.add("hidden");
    });

    btnSave.addEventListener("click", async () => {
      if (datePicker.hasPartial()) {
        notify("La fecha de nacimiento está incompleta.", "err");
        return;
      }
      btnSave.disabled = true;
      try {
        const { primary, secondary } = pitchWidget.getValue();
        await approvePlayerBio(
          rec.playerId,
          {
            birth_date: datePicker.getValue(),
            birth_place: placeInput.value.trim().slice(0, 120),
            primary_position: primary,
            secondary_positions: secondary,
          },
          []
        );
        notify(`Bio privada de ${rec.playerName} actualizada.`, "ok");
        clearNode(box);
        box.classList.add("hidden");
        await refreshFirestoreData();
      } catch (err) {
        notify(err.message, "err");
        btnSave.disabled = false;
      }
    });

    box.appendChild(
      el("div", { class: "section-card" }, [
        el("h3", { text: `Editar bio privada: ${rec.playerName} (${rec.playerId})` }),
        el("div", { class: "contrib-edit-grid" }, [
          el("div", { class: "contrib-edit-col" }, [
            el("div", { class: "field" }, [el("label", { text: "Fecha de nacimiento" }), datePicker.el]),
            el("div", { class: "field" }, [el("label", { text: "Lugar de nacimiento" }), placeInput]),
            el("div", { class: "row-inline contrib-card-actions" }, [btnSave, btnClose]),
          ]),
          el("div", { class: "contrib-edit-col" }, [
            el("div", { class: "field" }, [el("label", { text: "Posiciones" }), pitchWidget.el]),
          ]),
        ]),
      ])
    );
  }

  /* -----------------------------------------------------------------------
   * Atomic Firestore writes
   * ----------------------------------------------------------------------- */
  async function approvePlayerBio(playerId, bio, submissionIds) {
    const prev = cState.approvedById.get(playerId);
    const prevSubIds = Array.isArray(prev && prev.approved_from_submission_ids)
      ? prev.approved_from_submission_ids
      : [];
    const mergedIds = Array.from(new Set([...prevSubIds, ...(submissionIds || [])])).slice(-100);

    const writes = [
      {
        update: {
          name: fsDocPath("player_bio_approved", playerId),
          fields: {
            player_id: { stringValue: playerId },
            birth_date: { stringValue: bio.birth_date || "" },
            birth_place: { stringValue: bio.birth_place || "" },
            primary_position: { stringValue: bio.primary_position || "" },
            secondary_positions: {
              arrayValue: {
                values: (bio.secondary_positions || []).map((c) => ({ stringValue: c })),
              },
            },
            approved_from_submission_ids: {
              arrayValue: {
                values: mergedIds.map((id) => ({ stringValue: String(id) })),
              },
            },
          },
        },
        updateTransforms: [{ fieldPath: "updated_at", setToServerValue: "REQUEST_TIME" }],
      },
    ];

    for (const sid of submissionIds || []) {
      writes.push({
        update: {
          name: fsDocPath("player_submissions", sid),
          fields: {
            status: { stringValue: "approved" },
          },
        },
        updateMask: { fieldPaths: ["status"] },
        updateTransforms: [{ fieldPath: "reviewed_at", setToServerValue: "REQUEST_TIME" }],
      });
    }

    await fsCommit(writes);
  }

  async function markSubmissionsStatus(submissionIds, newStatus) {
    const writes = submissionIds.map((sid) => ({
      update: {
        name: fsDocPath("player_submissions", sid),
        fields: {
          status: { stringValue: newStatus },
        },
      },
      updateMask: { fieldPaths: ["status"] },
      updateTransforms: [{ fieldPath: "reviewed_at", setToServerValue: "REQUEST_TIME" }],
    }));
    if (writes.length > 0) await fsCommit(writes);
  }

  /* -----------------------------------------------------------------------
   * Firebase Auth initialization
   * ----------------------------------------------------------------------- */
  async function loadConfig() {
    try {
      const res = await fetch("firebase_config.json", { cache: "no-store" });
      if (!res.ok) return null;
      return await res.json();
    } catch (_err) {
      return null;
    }
  }

  function updateAuthUi() {
    const btnIn = $("btn-fb-signin");
    const btnOut = $("btn-fb-signout");
    const btnRef = $("btn-fb-refresh");
    const btnReb = $("btn-fb-rebuild");
    const statusEl = $("contrib-fb-status");
    const contentEl = $("contrib-authed-area");
    if (!btnIn || !statusEl || !contentEl) return;

    const configured = Boolean(cState.config && cState.config.apiKey && cState.config.projectId);
    if (!configured) {
      btnIn.disabled = true;
      statusEl.textContent =
        "Falta configurar apiKey en admin/firebase_config.json (App Web de Firebase).";
      contentEl.classList.add("hidden");
      return;
    }

    btnIn.disabled = false;
    if (cState.user) {
      btnIn.classList.add("hidden");
      if (btnOut) btnOut.classList.remove("hidden");
      if (btnRef) btnRef.classList.remove("hidden");
      if (btnReb) btnReb.classList.remove("hidden");
      contentEl.classList.remove("hidden");
    } else {
      btnIn.classList.remove("hidden");
      if (btnOut) btnOut.classList.add("hidden");
      if (btnRef) btnRef.classList.add("hidden");
      if (btnReb) btnReb.classList.add("hidden");
      contentEl.classList.add("hidden");
      statusEl.textContent =
        "Inicia sesión con tu cuenta Google (zfudbalmk@gmail.com) para revisar propuestas y el almacén privado.";
    }
  }

  async function initContributions(opts) {
    cState.meta = opts.meta || null;
    cState.showBanner = opts.showBanner || null;
    cState.triggerRebuildCb = opts.triggerRebuild || null;

    cState.playerNameById.clear();
    for (const p of (cState.meta && cState.meta.players) || []) {
      cState.playerNameById.set(p.id, p.name);
    }
    cState.knownCitiesMk = new Set((cState.meta && cState.meta.cities) || []);

    const dlCities = $("dl-cities");
    if (dlCities) {
      clearNode(dlCities);
      for (const c of (cState.meta && cState.meta.cities) || []) {
        dlCities.appendChild(el("option", { value: c }));
      }
    }

    cState.config = await loadConfig();

    const btnIn = $("btn-fb-signin");
    const btnOut = $("btn-fb-signout");
    const btnRef = $("btn-fb-refresh");
    const btnRebuild = $("btn-fb-rebuild");
    const btnSubP = $("btn-csub-pending");
    const btnSubA = $("btn-csub-approved");
    const chkDup = $("chk-contrib-dups");
    const inpSearch = $("contrib-search");

    if (btnSubP) {
      btnSubP.addEventListener("click", () => {
        cState.subtab = "pending";
        renderView();
      });
    }
    if (btnSubA) {
      btnSubA.addEventListener("click", () => {
        cState.subtab = "approved";
        renderView();
      });
    }
    if (chkDup) {
      chkDup.addEventListener("change", () => {
        cState.onlyDuplicates = chkDup.checked;
        renderPendingGroups();
      });
    }
    if (inpSearch) {
      inpSearch.addEventListener("input", () => {
        cState.searchQuery = inpSearch.value || "";
        renderView();
      });
    }
    if (btnRef) {
      btnRef.addEventListener("click", () => refreshFirestoreData());
    }
    if (btnRebuild) {
      btnRebuild.addEventListener("click", async () => {
        if (typeof cState.triggerRebuildCb === "function") {
          await cState.triggerRebuildCb();
        }
      });
    }

    if (cState.config && cState.config.apiKey && window.firebase && window.firebase.auth) {
      if (!window.firebase.apps.length) {
        window.firebase.initializeApp({
          apiKey: cState.config.apiKey,
          authDomain: cState.config.authDomain || `${cState.config.projectId}.firebaseapp.com`,
          projectId: cState.config.projectId,
          appId: cState.config.appId || undefined,
        });
      }
      cState.auth = window.firebase.auth();
      cState.auth.onAuthStateChanged(async (user) => {
        const expectedEmail = (cState.config.adminEmail || "zfudbalmk@gmail.com").toLowerCase();
        if (user && String(user.email || "").toLowerCase() !== expectedEmail) {
          notify(`Cuenta no autorizada (${user.email}). Usa ${expectedEmail}.`, "err");
          await cState.auth.signOut();
          return;
        }
        cState.user = user || null;
        updateAuthUi();
        if (cState.user) {
          await refreshFirestoreData();
        }
      });

      if (btnIn) {
        btnIn.addEventListener("click", async () => {
          try {
            const provider = new window.firebase.auth.GoogleAuthProvider();
            provider.setCustomParameters({
              login_hint: cState.config.adminEmail || "zfudbalmk@gmail.com",
              prompt: "select_account",
            });
            await cState.auth.signInWithPopup(provider);
          } catch (err) {
            notify(`Error de inicio de sesión Firebase: ${err.message}`, "err");
          }
        });
      }
      if (btnOut) {
        btnOut.addEventListener("click", async () => {
          await cState.auth.signOut();
          cState.pendingSubs = [];
          cState.approvedById.clear();
          updateBadge();
          notify("Sesión de Firebase cerrada.", "ok");
        });
      }
    }

    updateAuthUi();
  }

  window.ZfAdminContributions = {
    init: initContributions,
    refresh: refreshFirestoreData,
  };
})();
