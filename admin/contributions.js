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
    stagedByPlayer: new Map(), // playerId -> { kind, playerId, playerName, bio?, submissionIds? }
    stagedRejectSingle: new Set(), // individual submissionIds staged for reject
    expandedStagedIds: new Set(), // staged player cards manually expanded for re-editing
    stagingExpanded: false,
    subtab: "pending", // 'pending' | 'approved' | 'missing'
    missingFilter: "any_missing",
    onlyDuplicates: false,
    hideStaged: false,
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

  function countStagedOps() {
    let approves = 0;
    let rejects = 0;
    let deletes = 0;
    for (const item of cState.stagedByPlayer.values()) {
      if (item.kind === "approve") approves += 1;
      else if (item.kind === "reject_all") rejects += 1;
      else if (item.kind === "delete_subs" || item.kind === "delete_approved") deletes += 1;
    }
    const singleRejCount = Array.from(cState.stagedRejectSingle).filter((sid) => {
      const sub = cState.pendingSubs.find((s) => s._docId === sid);
      return sub && !cState.stagedByPlayer.has(sub.player_id);
    }).length;
    rejects += singleRejCount;
    return { approves, rejects, deletes, total: approves + rejects + deletes };
  }

  function renderStagingBar() {
    const bar = $("contrib-staging-bar");
    const titleEl = $("contrib-staging-title");
    const breakEl = $("contrib-staging-breakdown");
    const listEl = $("contrib-staging-list");
    const btnToggle = $("btn-staging-toggle");
    const btnCommit = $("btn-staging-commit");
    if (!bar || !titleEl || !listEl) return;

    const counts = countStagedOps();
    bar.classList.toggle("hidden", counts.total === 0);
    if (counts.total === 0) return;

    titleEl.textContent = `Lote preparado para commit (${counts.total})`;
    const parts = [];
    if (counts.approves) parts.push(`${counts.approves} aprobada(s)`);
    if (counts.rejects) parts.push(`${counts.rejects} rechazada(s)`);
    if (counts.deletes) parts.push(`${counts.deletes} borrado(s)`);
    if (breakEl) breakEl.textContent = parts.join(" · ");
    if (btnCommit) btnCommit.textContent = `Commit de todo el lote (${counts.total})`;
    if (btnToggle) btnToggle.textContent = cState.stagingExpanded ? "Ocultar detalle" : "Ver detalle";

    listEl.classList.toggle("hidden", !cState.stagingExpanded);
    clearNode(listEl);

    const stagedItems = Array.from(cState.stagedByPlayer.values()).sort((a, b) =>
      a.playerName.localeCompare(b.playerName)
    );
    for (const item of stagedItems) {
      let tagCls = "tag tag-staged";
      let tagTxt = "Aprobar";
      let detailTxt = "";
      if (item.kind === "approve") {
        const b = item.bio || {};
        const posArr = [b.primary_position || "", ...(b.secondary_positions || [])].filter(Boolean);
        const nApp = (item.approvedSubmissionIds || item.submissionIds || []).length;
        const nRej = (item.rejectedSubmissionIds || []).length;
        const countsParts = [];
        if (nApp) countsParts.push(`${nApp} aprob.`);
        if (nRej) countsParts.push(`${nRej} rech.`);
        detailTxt =
          `Fecha: ${formatDmy(b.birth_date)}` +
          (isUnder16(b.birth_date) ? " [<16 privado]" : "") +
          ` · Lugar: ${b.birth_place || "—"}` +
          ` · Pos.: ${posArr.length ? posArr.join(", ") : "—"}` +
          (countsParts.length ? ` (${countsParts.join(" · ")})` : " (edición directa)");
      } else if (item.kind === "reject_all") {
        tagCls = "tag tag-dup";
        tagTxt = `Rechazar (${(item.submissionIds || []).length})`;
        detailTxt = "Descarta las propuestas pendientes sin modificar el almacén privado.";
      } else if (item.kind === "delete_subs") {
        tagCls = "tag tag-minor";
        tagTxt = `Borrar envío(s) (${(item.submissionIds || []).length})`;
        detailTxt = "Eliminación definitiva de los envíos pendientes.";
      } else if (item.kind === "delete_approved") {
        tagCls = "tag tag-minor";
        tagTxt = "Borrar bio privada";
        detailTxt = "Eliminación definitiva del registro en player_bio_approved.";
      }

      const btnUnstage = el("button", { type: "button", class: "btn btn-sm", text: "Quitar" });
      btnUnstage.addEventListener("click", () => {
        cState.stagedByPlayer.delete(item.playerId);
        cState.expandedStagedIds.delete(item.playerId);
        refreshSingleCardOrView(item.playerId);
      });

      listEl.appendChild(
        el("div", { class: "contrib-staging-row" }, [
          el("div", { class: "row-inline" }, [
            el("span", { class: tagCls, text: tagTxt }),
            el("strong", { text: item.playerName }),
            el("span", { class: "muted", text: detailTxt }),
          ]),
          btnUnstage,
        ])
      );
    }

    // Individual single-proposal rejects not covered by a player-level staged item
    for (const sid of Array.from(cState.stagedRejectSingle)) {
      const sub = cState.pendingSubs.find((s) => s._docId === sid);
      if (!sub || cState.stagedByPlayer.has(sub.player_id)) continue;
      const pName = playerLabel(sub.player_id, sub.player_name_mk);
      const btnUn = el("button", { type: "button", class: "btn btn-sm", text: "Quitar" });
      btnUn.addEventListener("click", () => {
        cState.stagedRejectSingle.delete(sid);
        refreshSingleCardOrView(sub.player_id);
      });
      listEl.appendChild(
        el("div", { class: "contrib-staging-row" }, [
          el("div", { class: "row-inline" }, [
            el("span", { class: "tag tag-dup", text: "Rechazar 1 propuesta" }),
            el("strong", { text: pName }),
            el("span", { class: "muted", text: `Envío ${sid.slice(0, 8)}…` }),
          ]),
          btnUn,
        ])
      );
    }
  }

  function playerLabel(pid, fallbackName) {
    return cState.playerNameById.get(pid) || fallbackName || pid;
  }

  function renderView() {
    renderStagingBar();
    const pendingBox = $("contrib-pending-view");
    const approvedBox = $("contrib-approved-view");
    const missingBox = $("contrib-missing-view");
    if (!pendingBox || !approvedBox) return;

    const activeList = (cState.meta && cState.meta.active_players_bio) || [];
    const missingCnt = activeList.filter((p) => {
      const app = cState.approvedById.get(p.id);
      const hasDob = p.has_dob || Boolean(app && app.birth_date);
      const hasPlace = p.has_place || Boolean(app && app.birth_place);
      const hasPos = p.has_pos || Boolean(app && app.primary_position);
      return !(hasDob && hasPlace && hasPos);
    }).length;

    const btnTabP = $("btn-csub-pending");
    const btnTabA = $("btn-csub-approved");
    const btnTabM = $("btn-csub-missing");
    if (btnTabP) {
      btnTabP.classList.toggle("active", cState.subtab === "pending");
      btnTabP.textContent = `Pendientes (${cState.pendingSubs.length})`;
    }
    if (btnTabA) {
      btnTabA.classList.toggle("active", cState.subtab === "approved");
      btnTabA.textContent = `Almacén privado aprobado (${cState.approvedById.size})`;
    }
    if (btnTabM) {
      btnTabM.classList.toggle("active", cState.subtab === "missing");
      btnTabM.textContent = `Activas sin bio (${missingCnt})`;
    }

    pendingBox.classList.toggle("hidden", cState.subtab !== "pending");
    approvedBox.classList.toggle("hidden", cState.subtab !== "approved");
    if (missingBox) missingBox.classList.toggle("hidden", cState.subtab !== "missing");

    if (cState.subtab === "pending") renderPendingGroups();
    else if (cState.subtab === "approved") renderApprovedTable();
    else if (cState.subtab === "missing") renderMissingActiveTable();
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
    if (cState.hideStaged) {
      groups = groups.filter((g) => !cState.stagedByPlayer.has(g.playerId));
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

  function buildGroupForPlayer(pid) {
    const items = cState.pendingSubs.filter((s) => String(s.player_id || "").trim() === pid);
    if (items.length === 0) return null;
    return {
      playerId: pid,
      playerName: playerLabel(pid, items[0].player_name_mk),
      items,
      hasDuplicates: items.length > 1,
    };
  }

  function refreshSingleCardOrView(playerId) {
    const prevScroll = window.scrollY;
    renderStagingBar();
    if (cState.subtab === "approved") {
      renderApprovedTable();
      window.scrollTo({ top: prevScroll, behavior: "instant" });
      return;
    }
    if (cState.subtab === "missing") {
      renderMissingActiveTable();
      window.scrollTo({ top: prevScroll, behavior: "instant" });
      return;
    }
    const container = $("contrib-groups-list");
    if (!container) return;
    const existingNode = container.querySelector(`[data-player-card-id="${CSS.escape(playerId)}"]`);
    if (!existingNode) {
      renderPendingGroups();
      window.scrollTo({ top: prevScroll, behavior: "instant" });
      return;
    }
    if (cState.hideStaged && cState.stagedByPlayer.has(playerId)) {
      existingNode.remove();
      window.scrollTo({ top: prevScroll, behavior: "instant" });
      return;
    }
    const grp = buildGroupForPlayer(playerId);
    if (!grp) {
      existingNode.remove();
      return;
    }
    const replacement = buildPlayerReviewCard(grp);
    existingNode.replaceWith(replacement);
    window.scrollTo({ top: prevScroll, behavior: "instant" });
  }

  function buildCollapsedStagedCard(grp, staged) {
    let tagCls = "tag tag-staged";
    let tagTxt = "En lote: Aprobar";
    let summaryTxt = "";
    if (staged.kind === "approve") {
      const b = staged.bio || {};
      const posArr = [b.primary_position || "", ...(b.secondary_positions || [])].filter(Boolean);
      const nApp = (staged.approvedSubmissionIds || staged.submissionIds || []).length;
      const nRej = (staged.rejectedSubmissionIds || []).length;
      const pCounts = [];
      if (nApp) pCounts.push(`${nApp} aprob.`);
      if (nRej) pCounts.push(`${nRej} rech.`);
      summaryTxt =
        `Fecha: ${formatDmy(b.birth_date)}` +
        (isUnder16(b.birth_date) ? " [<16 privado]" : "") +
        ` · Lugar: ${b.birth_place || "—"}` +
        ` · Pos.: ${posArr.length ? posArr.join(", ") : "—"}` +
        (pCounts.length ? ` (${pCounts.join(" · ")})` : "");
    } else if (staged.kind === "reject_all") {
      tagCls = "tag tag-dup";
      tagTxt = `En lote: Rechazar (${(staged.submissionIds || []).length})`;
      summaryTxt = "Se descartarán las propuestas pendientes.";
    } else if (staged.kind === "delete_subs") {
      tagCls = "tag tag-minor";
      tagTxt = `En lote: Borrar (${(staged.submissionIds || []).length})`;
      summaryTxt = "Se eliminarán definitivamente los envíos.";
    }

    const btnExpand = el("button", { type: "button", class: "btn btn-sm", text: "Expandir / editar" });
    btnExpand.addEventListener("click", () => {
      cState.expandedStagedIds.add(grp.playerId);
      refreshSingleCardOrView(grp.playerId);
    });

    const btnUnstage = el("button", { type: "button", class: "btn btn-sm", text: "Quitar del lote" });
    btnUnstage.addEventListener("click", () => {
      cState.stagedByPlayer.delete(grp.playerId);
      cState.expandedStagedIds.delete(grp.playerId);
      refreshSingleCardOrView(grp.playerId);
    });

    return el(
      "div",
      {
        class: "contrib-card is-staged is-collapsed",
        "data-player-card-id": grp.playerId,
      },
      [
        el("div", { class: "contrib-collapsed-row" }, [
          el("div", { class: "row-inline contrib-collapsed-info" }, [
            el("span", { class: tagCls, text: tagTxt }),
            el("strong", { text: grp.playerName }),
            el("span", { class: "muted", text: summaryTxt }),
          ]),
          el("div", { class: "row-inline" }, [btnExpand, btnUnstage]),
        ]),
      ]
    );
  }

  function buildPlayerReviewCard(grp) {
    const existing = cState.approvedById.get(grp.playerId) || null;
    const staged = cState.stagedByPlayer.get(grp.playerId) || null;

    // Auto-collapse staged cards into a sleek 1-line bar unless user clicked "Expandir / editar"
    if (staged && !cState.expandedStagedIds.has(grp.playerId)) {
      return buildCollapsedStagedCard(grp, staged);
    }

    const card = el("div", {
      class:
        `contrib-card${grp.hasDuplicates ? " has-duplicates" : ""}` +
        `${staged ? " is-staged" : ""}`,
      "data-player-card-id": grp.playerId,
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
    if (staged) {
      const sLbl =
        staged.kind === "approve"
          ? "En lote: Aprobar"
          : staged.kind === "reject_all"
          ? "En lote: Rechazar"
          : "En lote: Borrar";
      badges.appendChild(el("span", { class: "tag tag-staged", text: sLbl }));
    }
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

    // Smart union merge across ALL proposals (fills complementary fields & detects conflicts)
    const stagedBio = staged && staged.kind === "approve" ? staged.bio : null;
    const distinctDobs = Array.from(new Set(grp.items.map((s) => s.birth_date || "").filter(Boolean)));
    const distinctPlaces = Array.from(
      new Set(grp.items.map((s) => s.birth_place_city_mk || s.birth_place_custom || "").filter(Boolean))
    );
    const distinctPosKeys = Array.from(
      new Set(
        grp.items
          .map((s) => {
            const p = s.primary_position || "";
            const sc = Array.isArray(s.secondary_positions) ? s.secondary_positions.slice().sort() : [];
            return p || sc.length ? `${p}|${sc.join(",")}` : "";
          })
          .filter(Boolean)
      )
    );
    const conflicts = [];
    if (distinctDobs.length > 1) conflicts.push("Fecha");
    if (distinctPlaces.length > 1) conflicts.push("Lugar");
    if (distinctPosKeys.length > 1) conflicts.push("Posición");

    const lastDobSub = [...grp.items].reverse().find((s) => s.birth_date);
    const lastPlaceSub = [...grp.items].reverse().find((s) => s.birth_place_city_mk || s.birth_place_custom);
    const lastPosSub = [...grp.items]
      .reverse()
      .find((s) => s.primary_position || (Array.isArray(s.secondary_positions) && s.secondary_positions.length));

    const initDob = stagedBio
      ? stagedBio.birth_date || ""
      : (lastDobSub && lastDobSub.birth_date) || (existing && existing.birth_date) || "";
    const initPlace = stagedBio
      ? stagedBio.birth_place || ""
      : (lastPlaceSub && (lastPlaceSub.birth_place_city_mk || lastPlaceSub.birth_place_custom)) ||
        (existing && existing.birth_place) ||
        "";
    const initPrim = stagedBio
      ? stagedBio.primary_position || ""
      : (lastPosSub && lastPosSub.primary_position) || (existing && existing.primary_position) || "";
    const initSecs = stagedBio
      ? stagedBio.secondary_positions || []
      : lastPosSub
      ? lastPosSub.secondary_positions || []
      : (existing && existing.secondary_positions) || [];

    // Per-proposal decision state: 'approve' | 'reject' | 'keep' (leave pending)
    const decisions = new Map();
    const stagedApprovedSet = new Set(
      (staged && (staged.approvedSubmissionIds || (staged.kind === "approve" ? staged.submissionIds : []))) || []
    );
    const stagedRejectedSet = new Set(
      (staged && (staged.rejectedSubmissionIds || (staged.kind === "reject_all" ? staged.submissionIds : []))) || []
    );
    for (const sub of grp.items) {
      if (staged) {
        if (stagedApprovedSet.has(sub._docId)) decisions.set(sub._docId, "approve");
        else if (stagedRejectedSet.has(sub._docId)) decisions.set(sub._docId, "reject");
        else decisions.set(sub._docId, "keep");
      } else if (cState.stagedRejectSingle.has(sub._docId)) {
        decisions.set(sub._docId, "reject");
      } else {
        decisions.set(sub._docId, "approve");
      }
    }

    if (conflicts.length > 0) {
      card.appendChild(
        el("div", {
          class: "contrib-conflict-box",
          text: `Conflicto entre propuestas en: ${conflicts.join(", ")} — haz clic en el dato correcto de cada propuesta para elegirlo y marca Aprobar / Rechazar en cada una.`,
        })
      );
    }

    const fieldPillUpdaters = [];
    function refreshFieldPills() {
      for (const fn of fieldPillUpdaters) fn();
    }

    const datePicker = createDatePicker(initDob, refreshFieldPills);
    const placeInput = el("input", {
      type: "text",
      list: "dl-cities",
      value: initPlace,
      maxlength: "120",
      placeholder: "Ciudad de gradovi.txt o texto libre...",
    });
    placeInput.addEventListener("input", refreshFieldPills);
    const pitchWidget = createAdminPitch(initPrim, initSecs);
    pitchWidget.el.addEventListener("click", () => window.setTimeout(refreshFieldPills, 0));

    // Action button declared early so per-proposal decision toggles can refresh its label
    const btnApprove = el("button", { type: "button", class: "btn btn-primary", text: "Añadir al lote" });
    const decisionRowUpdaters = [];

    function refreshCardDecisionSummary() {
      let nApp = 0;
      let nRej = 0;
      let nKeep = 0;
      for (const d of decisions.values()) {
        if (d === "approve") nApp += 1;
        else if (d === "reject") nRej += 1;
        else nKeep += 1;
      }
      for (const fn of decisionRowUpdaters) fn();

      if (grp.items.length === 1) {
        if (nApp === 1) {
          btnApprove.textContent =
            staged && staged.kind === "approve" ? "Actualizar en lote" : "Añadir al lote (aprobar)";
        } else if (nRej === 1) {
          btnApprove.textContent = "Añadir al lote (rechazar)";
        } else {
          btnApprove.textContent = "Dejar pendiente (sin cambios)";
        }
        return;
      }
      const parts = [];
      if (nApp) parts.push(`${nApp} aprob.`);
      if (nRej) parts.push(`${nRej} rech.`);
      if (nKeep) parts.push(`${nKeep} pend.`);
      const prefix = staged ? "Actualizar en lote" : "Añadir al lote";
      btnApprove.textContent = parts.length ? `${prefix} (${parts.join(" · ")})` : `${prefix}`;
    }

    // List ALL pending submissions with clickable per-field pills & per-proposal disposition
    const subsList = el("div", { class: "contrib-subs-list" });
    grp.items.forEach((sub, idx) => {
      const subPlaceVal = sub.birth_place_city_mk || sub.birth_place_custom || "";
      const subPlaceLabel = sub.birth_place_city_mk
        ? `${sub.birth_place_city_mk} (gradovi)`
        : sub.birth_place_custom
        ? `${sub.birth_place_custom} (Otro)`
        : "";
      const subSecs = Array.isArray(sub.secondary_positions) ? sub.secondary_positions : [];
      const subPosLabel =
        (sub.primary_position ? sub.primary_position : "") +
        (subSecs.length ? `${sub.primary_position ? " + " : ""}${subSecs.join(", ")}` : "");
      const tsStr = sub.created_at ? String(sub.created_at).replace("T", " ").slice(0, 16) + " UTC" : "";

      // Clickable per-field pick pills
      const fieldsWrap = el("div", { class: "contrib-sub-pills" });

      if (sub.birth_date) {
        const dobTxt = `${formatDmy(sub.birth_date)}${isUnder16(sub.birth_date) ? " [<16]" : ""}`;
        const pillDob = el("button", {
          type: "button",
          class: "contrib-pick-pill",
          title: "Usar esta fecha en el editor",
          text: `Fecha: ${dobTxt}`,
        });
        pillDob.addEventListener("click", () => {
          datePicker.setValue(sub.birth_date);
          decisions.set(sub._docId, "approve");
          refreshFieldPills();
          refreshCardDecisionSummary();
        });
        fieldPillUpdaters.push(() => {
          pillDob.classList.toggle("is-applied", datePicker.getValue() === sub.birth_date);
        });
        fieldsWrap.appendChild(pillDob);
      }

      if (subPlaceVal) {
        const pillPlace = el("button", {
          type: "button",
          class: "contrib-pick-pill",
          title: "Usar este lugar en el editor",
          text: `Lugar: ${subPlaceLabel}`,
        });
        pillPlace.addEventListener("click", () => {
          placeInput.value = subPlaceVal;
          decisions.set(sub._docId, "approve");
          refreshFieldPills();
          refreshCardDecisionSummary();
        });
        fieldPillUpdaters.push(() => {
          pillPlace.classList.toggle("is-applied", placeInput.value.trim() === subPlaceVal);
        });
        fieldsWrap.appendChild(pillPlace);
      }

      if (sub.primary_position || subSecs.length) {
        const pillPos = el("button", {
          type: "button",
          class: "contrib-pick-pill",
          title: "Usar estas posiciones en el editor",
          text: `Posición: ${subPosLabel}`,
        });
        pillPos.addEventListener("click", () => {
          pitchWidget.setValue(sub.primary_position || "", subSecs);
          decisions.set(sub._docId, "approve");
          refreshFieldPills();
          refreshCardDecisionSummary();
        });
        fieldPillUpdaters.push(() => {
          const cur = pitchWidget.getValue();
          const samePrim = (cur.primary || "") === (sub.primary_position || "");
          const sameSec = cur.secondary.slice().sort().join(",") === subSecs.slice().sort().join(",");
          pillPos.classList.toggle("is-applied", samePrim && sameSec);
        });
        fieldsWrap.appendChild(pillPos);
      }

      if (sub.note) {
        fieldsWrap.appendChild(el("span", { class: "contrib-note-chip", text: `Nota: ${sub.note}` }));
      }

      const btnUseAll = el("button", {
        type: "button",
        class: "btn btn-sm",
        text: "Usar toda esta",
      });
      btnUseAll.addEventListener("click", () => {
        if (sub.birth_date) datePicker.setValue(sub.birth_date);
        if (subPlaceVal) placeInput.value = subPlaceVal;
        if (sub.primary_position || subSecs.length) {
          pitchWidget.setValue(sub.primary_position || "", subSecs);
        }
        decisions.set(sub._docId, "approve");
        refreshFieldPills();
        refreshCardDecisionSummary();
      });

      // 3-way per-proposal disposition selector: Aprobar / Rechazar / Pendiente
      const segWrap = el("div", { class: "contrib-dec-group", role: "group" });
      const bDecApp = el("button", { type: "button", class: "contrib-dec-btn", text: "Aprobar" });
      const bDecRej = el("button", { type: "button", class: "contrib-dec-btn", text: "Rechazar" });
      const bDecKeep = el("button", { type: "button", class: "contrib-dec-btn", text: "Pendiente" });
      segWrap.appendChild(bDecApp);
      segWrap.appendChild(bDecRej);
      segWrap.appendChild(bDecKeep);

      const itemRow = el("div", { class: "contrib-sub-item" }, [
        el("div", { class: "contrib-sub-top" }, [
          el("div", { class: "contrib-sub-meta" }, [
            el("strong", { text: `Propuesta #${idx + 1}` }),
            el("span", { class: "muted", text: ` · ${tsStr} · idioma: ${sub.lang || "?"}` }),
          ]),
          el("div", { class: "row-inline" }, [btnUseAll, segWrap]),
        ]),
        fieldsWrap,
      ]);

      const setDec = (mode) => {
        decisions.set(sub._docId, mode);
        refreshCardDecisionSummary();
      };
      bDecApp.addEventListener("click", () => setDec("approve"));
      bDecRej.addEventListener("click", () => setDec("reject"));
      bDecKeep.addEventListener("click", () => setDec("keep"));

      decisionRowUpdaters.push(() => {
        const mode = decisions.get(sub._docId) || "approve";
        bDecApp.classList.toggle("is-on-approve", mode === "approve");
        bDecRej.classList.toggle("is-on-reject", mode === "reject");
        bDecKeep.classList.toggle("is-on-keep", mode === "keep");
        itemRow.classList.toggle("is-staged-reject", mode === "reject");
        itemRow.classList.toggle("is-dec-keep", mode === "keep");
      });

      subsList.appendChild(itemRow);
    });
    card.appendChild(subsList);
    refreshFieldPills();
    refreshCardDecisionSummary();

    const btnRejAll = el("button", {
      type: "button",
      class: "btn",
      text: grp.items.length > 1 ? `Rechazar todas (${grp.items.length})` : "Rechazar (lote)",
    });
    const btnDelAll = el("button", {
      type: "button",
      class: "btn btn-danger",
      text: "Borrar envío(s) (lote)",
    });
    const btnUnstage = staged
      ? el("button", { type: "button", class: "btn", text: "Quitar del lote" })
      : null;

    btnApprove.addEventListener("click", () => {
      const appIds = [];
      const rejIds = [];
      for (const sub of grp.items) {
        const d = decisions.get(sub._docId) || "approve";
        if (d === "approve") appIds.push(sub._docId);
        else if (d === "reject") rejIds.push(sub._docId);
      }

      if (appIds.length === 0 && rejIds.length === 0) {
        cState.stagedByPlayer.delete(grp.playerId);
        cState.expandedStagedIds.delete(grp.playerId);
        notify(`Todas las propuestas de ${grp.playerName} quedan pendientes.`, "ok");
        refreshSingleCardOrView(grp.playerId);
        return;
      }

      // Clear any legacy single-reject markers for this player
      for (const sub of grp.items) cState.stagedRejectSingle.delete(sub._docId);

      if (appIds.length === 0) {
        cState.stagedByPlayer.set(grp.playerId, {
          kind: "reject_all",
          playerId: grp.playerId,
          playerName: grp.playerName,
          submissionIds: rejIds,
        });
        cState.expandedStagedIds.delete(grp.playerId);
        refreshSingleCardOrView(grp.playerId);
        return;
      }

      if (datePicker.hasPartial()) {
        notify("La fecha de nacimiento está incompleta (elige día, mes y año o déjala vacía).", "err");
        return;
      }
      const birthDate = datePicker.getValue();
      const birthPlace = placeInput.value.trim().slice(0, 120);
      const { primary, secondary } = pitchWidget.getValue();
      if (!birthDate && !birthPlace && !primary && secondary.length === 0) {
        notify("No hay ningún dato en el editor para aprobar. Marca Rechazar o rellena algún campo.", "err");
        return;
      }
      cState.stagedByPlayer.set(grp.playerId, {
        kind: "approve",
        playerId: grp.playerId,
        playerName: grp.playerName,
        bio: {
          birth_date: birthDate,
          birth_place: birthPlace,
          primary_position: primary,
          secondary_positions: secondary,
        },
        approvedSubmissionIds: appIds,
        rejectedSubmissionIds: rejIds,
        submissionIds: appIds,
      });
      cState.expandedStagedIds.delete(grp.playerId);
      refreshSingleCardOrView(grp.playerId);
    });

    btnRejAll.addEventListener("click", () => {
      cState.stagedByPlayer.set(grp.playerId, {
        kind: "reject_all",
        playerId: grp.playerId,
        playerName: grp.playerName,
        submissionIds: grp.items.map((it) => it._docId),
      });
      cState.expandedStagedIds.delete(grp.playerId);
      refreshSingleCardOrView(grp.playerId);
    });

    btnDelAll.addEventListener("click", () => {
      cState.stagedByPlayer.set(grp.playerId, {
        kind: "delete_subs",
        playerId: grp.playerId,
        playerName: grp.playerName,
        submissionIds: grp.items.map((it) => it._docId),
      });
      cState.expandedStagedIds.delete(grp.playerId);
      refreshSingleCardOrView(grp.playerId);
    });

    if (btnUnstage) {
      btnUnstage.addEventListener("click", () => {
        cState.stagedByPlayer.delete(grp.playerId);
        cState.expandedStagedIds.delete(grp.playerId);
        refreshSingleCardOrView(grp.playerId);
      });
    }

    const actionButtons = [btnApprove, btnRejAll, btnDelAll];
    if (btnUnstage) actionButtons.push(btnUnstage);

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
        el("div", { class: "row-inline contrib-card-actions" }, actionButtons),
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

      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Borrar (lote)" });
      btnDel.addEventListener("click", () => {
        cState.stagedByPlayer.set(r.playerId, {
          kind: "delete_approved",
          playerId: r.playerId,
          playerName: r.playerName,
        });
        renderView();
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

  function renderMissingActiveTable() {
    const tbody = $("contrib-missing-tbody");
    const summaryEl = $("contrib-missing-summary");
    if (!tbody) return;
    clearNode(tbody);

    const activeList = (cState.meta && cState.meta.active_players_bio) || [];
    const q = cState.searchQuery.trim().toLowerCase();
    const flt = cState.missingFilter || "any_missing";

    const enriched = activeList.map((p) => {
      const app = cState.approvedById.get(p.id);
      const staged = cState.stagedByPlayer.get(p.id);
      const effBio = staged && staged.kind === "approve" ? staged.bio : app;
      const hasDob = p.has_dob || Boolean(effBio && effBio.birth_date);
      const hasPlace = p.has_place || Boolean(effBio && effBio.birth_place);
      const hasPos = p.has_pos || Boolean(effBio && effBio.primary_position);
      const missing = [];
      if (!hasPos) missing.push("Posición");
      if (!hasDob) missing.push("Fecha nac.");
      if (!hasPlace) missing.push("Lugar");
      return { ...p, app, staged, hasDob, hasPlace, hasPos, missing };
    });

    const filtered = enriched.filter((p) => {
      if (flt === "any_missing" && p.missing.length === 0) return false;
      if (flt === "no_pos" && p.hasPos) return false;
      if (flt === "no_dob" && p.hasDob) return false;
      if (flt === "no_place" && p.hasPlace) return false;
      if (cState.hideStaged && p.staged) return false;
      if (q) {
        return (
          p.name.toLowerCase().includes(q) ||
          p.id.toLowerCase().includes(q) ||
          String(p.club || "").toLowerCase().includes(q)
        );
      }
      return true;
    });

    const slice = filtered.slice(0, 150);
    if (summaryEl) {
      summaryEl.textContent =
        filtered.length > 150
          ? `Mostrando top ${slice.length} de ${filtered.length} jugadoras activas (ordenadas por partidos).`
          : `${filtered.length} jugadora(s) activa(s)`;
    }

    for (const p of slice) {
      const btnEdit = el("button", {
        type: "button",
        class: p.staged ? "btn btn-sm" : "btn btn-primary btn-sm",
        text: p.staged ? "En lote (editar)" : "Añadir / editar bio",
      });
      btnEdit.addEventListener("click", () => openDirectBioEditor(p));

      const missingCell = p.missing.length
        ? el("span", { class: "muted", text: p.missing.join(", ") })
        : el("span", { class: "tag", text: "Completa" });

      tbody.appendChild(
        el("tr", null, [
          el("td", { text: p.name }),
          el("td", { text: p.club || "—" }),
          el("td", { class: "num", text: String(p.apps) }),
          el("td", null, [missingCell]),
          el("td", null, [btnEdit]),
        ])
      );
    }

    if (slice.length === 0) {
      tbody.appendChild(
        el("tr", null, [
          el("td", { colspan: "5", class: "muted", text: "No hay jugadoras que coincidan con el filtro." }),
        ])
      );
    }
  }

  function openDirectBioEditor(p) {
    const box = $("contrib-missing-editor");
    if (!box) return;
    clearNode(box);
    box.classList.remove("hidden");

    const existing = cState.approvedById.get(p.id) || {};
    const staged = cState.stagedByPlayer.get(p.id);
    const seed = staged && staged.kind === "approve" && staged.bio ? staged.bio : existing;

    const datePicker = createDatePicker(seed.birth_date || "");
    const placeInput = el("input", {
      type: "text",
      list: "dl-cities",
      value: seed.birth_place || "",
      maxlength: "120",
      placeholder: "Ciudad (MK de gradovi.txt o texto libre)...",
    });
    const pitchWidget = createAdminPitch(seed.primary_position || "", seed.secondary_positions || []);

    const btnSave = el("button", { type: "button", class: "btn btn-primary", text: "Añadir al lote" });
    const btnClose = el("button", { type: "button", class: "btn", text: "Cerrar" });

    btnSave.addEventListener("click", () => {
      if (datePicker.hasPartial()) {
        notify("La fecha de nacimiento está incompleta (elige día, mes y año o déjala vacía).", "err");
        return;
      }
      const birthDate = datePicker.getValue();
      const birthPlace = placeInput.value.trim().slice(0, 120);
      const { primary, secondary } = pitchWidget.getValue();
      if (!birthDate && !birthPlace && !primary && secondary.length === 0) {
        notify("Rellena al menos un campo (fecha, lugar o posición).", "err");
        return;
      }
      cState.stagedByPlayer.set(p.id, {
        kind: "approve",
        playerId: p.id,
        playerName: p.name,
        bio: {
          birth_date: birthDate,
          birth_place: birthPlace,
          primary_position: primary,
          secondary_positions: secondary,
        },
        approvedSubmissionIds: [],
        rejectedSubmissionIds: [],
        submissionIds: [],
      });
      box.classList.add("hidden");
      clearNode(box);
      notify(`Bio directa de ${p.name} añadida al lote.`, "ok");
      renderView();
    });

    btnClose.addEventListener("click", () => {
      box.classList.add("hidden");
      clearNode(box);
    });

    box.appendChild(
      el("div", { class: "section-card" }, [
        el("h3", { text: `Editar bio directa: ${p.name} (${p.club || "—"})` }),
        el("div", { class: "contrib-edit-grid" }, [
          el("div", { class: "contrib-edit-col" }, [
            el("div", { class: "field" }, [
              el("label", { text: "Fecha de nacimiento (DD/MM/AAAA)" }),
              datePicker.el,
            ]),
            el("div", { class: "field" }, [
              el("label", { text: "Lugar de nacimiento" }),
              placeInput,
            ]),
            el("div", { class: "row-inline contrib-card-actions" }, [btnSave, btnClose]),
          ]),
          el("div", { class: "contrib-edit-col" }, [
            el("div", { class: "field" }, [
              el("label", { text: "Posición principal y secundarias" }),
              pitchWidget.el,
            ]),
          ]),
        ]),
      ])
    );
    box.scrollIntoView({ behavior: "smooth", block: "nearest" });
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

    const btnSave = el("button", { type: "button", class: "btn btn-primary", text: "Añadir edición al lote" });
    const btnClose = el("button", { type: "button", class: "btn", text: "Cerrar" });

    btnClose.addEventListener("click", () => {
      clearNode(box);
      box.classList.add("hidden");
    });

    btnSave.addEventListener("click", () => {
      if (datePicker.hasPartial()) {
        notify("La fecha de nacimiento está incompleta.", "err");
        return;
      }
      const { primary, secondary } = pitchWidget.getValue();
      const prevStaged = cState.stagedByPlayer.get(rec.playerId);
      const prevSubIds =
        prevStaged && Array.isArray(prevStaged.submissionIds) ? prevStaged.submissionIds : [];
      cState.stagedByPlayer.set(rec.playerId, {
        kind: "approve",
        playerId: rec.playerId,
        playerName: rec.playerName,
        bio: {
          birth_date: datePicker.getValue(),
          birth_place: placeInput.value.trim().slice(0, 120),
          primary_position: primary,
          secondary_positions: secondary,
        },
        submissionIds: prevSubIds,
      });
      clearNode(box);
      box.classList.add("hidden");
      renderView();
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
   * Single atomic batch commit of all staged player bio changes
   * ----------------------------------------------------------------------- */
  async function commitStagedBatch() {
    const counts = countStagedOps();
    if (counts.total === 0) return;

    const btnCommit = $("btn-staging-commit");
    if (btnCommit) {
      btnCommit.disabled = true;
      btnCommit.textContent = "Guardando lote...";
    }

    try {
      const writes = [];
      const seenSubIds = new Set();

      for (const item of cState.stagedByPlayer.values()) {
        if (item.kind === "approve") {
          const prev = cState.approvedById.get(item.playerId);
          const prevSubIds = Array.isArray(prev && prev.approved_from_submission_ids)
            ? prev.approved_from_submission_ids
            : [];
          const appSubIds = item.approvedSubmissionIds || item.submissionIds || [];
          const rejSubIds = item.rejectedSubmissionIds || [];
          const mergedIds = Array.from(new Set([...prevSubIds, ...appSubIds])).slice(-100);
          const bio = item.bio || {};

          writes.push({
            update: {
              name: fsDocPath("player_bio_approved", item.playerId),
              fields: {
                player_id: { stringValue: item.playerId },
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
          });

          for (const sid of appSubIds) {
            if (seenSubIds.has(sid)) continue;
            seenSubIds.add(sid);
            writes.push({
              update: {
                name: fsDocPath("player_submissions", sid),
                fields: { status: { stringValue: "approved" } },
              },
              updateMask: { fieldPaths: ["status"] },
              updateTransforms: [{ fieldPath: "reviewed_at", setToServerValue: "REQUEST_TIME" }],
            });
          }

          for (const sid of rejSubIds) {
            if (seenSubIds.has(sid)) continue;
            seenSubIds.add(sid);
            writes.push({
              update: {
                name: fsDocPath("player_submissions", sid),
                fields: { status: { stringValue: "rejected" } },
              },
              updateMask: { fieldPaths: ["status"] },
              updateTransforms: [{ fieldPath: "reviewed_at", setToServerValue: "REQUEST_TIME" }],
            });
          }
        } else if (item.kind === "reject_all") {
          for (const sid of item.submissionIds || []) {
            if (seenSubIds.has(sid)) continue;
            seenSubIds.add(sid);
            writes.push({
              update: {
                name: fsDocPath("player_submissions", sid),
                fields: { status: { stringValue: "rejected" } },
              },
              updateMask: { fieldPaths: ["status"] },
              updateTransforms: [{ fieldPath: "reviewed_at", setToServerValue: "REQUEST_TIME" }],
            });
          }
        } else if (item.kind === "delete_subs") {
          for (const sid of item.submissionIds || []) {
            if (seenSubIds.has(sid)) continue;
            seenSubIds.add(sid);
            writes.push({ delete: fsDocPath("player_submissions", sid) });
          }
        } else if (item.kind === "delete_approved") {
          writes.push({ delete: fsDocPath("player_bio_approved", item.playerId) });
        }
      }

      for (const sid of Array.from(cState.stagedRejectSingle)) {
        if (seenSubIds.has(sid)) continue;
        seenSubIds.add(sid);
        writes.push({
          update: {
            name: fsDocPath("player_submissions", sid),
            fields: { status: { stringValue: "rejected" } },
          },
          updateMask: { fieldPaths: ["status"] },
          updateTransforms: [{ fieldPath: "reviewed_at", setToServerValue: "REQUEST_TIME" }],
        });
      }

      // Firestore commit supports up to 500 writes per batch; chunk safely at 400
      for (let i = 0; i < writes.length; i += 400) {
        await fsCommit(writes.slice(i, i + 400));
      }

      cState.stagedByPlayer.clear();
      cState.stagedRejectSingle.clear();
      notify(
        `Commit completado en un solo lote: ${counts.approves} aprobada(s), ${counts.rejects} rechazada(s), ${counts.deletes} borrado(s).`,
        "ok"
      );
      await refreshFirestoreData();

      const chkReb = $("chk-staging-rebuild");
      if (chkReb && chkReb.checked && typeof cState.triggerRebuildCb === "function") {
        await cState.triggerRebuildCb();
      }
    } catch (err) {
      notify(`Error al guardar el lote: ${err.message}`, "err");
    } finally {
      if (btnCommit) btnCommit.disabled = false;
      renderStagingBar();
    }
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
    const btnSubM = $("btn-csub-missing");
    const selMissFlt = $("contrib-missing-filter");
    const chkDup = $("chk-contrib-dups");
    const chkHideStaged = $("chk-contrib-hide-staged");
    const inpSearch = $("contrib-search");
    const btnStToggle = $("btn-staging-toggle");
    const btnStClear = $("btn-staging-clear");
    const btnStCommit = $("btn-staging-commit");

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
    if (btnSubM) {
      btnSubM.addEventListener("click", () => {
        cState.subtab = "missing";
        renderView();
      });
    }
    if (selMissFlt) {
      selMissFlt.addEventListener("change", () => {
        cState.missingFilter = selMissFlt.value || "any_missing";
        renderMissingActiveTable();
      });
    }
    if (chkDup) {
      chkDup.addEventListener("change", () => {
        cState.onlyDuplicates = chkDup.checked;
        renderPendingGroups();
      });
    }
    if (chkHideStaged) {
      chkHideStaged.addEventListener("change", () => {
        cState.hideStaged = chkHideStaged.checked;
        renderPendingGroups();
      });
    }
    if (btnStToggle) {
      btnStToggle.addEventListener("click", () => {
        cState.stagingExpanded = !cState.stagingExpanded;
        renderStagingBar();
      });
    }
    if (btnStClear) {
      btnStClear.addEventListener("click", () => {
        cState.stagedByPlayer.clear();
        cState.stagedRejectSingle.clear();
        cState.expandedStagedIds.clear();
        renderView();
      });
    }
    if (btnStCommit) {
      btnStCommit.addEventListener("click", () => commitStagedBatch());
    }

    window.addEventListener("beforeunload", (ev) => {
      if (countStagedOps().total > 0) {
        ev.preventDefault();
        ev.returnValue = "";
      }
    });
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
