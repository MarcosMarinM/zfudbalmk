/* zfudbalmk /admin/ SPA controller (zero third-party dependencies, strict CSP safe). */

(function () {
  "use strict";

  const CryptoMod = window.ZfAdminCrypto;
  const Validators = window.ZfAdminValidators;
  const Adapters = window.ZfAdminAdapters;
  const Editor = window.ZfMatchEditor;

  const state = {
    meta: null,
    seasonIndex: new Map(),
    seasonDetail: new Map(),
    currentSeasonSlug: "",
    activeMatch: null,
    activeMatchDetail: null,
    editorInitial: null,
    editorCurrent: null,
    manualState: Editor.createEmptyEditorState(),
    mode: "readonly", // "local" | "github" | "readonly"
    localToken: "",
    adapter: null,
    repoOwner: "MarcosMarinM",
    repoName: "zfudbalmk",
    branch: "main",
    pendingCommit: null,
    knownMatchIds: new Set(),
    knownClubs: new Set(),
    knownCompIds: new Set(),
    officialIds: new Set(),
    overrideMatchIds: new Set(),
    healthStaged: new Map(),
  };

  function $(id) {
    return document.getElementById(id);
  }

  function el(tag, attrs, children) {
    const node = document.createElement(tag);
    if (attrs) {
      for (const [k, v] of Object.entries(attrs)) {
        if (k === "class") node.className = v;
        else if (k === "text") node.textContent = v;
        else if (k.startsWith("data-")) node.setAttribute(k, String(v));
        else if (k === "type" || k === "href" || k === "target" || k === "rel" || k === "value") {
          node.setAttribute(k, String(v));
        }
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
    while (node.firstChild) node.removeChild(node.firstChild);
  }

  function showBanner(msg, kind) {
    const b = $("global-banner");
    clearNode(b);
    b.className = "banner" + (kind ? ` ${kind}` : "");
    b.appendChild(el("span", { text: msg }));
    const closeBtn = el("button", { type: "button", class: "btn btn-sm", text: "Ocultar" });
    closeBtn.addEventListener("click", () => b.classList.add("hidden"));
    b.appendChild(closeBtn);
    b.classList.remove("hidden");
  }

  function showActionsBanner(contentNodes, kind) {
    const b = $("actions-banner");
    clearNode(b);
    b.className = "banner" + (kind ? ` ${kind}` : "");
    for (const n of contentNodes) b.appendChild(n);
    b.classList.remove("hidden");
  }

  function optInt(val) {
    if (val === "" || val === null || val === undefined) return null;
    const n = Number(val);
    return Number.isInteger(n) ? n : null;
  }

  /* Theme toggle */
  function initTheme() {
    const saved = localStorage.getItem("zf_admin_theme") || "light";
    applyTheme(saved);
    $("btn-theme").addEventListener("click", () => {
      const next = document.documentElement.getAttribute("data-theme") === "dark" ? "light" : "dark";
      applyTheme(next);
      localStorage.setItem("zf_admin_theme", next);
    });
  }

  function applyTheme(theme) {
    if (theme === "dark") {
      document.documentElement.setAttribute("data-theme", "dark");
      $("btn-theme").textContent = "Tema claro";
    } else {
      document.documentElement.removeAttribute("data-theme");
      $("btn-theme").textContent = "Tema oscuro";
    }
  }

  /* Connection mode detection (Local mode vs GitHub PAT) */
  async function detectConnection() {
    const params = new URLSearchParams(window.location.search);
    const urlTok = params.get("token") || "";
    if (urlTok) {
      sessionStorage.setItem("zf_admin_local_token", urlTok);
      if (window.history && window.history.replaceState) {
        params.delete("token");
        const cleanUrl = window.location.pathname + (params.toString() ? `?${params.toString()}` : "");
        window.history.replaceState({}, "", cleanUrl);
      }
    }
    const localTok = urlTok || sessionStorage.getItem("zf_admin_local_token") || "";
    if (localTok) {
      try {
        const res = await fetch("/api/mode", { headers: { "X-Admin-Token": localTok } });
        if (res.ok) {
          const info = await res.json();
          state.mode = "local";
          state.localToken = localTok;
          state.branch = info.branch || "main";
          state.adapter = new Adapters.LocalAdapter({ token: localTok, baseUrl: "" });
          updateConnUi();
          return;
        }
      } catch (_err) {
        // Not running under local server
      }
    }

    const savedRepo = localStorage.getItem("zf_admin_repo") || "MarcosMarinM/zfudbalmk";
    const savedBranch = localStorage.getItem("zf_admin_branch") || "main";
    const parts = savedRepo.split("/");
    if (parts.length === 2) {
      state.repoOwner = parts[0];
      state.repoName = parts[1];
    }
    state.branch = savedBranch;

    const sessTok = CryptoMod.getSessionToken();
    if (sessTok) {
      state.mode = "github";
      state.adapter = new Adapters.GitHubAdapter({
        owner: state.repoOwner,
        repo: state.repoName,
        branch: state.branch,
        token: sessTok,
      });
    } else {
      state.mode = "readonly";
      state.adapter = null;
    }
    updateConnUi();
  }

  function updateConnUi() {
    const pill = $("conn-status");
    const btnLocal = $("btn-local-build");
    const btnAuth = $("btn-auth");
    if (state.mode === "local") {
      pill.textContent = `Modo local (${state.branch})`;
      pill.className = "status-pill is-connected";
      btnLocal.classList.remove("hidden");
      btnAuth.textContent = "Publicar vía GitHub";
    } else if (state.mode === "github") {
      pill.textContent = `GitHub: ${state.repoOwner}/${state.repoName}@${state.branch}`;
      pill.className = "status-pill is-connected";
      btnLocal.classList.add("hidden");
      btnAuth.textContent = "Cuenta GitHub";
    } else {
      pill.textContent = CryptoMod.hasRememberedToken() ? "Bloqueado (desbloquear PAT)" : "Solo lectura";
      pill.className = "status-pill";
      btnLocal.classList.add("hidden");
      btnAuth.textContent = "Conectar GitHub";
    }
  }

  /* Data loading */
  async function loadMeta() {
    const res = await fetch("data/meta.json", { cache: "no-store" });
    if (!res.ok) {
      showBanner(
        "No se encontró data/meta.json. Ejecuta `zfudbalmk build-admin` para generar el catálogo.",
        "warn"
      );
      return;
    }
    state.meta = await res.json();
    state.knownClubs = new Set((state.meta.clubs || []).map((c) => c.mk));
    state.knownCompIds = new Set((state.meta.competitions || []).map((c) => c.competicion_id));
    state.officialIds = new Set((state.meta.txt_state.official_results || []).map((e) => e.id_partido));
    state.overrideMatchIds = new Set(state.meta.override_match_ids || []);

    populateDatalists();
    populateSeasonSelector();
    renderOfficialsTable();
    renderPenaltiesTable();
    renderSanctionsTable();
    renderWithdrawalsTable();
    renderCancelledCompsTable();
    renderDataHealthTab();

    $("mm-id").value = String(state.meta.next_manual_id || 900000000);
    $("mm-season").value = state.meta.current_season || "";
    $("sn-season").value = state.meta.current_season || "";
    renderManualVisualEditors();

    if (state.meta.seasons && state.meta.seasons.length > 0) {
      await selectSeason(state.meta.seasons[0].slug);
    }

    if (window.ZfAdminContributions && typeof window.ZfAdminContributions.init === "function") {
      await window.ZfAdminContributions.init({
        meta: state.meta,
        showBanner,
        triggerRebuild: triggerSiteRebuild,
      });
    }

    if (window.ZfAdminDictionaries && typeof window.ZfAdminDictionaries.init === "function") {
      window.ZfAdminDictionaries.init({
        prepareCommit,
        showBanner,
        getMeta: () => state.meta,
      });
    }
  }

  async function triggerSiteRebuild() {
    if (state.mode !== "github" || !state.adapter) {
      showBanner(
        "Conecta GitHub arriba para disparar un rebuild inmediato (o espera a la siguiente ejecución automática).",
        "warn"
      );
      return;
    }
    const tok = (state.adapter && state.adapter.token) || CryptoMod.getSessionToken();
    if (!tok) {
      showBanner("Desbloquea o conecta tu token de GitHub primero.", "warn");
      return;
    }
    try {
      const url = `https://api.github.com/repos/${state.repoOwner}/${state.repoName}/actions/workflows/scrape_and_deploy.yml/dispatches`;
      const res = await fetch(url, {
        method: "POST",
        headers: {
          Authorization: `Bearer ${tok}`,
          Accept: "application/vnd.github+json",
          "Content-Type": "application/json",
        },
        body: JSON.stringify({
          ref: state.branch || "main",
          inputs: { skip_scrape: "true", force_deploy: "true" },
        }),
      });
      if (res.status === 403) {
        showBanner(
          "Los cambios ya están guardados en Firestore, pero tu token de GitHub necesita permiso 'Actions: Read and write' para disparar el rebuild al instante (se publicarán solos en el próximo cron).",
          "warn"
        );
        return;
      }
      if (!res.ok) {
        throw new Error(`HTTP ${res.status}`);
      }
      showBanner("Rebuild y despliegue lanzados en GitHub Actions (tarda ~1-2 minutos).", "ok");
    } catch (err) {
      showBanner(`No se pudo disparar el workflow: ${err.message}`, "err");
    }
  }

  function populateDatalists() {
    const dlClubs = $("dl-clubs");
    clearNode(dlClubs);
    for (const c of state.meta.clubs || []) {
      dlClubs.appendChild(el("option", { value: c.mk }));
    }

    const dlCompNames = $("dl-comp-names");
    clearNode(dlCompNames);
    const uniqCompNames = Array.from(
      new Set((state.meta.competitions || []).map((c) => c.competicion_nombre))
    ).sort();
    for (const cn of uniqCompNames) {
      dlCompNames.appendChild(el("option", { value: cn }));
    }

    const dlSeasons = $("dl-seasons");
    clearNode(dlSeasons);
    for (const s of state.meta.seasons || []) {
      dlSeasons.appendChild(el("option", { value: s.season }));
    }

    const dlPlayers = $("dl-players");
    clearNode(dlPlayers);
    for (const p of state.meta.players || []) {
      dlPlayers.appendChild(el("option", { value: p.name }));
    }

    const dlRefs = $("dl-referees");
    clearNode(dlRefs);
    for (const r of state.meta.referees || []) {
      dlRefs.appendChild(el("option", { value: r }));
    }

    const dlStaff = $("dl-staff");
    clearNode(dlStaff);
    for (const st of state.meta.staff || []) {
      dlStaff.appendChild(el("option", { value: st }));
    }

    const dlStadiums = $("dl-stadiums");
    clearNode(dlStadiums);
    for (const std of state.meta.stadiums || []) {
      dlStadiums.appendChild(el("option", { value: std }));
    }

    // Unified search autocomplete containing ONLY final post-correction leagues, clubs, people & stadiums
    const dlSearch = $("dl-search-entities");
    clearNode(dlSearch);
    const seenSearch = new Set();
    const pushSearchOpt = (val) => {
      const s = String(val || "").trim();
      if (!s || seenSearch.has(s)) return;
      seenSearch.add(s);
      dlSearch.appendChild(el("option", { value: s }));
    };
    for (const cn of uniqCompNames) pushSearchOpt(cn);
    for (const c of state.meta.clubs || []) pushSearchOpt(c.mk);
    for (const p of state.meta.players || []) pushSearchOpt(p.name);
    for (const r of state.meta.referees || []) pushSearchOpt(r);
    for (const st of state.meta.staff || []) pushSearchOpt(st);
    for (const std of state.meta.stadiums || []) pushSearchOpt(std);
  }

  function populateSeasonSelector() {
    const sel = $("f-season");
    clearNode(sel);
    for (const s of state.meta.seasons || []) {
      sel.appendChild(el("option", { value: s.slug, text: `${s.season} (${s.match_count})` }));
    }
  }

  async function selectSeason(slug) {
    state.currentSeasonSlug = slug;
    if (!state.seasonIndex.has(slug)) {
      const res = await fetch(`data/index-${slug}.json`, { cache: "no-store" });
      if (!res.ok) {
        showBanner(`No se pudo cargar data/index-${slug}.json`, "err");
        return;
      }
      const rows = await res.json();
      state.seasonIndex.set(slug, rows);
      for (const r of rows) state.knownMatchIds.add(String(r.id_partido));
    }
    populateCompFilter();
    renderMatchesTable();
  }

  async function loadSeasonDetail(slug) {
    if (!state.seasonDetail.has(slug)) {
      const res = await fetch(`data/matches-${slug}.json`, { cache: "no-store" });
      if (!res.ok) throw new Error(`No se pudo cargar data/matches-${slug}.json`);
      state.seasonDetail.set(slug, await res.json());
    }
    return state.seasonDetail.get(slug);
  }

  function populateCompFilter() {
    const rows = state.seasonIndex.get(state.currentSeasonSlug) || [];
    const comps = Array.from(new Set(rows.map((r) => r.competicion_nombre))).sort();
    const sel = $("f-comp");
    clearNode(sel);
    sel.appendChild(el("option", { value: "", text: "Todas las competiciones" }));
    for (const c of comps) {
      sel.appendChild(el("option", { value: c, text: c }));
    }
  }

  function renderMatchesTable() {
    const rows = state.seasonIndex.get(state.currentSeasonSlug) || [];
    const compF = $("f-comp").value;
    const roundF = $("f-round").value.trim().toLowerCase();
    const flagF = $("f-flag").value;
    const searchF = $("f-search").value.trim().toLowerCase();

    const filtered = rows.filter((m) => {
      if (compF && m.competicion_nombre !== compF) return false;
      if (roundF && String(m.jornada || "").toLowerCase() !== roundF) return false;
      if (flagF === "override" && !m.has_override) return false;
      if (flagF === "official" && !m.es_resultado_oficial && !m.has_official) return false;
      if (flagF === "note" && !m.has_referee_note) return false;
      if (flagF === "penalty" && !m.has_penalty && m.penales_local === null) return false;
      if (flagF === "cancelled" && !m.es_cancelado && !m.es_retirado) return false;
      if (flagF === "scheduled" && !m.es_programado) return false;
      if (flagF === "manual" && !m.is_manual) return false;
      if (searchF) {
        const hay = [
          m.id_partido,
          m.competicion_nombre || "",
          m.local || "",
          m.visitante || "",
          m.search_clubs || "",
          m.estadio || "",
          m.search_people || "",
        ]
          .join(" ")
          .toLowerCase();
        if (!hay.includes(searchF)) return false;
      }
      return true;
    });

    $("matches-count").textContent = `Mostrando ${filtered.length} de ${rows.length} partidos.`;
    const tbody = $("matches-tbody");
    clearNode(tbody);

    for (const m of filtered.slice(0, 250)) {
      const scoreText =
        m.goles_local !== null && m.goles_visitante !== null
          ? `${m.goles_local}-${m.goles_visitante}${m.es_resultado_oficial ? "*" : ""}` +
            (m.penales_local !== null && m.penales_visitante !== null
              ? ` (${m.penales_local}-${m.penales_visitante} p.)`
              : "")
          : m.es_cancelado || m.es_retirado
          ? "Canc."
          : "Prog.";

      const tagsCell = el("td");
      if (m.has_override) tagsCell.appendChild(el("span", { class: "tag tag-override", text: "Parche" }));
      if (m.is_manual) tagsCell.appendChild(el("span", { class: "tag tag-override", text: "Manual" }));
      if (m.has_official || m.es_resultado_oficial) {
        tagsCell.appendChild(el("span", { class: "tag tag-official", text: "Oficial*" }));
      }
      if (m.has_penalty) tagsCell.appendChild(el("span", { class: "tag", text: "Pen." }));
      if (m.has_referee_note) tagsCell.appendChild(el("span", { class: "tag", text: "Nota" }));

      const btn = el("button", { type: "button", class: "btn btn-sm", text: "Editar acta" });
      btn.addEventListener("click", () => openMatchModal(m));

      const tr = el("tr", null, [
        el("td", { class: "num", text: m.id_partido }),
        el("td", { text: m.competicion_nombre }),
        el("td", { class: "num", text: m.jornada || "" }),
        el("td", { class: "num", text: m.fecha || "-" }),
        el("td", { text: `${m.local || "?"} – ${m.visitante || "?"}` }),
        el("td", { class: "num", text: scoreText }),
        tagsCell,
        el("td", null, [btn]),
      ]);
      tbody.appendChild(tr);
    }
    if (filtered.length > 250) {
      tbody.appendChild(
        el("tr", null, [
          el("td", {
            class: "muted",
            text: `... y ${filtered.length - 250} partidos más. Usa los filtros para acotar.`,
          }),
        ])
      );
    }
  }

  /* -------------------------------------------------------------------------
   * Visual Match Editor Modal (Zero JSON required)
   * ------------------------------------------------------------------------- */
  function buildFallbackEditorFromDetail(matchSummary, detail) {
    const eff = (detail && detail.effective) || matchSummary;
    if (eff && eff.editor) return Editor.normalizeEditorState(eff.editor);
    return Editor.normalizeEditorState({
      match: {
        fecha: eff.fecha || "",
        hora: eff.hora || "",
        estadio: eff.estadio || "",
        local: eff.local || "",
        visitante: eff.visitante || "",
        jornada: eff.jornada || "",
        es_programado: Boolean(eff.es_programado),
        es_cancelado: Boolean(eff.es_cancelado),
      },
      score: {
        goles_local: eff.goles_local,
        goles_visitante: eff.goles_visitante,
        penales_local: eff.penales_local,
        penales_visitante: eff.penales_visitante,
      },
    });
  }

  function updateEditorBadgesAndSummary() {
    if (!state.activeMatch || !state.editorCurrent || !state.editorInitial) return;
    const cur = state.editorCurrent;
    $("ed-cnt-goals").textContent = String(cur.goals.length);
    $("ed-cnt-cards").textContent = String(cur.cards.length);
    if ($("ed-cnt-penalties")) $("ed-cnt-penalties").textContent = String((cur.penalties || []).length);
    $("ed-cnt-lineups").textContent = String(cur.lineups.length);
    $("ed-cnt-subs").textContent = String(cur.substitutions.length);

    const mid = String(state.activeMatch.id_partido);
    const raw = state.activeMatchDetail && state.activeMatchDetail.raw;
    const existingOv = state.activeMatchDetail && state.activeMatchDetail.override;
    const { payload, changedSections } = Editor.buildMatchOverridePayload({
      id_partido: mid,
      reason: $("ed-reason").value,
      base_payload_hash: raw && raw.payload_hash ? raw.payload_hash : null,
      initial: state.editorInitial,
      current: cur,
      existingOverride: state.activeMatch.is_manual ? null : existingOv,
      hasOfficialResult: state.officialIds.has(mid),
    });

    $("ed-json-preview").textContent = JSON.stringify(payload, null, 2);
    const dirtyBox = $("ed-dirty-summary");
    const saveBtn = $("btn-ed-save");
    const stageBtn = $("btn-ed-stage");
    if (changedSections.length > 0) {
      dirtyBox.textContent = `Secciones incluidas en el parche: ${changedSections.join(", ")}.`;
      dirtyBox.className = "tag tag-override";
      saveBtn.disabled = false;
      if (stageBtn) stageBtn.disabled = Boolean(state.activeMatch.is_manual);
    } else {
      dirtyBox.textContent = "Sin cambios en el acta todavía. Edita cualquier pestaña arriba y pulsa Guardar.";
      dirtyBox.className = "muted";
      saveBtn.disabled = true;
      if (stageBtn) stageBtn.disabled = true;
    }
  }

  function renderMatchVisualSubtabs() {
    const cur = state.editorCurrent;
    const allPlayers = (state.meta && state.meta.players) || [];
    const onChange = () => updateEditorBadgesAndSummary();

    Editor.renderGoalsEditor($("msub-goals"), { state: cur, prefix: "ed", allPlayers, onChange });
    Editor.renderCardsEditor($("msub-cards"), { state: cur, prefix: "ed", allPlayers, onChange });
    if ($("msub-penalties")) {
      Editor.renderPenaltiesEditor($("msub-penalties"), { state: cur, prefix: "ed", allPlayers, onChange });
    }
    Editor.renderLineupsEditor($("msub-lineups"), { state: cur, prefix: "ed", allPlayers, onChange });
    Editor.renderSubsEditor($("msub-subs"), { state: cur, prefix: "ed", allPlayers, onChange });
    Editor.renderRefsAndStaffEditor($("msub-refs"), { state: cur, onChange });
    updateEditorBadgesAndSummary();
  }

  async function openMatchModal(matchSummary) {
    state.activeMatch = matchSummary;
    try {
      const detailMap = await loadSeasonDetail(state.currentSeasonSlug);
      state.activeMatchDetail = detailMap[String(matchSummary.id_partido)] || {
        raw: null,
        effective: matchSummary,
        override: null,
      };
    } catch (err) {
      showBanner(err.message, "err");
      return;
    }

    const mid = String(matchSummary.id_partido);
    const eff = state.activeMatchDetail.effective || matchSummary;
    const raw = state.activeMatchDetail.raw;
    const existingOv = state.activeMatchDetail.override;

    $("modal-match-title").textContent = `Editar partido #${mid}`;
    $("match-summary").textContent =
      `${matchSummary.competicion_nombre} ${matchSummary.competicion_temporada} · J.${matchSummary.jornada || "-"} · ` +
      `${matchSummary.local || "?"} – ${matchSummary.visitante || "?"}`;

    // Build initial + mutable editor states
    state.editorInitial = buildFallbackEditorFromDetail(matchSummary, state.activeMatchDetail);
    state.editorCurrent = Editor.deepClone(state.editorInitial);

    // Populate General & Score inputs
    const m = state.editorCurrent.match;
    const sc = state.editorCurrent.score;
    $("ed-fecha").value = m.fecha || "";
    $("ed-hora").value = m.hora || "";
    $("ed-estadio").value = m.estadio || "";
    $("ed-jornada").value = m.jornada || "";
    $("ed-local").value = m.local || "";
    $("ed-visitante").value = m.visitante || "";
    $("ed-gl").value = sc.goles_local !== null ? String(sc.goles_local) : "";
    $("ed-gv").value = sc.goles_visitante !== null ? String(sc.goles_visitante) : "";
    $("ed-pl").value = sc.penales_local !== null ? String(sc.penales_local) : "";
    $("ed-pv").value = sc.penales_visitante !== null ? String(sc.penales_visitante) : "";
    $("ed-programado").checked = Boolean(m.es_programado);
    $("ed-cancelado").checked = Boolean(m.es_cancelado);

    const hasOfficial = state.officialIds.has(mid);
    $("ed-official-lock-banner").classList.toggle("hidden", !hasOfficial);
    $("ed-gl").disabled = hasOfficial;
    $("ed-gv").disabled = hasOfficial;

    $("ed-reason").value = (existingOv && existingOv.reason) || "";
    $("btn-ed-delete").classList.toggle("hidden", !existingOv);

    // Populate Official & Penalty subtab
    const existingOff = (state.meta.txt_state.official_results || []).find((e) => e.id_partido === mid);
    const existingNote = (state.meta.txt_state.referee_notes || []).find((e) => e.id_partido === mid);
    $("mo-gl").value = existingOff ? String(existingOff.goles_local) : "3";
    $("mo-gv").value = existingOff ? String(existingOff.goles_visitante) : "0";
    $("mo-note").value = existingNote ? existingNote.note || "" : "";
    $("mo-note-sq").value = existingNote ? existingNote.note_sq || "" : "";
    $("mo-note-es").value = existingNote ? existingNote.note_es || "" : "";
    $("mo-note-en").value = existingNote ? existingNote.note_en || "" : "";
    $("mo-note-i18n-details").open = Boolean(
      existingNote && (existingNote.note_sq || existingNote.note_es || existingNote.note_en)
    );
    $("btn-mo-note-delete").classList.toggle("hidden", !existingNote);

    const existingPen = (state.meta.txt_state.penalty_results || []).find((e) => e.id_partido === mid);
    $("mp-gl").value =
      existingPen && existingPen.goles_local !== null ? String(existingPen.goles_local) : "";
    $("mp-gv").value =
      existingPen && existingPen.goles_visitante !== null ? String(existingPen.goles_visitante) : "";
    $("mp-pl").value = existingPen ? String(existingPen.penales_local) : "";
    $("mp-pv").value = existingPen ? String(existingPen.penales_visitante) : "";

    // Raw vs Effective
    $("raw-json-view").textContent = JSON.stringify(raw, null, 2);
    $("eff-json-view").textContent = JSON.stringify(eff, null, 2);

    renderMatchVisualSubtabs();
    switchMatchSubtab("general");
    $("modal-match").classList.remove("hidden");
  }

  function switchMatchSubtab(name) {
    for (const btn of $("match-subtabs").querySelectorAll(".subtab-btn")) {
      btn.classList.toggle("active", btn.getAttribute("data-subtab") === name);
    }
    const allSubs = ["general", "goals", "cards", "penalties", "lineups", "subs", "refs", "official", "raw"];
    for (const sub of allSubs) {
      $(`msub-${sub}`).classList.toggle("hidden", sub !== name);
    }
    // Hide the override save bar only when inside the standalone Official/Penalties tab
    $("ed-savebar").classList.toggle("hidden", name === "official");
  }

  /* -------------------------------------------------------------------------
   * Manual Match Visual Sub-editors
   * ------------------------------------------------------------------------- */
  function updateManualCounts() {
    $("mm-cnt-goals").textContent = String(state.manualState.goals.length);
    $("mm-cnt-cards").textContent = String(state.manualState.cards.length);
    $("mm-cnt-lineups").textContent = String(state.manualState.lineups.length);
    $("mm-cnt-subs").textContent = String(state.manualState.substitutions.length);
  }

  function renderManualVisualEditors() {
    const ms = state.manualState;
    const allPlayers = (state.meta && state.meta.players) || [];
    const onChange = () => updateManualCounts();

    Editor.renderGoalsEditor($("mmsub-goals"), { state: ms, prefix: "mm", allPlayers, onChange });
    Editor.renderCardsEditor($("mmsub-cards"), { state: ms, prefix: "mm", allPlayers, onChange });
    Editor.renderLineupsEditor($("mmsub-lineups"), { state: ms, prefix: "mm", allPlayers, onChange });
    Editor.renderSubsEditor($("mmsub-subs"), { state: ms, prefix: "mm", allPlayers, onChange });
    Editor.renderRefsAndStaffEditor($("mmsub-refs"), { state: ms, onChange });
    updateManualCounts();
  }

  function switchManualSubtab(name) {
    for (const btn of $("mm-subtabs").querySelectorAll(".subtab-btn")) {
      btn.classList.toggle("active", btn.getAttribute("data-mmsub") === name);
    }
    for (const sub of ["goals", "cards", "lineups", "subs", "refs"]) {
      $(`mmsub-${sub}`).classList.toggle("hidden", sub !== name);
    }
  }

  /* -------------------------------------------------------------------------
   * Tables for dictionaries
   * ------------------------------------------------------------------------- */
  function buildRefereeNotePayload(mid, noteMk, noteSq, noteEs, noteEn) {
    const mk = String(noteMk || "").trim();
    const sq = String(noteSq || "").trim();
    const es = String(noteEs || "").trim();
    const en = String(noteEn || "").trim();
    if (!mk && (sq || es || en)) {
      return {
        error: "Para guardar traducciones (SQ/ES/EN), introduce primero la nota original en macedonio (MK).",
      };
    }
    if (!mk) return { empty: true };
    return {
      intent: {
        op: "upsert",
        id_partido: mid,
        note: mk,
        note_sq: sq,
        note_es: es,
        note_en: en,
      },
    };
  }

  function makeNoteCell(noteObj) {
    const td = el("td");
    if (!noteObj || !noteObj.note) {
      td.textContent = "—";
      return td;
    }
    const preview = noteObj.note.length > 90 ? `${noteObj.note.slice(0, 90)}…` : noteObj.note;
    td.appendChild(document.createTextNode(preview));
    const langs = ["MK"];
    if (noteObj.note_sq) langs.push("SQ");
    if (noteObj.note_es) langs.push("ES");
    if (noteObj.note_en) langs.push("EN");
    const badgeCls = langs.length === 4 ? "note-lang-badge is-complete" : "note-lang-badge";
    td.appendChild(
      el("span", {
        class: badgeCls,
        text: langs.length === 1 ? "Solo MK" : langs.join("·"),
      })
    );
    return td;
  }

  function renderOfficialsTable() {
    const entries = state.meta.txt_state.official_results || [];
    const allNotes = state.meta.txt_state.referee_notes || [];
    const notesMap = new Map(allNotes.map((n) => [n.id_partido, n]));
    const officialIdSet = new Set(entries.map((e) => e.id_partido));
    $("officials-count").textContent = String(entries.length);
    const tbody = $("officials-tbody");
    clearNode(tbody);
    for (const e of entries) {
      const noteObj = notesMap.get(e.id_partido) || null;
      const btnEdit = el("button", { type: "button", class: "btn btn-sm", text: "Cargar" });
      btnEdit.addEventListener("click", () => {
        $("of-id").value = e.id_partido;
        $("of-gl").value = String(e.goles_local);
        $("of-gv").value = String(e.goles_visitante);
        $("of-note").value = noteObj ? noteObj.note || "" : "";
        $("of-note-sq").value = noteObj ? noteObj.note_sq || "" : "";
        $("of-note-es").value = noteObj ? noteObj.note_es || "" : "";
        $("of-note-en").value = noteObj ? noteObj.note_en || "" : "";
        $("of-note-i18n-details").open = Boolean(
          noteObj && (noteObj.note_sq || noteObj.note_es || noteObj.note_en)
        );
      });
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        prepareCommit(
          [{ path: "official_results.txt", intent: { op: "delete", id_partido: e.id_partido } }],
          `admin: remove official result ${e.id_partido}`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { class: "num", text: e.id_partido }),
          el("td", { class: "num", text: `${e.goles_local}-${e.goles_visitante}*` }),
          makeNoteCell(noteObj),
          el("td", { class: "row-inline" }, [btnEdit, btnDel]),
        ])
      );
    }

    const standaloneNotes = allNotes.filter((n) => !officialIdSet.has(n.id_partido));
    $("standalone-notes-count").textContent = String(standaloneNotes.length);
    $("standalone-notes-details").classList.toggle("hidden", standaloneNotes.length === 0);
    const stBody = $("standalone-notes-tbody");
    clearNode(stBody);
    for (const n of standaloneNotes) {
      const btnLoad = el("button", { type: "button", class: "btn btn-sm", text: "Cargar" });
      btnLoad.addEventListener("click", () => {
        $("of-id").value = n.id_partido;
        $("of-note").value = n.note || "";
        $("of-note-sq").value = n.note_sq || "";
        $("of-note-es").value = n.note_es || "";
        $("of-note-en").value = n.note_en || "";
        $("of-note-i18n-details").open = Boolean(n.note_sq || n.note_es || n.note_en);
      });
      const btnDelNote = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar nota" });
      btnDelNote.addEventListener("click", () => {
        prepareCommit(
          [{ path: "referee_notes.txt", intent: { op: "delete", id_partido: n.id_partido } }],
          `admin: remove referee note ${n.id_partido}`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      stBody.appendChild(
        el("tr", null, [
          el("td", { class: "num", text: n.id_partido }),
          makeNoteCell(n),
          el("td", { class: "row-inline" }, [btnLoad, btnDelNote]),
        ])
      );
    }
  }

  function renderPenaltiesTable() {
    const entries = state.meta.txt_state.penalty_results || [];
    $("penalties-count").textContent = String(entries.length);
    const tbody = $("penalties-tbody");
    clearNode(tbody);
    for (const e of entries) {
      const btnEdit = el("button", { type: "button", class: "btn btn-sm", text: "Cargar" });
      btnEdit.addEventListener("click", () => {
        $("pn-id").value = e.id_partido;
        $("pn-gl").value = e.goles_local !== null ? String(e.goles_local) : "";
        $("pn-gv").value = e.goles_visitante !== null ? String(e.goles_visitante) : "";
        $("pn-pl").value = String(e.penales_local);
        $("pn-pv").value = String(e.penales_visitante);
      });
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        prepareCommit(
          [{ path: "penalty_results.txt", intent: { op: "delete", id_partido: e.id_partido } }],
          `admin: remove penalty shootout ${e.id_partido}`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      const gTxt =
        e.goles_local !== null && e.goles_visitante !== null
          ? `${e.goles_local}-${e.goles_visitante}`
          : "—";
      tbody.appendChild(
        el("tr", null, [
          el("td", { class: "num", text: e.id_partido }),
          el("td", { class: "num", text: gTxt }),
          el("td", { class: "num", text: `${e.penales_local}-${e.penales_visitante}` }),
          el("td", { class: "row-inline" }, [btnEdit, btnDel]),
        ])
      );
    }
  }

  function renderSanctionsTable() {
    const entries = state.meta.txt_state.sanctions || [];
    $("sanctions-count").textContent = String(entries.length);
    const tbody = $("sanctions-tbody");
    clearNode(tbody);
    for (const e of entries) {
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        prepareCommit(
          [
            {
              path: "sanctions.txt",
              intent: {
                op: "delete",
                competicion_nombre: e.competicion_nombre,
                competicion_temporada: e.competicion_temporada,
                equipo: e.equipo,
              },
            },
          ],
          `admin: remove sanction ${e.equipo} (${e.competicion_temporada})`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { text: e.competicion_nombre }),
          el("td", { class: "num", text: e.competicion_temporada }),
          el("td", { text: e.equipo }),
          el("td", { class: "num", text: `-${e.puntos_deducidos}` }),
          el("td", { text: e.motivo }),
          el("td", null, [btnDel]),
        ])
      );
    }
  }

  function renderWithdrawalsTable() {
    const rules = state.meta.txt_state.withdrawal_rules || [];
    $("withdrawals-count").textContent = String(rules.length);
    const tbody = $("withdrawals-tbody");
    clearNode(tbody);
    for (const r of rules) {
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        prepareCommit(
          [
            {
              path: "cancelled_matches.txt",
              intent: {
                op: "delete_rule",
                club: r.club,
                competicion: r.competicion,
                jornada_inicio: r.jornada_inicio,
              },
            },
          ],
          `admin: remove withdrawal ${r.club} (${r.competicion})`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { text: r.club }),
          el("td", { text: r.competicion }),
          el("td", { class: "num", text: String(r.jornada_inicio) }),
          el("td", null, [btnDel]),
        ])
      );
    }

    const cIds = state.meta.txt_state.cancelled_matches_ids || [];
    $("cancelled-ids-count").textContent = String(cIds.length);
    const listBox = $("cancelled-ids-list");
    clearNode(listBox);
    for (const mid of cIds) {
      const btn = el("button", { type: "button", class: "btn btn-danger btn-sm", text: `${mid} ×` });
      btn.addEventListener("click", () => {
        prepareCommit(
          [{ path: "cancelled_matches.txt", intent: { op: "delete_id", id_partido: mid } }],
          `admin: restore cancelled match ${mid}`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      listBox.appendChild(btn);
    }
  }

  function renderCancelledCompsTable() {
    const cancelledSet = new Set(state.meta.txt_state.cancelled_competitions || []);
    const sel = $("cc-select");
    clearNode(sel);
    const compMap = new Map();
    for (const c of state.meta.competitions || []) {
      compMap.set(c.competicion_id, c.nombre_completo_mk);
      if (!cancelledSet.has(c.competicion_id)) {
        sel.appendChild(
          el("option", { value: c.competicion_id, text: `${c.nombre_completo_mk} (${c.competicion_id})` })
        );
      }
    }

    const tbody = $("cancelled-comps-tbody");
    clearNode(tbody);
    for (const cid of state.meta.txt_state.cancelled_competitions || []) {
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        prepareCommit(
          [{ path: "cancelled_competitions.txt", intent: { op: "delete", competicion_id: cid } }],
          `admin: remove cancelled competition ${cid}`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { class: "num", text: cid }),
          el("td", { text: compMap.get(cid) || cid }),
          el("td", null, [btnDel]),
        ])
      );
    }
  }

  function renderHealthStagingBar() {
    const bar = $("health-staging-bar");
    const cnt = $("health-staged-count");
    const list = $("health-staged-list");
    const commitBtn = $("btn-health-stage-commit");
    if (!bar || !list) return;
    const items = Array.from(state.healthStaged.values());
    bar.classList.toggle("hidden", items.length === 0);
    if (cnt) cnt.textContent = String(items.length);
    if (commitBtn) commitBtn.textContent = `Publicar lote (${items.length})`;
    clearNode(list);
    for (const item of items) {
      const btnRm = el("button", { type: "button", class: "btn btn-sm", text: "Quitar" });
      btnRm.addEventListener("click", () => {
        state.healthStaged.delete(item.key);
        renderDataHealthTab();
      });
      list.appendChild(
        el("div", { class: "contrib-staging-row" }, [
          el("span", null, [
            el("strong", { text: item.label }),
            document.createTextNode(` — ${item.summary}`),
          ]),
          btnRm,
        ])
      );
    }
  }

  function isMatchStagedInHealth(mid) {
    const midStr = String(mid);
    for (const item of state.healthStaged.values()) {
      if (item.matchId === midStr) return true;
    }
    return false;
  }

  function renderDataHealthTab() {
    renderHealthStagingBar();
    const dh = state.meta && state.meta.data_health;
    const kpiGrid = $("health-kpi-grid");
    const badge = $("health-badge");
    if (!dh || !kpiGrid) return;

    const s = dh.summary || {};
    const pct = (num, den) => (den > 0 ? `${Math.round((num / den) * 100)}%` : "0%");

    if (badge) {
      const issues = Number(s.anomaly_matches_count || 0);
      badge.textContent = String(issues);
      badge.classList.toggle("hidden", issues <= 0);
    }

    clearNode(kpiGrid);
    const kpiCards = [
      {
        label: `Prva ŽFL (${state.meta.current_season || ""}) · Ficha bio`,
        val: pct(s.prva_active_with_dob || 0, s.prva_active_total || 0),
        sub: `Nac. ${s.prva_active_with_dob || 0}/${s.prva_active_total || 0} · Lugar ${s.prva_active_with_place || 0} · Pos. ${s.prva_active_with_pos || 0}`,
        warn: (s.prva_active_total || 0) > 0 && (s.prva_active_with_dob || 0) < (s.prva_active_total || 0),
      },
      {
        label: "Cobertura histórica total",
        val: pct(s.players_with_dob || 0, s.total_players || 0),
        sub: `${s.players_with_dob || 0}/${s.total_players || 0} nac. · ${s.players_with_pos || 0} pos.`,
        warn: false,
      },
      {
        label: "Actas con eventos sin minuto",
        val: String(s.anomaly_matches_count || 0),
        sub:
          `${s.missing_minute_goals || 0} goles · ${s.missing_minute_cards || 0} tarjetas` +
          ((s.ignored_anomalies_count || 0) > 0 ? ` · ${s.ignored_anomalies_count} pos-partido` : ""),
        warn: (s.anomaly_matches_count || 0) > 0,
      },
      {
        label: "Escudos y estadios",
        val: `${s.missing_logos_count || 0} / ${s.untranslated_stadiums_count || 0}`,
        sub: "Clubes sin escudo / estadios sin traducción",
        warn: (s.missing_logos_count || 0) > 0,
      },
    ];
    for (const c of kpiCards) {
      kpiGrid.appendChild(
        el("div", { class: "health-kpi-card" }, [
          el("span", { class: "health-kpi-label", text: c.label }),
          el("span", { class: `health-kpi-value${c.warn ? " is-warn" : ""}`, text: c.val }),
          el("span", { class: "health-kpi-sub", text: c.sub }),
        ])
      );
    }

    // A. Event anomalies table
    const anBody = $("health-anomalies-tbody");
    const anCount = $("health-anomalies-count");
    const btnIgnoreAllCards = $("btn-health-ignore-all-cards");
    const anomalies = dh.event_anomalies || [];
    const cardOnlyAnomalies = anomalies.filter((a) => (a.cards_no_min || 0) > 0 && (a.goals_no_min || 0) === 0);
    if (anCount) anCount.textContent = `${anomalies.length} actas`;
    if (btnIgnoreAllCards) {
      btnIgnoreAllCards.classList.toggle("hidden", cardOnlyAnomalies.length < 2);
      btnIgnoreAllCards.textContent = `Marcar las ${cardOnlyAnomalies.length} de tarjetas como pos-partido`;
    }
    clearNode(anBody);
    if (anomalies.length === 0) {
      anBody.appendChild(
        el("tr", null, [el("td", { colspan: "7", class: "muted", text: "Sin actas pendientes con goles o tarjetas sin minuto." })])
      );
    } else {
      for (const a of anomalies) {
        const parts = [];
        if (a.goals_no_min > 0) parts.push(`${a.goals_no_min} gol(es)`);
        if (a.cards_no_min > 0) parts.push(`${a.cards_no_min} tarjeta(s)`);
        const btnEdit = el("button", { type: "button", class: "btn btn-sm btn-primary", text: "Editar acta" });
        btnEdit.addEventListener("click", async () => {
          const selSeason = $("f-season");
          if (selSeason && a.season_slug) selSeason.value = a.season_slug;
          await selectSeason(a.season_slug);
          const idxRows = state.seasonIndex.get(a.season_slug) || [];
          const matchSum = idxRows.find((m) => String(m.id_partido) === String(a.id_partido));
          if (matchSum) {
            await openMatchModal(matchSum);
            if ((a.cards_no_min || 0) > 0 && (a.goals_no_min || 0) === 0) {
              switchMatchSubtab("cards");
            } else if ((a.goals_no_min || 0) > 0 && (a.cards_no_min || 0) === 0) {
              switchMatchSubtab("goals");
            }
          } else {
            showBanner(`No se encontró el partido #${a.id_partido} en el índice de ${a.season}.`, "warn");
          }
        });
        const isCardOnly = (a.cards_no_min || 0) > 0 && (a.goals_no_min || 0) === 0;
        const ignKind = isCardOnly ? "cards" : (a.cards_no_min || 0) === 0 ? "goals" : "all";
        const ignReason = isCardOnly ? "Pos-partido" : "Sin minuto en FFM";
        const btnDismiss = el("button", {
          type: "button",
          class: "btn btn-sm",
          text: isCardOnly ? "Pos-partido" : "Ignorar aviso",
          title: isCardOnly
            ? "Marcar como tarjeta pos-partido para ocultar esta notificación"
            : "Ocultar esta notificación de Salud de datos",
        });
        btnDismiss.addEventListener("click", () => {
          const midStr = String(a.id_partido);
          state.healthStaged.set(`hi:${midStr}:${ignKind}`, {
            key: `hi:${midStr}:${ignKind}`,
            matchId: midStr,
            path: "health_ignored.txt",
            intent: {
              op: "upsert",
              id_partido: midStr,
              kind: ignKind,
              reason: ignReason,
            },
            label: `#${midStr} · ${a.local} – ${a.visitante}`,
            summary: isCardOnly ? "Marcar tarjetas como pos-partido" : "Ignorar aviso de minuto",
            warnings: [],
          });
          renderDataHealthTab();
        });
        const incTd = el("td");
        incTd.appendChild(document.createTextNode(parts.join(" · ")));
        if (isMatchStagedInHealth(a.id_partido)) {
          incTd.appendChild(document.createTextNode(" "));
          incTd.appendChild(el("span", { class: "tag tag-staged", text: "En lote" }));
        }
        anBody.appendChild(
          el("tr", null, [
            el("td", { class: "num", text: a.id_partido }),
            el("td", { text: a.season }),
            el("td", { text: a.comp }),
            el("td", { text: a.fecha || "-" }),
            el("td", { text: `${a.local} – ${a.visitante}` }),
            incTd,
            el("td", { class: "row-inline" }, [btnEdit, btnDismiss]),
          ])
        );
      }
    }

    // A.bis Ignored / post-match dismissed anomalies
    const ignDetails = $("health-ignored-details");
    const ignCount = $("health-ignored-count");
    const ignBody = $("health-ignored-tbody");
    const ignored = dh.ignored_anomalies || [];
    if (ignCount) ignCount.textContent = String(ignored.length);
    if (ignDetails) ignDetails.classList.toggle("hidden", ignored.length === 0);
    if (ignBody) {
      clearNode(ignBody);
      for (const ig of ignored) {
        const parts = [];
        if (ig.goals_no_min > 0) parts.push(`${ig.goals_no_min} gol(es)`);
        if (ig.cards_no_min > 0) parts.push(`${ig.cards_no_min} tarjeta(s)`);
        if (ig.kind === "shootout" || ig.shootout_label) parts.push(`Tanda (${ig.shootout_label || "pen."})`);
        const btnRestore = el("button", { type: "button", class: "btn btn-sm", text: "Restaurar" });
        btnRestore.addEventListener("click", () => {
          const midStr = String(ig.id_partido);
          state.healthStaged.set(`hi-del:${midStr}:${ig.kind}`, {
            key: `hi-del:${midStr}:${ig.kind}`,
            matchId: midStr,
            path: "health_ignored.txt",
            intent: { op: "delete", id_partido: midStr, kind: ig.kind },
            label: `#${midStr} · ${ig.local} – ${ig.visitante}`,
            summary: "Restaurar aviso en Salud de datos",
            warnings: [],
          });
          renderDataHealthTab();
        });
        ignBody.appendChild(
          el("tr", null, [
            el("td", { class: "num", text: ig.id_partido }),
            el("td", { text: ig.season }),
            el("td", { text: ig.comp }),
            el("td", { text: `${ig.local} – ${ig.visitante}` }),
            el("td", { text: parts.join(" · ") }),
            el("td", null, [el("span", { class: "note-lang-badge", text: ig.reason || "Pos-partido" })]),
            el("td", null, [btnRestore]),
          ])
        );
      }
    }

    // A2. Penalty shootouts missing kicker detail
    const shBody = $("health-shootouts-tbody");
    const shCount = $("health-shootouts-count");
    const shootouts = dh.shootouts_without_detail || [];
    if (shCount) shCount.textContent = `${shootouts.length} tandas`;
    if (shBody) {
      clearNode(shBody);
      if (shootouts.length === 0) {
        shBody.appendChild(
          el("tr", null, [el("td", { colspan: "7", class: "muted", text: "Todas las tandas de penaltis tienen sus lanzadoras registradas." })])
        );
      } else {
        for (const sh of shootouts) {
          const btnImp = el("button", { type: "button", class: "btn btn-sm btn-primary", text: "Importar tanda" });
          btnImp.addEventListener("click", async () => {
            const selSeason = $("f-season");
            if (selSeason && sh.season_slug) selSeason.value = sh.season_slug;
            await selectSeason(sh.season_slug);
            const idxRows = state.seasonIndex.get(sh.season_slug) || [];
            const matchSum = idxRows.find((m) => String(m.id_partido) === String(sh.id_partido));
            if (matchSum) {
              await openMatchModal(matchSum);
              switchMatchSubtab("penalties");
            } else {
              showBanner(`No se encontró el partido #${sh.id_partido} en el índice de ${sh.season}.`, "warn");
            }
          });
          const btnNoData = el("button", {
            type: "button",
            class: "btn btn-sm",
            text: "Sin datos en COMET",
            title: "Ocultar esta tanda de Salud de datos (se puede restaurar luego)",
          });
          btnNoData.addEventListener("click", () => {
            const midStr = String(sh.id_partido);
            state.healthStaged.set(`hi:${midStr}:shootout`, {
              key: `hi:${midStr}:shootout`,
              matchId: midStr,
              path: "health_ignored.txt",
              intent: {
                op: "upsert",
                id_partido: midStr,
                kind: "shootout",
                reason: "Sin datos en COMET",
              },
              label: `#${midStr} · ${sh.local} – ${sh.visitante}`,
              summary: "Marcar tanda sin datos en COMET",
              warnings: [],
            });
            renderDataHealthTab();
          });
          const scoreTd = el("td", { class: "num" });
          scoreTd.appendChild(
            document.createTextNode(`${sh.goles_local}-${sh.goles_visitante} (${sh.penales_local}-${sh.penales_visitante} p.)`)
          );
          if (isMatchStagedInHealth(sh.id_partido)) {
            scoreTd.appendChild(document.createTextNode(" "));
            scoreTd.appendChild(el("span", { class: "tag tag-staged", text: "En lote" }));
          }
          shBody.appendChild(
            el("tr", null, [
              el("td", { class: "num", text: sh.id_partido }),
              el("td", { text: sh.season }),
              el("td", { text: sh.comp }),
              el("td", { text: sh.fecha || "-" }),
              el("td", { text: `${sh.local} – ${sh.visitante}` }),
              scoreTd,
              el("td", { class: "row-inline" }, [btnImp, btnNoData]),
            ])
          );
        }
      }
    }

    // B. Incomplete Prva players
    renderHealthPlayersTable();

    // C. Clubs without logos
    const lBody = $("health-logos-tbody");
    const lCnt = $("health-logos-count");
    const noLogos = dh.clubs_without_logo || [];
    if (lCnt) lCnt.textContent = `${noLogos.length} clubes`;
    clearNode(lBody);
    if (noLogos.length === 0) {
      lBody.appendChild(
        el("tr", null, [el("td", { colspan: "4", class: "muted", text: "Todos los clubes tienen escudo." })])
      );
    } else {
      for (const c of noLogos) {
        lBody.appendChild(
          el("tr", null, [
            el("td", { text: c.mk }),
            el("td", null, [el("code", { text: `${c.mk}.webp` })]),
            el("td", { class: "num", text: String(c.seasons_count) }),
            el("td", { text: c.latest_season || "-" }),
          ])
        );
      }
    }

    // D. Untranslated stadiums
    const stBody = $("health-stadiums-tbody");
    const stList = dh.untranslated_stadiums || [];
    clearNode(stBody);
    if (stList.length === 0) {
      stBody.appendChild(
        el("tr", null, [el("td", { colspan: "2", class: "muted", text: "Todos los estadios están registrados." })])
      );
    } else {
      for (const st of stList) {
        stBody.appendChild(
          el("tr", null, [
            el("td", { text: st.mk }),
            el("td", { class: "num", text: String(st.matches_count) }),
          ])
        );
      }
    }
  }

  function renderHealthPlayersTable() {
    const dh = state.meta && state.meta.data_health;
    const tbody = $("health-players-tbody");
    const countEl = $("health-pl-count");
    if (!dh || !tbody) return;

    const filterField = $("health-pl-missing") ? $("health-pl-missing").value : "";
    const q = ($("health-pl-search") ? $("health-pl-search").value : "").trim().toLowerCase();
    const list = (dh.prva_incomplete_players || []).filter((p) => {
      if (filterField === "dob" && p.has_dob) return false;
      if (filterField === "place" && p.has_place) return false;
      if (filterField === "pos" && p.has_pos) return false;
      if (q && !(`${p.name} ${p.club} ${p.id}`).toLowerCase().includes(q)) return false;
      return true;
    });

    if (countEl) countEl.textContent = `${list.length} jugadoras`;
    clearNode(tbody);
    if (list.length === 0) {
      tbody.appendChild(
        el("tr", null, [el("td", { colspan: "5", class: "muted", text: "No hay jugadoras pendientes con este filtro." })])
      );
      return;
    }

    for (const p of list.slice(0, 120)) {
      const missing = [];
      if (!p.has_dob) missing.push("Fecha nac.");
      if (!p.has_place) missing.push("Lugar nac.");
      if (!p.has_pos) missing.push("Posición");
      const link = el("a", {
        href: `https://zfudbalmk.web.app/igracki/${encodeURIComponent(p.id)}.html`,
        target: "_blank",
        rel: "noopener noreferrer",
        class: "btn btn-sm",
        text: "Ver perfil",
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { text: p.name }),
          el("td", { text: p.club || "-" }),
          el("td", { class: "num", text: String(p.apps) }),
          el("td", { text: missing.join(" · ") }),
          el("td", null, [link]),
        ])
      );
    }
  }

  /* Commit preparation & review modal */
  function prepareCommit(operations, defaultMessage, validation) {
    state.pendingCommit = { operations, validation };
    const valBox = $("commit-validation");
    clearNode(valBox);

    if (validation.errors && validation.errors.length) {
      const errBanner = el("div", { class: "banner err" });
      const ul = el("ul", { class: "list-clean" });
      for (const e of validation.errors) ul.appendChild(el("li", { text: e }));
      errBanner.appendChild(el("div", null, [el("strong", { text: "Errores de validación:" }), ul]));
      valBox.appendChild(errBanner);
    } else if (validation.warnings && validation.warnings.length) {
      const warnBanner = el("div", { class: "banner warn" });
      const ul = el("ul", { class: "list-clean" });
      for (const w of validation.warnings) ul.appendChild(el("li", { text: w }));
      warnBanner.appendChild(el("div", null, [el("strong", { text: "Avisos:" }), ul]));
      valBox.appendChild(warnBanner);
    } else {
      valBox.appendChild(el("div", { class: "banner ok", text: "Validación cliente superada sin errores." }));
    }

    $("commit-message").value = defaultMessage;
    const filesList = $("commit-files-list");
    clearNode(filesList);
    const uniqPaths = Array.from(new Set(operations.map((o) => o.path)));
    for (const p of uniqPaths) {
      filesList.appendChild(el("li", { text: p }));
    }

    const confirmBtn = $("btn-commit-confirm");
    confirmBtn.disabled = !validation.ok || state.mode === "readonly";
    if (state.mode === "readonly") {
      valBox.appendChild(
        el("div", {
          class: "banner warn",
          text: "Conecta un PAT de GitHub (botón superior) o inicia el modo local para aplicar los cambios.",
        })
      );
    }
    confirmBtn.textContent = state.mode === "local" ? "Guardar en disco local" : "Confirmar y publicar en GitHub";
    $("modal-commit").classList.remove("hidden");
  }

  function applyHealthIgnoredOptimistically(operations) {
    const dh = state.meta && state.meta.data_health;
    if (!dh) return;
    const hiOps = (operations || []).filter((o) => o.path === "health_ignored.txt");
    const ovOps = (operations || []).filter((o) => o.path && o.path.startsWith("overrides/matches/"));
    if (!hiOps.length && !ovOps.length) return;
    dh.event_anomalies = Array.isArray(dh.event_anomalies) ? dh.event_anomalies : [];
    dh.ignored_anomalies = Array.isArray(dh.ignored_anomalies) ? dh.ignored_anomalies : [];

    for (const opObj of ovOps) {
      const payload = opObj.intent && opObj.intent.payload;
      if (!payload || !payload.id_partido) continue;
      const mid = String(payload.id_partido);
      if (
        payload.penalties &&
        Array.isArray(payload.penalties.items) &&
        payload.penalties.items.length > 0 &&
        Array.isArray(dh.shootouts_without_detail)
      ) {
        dh.shootouts_without_detail = dh.shootouts_without_detail.filter((s) => String(s.id_partido) !== mid);
      }
      const idx = dh.event_anomalies.findIndex((a) => String(a.id_partido) === mid);
      if (idx === -1) continue;
      const cur = { ...dh.event_anomalies[idx] };
      if (payload.cards && Array.isArray(payload.cards.items)) {
        cur.cards_no_min = payload.cards.items.filter((c) => !String(c.minuto || "").trim()).length;
      }
      if (payload.goals && Array.isArray(payload.goals.items)) {
        cur.goals_no_min = payload.goals.items.filter((g) => !String(g.minuto || "").trim()).length;
      }
      if ((cur.goals_no_min || 0) <= 0 && (cur.cards_no_min || 0) <= 0) {
        dh.event_anomalies.splice(idx, 1);
      } else {
        dh.event_anomalies[idx] = cur;
      }
    }

    for (const opObj of hiOps) {
      const it = opObj.intent || {};
      const mid = String(it.id_partido || "").trim();
      const kind = String(it.kind || "cards").trim().toLowerCase();
      if (it.op === "upsert" && kind === "shootout") {
        dh.shootouts_without_detail = Array.isArray(dh.shootouts_without_detail) ? dh.shootouts_without_detail : [];
        const sIdx = dh.shootouts_without_detail.findIndex((s) => String(s.id_partido) === mid);
        if (sIdx !== -1) {
          const cur = dh.shootouts_without_detail.splice(sIdx, 1)[0];
          dh.ignored_anomalies = dh.ignored_anomalies.filter(
            (ig) => !(String(ig.id_partido) === mid && ig.kind === "shootout")
          );
          dh.ignored_anomalies.unshift({
            ...cur,
            goals_no_min: 0,
            cards_no_min: 0,
            kind: "shootout",
            reason: it.reason || "Sin datos en COMET",
            shootout_label: `${cur.penales_local}-${cur.penales_visitante} p.`,
          });
        }
      } else if (it.op === "upsert") {
        const idx = dh.event_anomalies.findIndex((a) => String(a.id_partido) === mid);
        if (idx !== -1) {
          const cur = dh.event_anomalies[idx];
          const ignG = kind === "goals" || kind === "all" ? cur.goals_no_min || 0 : 0;
          const ignC = kind === "cards" || kind === "all" ? cur.cards_no_min || 0 : 0;
          const remG = (cur.goals_no_min || 0) - ignG;
          const remC = (cur.cards_no_min || 0) - ignC;
          if (remG <= 0 && remC <= 0) {
            dh.event_anomalies.splice(idx, 1);
          } else {
            dh.event_anomalies[idx] = { ...cur, goals_no_min: remG, cards_no_min: remC };
          }
          dh.ignored_anomalies = dh.ignored_anomalies.filter(
            (ig) => !(String(ig.id_partido) === mid && ig.kind === kind)
          );
          dh.ignored_anomalies.unshift({
            ...cur,
            goals_no_min: ignG,
            cards_no_min: ignC,
            kind,
            reason: it.reason || "Pos-partido",
          });
        }
      } else if (it.op === "delete") {
        const idx = dh.ignored_anomalies.findIndex(
          (ig) => String(ig.id_partido) === mid && ig.kind === kind
        );
        if (idx !== -1) {
          const cur = dh.ignored_anomalies.splice(idx, 1)[0];
          if (kind === "shootout") {
            dh.shootouts_without_detail = Array.isArray(dh.shootouts_without_detail) ? dh.shootouts_without_detail : [];
            if (!dh.shootouts_without_detail.some((s) => String(s.id_partido) === mid)) {
              dh.shootouts_without_detail.unshift({
                id_partido: cur.id_partido,
                season: cur.season,
                season_slug: cur.season_slug,
                comp: cur.comp,
                fecha: cur.fecha,
                local: cur.local,
                visitante: cur.visitante,
                goles_local: cur.goles_local,
                goles_visitante: cur.goles_visitante,
                penales_local: cur.penales_local,
                penales_visitante: cur.penales_visitante,
              });
            }
          } else {
            const existingIdx = dh.event_anomalies.findIndex((a) => String(a.id_partido) === mid);
            if (existingIdx !== -1) {
              const ex = dh.event_anomalies[existingIdx];
              dh.event_anomalies[existingIdx] = {
                ...ex,
                goals_no_min: (ex.goals_no_min || 0) + (cur.goals_no_min || 0),
                cards_no_min: (ex.cards_no_min || 0) + (cur.cards_no_min || 0),
              };
            } else {
              dh.event_anomalies.unshift({
                id_partido: cur.id_partido,
                season: cur.season,
                season_slug: cur.season_slug,
                comp: cur.comp,
                fecha: cur.fecha,
                local: cur.local,
                visitante: cur.visitante,
                goals_no_min: cur.goals_no_min || 0,
                cards_no_min: cur.cards_no_min || 0,
              });
            }
          }
        }
      }
    }
    dh.summary = dh.summary || {};
    dh.summary.missing_minute_goals = dh.event_anomalies.reduce((s, a) => s + (a.goals_no_min || 0), 0);
    dh.summary.missing_minute_cards = dh.event_anomalies.reduce((s, a) => s + (a.cards_no_min || 0), 0);
    dh.summary.anomaly_matches_count = dh.event_anomalies.length;
    dh.summary.ignored_anomalies_count = dh.ignored_anomalies.length;
    dh.summary.shootouts_without_detail_count = (dh.shootouts_without_detail || []).length;
    renderDataHealthTab();
  }

  async function executePendingCommit() {
    if (!state.pendingCommit || !state.adapter) return;
    const { operations } = state.pendingCommit;
    const msg = $("commit-message").value.trim() || "admin: manual update";
    const btn = $("btn-commit-confirm");
    btn.disabled = true;
    btn.textContent = "Aplicando...";
    try {
      const res = await state.adapter.commitIntents(operations, msg);
      $("modal-commit").classList.add("hidden");
      $("modal-match").classList.add("hidden");
      if (res.local) {
        if (state.pendingCommit && state.pendingCommit.fromHealthBatch) {
          state.healthStaged.clear();
        }
        applyHealthIgnoredOptimistically(operations);
        showBanner(
          `Guardado en local (${res.changedPaths.join(", ")}). Validación Pydantic OK. Pulsa «Build y previsualizar» para ver el resultado.`,
          "ok"
        );
      } else if (res.noop) {
        showBanner("No hubo cambios efectivos respecto a la rama remota.", "warn");
      } else {
        if (state.pendingCommit && state.pendingCommit.fromHealthBatch) {
          state.healthStaged.clear();
        }
        applyHealthIgnoredOptimistically(operations);
        showBanner(
          `Commit ${res.commitSha.slice(0, 7)} publicado en ${state.branch} (${res.attempts} intento/s).`,
          "ok"
        );
        monitorActionsRun(res.commitSha, res.commitUrl);
      }
    } catch (err) {
      showBanner(`Error al guardar: ${err.message}`, "err");
    } finally {
      btn.disabled = false;
    }
  }

  async function monitorActionsRun(headSha, commitUrl) {
    if (!(state.adapter instanceof Adapters.GitHubAdapter)) return;
    const linkCommit = el("a", {
      href: commitUrl,
      target: "_blank",
      rel: "noopener noreferrer",
      text: `Commit ${headSha.slice(0, 7)}`,
    });
    showActionsBanner([el("span", { text: "Consultando GitHub Actions para " }), linkCommit], "");

    for (let attempt = 0; attempt < 6; attempt += 1) {
      await new Promise((r) => setTimeout(r, 4000));
      const info = await state.adapter.fetchWorkflowRuns(headSha);
      if (!info.available) {
        showActionsBanner(
          [
            el("span", {
              text: "Commit publicado (el PAT no tiene permiso Actions: Read para monitorizar el build): ",
            }),
            linkCommit,
          ],
          ""
        );
        return;
      }
      if (info.runs.length > 0) {
        const run = info.runs[0];
        const runLink = el("a", {
          href: run.html_url,
          target: "_blank",
          rel: "noopener noreferrer",
          text: `${run.name} (${run.status}${run.conclusion ? ` · ${run.conclusion}` : ""})`,
        });
        const kind = run.conclusion === "success" ? "ok" : run.conclusion === "failure" ? "err" : "";
        showActionsBanner([el("span", { text: "Workflow disparado: " }), runLink], kind);
        if (run.status === "completed") return;
      }
    }
  }

  /* Event bindings */
  function bindEvents() {
    // Main tabs
    const switchMainTab = (target) => {
      for (const b of $("main-tabs").querySelectorAll(".tab-btn")) {
        b.classList.toggle("active", b.getAttribute("data-tab") === target);
      }
      for (const sec of document.querySelectorAll(".tab-section")) {
        sec.classList.toggle("hidden", sec.id !== `tab-${target}`);
      }
      if (target === "dictionaries" && window.ZfAdminDictionaries) {
        window.ZfAdminDictionaries.onTabOpen();
      }
    };
    for (const btn of $("main-tabs").querySelectorAll(".tab-btn")) {
      btn.addEventListener("click", () => switchMainTab(btn.getAttribute("data-tab")));
    }
    const btnGoContrib = $("btn-health-go-contrib");
    if (btnGoContrib) {
      btnGoContrib.addEventListener("click", () => switchMainTab("contributions"));
    }
    const btnGoDict = $("btn-health-go-dict");
    if (btnGoDict) {
      btnGoDict.addEventListener("click", () => {
        switchMainTab("dictionaries");
        const entTabBtn = document.querySelector('#dict-subtabs [data-dsub="entities"]');
        if (entTabBtn) entTabBtn.click();
      });
    }
    const btnIgnoreAllCards = $("btn-health-ignore-all-cards");
    if (btnIgnoreAllCards) {
      btnIgnoreAllCards.addEventListener("click", () => {
        const dh = state.meta && state.meta.data_health;
        const cardOnly = ((dh && dh.event_anomalies) || []).filter(
          (a) => (a.cards_no_min || 0) > 0 && (a.goals_no_min || 0) === 0
        );
        if (!cardOnly.length) return;
        for (const a of cardOnly) {
          const midStr = String(a.id_partido);
          state.healthStaged.set(`hi:${midStr}:cards`, {
            key: `hi:${midStr}:cards`,
            matchId: midStr,
            path: "health_ignored.txt",
            intent: {
              op: "upsert",
              id_partido: midStr,
              kind: "cards",
              reason: "Pos-partido",
            },
            label: `#${midStr} · ${a.local} – ${a.visitante}`,
            summary: "Marcar tarjetas como pos-partido",
            warnings: [],
          });
        }
        renderDataHealthTab();
      });
    }
    const btnHealthStageClear = $("btn-health-stage-clear");
    if (btnHealthStageClear) {
      btnHealthStageClear.addEventListener("click", () => {
        state.healthStaged.clear();
        renderDataHealthTab();
      });
    }
    const btnHealthStageCommit = $("btn-health-stage-commit");
    if (btnHealthStageCommit) {
      btnHealthStageCommit.addEventListener("click", () => {
        const items = Array.from(state.healthStaged.values());
        if (!items.length) return;
        const ops = items.map((it) => ({ path: it.path, intent: it.intent }));
        const warnings = items.flatMap((it) => it.warnings || []);
        prepareCommit(
          ops,
          `admin: apply ${items.length} data health updates`,
          { ok: true, errors: [], warnings }
        );
        if (state.pendingCommit) state.pendingCommit.fromHealthBatch = true;
      });
    }
    for (const hid of ["health-pl-missing", "health-pl-search"]) {
      const hEl = $(hid);
      if (hEl) {
        hEl.addEventListener("input", renderHealthPlayersTable);
        hEl.addEventListener("change", renderHealthPlayersTable);
      }
    }

    // Match filters
    $("f-season").addEventListener("change", (ev) => selectSeason(ev.target.value));
    for (const id of ["f-comp", "f-round", "f-flag", "f-search"]) {
      $(id).addEventListener("input", renderMatchesTable);
      $(id).addEventListener("change", renderMatchesTable);
    }

    // Match subtabs & close
    for (const btn of $("match-subtabs").querySelectorAll(".subtab-btn")) {
      btn.addEventListener("click", () => switchMatchSubtab(btn.getAttribute("data-subtab")));
    }
    $("btn-match-close").addEventListener("click", () => $("modal-match").classList.add("hidden"));

    // Visual General & Score inputs -> sync into state.editorCurrent
    const syncGeneralFromInputs = () => {
      if (!state.editorCurrent) return;
      const m = state.editorCurrent.match;
      const sc = state.editorCurrent.score;
      const teamsChanged = m.local !== $("ed-local").value.trim() || m.visitante !== $("ed-visitante").value.trim();
      m.fecha = $("ed-fecha").value.trim();
      m.hora = $("ed-hora").value.trim();
      m.estadio = $("ed-estadio").value.trim();
      m.jornada = $("ed-jornada").value.trim();
      m.local = $("ed-local").value.trim();
      m.visitante = $("ed-visitante").value.trim();
      m.es_programado = $("ed-programado").checked;
      m.es_cancelado = $("ed-cancelado").checked;
      sc.goles_local = optInt($("ed-gl").value);
      sc.goles_visitante = optInt($("ed-gv").value);
      sc.penales_local = optInt($("ed-pl").value);
      sc.penales_visitante = optInt($("ed-pv").value);
      if (teamsChanged) {
        renderMatchVisualSubtabs();
      } else {
        // Re-render goals tally bar if score changed
        Editor.renderGoalsEditor($("msub-goals"), {
          state: state.editorCurrent,
          prefix: "ed",
          allPlayers: (state.meta && state.meta.players) || [],
          onChange: updateEditorBadgesAndSummary,
        });
        updateEditorBadgesAndSummary();
      }
    };
    for (const id of [
      "ed-fecha",
      "ed-hora",
      "ed-estadio",
      "ed-jornada",
      "ed-local",
      "ed-visitante",
      "ed-gl",
      "ed-gv",
      "ed-pl",
      "ed-pv",
      "ed-programado",
      "ed-cancelado",
    ]) {
      $(id).addEventListener("input", syncGeneralFromInputs);
      $(id).addEventListener("change", syncGeneralFromInputs);
    }
    $("ed-reason").addEventListener("input", updateEditorBadgesAndSummary);

    // Stage Visual Match Override into Salud de datos batch tray
    const btnEdStage = $("btn-ed-stage");
    if (btnEdStage) {
      btnEdStage.addEventListener("click", () => {
        if (!state.activeMatch || !state.editorCurrent || state.activeMatch.is_manual) return;
        const mid = String(state.activeMatch.id_partido);
        const raw = state.activeMatchDetail && state.activeMatchDetail.raw;
        const existingOv = state.activeMatchDetail && state.activeMatchDetail.override;
        let reason = $("ed-reason").value.trim();
        const { payload: probePayload, changedSections } = Editor.buildMatchOverridePayload({
          id_partido: mid,
          reason: reason || "Update card minutes (AM/DB)",
          base_payload_hash: raw && raw.payload_hash ? raw.payload_hash : null,
          initial: state.editorInitial,
          current: state.editorCurrent,
          existingOverride: existingOv,
          hasOfficialResult: state.officialIds.has(mid),
        });
        if (!reason && changedSections.length === 1 && changedSections[0].startsWith("Tarjetas")) {
          reason = "Update card minutes (AM/DB)";
          $("ed-reason").value = reason;
        } else if (!reason && changedSections.length === 1 && changedSections[0].startsWith("Tanda pen.")) {
          reason = "Add penalty shootout kickers from COMET";
          $("ed-reason").value = reason;
        }
        const payload = { ...probePayload, reason };
        const val = Validators.validateMatchOverride(payload, { officialIds: state.officialIds });
        if (changedSections.length === 0) {
          val.ok = false;
          val.errors.push("No se ha detectado ningún cambio en el acta.");
        }
        if (!val.ok) {
          showBanner(val.errors.join(" | "), "err");
          return;
        }
        state.healthStaged.set(`ov:${mid}`, {
          key: `ov:${mid}`,
          matchId: mid,
          path: `overrides/matches/${mid}.json`,
          intent: { op: "upsert", payload },
          label: `#${mid} · ${state.activeMatch.local || "?"} – ${state.activeMatch.visitante || "?"}`,
          summary: `Parche acta: ${changedSections.join(", ")}`,
          warnings: val.warnings || [],
        });
        $("modal-match").classList.add("hidden");
        renderDataHealthTab();
        showBanner(
          `Partido #${mid} añadido al lote de Salud de datos (${state.healthStaged.size} cambio/s pendientes).`,
          "ok"
        );
      });
    }

    // Save Visual Match Override (or Manual Match edit)
    $("btn-ed-save").addEventListener("click", () => {
      if (!state.activeMatch || !state.editorCurrent) return;
      const mid = String(state.activeMatch.id_partido);
      const raw = state.activeMatchDetail && state.activeMatchDetail.raw;
      const existingOv = state.activeMatchDetail && state.activeMatchDetail.override;
      const reason = $("ed-reason").value.trim();

      if (state.activeMatch.is_manual) {
        const payload = Editor.buildManualMatchPayload({
          id_partido: mid,
          reason,
          competicion_nombre: state.activeMatch.competicion_nombre,
          competicion_temporada: state.activeMatch.competicion_temporada,
          current: state.editorCurrent,
        });
        const val = Validators.validateManualMatch(payload, { knownClubs: state.knownClubs });
        prepareCommit(
          [{ path: `overrides/manual_matches/${mid}.json`, intent: { op: "upsert", payload } }],
          `admin: update manual match ${mid}`,
          val
        );
        return;
      }

      const { payload, changedSections } = Editor.buildMatchOverridePayload({
        id_partido: mid,
        reason,
        base_payload_hash: raw && raw.payload_hash ? raw.payload_hash : null,
        initial: state.editorInitial,
        current: state.editorCurrent,
        existingOverride: existingOv,
        hasOfficialResult: state.officialIds.has(mid),
      });
      const val = Validators.validateMatchOverride(payload, { officialIds: state.officialIds });
      if (changedSections.length === 0) {
        val.ok = false;
        val.errors.push("No se ha detectado ningún cambio en el acta.");
      }
      prepareCommit(
        [{ path: `overrides/matches/${mid}.json`, intent: { op: "upsert", payload } }],
        `admin: update match override ${mid}`,
        val
      );
    });

    $("btn-ed-delete").addEventListener("click", () => {
      if (!state.activeMatch) return;
      const mid = String(state.activeMatch.id_partido);
      const folder = state.activeMatch.is_manual ? "manual_matches" : "matches";
      prepareCommit(
        [{ path: `overrides/${folder}/${mid}.json`, intent: { op: "delete" } }],
        `admin: delete match override ${mid}`,
        { ok: true, errors: [], warnings: [] }
      );
    });

    // Presets 3-0* / 0-3*
    $("btn-mo-preset-30").addEventListener("click", () => {
      $("mo-gl").value = "3";
      $("mo-gv").value = "0";
    });
    $("btn-mo-preset-03").addEventListener("click", () => {
      $("mo-gl").value = "0";
      $("mo-gv").value = "3";
    });
    $("btn-of-preset-30").addEventListener("click", () => {
      $("of-gl").value = "3";
      $("of-gv").value = "0";
    });
    $("btn-of-preset-03").addEventListener("click", () => {
      $("of-gl").value = "0";
      $("of-gv").value = "3";
    });

    // Match drawer: Official + note
    $("btn-mo-save").addEventListener("click", () => {
      if (!state.activeMatch) return;
      const mid = String(state.activeMatch.id_partido);
      const gl = $("mo-gl").value;
      const gv = $("mo-gv").value;
      const noteRes = buildRefereeNotePayload(
        mid,
        $("mo-note").value,
        $("mo-note-sq").value,
        $("mo-note-es").value,
        $("mo-note-en").value
      );
      const val = Validators.validateOfficialResult(
        { id_partido: mid, goles_local: gl, goles_visitante: gv },
        {
          knownMatchIds: state.knownMatchIds,
          existingMatchOverride: state.activeMatchDetail && state.activeMatchDetail.override,
        }
      );
      if (noteRes.error) {
        val.ok = false;
        val.errors.push(noteRes.error);
      }
      const ops = [
        { path: "official_results.txt", intent: { op: "upsert", id_partido: mid, goles_local: gl, goles_visitante: gv } },
      ];
      if (noteRes.intent) {
        ops.push({ path: "referee_notes.txt", intent: noteRes.intent });
      }
      prepareCommit(ops, `admin: set official result ${mid} ${gl}-${gv}*`, val);
    });

    $("btn-mo-note-save").addEventListener("click", () => {
      if (!state.activeMatch) return;
      const mid = String(state.activeMatch.id_partido);
      const noteRes = buildRefereeNotePayload(
        mid,
        $("mo-note").value,
        $("mo-note-sq").value,
        $("mo-note-es").value,
        $("mo-note-en").value
      );
      const errors = [];
      if (noteRes.error) errors.push(noteRes.error);
      else if (noteRes.empty) errors.push("La nota del árbitro en macedonio (MK) no puede estar vacía.");
      prepareCommit(
        noteRes.intent ? [{ path: "referee_notes.txt", intent: noteRes.intent }] : [],
        `admin: update referee note ${mid}`,
        { ok: errors.length === 0, errors, warnings: [] }
      );
    });

    $("btn-mo-note-delete").addEventListener("click", () => {
      if (!state.activeMatch) return;
      const mid = String(state.activeMatch.id_partido);
      prepareCommit(
        [{ path: "referee_notes.txt", intent: { op: "delete", id_partido: mid } }],
        `admin: remove referee note ${mid}`,
        { ok: true, errors: [], warnings: [] }
      );
    });

    $("btn-mo-delete").addEventListener("click", () => {
      if (!state.activeMatch) return;
      const mid = String(state.activeMatch.id_partido);
      prepareCommit(
        [{ path: "official_results.txt", intent: { op: "delete", id_partido: mid } }],
        `admin: remove official result ${mid}`,
        { ok: true, errors: [], warnings: [] }
      );
    });

    // Match drawer: Penalty
    $("btn-mp-save").addEventListener("click", () => {
      if (!state.activeMatch) return;
      const mid = String(state.activeMatch.id_partido);
      const data = {
        id_partido: mid,
        goles_local: $("mp-gl").value,
        goles_visitante: $("mp-gv").value,
        penales_local: $("mp-pl").value,
        penales_visitante: $("mp-pv").value,
      };
      const val = Validators.validatePenaltyResult(data, { officialIds: state.officialIds });
      prepareCommit(
        [{ path: "penalty_results.txt", intent: { op: "upsert", ...data } }],
        `admin: set penalty shootout ${mid} (${data.penales_local}-${data.penales_visitante})`,
        val
      );
    });

    $("btn-mp-delete").addEventListener("click", () => {
      if (!state.activeMatch) return;
      const mid = String(state.activeMatch.id_partido);
      prepareCommit(
        [{ path: "penalty_results.txt", intent: { op: "delete", id_partido: mid } }],
        `admin: remove penalty shootout ${mid}`,
        { ok: true, errors: [], warnings: [] }
      );
    });

    // Manual Match visual subtabs & live team/score sync
    for (const btn of $("mm-subtabs").querySelectorAll(".subtab-btn")) {
      btn.addEventListener("click", () => switchManualSubtab(btn.getAttribute("data-mmsub")));
    }
    const syncManualHeader = () => {
      state.manualState.match.fecha = $("mm-date").value.trim();
      state.manualState.match.hora = $("mm-time").value.trim();
      state.manualState.match.estadio = $("mm-stadium").value.trim();
      state.manualState.match.jornada = $("mm-round").value.trim();
      state.manualState.match.local = $("mm-local").value.trim();
      state.manualState.match.visitante = $("mm-away").value.trim();
      state.manualState.score.goles_local = optInt($("mm-gl").value);
      state.manualState.score.goles_visitante = optInt($("mm-gv").value);
      state.manualState.score.penales_local = optInt($("mm-pl").value);
      state.manualState.score.penales_visitante = optInt($("mm-pv").value);
      renderManualVisualEditors();
    };
    for (const id of ["mm-local", "mm-away", "mm-gl", "mm-gv"]) {
      $(id).addEventListener("change", syncManualHeader);
    }
    $("btn-mm-reset").addEventListener("click", () => {
      $("form-manual-match").reset();
      if (state.meta) {
        $("mm-id").value = String(state.meta.next_manual_id || 900000000);
        $("mm-season").value = state.meta.current_season || "";
      }
      state.manualState = Editor.createEmptyEditorState();
      renderManualVisualEditors();
    });

    $("form-manual-match").addEventListener("submit", (ev) => {
      ev.preventDefault();
      syncManualHeader();
      const idNum = Number($("mm-id").value);
      const payload = Editor.buildManualMatchPayload({
        id_partido: idNum,
        reason: $("mm-reason").value.trim(),
        competicion_nombre: $("mm-comp").value.trim(),
        competicion_temporada: $("mm-season").value.trim(),
        current: state.manualState,
      });
      const val = Validators.validateManualMatch(payload, { knownClubs: state.knownClubs });
      prepareCommit(
        [{ path: `overrides/manual_matches/${idNum}.json`, intent: { op: "upsert", payload } }],
        `admin: save manual match ${idNum} (${payload.local} vs ${payload.visitante})`,
        val
      );
    });

    // Standalone dictionary forms
    $("form-official").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const mid = $("of-id").value.trim();
      const gl = $("of-gl").value;
      const gv = $("of-gv").value;
      const noteRes = buildRefereeNotePayload(
        mid,
        $("of-note").value,
        $("of-note-sq").value,
        $("of-note-es").value,
        $("of-note-en").value
      );
      const val = Validators.validateOfficialResult(
        { id_partido: mid, goles_local: gl, goles_visitante: gv },
        { knownMatchIds: state.knownMatchIds }
      );
      if (noteRes.error) {
        val.ok = false;
        val.errors.push(noteRes.error);
      }
      const ops = [
        { path: "official_results.txt", intent: { op: "upsert", id_partido: mid, goles_local: gl, goles_visitante: gv } },
      ];
      if (noteRes.intent) ops.push({ path: "referee_notes.txt", intent: noteRes.intent });
      prepareCommit(ops, `admin: set official result ${mid} ${gl}-${gv}*`, val);
    });

    $("btn-of-save-note").addEventListener("click", () => {
      const mid = $("of-id").value.trim();
      const noteRes = buildRefereeNotePayload(
        mid,
        $("of-note").value,
        $("of-note-sq").value,
        $("of-note-es").value,
        $("of-note-en").value
      );
      const errors = [];
      const warnings = [];
      if (!mid || !/^\d+$/.test(mid)) errors.push("El ID de partido debe ser numérico.");
      else if (state.knownMatchIds && !state.knownMatchIds.has(mid)) {
        warnings.push(`El partido ${mid} no figura en los partidos conocidos.`);
      }
      if (noteRes.error) errors.push(noteRes.error);
      else if (noteRes.empty) errors.push("La nota del árbitro en macedonio (MK) no puede estar vacía.");
      prepareCommit(
        noteRes.intent ? [{ path: "referee_notes.txt", intent: noteRes.intent }] : [],
        `admin: update referee note ${mid}`,
        { ok: errors.length === 0, errors, warnings }
      );
    });

    $("btn-of-del-note").addEventListener("click", () => {
      const mid = $("of-id").value.trim();
      const errors = [];
      if (!mid || !/^\d+$/.test(mid)) errors.push("El ID de partido debe ser numérico.");
      prepareCommit(
        errors.length === 0 ? [{ path: "referee_notes.txt", intent: { op: "delete", id_partido: mid } }] : [],
        `admin: remove referee note ${mid}`,
        { ok: errors.length === 0, errors, warnings: [] }
      );
    });

    $("form-penalty").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const data = {
        id_partido: $("pn-id").value.trim(),
        goles_local: $("pn-gl").value,
        goles_visitante: $("pn-gv").value,
        penales_local: $("pn-pl").value,
        penales_visitante: $("pn-pv").value,
      };
      const val = Validators.validatePenaltyResult(data, { officialIds: state.officialIds });
      prepareCommit(
        [{ path: "penalty_results.txt", intent: { op: "upsert", ...data } }],
        `admin: set penalty shootout ${data.id_partido} (${data.penales_local}-${data.penales_visitante})`,
        val
      );
    });

    $("form-sanction").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const data = {
        competicion_nombre: $("sn-comp").value.trim(),
        competicion_temporada: $("sn-season").value.trim(),
        equipo: $("sn-club").value.trim(),
        puntos_deducidos: Number($("sn-pts").value),
        motivo: $("sn-reason").value.trim() || ".",
      };
      const val = Validators.validateSanction(data, { knownClubs: state.knownClubs });
      prepareCommit(
        [{ path: "sanctions.txt", intent: { op: "upsert", ...data } }],
        `admin: set sanction ${data.equipo} -${data.puntos_deducidos} pts (${data.competicion_temporada})`,
        val
      );
    });

    $("btn-preview-withdrawal").addEventListener("click", async () => {
      const box = $("withdrawal-preview-box");
      clearNode(box);
      const data = {
        club: $("wr-club").value.trim(),
        competicion: $("wr-comp").value.trim(),
        jornada_inicio: Number($("wr-round").value),
      };
      const val = Validators.validateWithdrawalRule(data);
      if (!val.ok) {
        box.className = "banner err";
        box.textContent = val.errors.join(" ");
        return;
      }
      if (state.mode === "local" && state.adapter instanceof Adapters.LocalAdapter) {
        try {
          const prev = await state.adapter.previewWithdrawal(data);
          box.className = "panel";
          box.appendChild(
            el("p", {
              text:
                `Previsualización: ${prev.newly_cancelled_count} partidos existentes cancelados y ` +
                `${prev.generated_placeholders_count} placeholders de 2.ª vuelta generados.`,
            })
          );
          box.appendChild(
            el("pre", {
              class: "mono",
              text: JSON.stringify(
                { cancelados: prev.newly_cancelled, placeholders: prev.generated_placeholders },
                null,
                2
              ),
            })
          );
        } catch (err) {
          box.className = "banner err";
          box.textContent = err.message;
        }
      } else {
        box.className = "banner warn";
        box.textContent =
          "La previsualización exacta de placeholders de 2.ª vuelta requiere modo local (`python -m zfudbalmk admin`).";
      }
    });

    $("form-withdrawal-rule").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const data = {
        club: $("wr-club").value.trim(),
        competicion: $("wr-comp").value.trim(),
        jornada_inicio: Number($("wr-round").value),
      };
      const val = Validators.validateWithdrawalRule(data);
      prepareCommit(
        [{ path: "cancelled_matches.txt", intent: { op: "add_rule", ...data } }],
        `admin: add withdrawal ${data.club} in ${data.competicion} from R.${data.jornada_inicio}`,
        val
      );
    });

    $("form-cancelled-id").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const mid = $("cm-id").value.trim();
      const ok = /^[1-9]\d*$/.test(mid);
      prepareCommit(
        [{ path: "cancelled_matches.txt", intent: { op: "add_id", id_partido: mid } }],
        `admin: cancel match ${mid}`,
        { ok, errors: ok ? [] : ["El ID debe ser un entero positivo."], warnings: [] }
      );
    });

    $("btn-add-cancelled-comp").addEventListener("click", () => {
      const cid = $("cc-select").value;
      const val = Validators.validateCancelledCompetition(
        { competicion_id: cid },
        { knownCompIds: state.knownCompIds }
      );
      prepareCommit(
        [{ path: "cancelled_competitions.txt", intent: { op: "add", competicion_id: cid } }],
        `admin: mark competition cancelled ${cid}`,
        val
      );
    });

    // Local build button
    $("btn-local-build").addEventListener("click", async () => {
      if (!(state.adapter instanceof Adapters.LocalAdapter)) return;
      const btn = $("btn-local-build");
      btn.disabled = true;
      btn.textContent = "Generando sitio...";
      try {
        const res = await state.adapter.triggerLocalBuild();
        const link = el("a", {
          href: res.preview_url || "/preview/index.html",
          target: "_blank",
          rel: "noopener noreferrer",
          text: "Abrir previsualización local",
        });
        showActionsBanner(
          [
            el("span", {
              text: `Build local completado en ${res.build.timings_s.total}s (${res.build.total_html} HTML, 0 enlaces rotos): `,
            }),
            link,
          ],
          "ok"
        );
        await loadMeta();
        if (window.ZfAdminDictionaries && typeof window.ZfAdminDictionaries.refresh === "function") {
          await window.ZfAdminDictionaries.refresh();
        }
      } catch (err) {
        showBanner(`Error en build local: ${err.message}`, "err");
      } finally {
        btn.disabled = false;
        btn.textContent = "Build y previsualizar";
      }
    });

    // Commit modal buttons
    $("btn-commit-cancel").addEventListener("click", () => $("modal-commit").classList.add("hidden"));
    $("btn-commit-cancel-2").addEventListener("click", () => $("modal-commit").classList.add("hidden"));
    $("btn-commit-confirm").addEventListener("click", executePendingCommit);

    // Auth modal
    $("btn-auth").addEventListener("click", () => {
      $("auth-repo").value = `${state.repoOwner}/${state.repoName}`;
      $("auth-branch").value = state.branch;
      $("auth-token").value = "";
      $("auth-passphrase").value = "";
      $("auth-feedback").classList.add("hidden");
      $("auth-unlock-box").classList.toggle("hidden", !CryptoMod.hasRememberedToken());
      $("modal-auth").classList.remove("hidden");
    });
    $("btn-auth-close").addEventListener("click", () => $("modal-auth").classList.add("hidden"));
    $("auth-remember").addEventListener("change", (ev) => {
      $("auth-passphrase-wrap").classList.toggle("hidden", !ev.target.checked);
    });

    $("btn-auth-save").addEventListener("click", async () => {
      const repoVal = $("auth-repo").value.trim();
      const branchVal = $("auth-branch").value.trim() || "main";
      const tokenVal = $("auth-token").value.trim();
      const remember = $("auth-remember").checked;
      const pass = $("auth-passphrase").value;
      const fb = $("auth-feedback");

      const parts = repoVal.split("/");
      if (parts.length !== 2 || !parts[0] || !parts[1]) {
        fb.className = "banner err";
        fb.textContent = "Formato de repositorio no válido (esperado owner/repo).";
        return;
      }
      if (!tokenVal) {
        fb.className = "banner err";
        fb.textContent = "Introduce un Personal Access Token.";
        return;
      }
      const candidate = new Adapters.GitHubAdapter({
        owner: parts[0],
        repo: parts[1],
        branch: branchVal,
        token: tokenVal,
      });
      try {
        const info = await candidate.verifyAuth();
        if (remember) {
          await CryptoMod.saveRememberedToken(tokenVal, pass);
        } else {
          CryptoMod.setSessionToken(tokenVal);
        }
        localStorage.setItem("zf_admin_repo", repoVal);
        localStorage.setItem("zf_admin_branch", branchVal);
        state.repoOwner = parts[0];
        state.repoName = parts[1];
        state.branch = branchVal;
        state.mode = "github";
        state.adapter = candidate;
        updateConnUi();
        $("modal-auth").classList.add("hidden");
        showBanner(
          `Conectado a ${info.full_name} (rama ${branchVal})${info.push_permission ? "" : " — sin permiso de escritura"}.`,
          info.push_permission ? "ok" : "warn"
        );
      } catch (err) {
        fb.className = "banner err";
        fb.textContent = err.message;
      }
    });

    $("btn-auth-unlock").addEventListener("click", async () => {
      const fb = $("auth-feedback");
      try {
        const tok = await CryptoMod.unlockRememberedToken($("auth-unlock-pass").value);
        const parts = $("auth-repo").value.trim().split("/");
        const branchVal = $("auth-branch").value.trim() || "main";
        state.repoOwner = parts[0] || "MarcosMarinM";
        state.repoName = parts[1] || "zfudbalmk";
        state.branch = branchVal;
        state.mode = "github";
        state.adapter = new Adapters.GitHubAdapter({
          owner: state.repoOwner,
          repo: state.repoName,
          branch: state.branch,
          token: tok,
        });
        updateConnUi();
        $("modal-auth").classList.add("hidden");
        showBanner(`Token desbloqueado para ${state.repoOwner}/${state.repoName}@${state.branch}.`, "ok");
      } catch (err) {
        fb.className = "banner err";
        fb.textContent = err.message;
      }
    });

    $("btn-auth-forget").addEventListener("click", () => {
      CryptoMod.clearAllTokens();
      $("auth-unlock-box").classList.add("hidden");
      showBanner("Token cifrado eliminado de este dispositivo.", "warn");
    });

    $("btn-auth-logout").addEventListener("click", () => {
      CryptoMod.clearAllTokens();
      sessionStorage.removeItem("zf_admin_local_token");
      state.mode = "readonly";
      state.adapter = null;
      updateConnUi();
      $("modal-auth").classList.add("hidden");
      showBanner("Sesión cerrada y tokens eliminados del navegador.", "ok");
    });
  }

  async function init() {
    initTheme();
    bindEvents();
    await detectConnection();
    await loadMeta();
  }

  document.addEventListener("DOMContentLoaded", init);
})();
