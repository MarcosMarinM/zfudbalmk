/* Dictionaries & FFM ID ranges manager for zfudbalmk /admin/ (zero third-party deps).
 * Manages: conversions.txt, name_corrections.txt, entity_corrections.txt,
 * rangos_ids.txt, and person_links_exclude.txt via the standard commitIntents flow.
 */

(function () {
  "use strict";

  const Validators = window.ZfAdminValidators;
  const MAX_VISIBLE_ROWS = 150;

  const PAIR_LABELS = {
    all: "Todos los cruces",
    player_staff: "Jugadora ↔ Staff",
    player_referee: "Jugadora ↔ Árbitra",
    referee_staff: "Árbitra ↔ Staff",
  };

  let deps = null;
  let dictData = null;
  let loadingPromise = null;
  let activeSubtab = "conversions";
  let bound = false;

  function $(id) {
    return document.getElementById(id);
  }

  function clearNode(node) {
    if (!node) return;
    while (node.firstChild) node.removeChild(node.firstChild);
  }

  function el(tag, attrs, children) {
    const node = document.createElement(tag);
    if (attrs) {
      for (const [k, v] of Object.entries(attrs)) {
        if (k === "class") node.className = v;
        else if (k === "text") node.textContent = String(v);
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

  async function ensureLoaded(forceReload) {
    if (dictData && !forceReload) return dictData;
    if (loadingPromise && !forceReload) return loadingPromise;
    loadingPromise = fetch("data/dictionaries.json", { cache: "no-store" })
      .then((res) => {
        if (!res.ok) throw new Error(`HTTP ${res.status}`);
        return res.json();
      })
      .then((data) => {
        dictData = {
          conversions: Array.isArray(data.conversions) ? data.conversions : [],
          name_corrections: Array.isArray(data.name_corrections) ? data.name_corrections : [],
          entity_corrections: Array.isArray(data.entity_corrections) ? data.entity_corrections : [],
          rangos_ids: Array.isArray(data.rangos_ids) ? data.rangos_ids : [],
          person_links_exclude: Array.isArray(data.person_links_exclude) ? data.person_links_exclude : [],
          gradovi: Array.isArray(data.gradovi) ? data.gradovi : [],
          club_continuity: Array.isArray(data.club_continuity) ? data.club_continuity : [],
          classification_styles: Array.isArray(data.classification_styles) ? data.classification_styles : [],
          stadium_coords: Array.isArray(data.stadium_coords) ? data.stadium_coords : [],
        };
        updateCounts();
        renderActiveSubtab();
        return dictData;
      })
      .catch((err) => {
        loadingPromise = null;
        if (deps && deps.showBanner) {
          deps.showBanner(`No se pudo cargar data/dictionaries.json: ${err.message}`, "warn");
        }
        return null;
      });
    return loadingPromise;
  }

  function updateCounts() {
    if (!dictData) return;
    const map = [
      ["dict-cnt-conv", dictData.conversions.length],
      ["dict-cnt-names", dictData.name_corrections.length],
      ["dict-cnt-entities", dictData.entity_corrections.length],
      ["dict-cnt-ranges", dictData.rangos_ids.length],
      ["dict-cnt-ple", dictData.person_links_exclude.length],
      ["dict-cnt-cities", dictData.gradovi.length],
      ["dict-cnt-cc", dictData.club_continuity.length],
      ["dict-cnt-cs", dictData.classification_styles.length],
      ["dict-cnt-stcoords", dictData.stadium_coords.length],
    ];
    for (const [id, cnt] of map) {
      const node = $(id);
      if (node) node.textContent = String(cnt);
    }
  }

  function switchSubtab(name) {
    activeSubtab = name;
    const bar = $("dict-subtabs");
    if (bar) {
      for (const btn of bar.querySelectorAll(".subtab-btn")) {
        btn.classList.toggle("active", btn.getAttribute("data-dsub") === name);
      }
    }
    for (const key of ["conversions", "names", "entities", "ranges", "ple", "cities", "continuity", "styles", "stcoords"]) {
      const sec = $(`dsub-${key}`);
      if (sec) sec.classList.toggle("hidden", key !== name);
    }
    renderActiveSubtab();
  }

  function renderActiveSubtab() {
    if (!dictData) return;
    if (activeSubtab === "conversions") renderConversionsTable();
    else if (activeSubtab === "names") renderNamesTable();
    else if (activeSubtab === "entities") renderEntitiesTable();
    else if (activeSubtab === "ranges") renderRangesTable();
    else if (activeSubtab === "ple") renderPleTable();
    else if (activeSubtab === "cities") renderCitiesTable();
    else if (activeSubtab === "continuity") renderContinuityTable();
    else if (activeSubtab === "styles") renderStylesTable();
    else if (activeSubtab === "stcoords") renderStadiumCoordsTable();
  }

  function renderConversionsTable() {
    const q = ($("dc-search").value || "").trim().toLowerCase();
    const all = dictData.conversions;
    const filtered = q
      ? all.filter(
          (r) =>
            String(r.original || "").toLowerCase().includes(q) ||
            String(r.corregido || "").toLowerCase().includes(q)
        )
      : all;
    const slice = filtered.slice(0, MAX_VISIBLE_ROWS);
    $("dc-count").textContent =
      filtered.length > MAX_VISIBLE_ROWS
        ? `Mostrando ${slice.length} de ${filtered.length} coincidencias (${all.length} totales). Afina la búsqueda.`
        : `${filtered.length} de ${all.length} equivalencias`;

    const tbody = $("dc-tbody");
    clearNode(tbody);
    for (const row of slice) {
      const btnEdit = el("button", { type: "button", class: "btn btn-sm", text: "Editar" });
      btnEdit.addEventListener("click", () => {
        $("dc-orig").value = row.original;
        $("dc-corr").value = row.corregido;
        $("dc-corr").focus();
      });
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        deps.prepareCommit(
          [{ path: "conversions.txt", intent: { op: "delete", original: row.original } }],
          `admin: remove conversion "${row.original}"`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { text: row.original }),
          el("td", { text: row.corregido }),
          el("td", { class: "row-inline" }, [btnEdit, btnDel]),
        ])
      );
    }
  }

  function renderQuadTable(opts) {
    const q = ($(opts.searchId).value || "").trim().toLowerCase();
    const all = dictData[opts.key];
    const filtered = q
      ? all.filter((r) =>
          [r.original_mk, r.latin_sq, r.latin_es, r.latin_en].some((v) =>
            String(v || "").toLowerCase().includes(q)
          )
        )
      : all;
    const slice = filtered.slice(0, MAX_VISIBLE_ROWS);
    $(opts.countId).textContent =
      filtered.length > MAX_VISIBLE_ROWS
        ? `Mostrando ${slice.length} de ${filtered.length} coincidencias (${all.length} totales). Afina la búsqueda.`
        : `${filtered.length} de ${all.length} registros`;

    const tbody = $(opts.tbodyId);
    clearNode(tbody);
    for (const row of slice) {
      const btnEdit = el("button", { type: "button", class: "btn btn-sm", text: "Editar" });
      btnEdit.addEventListener("click", () => {
        $(`${opts.prefix}-mk`).value = row.original_mk;
        $(`${opts.prefix}-sq`).value = row.latin_sq;
        $(`${opts.prefix}-es`).value = row.latin_es;
        $(`${opts.prefix}-en`).value = row.latin_en;
        $(`${opts.prefix}-sq`).focus();
      });
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        deps.prepareCommit(
          [{ path: opts.file, intent: { op: "delete", original_mk: row.original_mk } }],
          `admin: remove ${opts.label} "${row.original_mk}"`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { text: row.original_mk }),
          el("td", { text: row.latin_sq }),
          el("td", { text: row.latin_es }),
          el("td", { text: row.latin_en }),
          el("td", { class: "row-inline" }, [btnEdit, btnDel]),
        ])
      );
    }
  }

  function renderNamesTable() {
    renderQuadTable({
      key: "name_corrections",
      file: "name_corrections.txt",
      label: "name correction",
      prefix: "dn",
      searchId: "dn-search",
      countId: "dn-count",
      tbodyId: "dn-tbody",
    });
  }

  function renderEntitiesTable() {
    renderQuadTable({
      key: "entity_corrections",
      file: "entity_corrections.txt",
      label: "entity correction",
      prefix: "de",
      searchId: "de-search",
      countId: "de-count",
      tbodyId: "de-tbody",
    });
  }

  function renderRangesTable() {
    const q = ($("dr-search").value || "").trim().toLowerCase();
    const all = dictData.rangos_ids.slice().reverse(); // Newest competitions first
    const filtered = q
      ? all.filter(
          (r) =>
            String(r.comment || "").toLowerCase().includes(q) ||
            String(r.start).includes(q) ||
            String(r.end).includes(q)
        )
      : all;
    $("dr-count").textContent = `${filtered.length} de ${all.length} rangos`;

    const tbody = $("dr-tbody");
    clearNode(tbody);
    for (const row of filtered) {
      const span = row.end - row.start + 1;
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        deps.prepareCommit(
          [{ path: "rangos_ids.txt", intent: { op: "delete_range", start: row.start, end: row.end } }],
          `admin: remove FFM range ${row.start}-${row.end}`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { text: row.comment || "—" }),
          el("td", { class: "num", text: row.start }),
          el("td", { class: "num", text: row.end }),
          el("td", { class: "num", text: span }),
          el("td", null, [btnDel]),
        ])
      );
    }
  }

  function renderPleTable() {
    const all = dictData.person_links_exclude;
    $("dp-count").textContent = `${all.length} exclusiones activas`;
    const tbody = $("dp-tbody");
    clearNode(tbody);
    if (!all.length) {
      tbody.appendChild(
        el("tr", null, [
          el("td", { colspan: "3", class: "muted", text: "No hay enlaces excluidos actualmente." }),
        ])
      );
      return;
    }
    for (const row of all) {
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        deps.prepareCommit(
          [
            {
              path: "person_links_exclude.txt",
              intent: { op: "delete", nombre_mk: row.nombre_mk, pair_type: row.pair_type },
            },
          ],
          `admin: remove person link exclusion "${row.nombre_mk}" (${row.pair_type})`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { text: row.nombre_mk }),
          el("td", { text: `${PAIR_LABELS[row.pair_type] || row.pair_type} (${row.pair_type})` }),
          el("td", null, [btnDel]),
        ])
      );
    }
  }

  function renderCitiesTable() {
    const q = ($("dg-search").value || "").trim().toLowerCase();
    const all = dictData.gradovi;
    const filtered = q
      ? all.filter((r) =>
          [r.mk, r.sq, r.es, r.en].some((v) => String(v || "").toLowerCase().includes(q))
        )
      : all;
    const slice = filtered.slice(0, MAX_VISIBLE_ROWS);
    $("dg-count").textContent =
      filtered.length > MAX_VISIBLE_ROWS
        ? `Mostrando ${slice.length} de ${filtered.length} coincidencias (${all.length} totales).`
        : `${filtered.length} de ${all.length} ciudades`;
    const tbody = $("dg-tbody");
    clearNode(tbody);
    for (const row of slice) {
      const btnEdit = el("button", { type: "button", class: "btn btn-sm", text: "Editar" });
      btnEdit.addEventListener("click", () => {
        $("dg-mk").value = row.mk;
        $("dg-sq").value = row.sq;
        $("dg-es").value = row.es;
        $("dg-en").value = row.en;
        $("dg-sq").focus();
      });
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        deps.prepareCommit(
          [{ path: "gradovi.txt", intent: { op: "delete", mk: row.mk } }],
          `admin: remove city "${row.mk}"`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { text: row.mk }),
          el("td", { text: row.sq }),
          el("td", { text: row.es }),
          el("td", { text: row.en }),
          el("td", { class: "row-inline" }, [btnEdit, btnDel]),
        ])
      );
    }
  }

  function renderContinuityTable() {
    const all = dictData.club_continuity;
    $("dcc-count").textContent = `${all.length} reglas de continuidad`;
    const tbody = $("dcc-tbody");
    clearNode(tbody);
    for (const row of all) {
      const btnEdit = el("button", { type: "button", class: "btn btn-sm", text: "Editar" });
      btnEdit.addEventListener("click", () => {
        $("dcc-old").value = row.old_name;
        $("dcc-new").value = row.new_name;
        $("dcc-season").value = row.season_from;
        $("dcc-new").focus();
      });
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        deps.prepareCommit(
          [{ path: "club_continuity.txt", intent: { op: "delete", old_name: row.old_name } }],
          `admin: remove club continuity "${row.old_name}"`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { text: row.old_name }),
          el("td", { text: row.new_name }),
          el("td", { text: row.season_from }),
          el("td", { class: "row-inline" }, [btnEdit, btnDel]),
        ])
      );
    }
  }

  function renderStylesTable() {
    const q = ($("dcs-search").value || "").trim().toLowerCase();
    const all = dictData.classification_styles.slice().reverse();
    const filtered = q
      ? all.filter(
          (r) =>
            String(r.competicion || "").toLowerCase().includes(q) ||
            String(r.texto_key || "").toLowerCase().includes(q)
        )
      : all;
    $("dcs-count").textContent = `${filtered.length} de ${all.length} franjas`;
    const tbody = $("dcs-tbody");
    clearNode(tbody);
    for (const row of filtered) {
      const btnEdit = el("button", { type: "button", class: "btn btn-sm", text: "Editar" });
      btnEdit.addEventListener("click", () => {
        $("dcs-comp").value = row.competicion;
        $("dcs-pos").value = String(row.puesto);
        $("dcs-color").value = row.color;
        $("dcs-key").value = row.texto_key;
        $("dcs-pos").focus();
      });
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        deps.prepareCommit(
          [
            {
              path: "classification_styles.txt",
              intent: { op: "delete", competicion: row.competicion, puesto: row.puesto },
            },
          ],
          `admin: remove table zone ${row.competicion} pos ${row.puesto}`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      const swatch = el("span", {
        text: row.color,
        style: `display:inline-block;padding:1px 7px;border-radius:4px;background:${row.color};color:#fff;font-size:0.78rem;`,
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { text: row.competicion }),
          el("td", { class: "num", text: row.puesto }),
          el("td", null, [swatch]),
          el("td", { text: row.texto_key }),
          el("td", { class: "row-inline" }, [btnEdit, btnDel]),
        ])
      );
    }
  }

  function updateStadiumCoordPreviewLink() {
    const link = $("dsc-preview-link");
    if (!link) return;
    const lat = Number($("dsc-lat").value.trim());
    const lng = Number($("dsc-lng").value.trim());
    if (Number.isFinite(lat) && Number.isFinite(lng) && lat >= -90 && lat <= 90 && lng >= -180 && lng <= 180) {
      link.href = `https://www.google.com/maps/search/?api=1&query=${lat.toFixed(6)},${lng.toFixed(6)}`;
      link.classList.remove("hidden");
    } else {
      link.classList.add("hidden");
    }
  }

  function renderStadiumCoordsTable() {
    const q = ($("dsc-search").value || "").trim().toLowerCase();
    const all = dictData.stadium_coords;
    const mappedSet = new Set(all.map((r) => r.estadio_mk));

    const meta = deps && typeof deps.getMeta === "function" ? deps.getMeta() : null;
    const allCatalog = meta && Array.isArray(meta.stadiums) ? meta.stadiums : [];
    const missing = allCatalog.filter((st) => !mappedSet.has(st));
    const missCountEl = $("dsc-missing-count");
    const missChipsEl = $("dsc-missing-chips");
    const missCard = $("dsc-missing-card");
    if (missCountEl) missCountEl.textContent = String(missing.length);
    if (missCard) missCard.classList.toggle("hidden", missing.length === 0);
    if (missChipsEl) {
      clearNode(missChipsEl);
      for (const st of missing) {
        const chip = el("button", { type: "button", class: "btn btn-sm", text: st });
        chip.addEventListener("click", () => {
          $("dsc-stadium").value = st;
          $("dsc-lat").value = "";
          $("dsc-lng").value = "";
          updateStadiumCoordPreviewLink();
          $("dsc-lat").focus();
        });
        missChipsEl.appendChild(chip);
      }
    }

    const filtered = q
      ? all.filter((r) => String(r.estadio_mk || "").toLowerCase().includes(q))
      : all;
    $("dsc-count").textContent = `${filtered.length} de ${all.length} estadios con mapa`;
    const tbody = $("dsc-tbody");
    clearNode(tbody);
    for (const row of filtered) {
      const latStr = Number(row.lat).toFixed(6);
      const lngStr = Number(row.lng).toFixed(6);
      const linkMap = el("a", {
        class: "btn btn-sm",
        href: `https://www.google.com/maps/search/?api=1&query=${latStr},${lngStr}`,
        target: "_blank",
        rel: "noopener noreferrer",
        text: "Maps ↗",
      });
      const btnEdit = el("button", { type: "button", class: "btn btn-sm", text: "Editar" });
      btnEdit.addEventListener("click", () => {
        $("dsc-stadium").value = row.estadio_mk;
        $("dsc-lat").value = latStr;
        $("dsc-lng").value = lngStr;
        updateStadiumCoordPreviewLink();
        $("dsc-lat").focus();
      });
      const btnDel = el("button", { type: "button", class: "btn btn-danger btn-sm", text: "Quitar" });
      btnDel.addEventListener("click", () => {
        deps.prepareCommit(
          [{ path: "stadium_coords.txt", intent: { op: "delete", estadio_mk: row.estadio_mk } }],
          `admin: remove stadium coords "${row.estadio_mk}"`,
          { ok: true, errors: [], warnings: [] }
        );
      });
      tbody.appendChild(
        el("tr", null, [
          el("td", { text: row.estadio_mk }),
          el("td", { class: "num", text: latStr }),
          el("td", { class: "num", text: lngStr }),
          el("td", { class: "row-inline" }, [linkMap, btnEdit, btnDel]),
        ])
      );
    }
  }

  function bindEventsOnce() {
    if (bound) return;
    bound = true;

    const subtabs = $("dict-subtabs");
    if (subtabs) {
      for (const btn of subtabs.querySelectorAll(".subtab-btn")) {
        btn.addEventListener("click", () => switchSubtab(btn.getAttribute("data-dsub")));
      }
    }

    $("dc-search").addEventListener("input", renderConversionsTable);
    $("dn-search").addEventListener("input", renderNamesTable);
    $("de-search").addEventListener("input", renderEntitiesTable);
    $("dr-search").addEventListener("input", renderRangesTable);
    $("dg-search").addEventListener("input", renderCitiesTable);
    $("dcs-search").addEventListener("input", renderStylesTable);
    $("dsc-search").addEventListener("input", renderStadiumCoordsTable);

    // Smart paste/split: pasting "41.020283, 21.337786" into lat auto-fills lat + lng
    $("dsc-lat").addEventListener("input", () => {
      const raw = $("dsc-lat").value.trim();
      const m = /^(-?\d+(?:\.\d+)?)\s*[,;\s]\s*(-?\d+(?:\.\d+)?)$/.exec(raw);
      if (m) {
        $("dsc-lat").value = m[1];
        $("dsc-lng").value = m[2];
      }
      updateStadiumCoordPreviewLink();
    });
    $("dsc-lng").addEventListener("input", updateStadiumCoordPreviewLink);

    $("btn-dn-copy-sq").addEventListener("click", () => {
      const sq = $("dn-sq").value.trim();
      if (!sq) return;
      if (!$("dn-es").value.trim()) $("dn-es").value = sq;
      if (!$("dn-en").value.trim()) $("dn-en").value = sq;
    });

    $("form-dict-conversion").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const data = {
        original: $("dc-orig").value.trim(),
        corregido: $("dc-corr").value.trim(),
      };
      const val = Validators.validateConversion(data);
      deps.prepareCommit(
        [{ path: "conversions.txt", intent: { op: "upsert", ...data } }],
        `admin: set conversion "${data.original}" -> "${data.corregido}"`,
        val
      );
    });

    $("form-dict-name").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const data = {
        original_mk: $("dn-mk").value.trim(),
        latin_sq: $("dn-sq").value.trim(),
        latin_es: $("dn-es").value.trim(),
        latin_en: $("dn-en").value.trim(),
      };
      const val = Validators.validateNameCorrection(data);
      deps.prepareCommit(
        [{ path: "name_corrections.txt", intent: { op: "upsert", ...data } }],
        `admin: set Latin name "${data.original_mk}"`,
        val
      );
    });

    $("form-dict-entity").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const data = {
        original_mk: $("de-mk").value.trim(),
        latin_sq: $("de-sq").value.trim(),
        latin_es: $("de-es").value.trim(),
        latin_en: $("de-en").value.trim(),
      };
      const val = Validators.validateEntityCorrection(data);
      deps.prepareCommit(
        [{ path: "entity_corrections.txt", intent: { op: "upsert", ...data } }],
        `admin: set entity translation "${data.original_mk}"`,
        val
      );
    });

    $("form-dict-range").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const data = {
        start: Number($("dr-start").value),
        end: Number($("dr-end").value),
        comment: $("dr-comment").value.trim(),
      };
      const val = Validators.validateIdRange(data, {
        existingRanges: dictData ? dictData.rangos_ids : [],
      });
      deps.prepareCommit(
        [{ path: "rangos_ids.txt", intent: { op: "add_range", ...data } }],
        `admin: add FFM range ${data.start}-${data.end}`,
        val
      );
    });

    $("form-dict-ple").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const data = {
        nombre_mk: $("dp-name").value.trim(),
        pair_type: $("dp-pair").value,
      };
      const val = Validators.validatePersonLinkExclude(data);
      deps.prepareCommit(
        [{ path: "person_links_exclude.txt", intent: { op: "upsert", ...data } }],
        `admin: exclude cross-role link "${data.nombre_mk}" (${data.pair_type})`,
        val
      );
    });

    $("form-dict-city").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const data = {
        mk: $("dg-mk").value.trim(),
        sq: $("dg-sq").value.trim(),
        es: $("dg-es").value.trim(),
        en: $("dg-en").value.trim(),
      };
      const val = Validators.validateCity(data);
      deps.prepareCommit(
        [{ path: "gradovi.txt", intent: { op: "upsert", ...data } }],
        `admin: set city translation "${data.mk}"`,
        val
      );
    });

    $("form-dict-cc").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const data = {
        old_name: $("dcc-old").value.trim(),
        new_name: $("dcc-new").value.trim(),
        season_from: $("dcc-season").value.trim(),
      };
      const val = Validators.validateClubContinuity(data);
      deps.prepareCommit(
        [{ path: "club_continuity.txt", intent: { op: "upsert", ...data } }],
        `admin: set club continuity "${data.old_name}" -> "${data.new_name}" (${data.season_from})`,
        val
      );
    });

    $("form-dict-cs").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const data = {
        competicion: $("dcs-comp").value.trim(),
        puesto: Number($("dcs-pos").value),
        color: $("dcs-color").value.trim(),
        texto_key: $("dcs-key").value,
      };
      const val = Validators.validateClassificationStyle(data);
      deps.prepareCommit(
        [{ path: "classification_styles.txt", intent: { op: "upsert", ...data } }],
        `admin: set table zone ${data.competicion} pos ${data.puesto}`,
        val
      );
    });

    $("form-dict-stcoord").addEventListener("submit", (ev) => {
      ev.preventDefault();
      const latRaw = $("dsc-lat").value.trim();
      const lngRaw = $("dsc-lng").value.trim();
      const data = {
        estadio_mk: $("dsc-stadium").value.trim(),
        lat: latRaw === "" ? "" : Number(latRaw),
        lng: lngRaw === "" ? "" : Number(lngRaw),
      };
      const val = Validators.validateStadiumCoord(data);
      deps.prepareCommit(
        [{ path: "stadium_coords.txt", intent: { op: "upsert", ...data } }],
        `admin: set stadium coords "${data.estadio_mk}"`,
        val
      );
    });
  }

  window.ZfAdminDictionaries = {
    init(options) {
      deps = options;
      bindEventsOnce();
    },
    async onTabOpen() {
      await ensureLoaded(false);
    },
    async refresh() {
      await ensureLoaded(true);
    },
  };
})();
