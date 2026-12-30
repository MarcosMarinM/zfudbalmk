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
    for (const key of ["conversions", "names", "entities", "ranges", "ple"]) {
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
