/* ==========================================================================
 * Community player bio contribution modal (lazy-loaded on igracki/<id>.html)
 * 0 € Spark architecture: posts directly to Cloud Firestore REST API
 * (write-only inbox collection `player_submissions`, moderated in /admin/).
 * ========================================================================== */
(function () {
  "use strict";

  const FIREBASE_PROJECT_ID = "zfudbalmk-mmm";
  const FIREBASE_WEB_API_KEY = "AIzaSyCOg_SVkdNSeDJZtSvxXvY-Gpiln_n_DNQ";
  const FIRESTORE_COMMIT_URL =
    "https://firestore.googleapis.com/v1/projects/" +
    FIREBASE_PROJECT_ID +
    "/databases/(default)/documents:commit?key=" +
    encodeURIComponent(FIREBASE_WEB_API_KEY);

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

  const POS_NAMES = {
    mk: {
      GK: "Голманка",
      DL: "Лев бек",
      DC: "Централен дефанзивец",
      DR: "Десен бек",
      WBL: "Лев крилен бек",
      WBR: "Десен крилен бек",
      DM: "Дефанзивен играч за врска",
      ML: "Лево крило (средина)",
      MC: "Централен играч за врска",
      MR: "Десно крило (средина)",
      AML: "Лево офанзивно крило",
      AMC: "Офанзивен играч за врска",
      AMR: "Десно офанзивно крило",
      SC: "Напаѓачка (шпиц)",
    },
    sq: {
      GK: "Portiere",
      DL: "Mbrojtëse e majtë",
      DC: "Mbrojtëse qendrore",
      DR: "Mbrojtëse e djathtë",
      WBL: "Mbrojtëse anësore e majtë",
      WBR: "Mbrojtëse anësore e djathtë",
      DM: "Mesfushore mbrojtëse",
      ML: "Mesfushore e majtë",
      MC: "Mesfushore qendrore",
      MR: "Mesfushore e djathtë",
      AML: "Sulmuese anësore e majtë",
      AMC: "Mesfushore sulmuese",
      AMR: "Sulmuese anësore e djathtë",
      SC: "Sulmuese qendrore",
    },
    es: {
      GK: "Portera",
      DL: "Lateral izquierda",
      DC: "Defensa central",
      DR: "Lateral derecha",
      WBL: "Carrilera izquierda",
      WBR: "Carrilera derecha",
      DM: "Pivote defensiva",
      ML: "Interior izquierda",
      MC: "Centrocampista",
      MR: "Interior derecha",
      AML: "Extremo izquierda",
      AMC: "Mediapunta",
      AMR: "Extremo derecha",
      SC: "Delantera centro",
    },
    en: {
      GK: "Goalkeeper",
      DL: "Left back",
      DC: "Centre back",
      DR: "Right back",
      WBL: "Left wing-back",
      WBR: "Right wing-back",
      DM: "Defensive midfielder",
      ML: "Left midfielder",
      MC: "Central midfielder",
      MR: "Right midfielder",
      AML: "Left winger",
      AMC: "Attacking midfielder",
      AMR: "Right winger",
      SC: "Striker",
    },
  };

  const I18N = {
    mk: {
      title: "Предложи или корегирај податоци",
      subtitle: "Ниту едно поле не е задолжително — пополни само тоа што го знаеш.",
      dobLabel: "Датум на раѓање (ДД/ММ/ГГГГ)",
      day: "Ден",
      month: "Месец",
      year: "Година",
      placeLabel: "Место на раѓање",
      placeSearch: "Пребарај град или село...",
      placeSelect: "— Избери од листата —",
      otherBtn: "Друго",
      otherPlaceholder: "Внеси град, населба или држава...",
      posLabel: "Позиција на терен",
      modePrimary: "Главна позиција (1)",
      modeSecondary: "Секундарни (повеќе)",
      primarySummary: "Главна",
      secondarySummary: "Секундарни",
      none: "нема",
      clearPos: "Исчисти",
      noteLabel: "Извор или коментар (опционално)",
      notePlaceholder: "На пр. фудбалерката лично, клуб, линк...",
      privacy: "Податоците се проверуваат рачно пред објавување. Датумот и местото на раѓање на фудбалерки под 16 години никогаш не се објавуваат јавно.",
      cancel: "Откажи",
      submit: "Испрати предлог",
      sending: "Се испраќа...",
      errEmpty: "Пополни барем едно поле (датум, место или позиција) пред испраќање.",
      errPartialDate: "За датум на раѓање избери ден, месец и година (или остави ги сите празни).",
      errInvalidDate: "Избраниот датум не е валиден (провери 29 февруари / престапна година).",
      errNetwork: "Не можеше да се испрати предлогот. Обиди се повторно подоцна.",
      errCooldown: "Почекај неколку секунди пред да испратиш нов предлог.",
      okSent: "Благодариме! Предлогот е примен и ќе биде прегледан пред објавување.",
      close: "Затвори",
    },
    sq: {
      title: "Sugjero ose korrigjo të dhënat",
      subtitle: "Asnjë fushë nuk është e detyrueshme — plotëso vetëm atë që di.",
      dobLabel: "Data e lindjes (DD/MM/VVVV)",
      day: "Dita",
      month: "Muaji",
      year: "Viti",
      placeLabel: "Vendi i lindjes",
      placeSearch: "Kërko qytet ose fshat...",
      placeSelect: "— Zgjidh nga lista —",
      otherBtn: "Tjetër",
      otherPlaceholder: "Shkruaj qytetin, vendin ose shtetin...",
      posLabel: "Pozicioni në fushë",
      modePrimary: "Pozicioni kryesor (1)",
      modeSecondary: "Dytësore (disa)",
      primarySummary: "Kryesor",
      secondarySummary: "Dytësore",
      none: "asnjë",
      clearPos: "Pastro",
      noteLabel: "Burimi ose koment (opsionale)",
      notePlaceholder: "P.sh. vetë lojtarja, klubi, link...",
      privacy: "Të dhënat verifikohen manualisht para publikimit. Data dhe vendi i lindjes për lojtaret nën 16 vjeç nuk publikohen kurrë.",
      cancel: "Anulo",
      submit: "Dërgo sugjerimin",
      sending: "Duke dërguar...",
      errEmpty: "Plotëso të paktën një fushë (datë, vend ose pozicion) para dërgimit.",
      errPartialDate: "Për datën e lindjes zgjidh ditën, muajin dhe vitin (ose lëri të gjitha bosh).",
      errInvalidDate: "Data e zgjedhur nuk është e vlefshme (kontrollo 29 shkurtin / vitin e brishtë).",
      errNetwork: "Sugjerimi nuk u dërgua dot. Provo përsëri më vonë.",
      errCooldown: "Prit disa sekonda para se të dërgosh një sugjerim tjetër.",
      okSent: "Faleminderit! Sugjerimi u pranua dhe do të shqyrtohet para publikimit.",
      close: "Mbyll",
    },
    es: {
      title: "Aportar o corregir datos",
      subtitle: "Ningún campo es obligatorio: rellena solo los datos que conozcas.",
      dobLabel: "Fecha de nacimiento (DD/MM/AAAA)",
      day: "Día",
      month: "Mes",
      year: "Año",
      placeLabel: "Lugar de nacimiento",
      placeSearch: "Filtrar ciudad macedonia...",
      placeSelect: "— Seleccionar de la lista —",
      otherBtn: "Otro",
      otherPlaceholder: "Escribe otra localidad o país...",
      posLabel: "Posición en el campo",
      modePrimary: "Principal (1)",
      modeSecondary: "Secundarias (varias)",
      primarySummary: "Principal",
      secondarySummary: "Secundarias",
      none: "ninguna",
      clearPos: "Limpiar",
      noteLabel: "Fuente o comentario (opcional)",
      notePlaceholder: "Ej. propia jugadora, club, enlace...",
      privacy: "Los datos se revisan manualmente antes de aprobarse. La fecha y el lugar de nacimiento de menores de 16 años nunca se muestran públicamente.",
      cancel: "Cancelar",
      submit: "Enviar propuesta",
      sending: "Enviando...",
      errEmpty: "Rellena al menos un dato (fecha, lugar o posición) antes de enviar.",
      errPartialDate: "Para la fecha de nacimiento elige día, mes y año (o deja los tres vacíos).",
      errInvalidDate: "La fecha elegida no es válida (revisa el 29 de febrero en años no bisiestos).",
      errNetwork: "No se pudo enviar la propuesta. Inténtalo de nuevo más tarde.",
      errCooldown: "Espera unos segundos antes de enviar otra propuesta.",
      okSent: "¡Gracias! La propuesta se ha enviado y se revisará antes de publicarse.",
      close: "Cerrar",
    },
    en: {
      title: "Suggest or correct info",
      subtitle: "No field is required — fill in only what you know.",
      dobLabel: "Date of birth (DD/MM/YYYY)",
      day: "Day",
      month: "Month",
      year: "Year",
      placeLabel: "Place of birth",
      placeSearch: "Filter Macedonian city...",
      placeSelect: "— Select from list —",
      otherBtn: "Other",
      otherPlaceholder: "Enter another town or country...",
      posLabel: "Position on pitch",
      modePrimary: "Primary (1)",
      modeSecondary: "Secondary (multiple)",
      primarySummary: "Primary",
      secondarySummary: "Secondary",
      none: "none",
      clearPos: "Clear",
      noteLabel: "Source or comment (optional)",
      notePlaceholder: "E.g. player herself, club, link...",
      privacy: "All submissions are reviewed manually before publishing. Date and place of birth for players under 16 are never made public.",
      cancel: "Cancel",
      submit: "Send suggestion",
      sending: "Sending...",
      errEmpty: "Fill in at least one field (date, birthplace, or position) before submitting.",
      errPartialDate: "For date of birth select day, month, and year (or leave all three blank).",
      errInvalidDate: "Selected calendar date is invalid (check Feb 29 leap year).",
      errNetwork: "Could not send suggestion. Please try again later.",
      errCooldown: "Please wait a few seconds before sending another suggestion.",
      okSent: "Thank you! Your suggestion has been received and will be reviewed.",
      close: "Close",
    },
  };

  let citiesCache = null;
  let citiesPromise = null;
  let activeOverlay = null;
  const MIN_HUMAN_FILL_MS = 1500;
  const GLOBAL_COOLDOWN_MS = 5000;
  const PLAYER_COOLDOWN_MS = 15000;
  const COOLDOWN_KEY_GLOBAL = "zfudbalmk-pc-last-submit";
  const COOLDOWN_KEY_PREFIX = "zfudbalmk-pc-last-player:";

  function readCooldownTs(key) {
    try {
      const raw = window.localStorage.getItem(key);
      const n = Number(raw);
      return Number.isFinite(n) && n > 0 ? n : 0;
    } catch (_e) {
      return 0;
    }
  }

  function writeCooldownTs(key, nowMs) {
    try {
      window.localStorage.setItem(key, String(nowMs));
    } catch (_e) {}
  }

  function isOnSubmitCooldown(playerId, nowMs) {
    const lastGlobal = readCooldownTs(COOLDOWN_KEY_GLOBAL);
    if (lastGlobal && nowMs - lastGlobal < GLOBAL_COOLDOWN_MS) return true;
    const lastPlayer = readCooldownTs(COOLDOWN_KEY_PREFIX + playerId);
    if (lastPlayer && nowMs - lastPlayer < PLAYER_COOLDOWN_MS) return true;
    return false;
  }

  const CYR_TO_LAT = {
    а: "a", б: "b", в: "v", г: "g", д: "d", ѓ: "gj", е: "e", ж: "z", з: "z",
    ѕ: "dz", и: "i", ј: "j", к: "k", л: "l", љ: "lj", м: "m", н: "n", њ: "nj",
    о: "o", п: "p", р: "r", с: "s", т: "t", ќ: "kj", у: "u", ф: "f", х: "h",
    ц: "c", ч: "c", џ: "dz", ш: "s",
    // extra Cyrillic variants
    ё: "e", й: "j", ђ: "dj", ћ: "c", ў: "u",
  };

  function normSearch(str) {
    let s = String(str || "").toLowerCase().trim();
    if (!s) return "";
    // Normalize Latin diacritics (ç -> c, ë -> e, š -> s, ž -> z, č -> c, đ -> d...)
    s = s.replace(/đ/g, "d").normalize("NFD").replace(/[\u0300-\u036f]/g, "");
    // Transliterate Cyrillic chars to plain Latin so cross-script queries match
    let out = "";
    for (let i = 0; i < s.length; i++) {
      const ch = s[i];
      out += Object.prototype.hasOwnProperty.call(CYR_TO_LAT, ch) ? CYR_TO_LAT[ch] : ch;
    }
    return out.replace(/\s+/g, " ").trim();
  }

  function activeLang() {
    const l = (document.documentElement.lang || "mk").toLowerCase();
    return I18N[l] ? l : "mk";
  }

  function isLeapYear(y) {
    return (y % 4 === 0 && y % 100 !== 0) || y % 400 === 0;
  }

  function daysInMonth(year, month) {
    if (!month) return 31;
    if (month === 2) {
      // Allow 29 when year not yet picked; enforce strict leap year once year is picked
      return !year || isLeapYear(year) ? 29 : 28;
    }
    if (month === 4 || month === 6 || month === 9 || month === 11) return 30;
    return 31;
  }

  function isValidCalendarDate(year, month, day) {
    if (!year || !month || !day) return false;
    const maxD = month === 2 ? (isLeapYear(year) ? 29 : 28) : daysInMonth(year, month);
    if (day < 1 || day > maxD) return false;
    const now = new Date();
    const chosen = new Date(Date.UTC(year, month - 1, day));
    if (chosen.getUTCFullYear() !== year || chosen.getUTCMonth() !== month - 1 || chosen.getUTCDate() !== day) {
      return false;
    }
    if (chosen.getTime() > now.getTime()) return false;
    return year >= 1950 && year <= now.getUTCFullYear();
  }

  function randomDocId() {
    const chars = "abcdefghijklmnopqrstuvwxyz0123456789";
    const buf = new Uint8Array(20);
    if (window.crypto && window.crypto.getRandomValues) {
      window.crypto.getRandomValues(buf);
    } else {
      for (let i = 0; i < buf.length; i++) buf[i] = Math.floor(Math.random() * 256);
    }
    let out = "";
    for (let i = 0; i < buf.length; i++) out += chars[buf[i] % chars.length];
    return out;
  }

  async function loadCities(assetsBase) {
    if (citiesCache) return citiesCache;
    if (!citiesPromise) {
      const url = (assetsBase || "../assets").replace(/\/+$/, "") + "/cities.json";
      citiesPromise = fetch(url)
        .then((r) => (r.ok ? r.json() : []))
        .then((data) => {
          citiesCache = Array.isArray(data) ? data : [];
          return citiesCache;
        })
        .catch(() => []);
    }
    return citiesPromise;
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

  function closeModal() {
    if (activeOverlay) {
      activeOverlay.remove();
      activeOverlay = null;
      document.removeEventListener("keydown", onEscKey);
    }
  }

  function onEscKey(e) {
    if (e.key === "Escape") closeModal();
  }

  function buildPitchWidget(lang, state, onUpdate) {
    const tr = I18N[lang];
    const pNames = POS_NAMES[lang] || POS_NAMES.en;

    const wrap = el("div", { class: "pc-pitch-wrap" });

    // Mode toggle: Primary (1) vs Secondary (multiple)
    const modeBar = el("div", { class: "pc-mode-bar" });
    const btnPrimary = el("button", { type: "button", class: "pc-mode-btn active", text: tr.modePrimary });
    const btnSecondary = el("button", { type: "button", class: "pc-mode-btn", text: tr.modeSecondary });
    const btnClear = el("button", { type: "button", class: "pc-mode-btn pc-mode-clear", text: tr.clearPos });
    modeBar.appendChild(btnPrimary);
    modeBar.appendChild(btnSecondary);
    modeBar.appendChild(btnClear);

    const pitchBox = el("div", { class: "pc-pitch-board", role: "group", "aria-label": tr.posLabel });
    // Minimal crisp SVG pitch markings (zero heavy gradients)
    const svgNS = "http://www.w3.org/2000/svg";
    const svg = document.createElementNS(svgNS, "svg");
    svg.setAttribute("viewBox", "0 0 100 104");
    svg.setAttribute("class", "pc-pitch-svg");
    svg.setAttribute("aria-hidden", "true");
    const shapes = [
      ["rect", { x: "3", y: "3", width: "94", height: "98", rx: "2", fill: "none", stroke: "currentColor", "stroke-width": "0.9" }],
      ["line", { x1: "3", y1: "52", x2: "97", y2: "52", stroke: "currentColor", "stroke-width": "0.7" }],
      ["circle", { cx: "50", cy: "52", r: "10", fill: "none", stroke: "currentColor", "stroke-width": "0.7" }],
      ["rect", { x: "24", y: "3", width: "52", height: "16", fill: "none", stroke: "currentColor", "stroke-width": "0.7" }],
      ["rect", { x: "36", y: "3", width: "28", height: "6", fill: "none", stroke: "currentColor", "stroke-width": "0.7" }],
      ["rect", { x: "24", y: "85", width: "52", height: "16", fill: "none", stroke: "currentColor", "stroke-width": "0.7" }],
      ["rect", { x: "36", y: "95", width: "28", height: "6", fill: "none", stroke: "currentColor", "stroke-width": "0.7" }],
    ];
    for (const [t, a] of shapes) {
      const s = document.createElementNS(svgNS, t);
      for (const [k, v] of Object.entries(a)) s.setAttribute(k, v);
      svg.appendChild(s);
    }
    pitchBox.appendChild(svg);

    const posButtons = new Map();
    for (const pos of POSITIONS) {
      const label = pNames[pos.code] || pos.code;
      const b = el("button", {
        type: "button",
        class: "pc-pos-dot",
        "data-pos": pos.code,
        title: `${pos.code} — ${label}`,
        "aria-label": `${pos.code} — ${label}`,
        text: pos.code,
      });
      b.style.left = `${pos.x}%`;
      b.style.top = `${pos.y}%`;
      b.addEventListener("click", () => {
        if (state.mode === "primary") {
          if (state.primary === pos.code) {
            state.primary = "";
          } else {
            state.primary = pos.code;
            state.secondaries.delete(pos.code);
            // Smooth UX: after choosing primary, switch to secondary mode automatically
            state.mode = "secondary";
          }
        } else {
          if (state.primary === pos.code) {
            state.primary = "";
          } else if (state.secondaries.has(pos.code)) {
            state.secondaries.delete(pos.code);
          } else {
            state.secondaries.add(pos.code);
          }
        }
        paint();
        onUpdate();
      });
      posButtons.set(pos.code, b);
      pitchBox.appendChild(b);
    }

    const summary = el("div", { class: "pc-pos-summary" });

    function paint() {
      btnPrimary.classList.toggle("active", state.mode === "primary");
      btnSecondary.classList.toggle("active", state.mode === "secondary");
      for (const [code, btn] of posButtons.entries()) {
        const isP = state.primary === code;
        const isS = state.secondaries.has(code);
        btn.classList.toggle("is-primary", isP);
        btn.classList.toggle("is-secondary", isS);
        btn.setAttribute("aria-pressed", isP || isS ? "true" : "false");
      }
      const pTxt = state.primary ? `${state.primary} (${pNames[state.primary] || state.primary})` : tr.none;
      const secArr = POSITIONS.map((p) => p.code).filter((c) => state.secondaries.has(c));
      const sTxt = secArr.length ? secArr.join(", ") : tr.none;
      summary.textContent = `${tr.primarySummary}: ${pTxt} · ${tr.secondarySummary}: ${sTxt}`;
    }

    btnPrimary.addEventListener("click", () => {
      state.mode = "primary";
      paint();
    });
    btnSecondary.addEventListener("click", () => {
      state.mode = "secondary";
      paint();
    });
    btnClear.addEventListener("click", () => {
      state.primary = "";
      state.secondaries.clear();
      state.mode = "primary";
      paint();
      onUpdate();
    });

    paint();
    wrap.appendChild(modeBar);
    wrap.appendChild(pitchBox);
    wrap.appendChild(summary);
    return wrap;
  }

  async function openContributeModal(triggerBtn) {
    closeModal();
    const lang = activeLang();
    const tr = I18N[lang];
    const playerId = (triggerBtn.getAttribute("data-player-id") || "").trim();
    const playerNameMk = (triggerBtn.getAttribute("data-player-name") || "").trim();
    const assetsBase = triggerBtn.getAttribute("data-assets-base") || "../assets";
    if (!playerId) return;

    const cities = await loadCities(assetsBase);
    const modalOpenedAt = Date.now();

    // State
    const posState = {
      mode: "primary",
      primary: "",
      secondaries: new Set(),
    };
    let useOtherCity = false;

    const overlay = el("div", { class: "pc-overlay", role: "dialog", "aria-modal": "true" });
    const modal = el("div", { class: "pc-modal" });

    // Header
    const closeBtn = el("button", { type: "button", class: "pc-close-btn", "aria-label": tr.close, text: "×" });
    closeBtn.addEventListener("click", closeModal);
    const header = el("div", { class: "pc-header" }, [
      el("div", null, [
        el("h3", { class: "pc-title", text: tr.title }),
        el("p", { class: "pc-subtitle", text: tr.subtitle }),
      ]),
      closeBtn,
    ]);

    const statusMsg = el("div", { class: "pc-status hidden", role: "status" });

    const form = el("form", { class: "pc-form", novalidate: "novalidate" });

    // Honeypot (invisible to humans)
    const hpInput = el("input", {
      type: "text",
      name: "website",
      tabindex: "-1",
      autocomplete: "off",
      class: "pc-hp",
      "aria-hidden": "true",
    });
    form.appendChild(hpInput);

    // 1. Date of birth (DD/MM/YYYY dropdowns with leap-year Feb 29 support)
    const selDay = el("select", { "aria-label": tr.day });
    const selMonth = el("select", { "aria-label": tr.month });
    const selYear = el("select", { "aria-label": tr.year });

    selMonth.appendChild(el("option", { value: "", text: tr.month }));
    for (let m = 1; m <= 12; m++) {
      selMonth.appendChild(el("option", { value: String(m), text: String(m).padStart(2, "0") }));
    }

    const maxYear = new Date().getUTCFullYear();
    selYear.appendChild(el("option", { value: "", text: tr.year }));
    for (let y = maxYear; y >= 1955; y--) {
      selYear.appendChild(el("option", { value: String(y), text: String(y) }));
    }

    function refreshDayOptions() {
      const prev = Number(selDay.value) || 0;
      const y = Number(selYear.value) || 0;
      const m = Number(selMonth.value) || 0;
      const maxD = daysInMonth(y, m);
      selDay.textContent = "";
      selDay.appendChild(el("option", { value: "", text: tr.day }));
      for (let d = 1; d <= maxD; d++) {
        selDay.appendChild(el("option", { value: String(d), text: String(d).padStart(2, "0") }));
      }
      if (prev >= 1 && prev <= maxD) {
        selDay.value = String(prev);
      }
    }
    refreshDayOptions();
    selMonth.addEventListener("change", refreshDayOptions);
    selYear.addEventListener("change", refreshDayOptions);

    form.appendChild(
      el("div", { class: "pc-field" }, [
        el("label", { class: "pc-label", text: tr.dobLabel }),
        el("div", { class: "pc-date-row" }, [selDay, selMonth, selYear]),
      ])
    );

    // 2. Place of birth (live 4-language autocomplete combobox + Other button)
    let selectedCityMk = "";
    let activeSuggestionIdx = -1;
    let currentMatches = [];

    const cityComboWrap = el("div", { class: "pc-city-wrap" });
    const cityInput = el("input", {
      type: "search",
      class: "pc-input",
      autocomplete: "off",
      role: "combobox",
      "aria-autocomplete": "list",
      "aria-expanded": "false",
      placeholder: tr.placeSearch,
      "aria-label": tr.placeLabel,
    });
    const cityDropdown = el("div", { class: "pc-city-dropdown hidden", role: "listbox" });
    const citySelectedChip = el("div", { class: "pc-city-chip hidden" });
    const cityChipText = el("span", { class: "pc-city-chip-text" });
    const cityChipClear = el("button", {
      type: "button",
      class: "pc-city-chip-clear",
      "aria-label": tr.clearPos,
      text: "×",
    });
    citySelectedChip.appendChild(cityChipText);
    citySelectedChip.appendChild(cityChipClear);
    cityComboWrap.appendChild(cityInput);
    cityComboWrap.appendChild(cityDropdown);

    const otherBtn = el("button", { type: "button", class: "pc-other-btn", text: tr.otherBtn });
    const otherInput = el("input", {
      type: "text",
      class: "pc-input pc-other-input hidden",
      maxlength: "120",
      placeholder: tr.otherPlaceholder,
      "aria-label": tr.otherPlaceholder,
    });

    // Precompute normalized 4-language search tokens for every city
    const indexedCities = cities.map((c) => {
      const display = c[lang] || c.mk || "";
      const allLabels = [c.mk, c.sq, c.es, c.en].filter(Boolean);
      const uniqueAlt = Array.from(new Set(allLabels.filter((lbl) => lbl !== display)));
      const normAll = allLabels.map((lbl) => normSearch(lbl));
      const rawAll = allLabels.map((lbl) => String(lbl).toLowerCase());
      return { c, display, altText: uniqueAlt.slice(0, 3).join(" · "), normAll, rawAll };
    });

    function closeCityDropdown() {
      cityDropdown.classList.add("hidden");
      cityInput.setAttribute("aria-expanded", "false");
      activeSuggestionIdx = -1;
    }

    function selectCity(item) {
      selectedCityMk = item.c.mk || "";
      cityInput.value = item.display;
      cityChipText.textContent = item.altText ? `${item.display} (${item.altText})` : item.display;
      citySelectedChip.classList.remove("hidden");
      closeCityDropdown();
    }

    function clearSelectedCity() {
      selectedCityMk = "";
      cityChipText.textContent = "";
      citySelectedChip.classList.add("hidden");
    }

    function updateActiveHighlight() {
      const opts = cityDropdown.querySelectorAll(".pc-city-opt");
      opts.forEach((opt, idx) => {
        opt.classList.toggle("is-active", idx === activeSuggestionIdx);
      });
      if (activeSuggestionIdx >= 0 && opts[activeSuggestionIdx]) {
        opts[activeSuggestionIdx].scrollIntoView({ block: "nearest" });
      }
    }

    function renderCitySuggestions(query) {
      const rawQ = String(query || "").trim().toLowerCase();
      const normQ = normSearch(rawQ);
      cityDropdown.textContent = "";
      activeSuggestionIdx = -1;

      if (!rawQ) {
        currentMatches = [];
        closeCityDropdown();
        return;
      }

      const rawTokens = rawQ.split(/\s+/).filter(Boolean);
      const normTokens = normQ.split(/\s+/).filter(Boolean);

      const scored = [];
      for (const item of indexedCities) {
        const normHay = item.normAll.join(" ");
        const rawHay = item.rawAll.join(" ");
        const matchesRaw = rawTokens.every((tok) => rawHay.includes(tok));
        const matchesNorm = normTokens.every((tok) => normHay.includes(tok));
        if (!matchesRaw && !matchesNorm) continue;

        let score = 2;
        if (item.rawAll.some((lbl) => lbl === rawQ) || item.normAll.some((lbl) => lbl === normQ)) {
          score = 0;
        } else if (
          item.rawAll.some((lbl) => lbl.startsWith(rawQ)) ||
          item.normAll.some((lbl) => lbl.startsWith(normQ))
        ) {
          score = 1;
        }
        scored.push({ item, score });
      }

      scored.sort((a, b) => a.score - b.score || a.item.display.localeCompare(b.item.display));
      currentMatches = scored.slice(0, 12).map((s) => s.item);

      if (currentMatches.length === 0) {
        closeCityDropdown();
        return;
      }

      currentMatches.forEach((item, idx) => {
        const optBtn = el("button", {
          type: "button",
          class: "pc-city-opt",
          role: "option",
        });
        optBtn.appendChild(el("span", { class: "pc-city-opt-main", text: item.display }));
        if (item.altText) {
          optBtn.appendChild(el("span", { class: "pc-city-opt-alt", text: item.altText }));
        }
        optBtn.addEventListener("mousedown", (ev) => {
          ev.preventDefault();
          selectCity(item);
        });
        optBtn.addEventListener("mouseenter", () => {
          activeSuggestionIdx = idx;
          updateActiveHighlight();
        });
        cityDropdown.appendChild(optBtn);
      });

      cityDropdown.classList.remove("hidden");
      cityInput.setAttribute("aria-expanded", "true");
    }

    cityInput.addEventListener("input", () => {
      if (selectedCityMk) clearSelectedCity();
      renderCitySuggestions(cityInput.value);
    });
    cityInput.addEventListener("focus", () => {
      if (cityInput.value.trim() && !selectedCityMk) {
        renderCitySuggestions(cityInput.value);
      }
    });
    cityInput.addEventListener("blur", () => {
      window.setTimeout(closeCityDropdown, 120);
    });
    cityInput.addEventListener("keydown", (ev) => {
      if (cityDropdown.classList.contains("hidden") || currentMatches.length === 0) return;
      if (ev.key === "ArrowDown") {
        ev.preventDefault();
        activeSuggestionIdx = (activeSuggestionIdx + 1) % currentMatches.length;
        updateActiveHighlight();
      } else if (ev.key === "ArrowUp") {
        ev.preventDefault();
        activeSuggestionIdx = (activeSuggestionIdx - 1 + currentMatches.length) % currentMatches.length;
        updateActiveHighlight();
      } else if (ev.key === "Enter" && activeSuggestionIdx >= 0) {
        ev.preventDefault();
        selectCity(currentMatches[activeSuggestionIdx]);
      } else if (ev.key === "Escape") {
        ev.stopPropagation();
        closeCityDropdown();
      }
    });

    cityChipClear.addEventListener("click", () => {
      clearSelectedCity();
      cityInput.value = "";
      cityInput.focus();
    });

    otherBtn.addEventListener("click", () => {
      useOtherCity = !useOtherCity;
      otherBtn.classList.toggle("active", useOtherCity);
      otherInput.classList.toggle("hidden", !useOtherCity);
      cityComboWrap.classList.toggle("hidden", useOtherCity);
      if (useOtherCity) {
        clearSelectedCity();
        cityInput.value = "";
        closeCityDropdown();
        otherInput.focus();
      } else {
        otherInput.value = "";
      }
    });

    form.appendChild(
      el("div", { class: "pc-field" }, [
        el("div", { class: "pc-label-row" }, [
          el("label", { class: "pc-label", text: tr.placeLabel }),
          otherBtn,
        ]),
        cityComboWrap,
        citySelectedChip,
        otherInput,
      ])
    );

    // 3. Tactical mini-pitch (14 positions)
    const pitchWidget = buildPitchWidget(lang, posState, () => {
      statusMsg.classList.add("hidden");
    });
    form.appendChild(
      el("div", { class: "pc-field" }, [
        el("label", { class: "pc-label", text: tr.posLabel }),
        pitchWidget,
      ])
    );

    // 4. Optional short note / source
    const noteInput = el("input", {
      type: "text",
      class: "pc-input",
      maxlength: "300",
      placeholder: tr.notePlaceholder,
    });
    form.appendChild(
      el("div", { class: "pc-field" }, [
        el("label", { class: "pc-label", text: tr.noteLabel }),
        noteInput,
      ])
    );

    // Privacy notice
    form.appendChild(el("p", { class: "pc-privacy", text: tr.privacy }));

    // Footer buttons
    const cancelBtn = el("button", { type: "button", class: "pc-btn", text: tr.cancel });
    cancelBtn.addEventListener("click", closeModal);
    const submitBtn = el("button", { type: "submit", class: "pc-btn pc-btn-primary", text: tr.submit });
    form.appendChild(el("div", { class: "pc-actions" }, [cancelBtn, submitBtn]));

    function showStatus(msg, kind) {
      statusMsg.textContent = msg;
      statusMsg.className = `pc-status pc-status-${kind}`;
    }

    form.addEventListener("submit", async (e) => {
      e.preventDefault();
      statusMsg.classList.add("hidden");

      // Bot honeypot + instant-submit trap
      const nowMs = Date.now();
      if ((hpInput.value && hpInput.value.trim() !== "") || nowMs - modalOpenedAt < MIN_HUMAN_FILL_MS) {
        showStatus(tr.okSent, "ok");
        form.classList.add("hidden");
        return;
      }

      // Client-side rate limit / cooldown against accidental double-submits or simple spam
      if (isOnSubmitCooldown(playerId, nowMs)) {
        showStatus(tr.errCooldown, "err");
        return;
      }

      // Validate optional date
      const dStr = selDay.value;
      const mStr = selMonth.value;
      const yStr = selYear.value;
      let birthDateIso = "";
      if (dStr || mStr || yStr) {
        if (!dStr || !mStr || !yStr) {
          showStatus(tr.errPartialDate, "err");
          return;
        }
        const y = Number(yStr);
        const m = Number(mStr);
        const d = Number(dStr);
        if (!isValidCalendarDate(y, m, d)) {
          showStatus(tr.errInvalidDate, "err");
          return;
        }
        birthDateIso = `${String(y).padStart(4, "0")}-${String(m).padStart(2, "0")}-${String(d).padStart(2, "0")}`;
      }

      let cityMk = "";
      if (!useOtherCity) {
        if (selectedCityMk) {
          cityMk = selectedCityMk;
        } else if (cityInput.value.trim()) {
          // If the user typed an exact match in any of the 4 languages without clicking, accept it
          const rawTyped = cityInput.value.trim().toLowerCase();
          const normTyped = normSearch(rawTyped);
          const exact = indexedCities.find(
            (item) =>
              item.rawAll.some((lbl) => lbl === rawTyped) ||
              item.normAll.some((lbl) => lbl === normTyped)
          );
          if (exact) cityMk = exact.c.mk || "";
        }
      }
      const cityCustom = useOtherCity
        ? (otherInput.value || "").trim().slice(0, 120)
        : !cityMk && cityInput.value.trim()
        ? cityInput.value.trim().slice(0, 120)
        : "";
      const primaryPos = posState.primary || "";
      const secondaryPos = POSITIONS.map((p) => p.code).filter(
        (c) => posState.secondaries.has(c) && c !== primaryPos
      );
      const note = (noteInput.value || "").trim().slice(0, 300);

      if (!birthDateIso && !cityMk && !cityCustom && !primaryPos && secondaryPos.length === 0) {
        showStatus(tr.errEmpty, "err");
        return;
      }

      submitBtn.disabled = true;
      submitBtn.textContent = tr.sending;

      try {
        const docName =
          `projects/${FIREBASE_PROJECT_ID}/databases/(default)/documents/player_submissions/${randomDocId()}`;
        const body = {
          writes: [
            {
              update: {
                name: docName,
                fields: {
                  player_id: { stringValue: playerId },
                  player_name_mk: { stringValue: playerNameMk.slice(0, 120) },
                  birth_date: { stringValue: birthDateIso },
                  birth_place_city_mk: { stringValue: cityMk },
                  birth_place_custom: { stringValue: cityCustom },
                  primary_position: { stringValue: primaryPos },
                  secondary_positions: {
                    arrayValue: {
                      values: secondaryPos.map((c) => ({ stringValue: c })),
                    },
                  },
                  note: { stringValue: note },
                  lang: { stringValue: lang },
                  status: { stringValue: "pending" },
                },
              },
              currentDocument: { exists: false },
              updateTransforms: [
                {
                  fieldPath: "created_at",
                  setToServerValue: "REQUEST_TIME",
                },
              ],
            },
          ],
        };

        const res = await fetch(FIRESTORE_COMMIT_URL, {
          method: "POST",
          headers: { "Content-Type": "application/json" },
          body: JSON.stringify(body),
        });
        if (!res.ok) {
          throw new Error(`HTTP ${res.status}`);
        }
        const sentAt = Date.now();
        writeCooldownTs(COOLDOWN_KEY_GLOBAL, sentAt);
        writeCooldownTs(COOLDOWN_KEY_PREFIX + playerId, sentAt);
        showStatus(tr.okSent, "ok");
        form.classList.add("hidden");
      } catch (_err) {
        showStatus(tr.errNetwork, "err");
        submitBtn.disabled = false;
        submitBtn.textContent = tr.submit;
      }
    });

    modal.appendChild(header);
    modal.appendChild(statusMsg);
    modal.appendChild(form);
    overlay.appendChild(modal);
    overlay.addEventListener("click", (ev) => {
      if (ev.target === overlay) closeModal();
    });

    document.body.appendChild(overlay);
    activeOverlay = overlay;
    document.addEventListener("keydown", onEscKey);
  }

  window.zfOpenPlayerContribute = openContributeModal;
})();
