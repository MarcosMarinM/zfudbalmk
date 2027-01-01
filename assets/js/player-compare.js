/* ==========================================================================
 * Player Comparator widget (lazy-loaded on igracki/<id>.html when expanded)
 * Supports general career stats comparison (by category) + Head-to-Head
 * (as opponents AND as teammates) using sharded static JSON under assets/cmp/.
 * ========================================================================== */
(function () {
  "use strict";

  const BALL_ICO_HTML =
    '<svg class="zf-ico zf-ico-ball" viewBox="0 0 24 24" width="12" height="12" aria-hidden="true">' +
    '<circle cx="12" cy="12" r="10" fill="none" stroke="currentColor" stroke-width="2"></circle>' +
    '<polygon points="12,7.6 15.8,10.4 14.3,14.8 9.7,14.8 8.2,10.4" fill="currentColor"></polygon>' +
    '<path d="M12 7.6V2.2M15.8 10.4l5.2-1.7M14.3 14.8l3.2 4.4M9.7 14.8l-3.2 4.4M8.2 10.4L3 8.7" stroke="currentColor" stroke-width="1.7" stroke-linecap="round"></path></svg>';
  const TEAM_ICO_HTML =
    '<svg class="zf-ico zf-ico-team" viewBox="0 0 24 24" width="12" height="12" fill="none" stroke="currentColor" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">' +
    '<circle cx="9" cy="8" r="3.2"></circle>' +
    '<path d="M3 19c0-3 2.5-5 6-5s6 2 6 5"></path>' +
    '<circle cx="17" cy="9" r="2.5"></circle>' +
    '<path d="M17 14c2.4 0 4.2 1.4 4.5 4"></path></svg>';

  const I18N = {
    mk: {
      pickPlaceholder: "Избери фудбалерка за споредба...",
      loading: "Се вчитуваат податоци...",
      loadErr: "Не можеше да се вчитаат податоците за споредба.",
      emptyHint: "Внеси име на фудбалерка погоре за да ги споредиш бројките и меѓусебните дуели.",
      noMatchesFound: "Нема пронајдени фудбалерки.",
      scopeAll: "Сите",
      scopePrva: "Прва лига",
      scopeSenior: "Сениори",
      scopeYouth: "Младинци",
      scopeCadet: "Кадети",
      secGeneral: "Општа споредба",
      secH2H: "Меѓусебни натпревари",
      tabRivals: "Како ривалки",
      tabTeammates: "Како соиграчки",
      apps: "Натпревари",
      starts: "Стартер",
      mins: "Минути",
      goals: "Голови",
      goals90: "Голови / 90 мин",
      minUnit: "мин",
      yellows: "Жолти картони",
      reds: "Црвени картони",
      seasons: "Сезони",
      gkApps: "Натпревари (Г)",
      gkGa: "Примени голови",
      gkCs: "Без примен гол",
      wins: "Победи",
      draws: "Нерешени",
      losses: "Порази",
      duelGoals: "Голови во дуелите",
      duelMins: "Минути во дуелите",
      duelCards: "Картони во дуелите",
      teamRecord: "Биланс заедно",
      combinedGoals: "Голови заедно",
      noRivalDuels: "Не се соочиле како ривалки во оваа категорија.",
      noTeammateMatches: "Не играле заедно во ист тим во оваа категорија.",
      swapTitle: "Отвори ја споредбата од профилот на другата фудбалерка",
      clearBtn: "Исчисти",
      appsShort: "нат.",
      goalsShort: "гол.",
      historyTitle: "Историја на натпревари",
      freqPeersHdr: "Најчести ривалки и соиграчки",
      topPlayersHdr: "Најмногу настапи",
      shareStory: "Слика со преглед",
      copyLink: "Копирај линк",
      linkCopied: "Линкот е копиран",
      storyTitle: "СПОРЕДБА",
      cardsShort: "Картони",
    },
    sq: {
      pickPlaceholder: "Zgjidh një lojtare për krahasim...",
      loading: "Duke ngarkuar të dhënat...",
      loadErr: "Nuk u ngarkuan dot të dhënat e krahasimit.",
      emptyHint: "Shkruaj emrin e një lojtareje më sipër për të krahasuar statistikat dhe duelet direkte.",
      noMatchesFound: "Nuk u gjet asnjë lojtare.",
      scopeAll: "Të gjitha",
      scopePrva: "Liga e Parë",
      scopeSenior: "Seniore",
      scopeYouth: "Të reja",
      scopeCadet: "Kadete",
      secGeneral: "Krahasimi i përgjithshëm",
      secH2H: "Përballjet direkte",
      tabRivals: "Si rivale",
      tabTeammates: "Si bashkëlojtare",
      apps: "Ndeshje",
      starts: "Titullare",
      mins: "Minuta",
      goals: "Gola",
      goals90: "Gola / 90 min",
      minUnit: "min",
      yellows: "Kartonë të verdhë",
      reds: "Kartonë të kuq",
      seasons: "Sezone",
      gkApps: "Ndeshje (P)",
      gkGa: "Gola të pësuar",
      gkCs: "Porta të paprekura",
      wins: "Fitore",
      draws: "Barazime",
      losses: "Humbje",
      duelGoals: "Gola në duele",
      duelMins: "Minuta në duele",
      duelCards: "Kartonë në duele",
      teamRecord: "Bilanci së bashku",
      combinedGoals: "Gola së bashku",
      noRivalDuels: "Nuk janë përballur si rivale në këtë kategori.",
      noTeammateMatches: "Nuk kanë luajtur së bashku në të njëjtin ekip në këtë kategori.",
      swapTitle: "Hap krahasimin nga profili i lojtares tjetër",
      clearBtn: "Pastro",
      appsShort: "nd.",
      goalsShort: "g.",
      historyTitle: "Historiku i ndeshjeve",
      freqPeersHdr: "Rivale dhe bashkëlojtare të shpeshta",
      topPlayersHdr: "Më së shumti ndeshje",
      shareStory: "Imazh përmbledhës",
      copyLink: "Kopjo lidhjen",
      linkCopied: "Lidhja u kopjua",
      storyTitle: "KRAHASIMI",
      cardsShort: "Kartonë",
    },
    es: {
      pickPlaceholder: "Buscar jugadora para comparar...",
      loading: "Cargando datos...",
      loadErr: "No se pudieron cargar los datos del comparador.",
      emptyHint: "Elige una jugadora en el desplegable para comparar sus cifras generales y sus cara a cara.",
      noMatchesFound: "No se encontraron jugadoras.",
      scopeAll: "Todas",
      scopePrva: "Primera",
      scopeSenior: "Sénior",
      scopeYouth: "Juvenil",
      scopeCadet: "Cadete",
      secGeneral: "Comparativa general",
      secH2H: "Cara a cara",
      tabRivals: "Como rivales",
      tabTeammates: "Como compañeras",
      apps: "Partidos",
      starts: "Titularidades",
      mins: "Minutos",
      goals: "Goles",
      goals90: "Goles / 90 min",
      minUnit: "min",
      yellows: "Amarillas",
      reds: "Rojas",
      seasons: "Temporadas",
      gkApps: "Partidos (POR)",
      gkGa: "Goles encajados",
      gkCs: "Porterías a cero",
      wins: "Victorias",
      draws: "Empates",
      losses: "Derrotas",
      duelGoals: "Goles en duelos",
      duelMins: "Minutos en duelos",
      duelCards: "Tarjetas en duelos",
      teamRecord: "Balance juntas",
      combinedGoals: "Goles combinados",
      noRivalDuels: "No se han enfrentado como rivales en esta categoría.",
      noTeammateMatches: "No han coincidido como compañeras en esta categoría.",
      swapTitle: "Abrir comparación desde el perfil de la otra jugadora",
      clearBtn: "Limpiar",
      appsShort: "PJ",
      goalsShort: "G",
      historyTitle: "Historial de partidos",
      freqPeersHdr: "Rivales y compañeras más frecuentes",
      topPlayersHdr: "Más partidos",
      shareStory: "Imagen resumen",
      copyLink: "Copiar enlace",
      linkCopied: "Enlace copiado",
      storyTitle: "COMPARATIVA",
      cardsShort: "Tarjetas",
    },
    en: {
      pickPlaceholder: "Search player to compare...",
      loading: "Loading data...",
      loadErr: "Could not load comparison data.",
      emptyHint: "Pick a player above to compare overall stats and head-to-head meetings.",
      noMatchesFound: "No players found.",
      scopeAll: "All",
      scopePrva: "First League",
      scopeSenior: "Senior",
      scopeYouth: "Youth",
      scopeCadet: "Cadet",
      secGeneral: "Overall comparison",
      secH2H: "Head to head",
      tabRivals: "As opponents",
      tabTeammates: "As teammates",
      apps: "Matches",
      starts: "Starts",
      mins: "Minutes",
      goals: "Goals",
      goals90: "Goals / 90 min",
      minUnit: "min",
      yellows: "Yellow cards",
      reds: "Red cards",
      seasons: "Seasons",
      gkApps: "Matches (GK)",
      gkGa: "Goals conceded",
      gkCs: "Clean sheets",
      wins: "Wins",
      draws: "Draws",
      losses: "Losses",
      duelGoals: "Goals in duels",
      duelMins: "Minutes in duels",
      duelCards: "Cards in duels",
      teamRecord: "Record together",
      combinedGoals: "Combined goals",
      noRivalDuels: "They have not faced each other in this category.",
      noTeammateMatches: "They have not played together in this category.",
      swapTitle: "Open comparison on the other player's profile",
      clearBtn: "Clear",
      appsShort: "apps",
      goalsShort: "G",
      historyTitle: "Match history",
      freqPeersHdr: "Most frequent opponents & teammates",
      topPlayersHdr: "Most appearances",
      shareStory: "Summary image",
      copyLink: "Copy link",
      linkCopied: "Link copied",
      storyTitle: "PLAYER COMPARISON",
      cardsShort: "Cards",
    },
  };

  let indexCache = null;
  let indexPromise = null;
  let matchesCache = null;
  let matchesPromise = null;
  const bucketCache = new Map();
  const bucketPromises = new Map();
  const CDN_CMP_BASE = "__CDN_CMP_BASE_URL__";

  function resolveCmpBase(assetsBase) {
    if (CDN_CMP_BASE.startsWith("http")) {
      return { base: CDN_CMP_BASE.replace(/\/+$/, ""), isCdn: true };
    }
    return { base: `${assetsBase}/cmp`, isCdn: false };
  }

  let activeCtx = null;

  function activeLang() {
    const l = (document.documentElement.lang || "mk").toLowerCase();
    return I18N[l] ? l : "mk";
  }

  function tr() {
    return I18N[activeLang()];
  }

  function esc(str) {
    return String(str == null ? "" : str)
      .replace(/&/g, "&amp;")
      .replace(/</g, "&lt;")
      .replace(/>/g, "&gt;")
      .replace(/"/g, "&quot;");
  }

  function normSearch(text) {
    if (typeof window.normalizeForSearch === "function") {
      return window.normalizeForSearch(text);
    }
    return String(text || "").toLowerCase().trim();
  }

  function playerLabel(row, lang) {
    if (!row) return "";
    if (lang === "mk") return row[2] || "";
    const lat = row[3];
    if (Array.isArray(lat)) {
      const idx = lang === "sq" ? 0 : lang === "es" ? 1 : 2;
      return lat[idx] || row[2] || "";
    }
    return lat || row[2] || "";
  }

  function clubLabel(clubRow, lang) {
    if (!clubRow) return "";
    const idx = lang === "mk" ? 0 : lang === "sq" ? 1 : lang === "es" ? 2 : 3;
    return clubRow[idx] || clubRow[0] || "";
  }

  function compLabel(compRow, lang) {
    if (!compRow) return "";
    const idx = lang === "mk" ? 1 : lang === "sq" ? 2 : lang === "es" ? 3 : 4;
    return compRow[idx] || compRow[1] || "";
  }

  function parseDateKey(dmy) {
    const s = String(dmy || "");
    if (s.length === 10 && s[2] === "." && s[5] === ".") {
      return s.slice(6, 10) + s.slice(3, 5) + s.slice(0, 2);
    }
    return "00000000";
  }

  function fmtNumSpaced(n) {
    const v = Math.round(Number(n) || 0);
    return Math.abs(v) >= 10000 ? String(v).replace(/\B(?=(\d{3})+(?!\d))/g, " ") : String(v);
  }

  function cacheVerQuery() {
    const verEl = document.getElementById("site-last-updated");
    const ver = verEl ? encodeURIComponent(verEl.getAttribute("datetime") || "") : "";
    return ver ? `?v=${ver}` : "";
  }

  async function loadIndex(assetsBase) {
    if (indexCache) return indexCache;
    if (!indexPromise) {
      const { base, isCdn } = resolveCmpBase(assetsBase);
      const url = `${base}/index.json${isCdn ? "" : cacheVerQuery()}`;
      indexPromise = fetch(url)
        .then((r) => {
          if (!r.ok) throw new Error(`HTTP ${r.status}`);
          return r.json();
        })
        .then((data) => {
          const byId = new Map();
          for (const row of data.p || []) {
            byId.set(row[0], row);
          }
          indexCache = {
            clubs: data.clubs || [],
            comps: data.comps || [],
            players: data.p || [],
            byId,
          };
          return indexCache;
        })
        .catch((err) => {
          indexPromise = null;
          throw err;
        });
    }
    return indexPromise;
  }

  async function loadMatches(assetsBase) {
    if (matchesCache) return matchesCache;
    if (!matchesPromise) {
      const { base, isCdn } = resolveCmpBase(assetsBase);
      const url = `${base}/matches.json${isCdn ? "" : cacheVerQuery()}`;
      matchesPromise = fetch(url)
        .then((r) => {
          if (!r.ok) throw new Error(`HTTP ${r.status}`);
          return r.json();
        })
        .then((data) => {
          matchesCache = data.m || [];
          return matchesCache;
        })
        .catch((err) => {
          matchesPromise = null;
          throw err;
        });
    }
    return matchesPromise;
  }

  async function loadBucket(assetsBase, bucketId) {
    if (bucketCache.has(bucketId)) return bucketCache.get(bucketId);
    if (!bucketPromises.has(bucketId)) {
      const pad = String(bucketId).padStart(2, "0");
      const { base, isCdn } = resolveCmpBase(assetsBase);
      const url = `${base}/b${pad}.json${isCdn ? "" : cacheVerQuery()}`;
      const p = fetch(url)
        .then((r) => {
          if (!r.ok) throw new Error(`HTTP ${r.status}`);
          return r.json();
        })
        .then((data) => {
          bucketCache.set(bucketId, data || {});
          return bucketCache.get(bucketId);
        })
        .catch((err) => {
          bucketPromises.delete(bucketId);
          throw err;
        });
      bucketPromises.set(bucketId, p);
    }
    return bucketPromises.get(bucketId);
  }

  function rowMatchesScope(appRow, matches, comps, scope) {
    if (scope === "all") return true;
    const m = matches[appRow[0]];
    if (!m) return false;
    const c = comps[m[2]];
    if (!c) return false;
    if (scope === "prva") return c[7] === 1;
    if (scope === "senior") return c[6] === 0;
    if (scope === "youth") return c[6] === 1;
    if (scope === "cadet") return c[6] === 2;
    return true;
  }

  function aggregatePlayerStats(rows, matches, comps, scope) {
    let apps = 0;
    let starts = 0;
    let mins = 0;
    let goals = 0;
    let yellows = 0;
    let reds = 0;
    let gkApps = 0;
    let gkGa = 0;
    let gkCs = 0;
    const seasons = new Set();

    for (const r of rows) {
      if (!rowMatchesScope(r, matches, comps, scope)) continue;
      apps += 1;
      starts += r[4] || 0;
      mins += r[3] || 0;
      goals += r[6] || 0;
      yellows += r[7] || 0;
      reds += r[8] || 0;
      if (r[5] === 1) {
        gkApps += 1;
        gkGa += r[9] || 0;
        gkCs += r[10] || 0;
      }
      const m = matches[r[0]];
      const c = m ? comps[m[2]] : null;
      if (c && c[5]) seasons.add(c[5]);
    }
    const seasonsList = Array.from(seasons).sort();
    const g90 = mins > 0 ? (goals * 90) / mins : 0;
    return {
      apps,
      starts,
      mins,
      goals,
      g90,
      yellows,
      reds,
      gkApps,
      gkGa,
      gkCs,
      seasonsCount: seasonsList.length,
      seasonsSpan:
        seasonsList.length > 1
          ? `${seasonsList[0]}–${seasonsList[seasonsList.length - 1]}`
          : seasonsList[0] || "",
    };
  }

  function computeSharedMatches(rowsA, rowsB, matches, comps, scope) {
    const mapB = new Map();
    for (const rb of rowsB) {
      if (rowMatchesScope(rb, matches, comps, scope)) {
        mapB.set(rb[0], rb);
      }
    }
    const rivals = [];
    const teammates = [];
    for (const ra of rowsA) {
      if (!rowMatchesScope(ra, matches, comps, scope)) continue;
      const rb = mapB.get(ra[0]);
      if (!rb) continue;
      const m = matches[ra[0]];
      if (!m) continue;
      const entry = { mIdx: ra[0], m, ra, rb, dateKey: parseDateKey(m[1]) };
      if (ra[1] !== rb[1]) {
        rivals.push(entry);
      } else {
        teammates.push(entry);
      }
    }
    const cmpDesc = (x, y) => (y.dateKey > x.dateKey ? 1 : y.dateKey < x.dateKey ? -1 : y.mIdx - x.mIdx);
    rivals.sort(cmpDesc);
    teammates.sort(cmpDesc);
    return { rivals, teammates };
  }

  function clubCrestsHtml(clubIdxs, clubs, lang) {
    if (!clubIdxs || !clubIdxs.length) return "";
    return clubIdxs
      .map((ci) => {
        const cl = clubs[ci];
        if (!cl) return "";
        const lbl = clubLabel(cl, lang);
        return `<a class="pcmp-crest-link" href="../timovi/${encodeURIComponent(cl[4])}.html" title="${esc(lbl)}" aria-label="${esc(lbl)}"><img class="mini-logo" src="${esc(cl[5])}" width="18" height="18" loading="lazy" decoding="async" alt=""></a>`;
      })
      .join("");
  }

  function renderStatBarRow(label, valA, valB, fmtA, fmtB, opts) {
    const higherBetter = opts && opts.lowerBetter ? false : true;
    const neutral = Boolean(opts && opts.neutral);
    const numA = Number(valA) || 0;
    const numB = Number(valB) || 0;
    const tot = numA + numB;
    const pctA = tot > 0 ? (numA / tot) * 100 : 50;
    const pctB = tot > 0 ? (numB / tot) * 100 : 50;
    let clsA = "pcmp-val";
    let clsB = "pcmp-val";
    if (!neutral && numA !== numB) {
      const aWins = higherBetter ? numA > numB : numA < numB;
      if (aWins) clsA += " is-lead";
      else clsB += " is-lead";
    }
    return `<div class="pcmp-stat-row">
      <div class="${clsA}">${esc(fmtA)}</div>
      <div class="pcmp-stat-mid">
        <div class="pcmp-stat-label">${esc(label)}</div>
        <div class="pcmp-bar-track">
          <div class="pcmp-bar-a" style="width:${pctA.toFixed(1)}%"></div>
          <div class="pcmp-bar-b" style="width:${pctB.toFixed(1)}%"></div>
        </div>
      </div>
      <div class="${clsB} pcmp-val--right">${esc(fmtB)}</div>
    </div>`;
  }

  function renderMatchBadges(appRow, nameShort) {
    const t = tr();
    const parts = [esc(appRow[3] + " " + t.minUnit)];
    if (appRow[6] > 0) parts.push('<span class="pcmp-ico-val">' + BALL_ICO_HTML + esc(String(appRow[6])) + "</span>");
    if (appRow[7] > 0) {
      const yCnt = appRow[7] > 1 ? esc(String(appRow[7])) : "";
      parts.push('<span class="pcmp-ico-val"><span class="card-yellow pcmp-card-ico" aria-hidden="true"></span>' + yCnt + "</span>");
    }
    if (appRow[8] > 0) parts.push('<span class="card-red pcmp-card-ico" aria-hidden="true"></span>');
    return '<span class="pcmp-m-badge" title="' + esc(nameShort) + '">' + parts.join(" · ") + "</span>";
  }

  function renderH2HMatchRow(item, clubs, comps, lang, nameA, nameB, isRival) {
    const m = item.m;
    const loc = clubs[m[3]];
    const vis = clubs[m[4]];
    const comp = comps[m[2]];
    const suf = m[7] === 1 ? "*" : "";
    const scoreTxt = `${m[5]}-${m[6]}${suf}`;
    const gl = m[5];
    const gv = m[6];
    const sideA = item.ra[1];
    const resA = sideA === 0 ? (gl > gv ? "w" : gl < gv ? "l" : "d") : (gv > gl ? "w" : gv < gl ? "l" : "d");
    const dotCls = `pcmp-res-dot pcmp-res-dot--${resA}`;
    const href = `../natprevari/${encodeURIComponent(m[0])}.html`;

    const badgeLeft = renderMatchBadges(item.ra, nameA);
    const badgeRight = renderMatchBadges(item.rb, nameB);
    const badgesHtml = isRival
      ? `<div class="pcmp-m-contribs"><span class="pcmp-m-side-a">${badgeLeft}</span><span class="pcmp-m-vs">vs</span><span class="pcmp-m-side-b">${badgeRight}</span></div>`
      : `<div class="pcmp-m-contribs"><span class="pcmp-m-side-a">${esc(nameA)}: ${badgeLeft}</span><span class="pcmp-m-side-b">${esc(nameB)}: ${badgeRight}</span></div>`;

    return `<a class="pcmp-match-row" href="${href}">
      <div class="pcmp-m-top">
        <span class="${dotCls}" aria-hidden="true"></span>
        <span class="pcmp-m-date">${esc(m[1] || "-")}</span>
        <span class="pcmp-m-comp">${esc(compLabel(comp, lang))}</span>
      </div>
      <div class="pcmp-m-scoreline">
        <span class="pcmp-m-team pcmp-m-team--home">${esc(clubLabel(loc, lang))}<img class="mini-logo" src="${esc(loc ? loc[5] : "")}" width="16" height="16" loading="lazy" alt=""></span>
        <span class="pcmp-m-score">${esc(scoreTxt)}</span>
        <span class="pcmp-m-team pcmp-m-team--away"><img class="mini-logo" src="${esc(vis ? vis[5] : "")}" width="16" height="16" loading="lazy" alt="">${esc(clubLabel(vis, lang))}</span>
      </div>
      ${badgesHtml}
    </a>`;
  }

  function renderComparison(state) {
    const out = state.resultEl;
    if (!out) return;
    const t = tr();
    const lang = activeLang();
    const { idx, matches, playerA, playerB, rowsA, rowsB, scope, h2hMode } = state;

    if (!playerB) {
      out.innerHTML = `<p class="pcmp-empty">${esc(t.emptyHint)}</p>`;
      return;
    }

    const availScopes = ["all"];
    for (const sc of ["prva", "senior", "youth", "cadet"]) {
      const hasAny =
        rowsA.some((r) => rowMatchesScope(r, matches, idx.comps, sc)) ||
        rowsB.some((r) => rowMatchesScope(r, matches, idx.comps, sc));
      if (hasAny) availScopes.push(sc);
    }
    const effScope = availScopes.includes(scope) ? scope : "all";
    state.scope = effScope;

    const scopeLabels = {
      all: t.scopeAll,
      prva: t.scopePrva,
      senior: t.scopeSenior,
      youth: t.scopeYouth,
      cadet: t.scopeCadet,
    };

    const nameA = playerLabel(playerA, lang);
    const nameB = playerLabel(playerB, lang);
    const stA = aggregatePlayerStats(rowsA, matches, idx.comps, effScope);
    const stB = aggregatePlayerStats(rowsB, matches, idx.comps, effScope);
    const shared = computeSharedMatches(rowsA, rowsB, matches, idx.comps, effScope);

    const swapHref = `${encodeURIComponent(playerB[0])}.html?compare=${encodeURIComponent(playerA[0])}`;
    const profileBHref = `${encodeURIComponent(playerB[0])}.html`;

    let html = "";

    // Scope selector bar + share/story actions
    html += '<div class="pcmp-top-bar">';
    if (availScopes.length > 2) {
      html += '<div class="pcmp-scopes" role="group">';
      for (const sc of availScopes) {
        html += `<button type="button" class="pcmp-scope-btn${sc === effScope ? " active" : ""}" data-pcmp-scope="${sc}">${esc(scopeLabels[sc])}</button>`;
      }
      html += "</div>";
    } else {
      html += "<div></div>";
    }
    html += `<div class="pcmp-actions">
      <button type="button" class="player-contribute-btn zf-action-btn" id="pcmp-story-btn">${esc(t.shareStory)}</button>
      <button type="button" class="player-contribute-btn zf-action-btn" id="pcmp-copy-link-btn">${esc(t.copyLink)}</button>
    </div></div>`;

    // Side-by-side header
    html += `<div class="pcmp-header">
      <div class="pcmp-player-col pcmp-player-col--a">
        <div class="pcmp-player-name">${esc(nameA)}${playerA[5] ? `<span class="pcmp-pos-tag">${esc(playerA[5])}</span>` : ""}</div>
        <div class="pcmp-crests">${clubCrestsHtml(playerA[8], idx.clubs, lang)}</div>
      </div>
      <div class="pcmp-header-mid">
        <a class="pcmp-swap-link" href="${swapHref}" title="${esc(t.swapTitle)}" aria-label="${esc(t.swapTitle)}">⇄</a>
      </div>
      <div class="pcmp-player-col pcmp-player-col--b">
        <div class="pcmp-player-name"><a href="${profileBHref}">${esc(nameB)}</a>${playerB[5] ? `<span class="pcmp-pos-tag">${esc(playerB[5])}</span>` : ""}</div>
        <div class="pcmp-crests">${clubCrestsHtml(playerB[8], idx.clubs, lang)}</div>
      </div>
    </div>`;

    // Section 1: General comparison
    const pctStartA = stA.apps > 0 ? Math.round((stA.starts / stA.apps) * 100) : 0;
    const pctStartB = stB.apps > 0 ? Math.round((stB.starts / stB.apps) * 100) : 0;
    const seasFmtA = stA.seasonsSpan ? `${stA.seasonsCount} (${stA.seasonsSpan})` : "0";
    const seasFmtB = stB.seasonsSpan ? `${stB.seasonsCount} (${stB.seasonsSpan})` : "0";

    html += `<div class="pcmp-section">
      <h4 class="pcmp-section-title">${esc(t.secGeneral)}</h4>
      <div class="pcmp-bars">
        ${renderStatBarRow(t.apps, stA.apps, stB.apps, String(stA.apps), String(stB.apps))}
        ${renderStatBarRow(t.starts, stA.starts, stB.starts, `${stA.starts} (${pctStartA}%)`, `${stB.starts} (${pctStartB}%)`)}
        ${renderStatBarRow(t.mins, stA.mins, stB.mins, fmtNumSpaced(stA.mins), fmtNumSpaced(stB.mins))}
        ${renderStatBarRow(t.goals, stA.goals, stB.goals, String(stA.goals), String(stB.goals))}
        ${renderStatBarRow(t.goals90, stA.g90, stB.g90, stA.g90.toFixed(2), stB.g90.toFixed(2))}
        ${renderStatBarRow(t.yellows, stA.yellows, stB.yellows, String(stA.yellows), String(stB.yellows), { neutral: true })}
        ${renderStatBarRow(t.reds, stA.reds, stB.reds, String(stA.reds), String(stB.reds), { neutral: true })}
        ${renderStatBarRow(t.seasons, stA.seasonsCount, stB.seasonsCount, seasFmtA, seasFmtB, { neutral: true })}`;

    if (stA.gkApps > 0 || stB.gkApps > 0) {
      html += renderStatBarRow(t.gkApps, stA.gkApps, stB.gkApps, String(stA.gkApps), String(stB.gkApps));
      html += renderStatBarRow(t.gkGa, stA.gkGa, stB.gkGa, String(stA.gkGa), String(stB.gkGa), { lowerBetter: true });
      html += renderStatBarRow(t.gkCs, stA.gkCs, stB.gkCs, String(stA.gkCs), String(stB.gkCs));
    }
    html += "</div></div>";

    // Section 2: Head-to-Head (as opponents + optional teammates tab)
    const effH2HMode = h2hMode === "teammates" && shared.teammates.length > 0 ? "teammates" : "rivals";
    state.h2hMode = effH2HMode;

    const teammatesTabHtml = shared.teammates.length > 0
      ? `<button type="button" class="pcmp-h2h-tab${effH2HMode === "teammates" ? " active" : ""}" data-pcmp-h2h="teammates">${esc(t.tabTeammates)} (${shared.teammates.length})</button>`
      : "";

    html += `<div class="pcmp-section">
      <div class="pcmp-h2h-head">
        <h4 class="pcmp-section-title">${esc(t.secH2H)}</h4>
        <div class="pcmp-h2h-tabs" role="tablist">
          <button type="button" class="pcmp-h2h-tab${effH2HMode === "rivals" ? " active" : ""}" data-pcmp-h2h="rivals">${esc(t.tabRivals)} (${shared.rivals.length})</button>
          ${teammatesTabHtml}
        </div>
      </div>`;

    if (effH2HMode === "rivals") {
      if (shared.rivals.length === 0) {
        html += `<p class="pcmp-empty">${esc(t.noRivalDuels)}</p>`;
      } else {
        let wA = 0, dr = 0, wB = 0;
        let gA = 0, gB = 0, mA = 0, mB = 0, cA = 0, cB = 0;
        for (const it of shared.rivals) {
          const gl = it.m[5], gv = it.m[6];
          const sideA = it.ra[1];
          const aScore = sideA === 0 ? gl : gv;
          const bScore = sideA === 0 ? gv : gl;
          if (aScore > bScore) wA += 1;
          else if (aScore < bScore) wB += 1;
          else dr += 1;
          gA += it.ra[6] || 0;
          gB += it.rb[6] || 0;
          mA += it.ra[3] || 0;
          mB += it.rb[3] || 0;
          cA += (it.ra[7] || 0) + (it.ra[8] || 0);
          cB += (it.rb[7] || 0) + (it.rb[8] || 0);
        }
        const totD = shared.rivals.length;
        const pctW = (wA / totD) * 100;
        const pctD = (dr / totD) * 100;
        const pctL = (wB / totD) * 100;

        const tugSegW = pctW > 0 ? `<div class="h2h-tug-seg--w" style="width:${pctW.toFixed(1)}%"></div>` : "";
        const tugSegD = pctD > 0 ? `<div class="h2h-tug-seg--d" style="width:${pctD.toFixed(1)}%"></div>` : "";
        const tugSegL = pctL > 0 ? `<div class="h2h-tug-seg--l" style="width:${pctL.toFixed(1)}%"></div>` : "";

        html += `<div class="pcmp-duel-summary">
          <div class="pcmp-duel-trio">
            <div class="pcmp-trio-item"><span class="pcmp-trio-num pcmp-trio-num--w">${wA}</span><span class="pcmp-trio-lbl">${esc(nameA)}</span></div>
            <div class="pcmp-trio-item"><span class="pcmp-trio-num pcmp-trio-num--d">${dr}</span><span class="pcmp-trio-lbl">${esc(t.draws)}</span></div>
            <div class="pcmp-trio-item"><span class="pcmp-trio-num pcmp-trio-num--l">${wB}</span><span class="pcmp-trio-lbl">${esc(nameB)}</span></div>
          </div>
          <div class="h2h-tug-bar">
            ${tugSegW}
            ${tugSegD}
            ${tugSegL}
          </div>
          <div class="pcmp-duel-kpis">
            <div class="pcmp-duel-kpi"><span class="pcmp-kpi-lbl">${esc(t.duelGoals)}</span><span class="pcmp-kpi-val">${gA} : ${gB}</span></div>
            <div class="pcmp-duel-kpi"><span class="pcmp-kpi-lbl">${esc(t.duelMins)}</span><span class="pcmp-kpi-val">${fmtNumSpaced(mA)} ${esc(t.minUnit)} : ${fmtNumSpaced(mB)} ${esc(t.minUnit)}</span></div>
            <div class="pcmp-duel-kpi"><span class="pcmp-kpi-lbl">${esc(t.duelCards)}</span><span class="pcmp-kpi-val">${cA} : ${cB}</span></div>
          </div>
        </div>
        <div class="pcmp-match-list">${shared.rivals.map((it) => renderH2HMatchRow(it, idx.clubs, idx.comps, lang, nameA, nameB, true)).join("")}</div>`;
      }
    } else {
      if (shared.teammates.length === 0) {
        html += `<p class="pcmp-empty">${esc(t.noTeammateMatches)}</p>`;
      } else {
        let tw = 0, td = 0, tl = 0, gA = 0, gB = 0;
        for (const it of shared.teammates) {
          const gl = it.m[5], gv = it.m[6];
          const sideA = it.ra[1];
          const myS = sideA === 0 ? gl : gv;
          const oppS = sideA === 0 ? gv : gl;
          if (myS > oppS) tw += 1;
          else if (myS < oppS) tl += 1;
          else td += 1;
          gA += it.ra[6] || 0;
          gB += it.rb[6] || 0;
        }
        html += `<div class="pcmp-duel-summary">
          <div class="pcmp-duel-kpis">
            <div class="pcmp-duel-kpi"><span class="pcmp-kpi-lbl">${esc(t.teamRecord)}</span><span class="pcmp-kpi-val">${tw}-${td}-${tl}</span></div>
            <div class="pcmp-duel-kpi"><span class="pcmp-kpi-lbl">${esc(t.combinedGoals)}</span><span class="pcmp-kpi-val">${gA + gB} (${gA} + ${gB})</span></div>
          </div>
        </div>
        <div class="pcmp-match-list">${shared.teammates.map((it) => renderH2HMatchRow(it, idx.clubs, idx.comps, lang, nameA, nameB, false)).join("")}</div>`;
      }
    }
    html += "</div>";

    out.innerHTML = html;

    out.querySelectorAll("[data-pcmp-scope]").forEach((btn) => {
      btn.addEventListener("click", () => {
        state.scope = btn.getAttribute("data-pcmp-scope") || "all";
        renderComparison(state);
      });
    });
    out.querySelectorAll("[data-pcmp-h2h]").forEach((btn) => {
      btn.addEventListener("click", () => {
        state.h2hMode = btn.getAttribute("data-pcmp-h2h") || "rivals";
        renderComparison(state);
      });
    });

    const copyBtn = out.querySelector("#pcmp-copy-link-btn");
    if (copyBtn) {
      copyBtn.addEventListener("click", async () => {
        const u = new URL(window.location.href);
        u.searchParams.set("lang", lang);
        u.searchParams.set("compare", playerB[0]);
        const shareUrl = u.toString();
        try {
          if (navigator.clipboard && navigator.clipboard.writeText) {
            await navigator.clipboard.writeText(shareUrl);
          }
          const orig = copyBtn.textContent;
          copyBtn.textContent = "✓ " + t.linkCopied;
          copyBtn.classList.add("is-copied");
          setTimeout(() => {
            copyBtn.textContent = orig;
            copyBtn.classList.remove("is-copied");
          }, 1800);
        } catch (_e) {}
      });
    }

    const storyBtn = out.querySelector("#pcmp-story-btn");
    if (storyBtn && typeof window.runSnapshotAction === "function") {
      storyBtn.addEventListener("click", () => {
        const pickClubLogo = (pRow) => {
          const curIdx = pRow.length > 10 ? pRow[10] : null;
          const idxUse = curIdx !== null && curIdx !== undefined ? curIdx : (Array.isArray(pRow[8]) && pRow[8].length ? pRow[8][0] : null);
          const club = idxUse !== null && idxUse !== undefined ? idx.clubs[idxUse] : null;
          return club && club[5] ? String(club[5]).replace("/Logos/64/", "/Logos/") : "";
        };
        const isGkCmp = stA.gkApps > 0 && stB.gkApps > 0;
        const storyRows = isGkCmp
          ? [
              { label: t.apps, numA: stA.apps, numB: stB.apps, valA: String(stA.apps), valB: String(stB.apps) },
              { label: t.starts, numA: stA.starts, numB: stB.starts, valA: String(stA.starts), valB: String(stB.starts) },
              { label: t.mins, numA: stA.mins, numB: stB.mins, valA: fmtNumSpaced(stA.mins), valB: fmtNumSpaced(stB.mins) },
              { label: t.gkCs, numA: stA.gkCs, numB: stB.gkCs, valA: String(stA.gkCs), valB: String(stB.gkCs) },
              { label: t.gkGa, numA: stA.gkGa, numB: stB.gkGa, valA: String(stA.gkGa), valB: String(stB.gkGa), lowerBetter: true },
              { label: t.cardsShort, numA: stA.yellows + stA.reds, numB: stB.yellows + stB.reds, valA: `${stA.yellows}/${stA.reds}`, valB: `${stB.yellows}/${stB.reds}`, neutral: true },
            ]
          : [
              { label: t.apps, numA: stA.apps, numB: stB.apps, valA: String(stA.apps), valB: String(stB.apps) },
              { label: t.starts, numA: stA.starts, numB: stB.starts, valA: String(stA.starts), valB: String(stB.starts) },
              { label: t.mins, numA: stA.mins, numB: stB.mins, valA: fmtNumSpaced(stA.mins), valB: fmtNumSpaced(stB.mins) },
              { label: t.goals, numA: stA.goals, numB: stB.goals, valA: String(stA.goals), valB: String(stB.goals) },
              { label: t.goals90, numA: stA.g90, numB: stB.g90, valA: stA.g90.toFixed(2), valB: stB.g90.toFixed(2) },
              { label: t.cardsShort, numA: stA.yellows + stA.reds, numB: stB.yellows + stB.reds, valA: `${stA.yellows}/${stA.reds}`, valB: `${stB.yellows}/${stB.reds}`, neutral: true },
            ];

        let h2hPrimary = "";
        let h2hSecondary = "";
        if (shared.rivals.length > 0) {
          let wA = 0, dr = 0, wB = 0;
          for (const it of shared.rivals) {
            const gl = it.m[5], gv = it.m[6];
            const resA = it.ra[1] === 0 ? (gl > gv ? "w" : gl < gv ? "l" : "d") : (gv > gl ? "w" : gv < gl ? "l" : "d");
            if (resA === "w") wA++; else if (resA === "d") dr++; else wB++;
          }
          h2hPrimary = `${t.tabRivals}:  ${wA} - ${dr} - ${wB}  (${shared.rivals.length})`;
        }
        if (shared.teammates.length > 0) {
          h2hSecondary = `${t.tabTeammates}:  ${shared.teammates.length} ${t.appsShort}`;
          if (!h2hPrimary) {
            h2hPrimary = h2hSecondary;
            h2hSecondary = "";
          }
        }

        window.runSnapshotAction("sharePlayerCompareStorySnapshot", storyBtn, {
          idA: playerA[0],
          idB: playerB[0],
          title: t.storyTitle,
          subtitle: scopeLabels[effScope] || "",
          nameA,
          nameB,
          posA: playerA[5] || "",
          posB: playerB[5] || "",
          logoUrlA: pickClubLogo(playerA),
          logoUrlB: pickClubLogo(playerB),
          rows: storyRows,
          h2hTitle: h2hPrimary ? t.secH2H : "",
          h2hPrimary,
          h2hSecondary,
        });
      });
    }
  }

  async function initPlayerCompare(boxEl) {
    if (!boxEl) return;
    if (boxEl.dataset.initialized === "1") return;
    boxEl.dataset.initialized = "1";

    const bodyEl = boxEl.querySelector("#player-compare-body");
    if (!bodyEl) return;
    const playerAId = (boxEl.dataset.playerId || "").trim();
    const assetsBase = (boxEl.dataset.assetsBase || "../assets").replace(/\/+$/, "");
    if (!playerAId) return;

    bodyEl.innerHTML = `<p class="pcmp-loading">${esc(tr().loading)}</p>`;

    let idx;
    let matches;
    let bucketA;
    try {
      idx = await loadIndex(assetsBase);
      const pRowA = idx.byId.get(playerAId);
      if (!pRowA) {
        bodyEl.innerHTML = `<p class="pcmp-empty">${esc(tr().noMatchesFound)}</p>`;
        return;
      }
      [matches, bucketA] = await Promise.all([
        loadMatches(assetsBase),
        loadBucket(assetsBase, pRowA[1]),
      ]);
    } catch (_err) {
      boxEl.dataset.initialized = "0";
      bodyEl.innerHTML = `<p class="pcmp-empty">${esc(tr().loadErr)}</p>`;
      return;
    }

    const playerA = idx.byId.get(playerAId);
    const rowsA = bucketA[playerAId] || [];

    const state = {
      assetsBase,
      idx,
      matches,
      playerA,
      playerB: null,
      rowsA,
      rowsB: [],
      scope: "all",
      h2hMode: "rivals",
      inputEl: null,
      dropdownEl: null,
      clearBtn: null,
      resultEl: null,
      activeIdx: -1,
      currentList: [],
    };
    activeCtx = state;

    bodyEl.innerHTML = `
      <div class="pcmp-picker-bar">
        <div class="pcmp-combo-wrap">
          <input type="search" id="pcmp-search-input" class="pcmp-search-input" autocomplete="off"
                 role="combobox" aria-autocomplete="list" aria-expanded="false"
                 placeholder="${esc(tr().pickPlaceholder)}">
          <button type="button" id="pcmp-clear-btn" class="pcmp-clear-btn hidden" aria-label="${esc(tr().clearBtn)}">×</button>
          <div id="pcmp-dropdown" class="pcmp-dropdown hidden" role="listbox"></div>
        </div>
      </div>
      <div id="pcmp-result" class="pcmp-result"></div>
    `;

    state.inputEl = bodyEl.querySelector("#pcmp-search-input");
    state.dropdownEl = bodyEl.querySelector("#pcmp-dropdown");
    state.clearBtn = bodyEl.querySelector("#pcmp-clear-btn");
    state.resultEl = bodyEl.querySelector("#pcmp-result");

    function closeDropdown() {
      state.dropdownEl.classList.add("hidden");
      state.inputEl.setAttribute("aria-expanded", "false");
      state.activeIdx = -1;
    }

    function updateHighlight() {
      const opts = state.dropdownEl.querySelectorAll(".pcmp-opt");
      opts.forEach((opt, i) => {
        const active = i === state.activeIdx;
        opt.classList.toggle("is-active", active);
        opt.setAttribute("aria-selected", active ? "true" : "false");
        if (active) opt.scrollIntoView({ block: "nearest" });
      });
    }

    async function selectPlayerB(pRowB, syncUrl) {
      if (!pRowB) return;
      closeDropdown();
      state.playerB = pRowB;
      state.inputEl.value = playerLabel(pRowB, activeLang());
      state.clearBtn.classList.remove("hidden");
      state.resultEl.innerHTML = `<p class="pcmp-loading">${esc(tr().loading)}</p>`;

      if (syncUrl && window.history && window.history.replaceState) {
        try {
          const u = new URL(window.location.href);
          u.searchParams.set("compare", pRowB[0]);
          window.history.replaceState({}, "", u.toString());
        } catch (_e) {}
      }

      try {
        const bData = await loadBucket(assetsBase, pRowB[1]);
        state.rowsB = bData[pRowB[0]] || [];
        renderComparison(state);
      } catch (_err) {
        state.resultEl.innerHTML = `<p class="pcmp-empty">${esc(tr().loadErr)}</p>`;
      }
    }

    function renderDropdown(query) {
      const lang = activeLang();
      const t = tr();
      const normQ = normSearch(query);
      const tokens = normQ.split(/\s+/).filter(Boolean);

      let matchesList;
      const peerMetaById = new Map();
      let freqCount = 0;
      if (tokens.length === 0) {
        // Prioritize frequent opponents & teammates of playerA, then fill with top-apps players
        const picked = [];
        const pickedIds = new Set([playerAId]);
        const rawPeers = Array.isArray(playerA[9]) ? playerA[9] : [];
        for (const pInfo of rawPeers) {
          const otherRow = idx.byId.get(pInfo[0]);
          if (otherRow && !pickedIds.has(otherRow[0])) {
            picked.push(otherRow);
            pickedIds.add(otherRow[0]);
            peerMetaById.set(otherRow[0], { rivals: pInfo[1] || 0, team: pInfo[2] || 0 });
          }
        }
        freqCount = picked.length;
        const extras = idx.players
          .filter((r) => !pickedIds.has(r[0]))
          .slice()
          .sort((a, b) => b[6] - a[6] || b[7] - a[7])
          .slice(0, Math.max(4, 14 - freqCount));
        matchesList = picked.concat(extras);
      } else {
        const scored = [];
        for (const r of idx.players) {
          if (r[0] === playerAId) continue;
          const hay = r[4] || "";
          if (!tokens.every((tok) => hay.includes(tok))) continue;
          const dispNorm = normSearch(playerLabel(r, lang));
          const score = dispNorm.startsWith(normQ) ? 0 : 1;
          scored.push({ r, score });
        }
        scored.sort((a, b) => a.score - b.score || b.r[6] - a.r[6] || b.r[7] - a.r[7]);
        matchesList = scored.slice(0, 16).map((x) => x.r);
      }

      state.currentList = matchesList;
      state.activeIdx = -1;

      if (matchesList.length === 0) {
        state.dropdownEl.innerHTML = `<div class="pcmp-opt-empty">${esc(t.noMatchesFound)}</div>`;
        state.dropdownEl.classList.remove("hidden");
        state.inputEl.setAttribute("aria-expanded", "true");
        return;
      }

      const chunks = [];
      matchesList.forEach((r, i) => {
        if (tokens.length === 0 && freqCount > 0 && i === 0) {
          chunks.push(`<div class="pcmp-opt-group-hdr">${esc(t.freqPeersHdr)}</div>`);
        } else if (tokens.length === 0 && freqCount > 0 && i === freqCount) {
          chunks.push(`<div class="pcmp-opt-group-hdr">${esc(t.topPlayersHdr)}</div>`);
        }
        const nm = playerLabel(r, lang);
        const currClubIdx = r.length > 10 ? r[10] : null;
        const currClub = currClubIdx !== null && currClubIdx !== undefined ? idx.clubs[currClubIdx] : null;
        const crest = currClub
          ? `<img class="mini-logo" src="${esc(currClub[5])}" width="16" height="16" loading="lazy" alt="">`
          : "";
        const pos = r[5] ? `<span class="pcmp-opt-pos">${esc(r[5])}</span>` : "";
        const pm = peerMetaById.get(r[0]);
        let duelBadge = "";
        if (pm) {
          const dp = [];
          if (pm.rivals > 0) dp.push(esc(pm.rivals + " vs"));
          if (pm.team > 0) dp.push('<span class="pcmp-ico-val">' + esc(String(pm.team)) + TEAM_ICO_HTML + "</span>");
          if (dp.length) duelBadge = '<span class="pcmp-opt-duel">' + dp.join(" · ") + "</span>";
        }
        const meta = `${r[6]} ${t.appsShort} · ${r[7]} ${t.goalsShort}`;
        chunks.push(`<button type="button" class="pcmp-opt" role="option" aria-selected="false" data-pcmp-idx="${i}">
          <span class="pcmp-opt-left">${crest}<span class="pcmp-opt-name">${esc(nm)}</span>${pos}</span>
          <span class="pcmp-opt-meta">${duelBadge}${esc(meta)}</span>
        </button>`);
      });
      state.dropdownEl.innerHTML = chunks.join("");

      state.dropdownEl.querySelectorAll(".pcmp-opt").forEach((btn) => {
        btn.addEventListener("mousedown", (ev) => {
          ev.preventDefault();
          const i = Number(btn.getAttribute("data-pcmp-idx"));
          if (state.currentList[i]) selectPlayerB(state.currentList[i], true);
        });
      });

      state.dropdownEl.classList.remove("hidden");
      state.inputEl.setAttribute("aria-expanded", "true");
    }

    state.inputEl.addEventListener("focus", () => {
      renderDropdown(state.playerB ? "" : state.inputEl.value);
    });
    state.inputEl.addEventListener("input", () => {
      state.clearBtn.classList.toggle("hidden", !state.inputEl.value.trim());
      renderDropdown(state.inputEl.value);
    });
    state.inputEl.addEventListener("blur", () => {
      window.setTimeout(closeDropdown, 130);
    });
    state.inputEl.addEventListener("keydown", (ev) => {
      if (state.dropdownEl.classList.contains("hidden") || !state.currentList.length) return;
      if (ev.key === "ArrowDown") {
        ev.preventDefault();
        state.activeIdx = (state.activeIdx + 1) % state.currentList.length;
        updateHighlight();
      } else if (ev.key === "ArrowUp") {
        ev.preventDefault();
        state.activeIdx = (state.activeIdx - 1 + state.currentList.length) % state.currentList.length;
        updateHighlight();
      } else if (ev.key === "Enter" && state.activeIdx >= 0) {
        ev.preventDefault();
        selectPlayerB(state.currentList[state.activeIdx], true);
      } else if (ev.key === "Escape") {
        closeDropdown();
      }
    });

    state.clearBtn.addEventListener("click", () => {
      state.playerB = null;
      state.rowsB = [];
      state.inputEl.value = "";
      state.clearBtn.classList.add("hidden");
      if (window.history && window.history.replaceState) {
        try {
          const u = new URL(window.location.href);
          u.searchParams.delete("compare");
          window.history.replaceState({}, "", u.toString());
        } catch (_e) {}
      }
      renderComparison(state);
      state.inputEl.focus();
    });

    // Check deep-link ?compare=<other_id>
    const initCmp = new URLSearchParams(window.location.search).get("compare");
    if (initCmp && initCmp.trim() && initCmp.trim() !== playerAId) {
      const targetRow = idx.byId.get(initCmp.trim());
      if (targetRow) {
        await selectPlayerB(targetRow, false);
        return;
      }
    }
    renderComparison(state);
  }

  function refreshLang() {
    if (!activeCtx) return;
    if (activeCtx.inputEl) {
      activeCtx.inputEl.placeholder = tr().pickPlaceholder;
      if (activeCtx.playerB) {
        activeCtx.inputEl.value = playerLabel(activeCtx.playerB, activeLang());
      }
    }
    renderComparison(activeCtx);
  }

  window.zfInitPlayerCompare = initPlayerCompare;
  window.zfRefreshPlayerCompareLang = refreshLang;
})();
