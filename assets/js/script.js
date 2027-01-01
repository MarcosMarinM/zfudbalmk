
// ==========================================================================
// VARIABLES GLOBALES, TEMA Y MULTILING\u00dcISMO
// ==========================================================================
let searchData = [];
let searchTypeLabels = {};
let searchDataLoaded = false;
let searchDataPromise = null;
let currentLang = 'mk';
const SITE_LAST_UPDATED_ISO = "__SITE_LAST_UPDATED_ISO__";
const SITE_LAST_UPDATED_SKOPJE = "__SITE_LAST_UPDATED_SKOPJE__";

// Detect language: URL param > localStorage > default
(function() {
  const urlParams = new URLSearchParams(window.location.search);
  const paramLang = urlParams.get('lang');
  const storedLang = localStorage.getItem('zfudbalmk-lang');
  currentLang = paramLang || storedLang || 'mk';
})();

function getSystemTheme() {
  return window.matchMedia && window.matchMedia('(prefers-color-scheme: dark)').matches ? 'dark' : 'light';
}

function applyTheme(theme, persist = false) {
  const resolved = theme === 'dark' ? 'dark' : 'light';
  document.documentElement.setAttribute('data-theme', resolved);
  if (persist) {
    try { localStorage.setItem('zfudbalmk-theme', resolved); } catch (e) {}
  }
  const btn = document.getElementById('theme-toggle-btn');
  if (btn) {
    btn.setAttribute('aria-pressed', resolved === 'dark' ? 'true' : 'false');
  }
}

function toggleTheme() {
  const current = document.documentElement.getAttribute('data-theme') || getSystemTheme();
  applyTheme(current === 'dark' ? 'light' : 'dark', true);
}

function initializeTheme() {
  let stored = null;
  try { stored = localStorage.getItem('zfudbalmk-theme'); } catch (e) {}
  if (stored === 'dark' || stored === 'light') {
    applyTheme(stored, false);
  } else {
    applyTheme(getSystemTheme(), false);
  }

  if (window.matchMedia) {
    const mq = window.matchMedia('(prefers-color-scheme: dark)');
    const onChange = (e) => {
      let userOverride = null;
      try { userOverride = localStorage.getItem('zfudbalmk-theme'); } catch (err) {}
      if (userOverride !== 'dark' && userOverride !== 'light') {
        applyTheme(e.matches ? 'dark' : 'light', false);
      }
    };
    if (typeof mq.addEventListener === 'function') {
      mq.addEventListener('change', onChange);
    } else if (typeof mq.addListener === 'function') {
      mq.addListener(onChange);
    }
  }
}

function syncLastUpdatedFooter() {
  const el = document.getElementById('site-last-updated');
  if (!el) return;
  if (SITE_LAST_UPDATED_ISO && !SITE_LAST_UPDATED_ISO.startsWith('__SITE_')) {
    el.setAttribute('datetime', SITE_LAST_UPDATED_ISO);
  }
  if (SITE_LAST_UPDATED_SKOPJE && !SITE_LAST_UPDATED_SKOPJE.startsWith('__SITE_')) {
    el.textContent = SITE_LAST_UPDATED_SKOPJE;
  }
}

document.addEventListener('DOMContentLoaded', function() {
  // 1. Apply theme, footer timestamp and language immediately
  initializeTheme();
  syncLastUpdatedFooter();
  switchLanguage(currentLang, !new URLSearchParams(window.location.search).has('lang'));

  // 2. Initialize components
  initializeSearch();
  initializeMobileMenu();
  initializePlayerProfileInteractions();
  initializeHomePage();
  initializeClubsDirectory();
  initializePlayersDirectory();
  initializeStandingsSplitToggle();
  initializeCalendarSubscribeMenus();
  initializeAgendaWidgets();
  initializeProfileHistoryFilters();
  initializeBumpCharts();
  initializeCopyLinkButtons();
  initializeTodayWidget();

  if (document.getElementById('team-page-data')) initializeTeamProfilePage();
  if (document.getElementById('competition-hub-data')) initializeCompetitionHub();
  if (document.getElementById('player-snapshot-data')) {
    const playerStoryBtn = document.getElementById('player-story-btn');
    if (playerStoryBtn) {
      playerStoryBtn.addEventListener('click', () => runSnapshotAction('sharePlayerStorySnapshot', playerStoryBtn));
    }
    document.querySelectorAll('.season-story-btn').forEach((btn) => {
      btn.addEventListener('click', () => {
        const seasonKey = btn.dataset.season || '';
        if (seasonKey) runSnapshotAction('sharePlayerSeasonSnapshot', btn, seasonKey, btn);
      });
    });
  }
  if (document.getElementById('match-snapshot-data')) {
    const matchShareBtn = document.getElementById('mp-share-btn');
    if (matchShareBtn) {
      matchShareBtn.addEventListener('click', () => runSnapshotAction('shareMatchSnapshot', matchShareBtn));
    }
  }
  if (document.getElementById('match-preview-snapshot-data')) {
    const previewShareBtn = document.getElementById('mp-preview-share-btn');
    if (previewShareBtn) {
      previewShareBtn.addEventListener('click', () => runSnapshotAction('shareMatchPreviewSnapshot', previewShareBtn));
    }
  }
  if (document.getElementById('scorers-snapshot-data')) {
    const scorersShareBtn = document.getElementById('scorers-share-btn');
    if (scorersShareBtn) {
      scorersShareBtn.addEventListener('click', () => runSnapshotAction('shareScorersSnapshot', scorersShareBtn));
    }
  }
  if (document.getElementById('goalkeepers-snapshot-data')) {
    const gkShareBtn = document.getElementById('goalkeepers-share-btn');
    if (gkShareBtn) {
      gkShareBtn.addEventListener('click', () => runSnapshotAction('shareGoalkeepersSnapshot', gkShareBtn));
    }
  }
  if (document.getElementById('standings-snapshot-data')) {
    const stShareBtn = document.getElementById('standings-share-btn');
    if (stShareBtn) {
      stShareBtn.addEventListener('click', () => runSnapshotAction('shareStandingsSnapshot', stShareBtn));
    }
  }
});

const ASSET_VER_SNAPSHOTS = "__ASSET_VER_SNAPSHOTS__";
const ASSET_VER_CONTRIBUTE = "__ASSET_VER_CONTRIBUTE__";
const ASSET_VER_COMPARE = "__ASSET_VER_COMPARE__";

function resolveLazyAssetVersion(injectedHash) {
  if (injectedHash && !injectedHash.startsWith("__ASSET_VER_")) return injectedHash;
  const verEl = document.getElementById('site-last-updated');
  return verEl ? encodeURIComponent(verEl.getAttribute('datetime') || '') : '';
}

let _snapshotsLoadPromise = null;
function ensureSnapshotsLoaded() {
  if (window.zfSnapshots) return Promise.resolve(window.zfSnapshots);
  if (_snapshotsLoadPromise) return _snapshotsLoadPromise;
  _snapshotsLoadPromise = new Promise((resolve, reject) => {
    const s = document.createElement('script');
    s.id = 'zf-snapshots-script';
    const ver = resolveLazyAssetVersion(ASSET_VER_SNAPSHOTS);
    s.src = `${getBasePath()}assets/snapshots.js${ver ? '?v=' + ver : ''}`;
    s.onload = () => {
      if (window.zfSnapshots) resolve(window.zfSnapshots);
      else reject(new Error('zfSnapshots not initialized'));
    };
    s.onerror = () => {
      _snapshotsLoadPromise = null;
      reject(new Error('Failed to load snapshots.js'));
    };
    document.head.appendChild(s);
  });
  return _snapshotsLoadPromise;
}
window.ensureSnapshotsLoaded = ensureSnapshotsLoaded;

function runSnapshotAction(fnName, btn, ...args) {
  if (btn && btn.disabled) return;
  const origHtml = btn ? btn.innerHTML : '';
  if (btn && !window.zfSnapshots) {
    btn.disabled = true;
    btn.innerHTML = '<span class="zf-spinner" aria-hidden="true"></span>';
  }
  ensureSnapshotsLoaded()
    .then((api) => {
      if (btn) {
        btn.disabled = false;
        if (origHtml) btn.innerHTML = origHtml;
      }
      if (api && typeof api[fnName] === 'function') {
        return api[fnName](...args);
      }
    })
    .catch((err) => {
      console.error('Snapshot module load failed:', err);
      if (btn) {
        btn.disabled = false;
        if (origHtml) btn.innerHTML = origHtml;
      }
    });
}
window.runSnapshotAction = runSnapshotAction;

function copyUrlWithFeedback(url, btn, copiedLabel) {
  const finish = () => {
    if (!btn) return;
    const orig = btn.innerHTML;
    btn.classList.add('is-copied');
    btn.textContent = '\u2713 ' + (copiedLabel || 'Copied');
    setTimeout(() => {
      btn.innerHTML = orig;
      btn.classList.remove('is-copied');
    }, 1800);
  };
  if (navigator.clipboard && navigator.clipboard.writeText) {
    navigator.clipboard.writeText(url).then(finish).catch(() => {});
  } else {
    try {
      const ta = document.createElement('textarea');
      ta.value = url;
      ta.style.position = 'fixed';
      ta.style.opacity = '0';
      document.body.appendChild(ta);
      ta.select();
      document.execCommand('copy');
      document.body.removeChild(ta);
      finish();
    } catch (_e) {}
  }
}

function initializeCopyLinkButtons() {
  document.addEventListener('click', (e) => {
    const btn = e.target.closest('.zf-copy-link-btn');
    if (!btn) return;
    const u = new URL(window.location.href);
    u.searchParams.set('lang', currentLang || 'mk');
    const lg = currentLang || 'mk';
    const copiedLbl = btn.dataset['copied' + lg.charAt(0).toUpperCase() + lg.slice(1)]
      || btn.dataset.copiedEn || 'Copied';
    copyUrlWithFeedback(u.toString(), btn, copiedLbl);
  });
}

/**
 * Switches language dynamically across the entire page.
 */
function switchLanguage(langCode, save = true) {
  currentLang = langCode;
  if(save) localStorage.setItem('zfudbalmk-lang', langCode);

  // 1. CSS magic: toggle visibility of lang-XX spans
  document.documentElement.lang = langCode;

  // 2. Update language selector buttons
  document.querySelectorAll('.lang-btn').forEach(btn => {
    btn.classList.toggle('active', btn.dataset.lang === langCode);
  });

  // 3. Update browser tab title & non-HTML attributes (placeholders)
  try {
    const pageTitleRaw = document.body.dataset.pageTitle;
    if (pageTitleRaw) {
      const titles = JSON.parse(pageTitleRaw);
      if (titles && (titles[langCode] || titles.mk)) {
        document.title = titles[langCode] || titles.mk;
      }
    }
    const searchPromptRaw = document.body.dataset.searchPromptMsg;
    if (searchPromptRaw) {
      const searchPrompt = JSON.parse(searchPromptRaw);
      const searchInput = document.getElementById('search-input');
      if (searchInput && searchPrompt[langCode]) {
        searchInput.placeholder = searchPrompt[langCode];
      }
    }
    document.querySelectorAll('input[data-placeholders]').forEach(inp => {
      try {
        const ph = JSON.parse(inp.dataset.placeholders);
        if (ph && ph[langCode]) inp.placeholder = ph[langCode];
      } catch (err) {}
    });
  } catch(e) { console.error('Error parsing dataset JSON', e); }

  // 4. Sync alphabetical list blocks & directories (teams/players pages)
  updateAlphabetBlocksForLanguage(langCode);
  if (typeof window.refreshClubsDirectory === 'function') window.refreshClubsDirectory();
  if (typeof window.refreshPlayersDirectory === 'function') window.refreshPlayersDirectory();
  syncSelectOptionLabels(langCode);

  // 5. Update URL with ?lang= parameter
  const url = new URL(window.location);
  url.searchParams.set('lang', langCode);
  window.history.replaceState({}, '', url);

  // 6. If search results or suggestions are open, repaint them in the new language
  const searchInput = document.getElementById('search-input');
  if (searchInput && searchInput.value.trim().length >= 2) {
    const suggestionsEl = document.getElementById('search-suggestions');
    if (suggestionsEl && suggestionsEl.style.display === 'block') {
      renderSearchSuggestionsForValue(searchInput.value.trim());
    }
    const panelEl = document.getElementById('search-results-panel');
    if (panelEl && panelEl.style.display === 'block') {
      showSearchResults();
    }
  }

  // 7. Re-render dynamic content (Team Profiles and Competition Hubs)
  // We use custom events or global functions to trigger re-renders
  if (document.getElementById('team-page-data')) {
    if (typeof updateTeamLangViews === 'function') {
      updateTeamLangViews();
    } else {
      if (typeof updateRosterView === 'function') updateRosterView();
      if (typeof updateScheduleView === 'function') updateScheduleView();
    }
  }
  if (document.getElementById('competition-hub-data')) {
    if (typeof window.syncHubRoundSelect === 'function') window.syncHubRoundSelect();
    if (typeof renderScheduleRound === 'function') renderScheduleRound(window.currentRoundIndex || 0);
    if (typeof renderStatsTable === 'function') {
        const activeTab = document.querySelector('.comp-hub-tab-btn.active');
        if (activeTab) renderStatsTable(activeTab.dataset.tab);
    }
  }
  if (typeof window.zfRefreshPlayerCompareLang === 'function') {
    window.zfRefreshPlayerCompareLang(langCode);
  }
  if (typeof window.zfRefreshTodayWidget === 'function') {
    window.zfRefreshTodayWidget();
  }
  document.querySelectorAll('.sp-map-iframe[data-map-lat][data-map-lng]').forEach(frame => {
    const lat = frame.dataset.mapLat;
    const lng = frame.dataset.mapLng;
    if (!lat || !lng) return;
    const targetSrc = `https://maps.google.com/maps?q=${encodeURIComponent(lat)},${encodeURIComponent(lng)}&z=15&output=embed&hl=${encodeURIComponent(langCode)}`;
    if (frame.getAttribute('src') !== targetSrc) {
      frame.setAttribute('src', targetSrc);
    }
  });
}

function updateAlphabetBlocksForLanguage(langCode) {
  const blocks = document.querySelectorAll('.lang-alphabet-block');
  if (!blocks.length) return;

  blocks.forEach(block => {
    const isTargetLang = block.classList.contains(`lang-${langCode}`);
    block.style.display = isTargetLang ? '' : 'none';
  });

  activateDefaultAlphabetLetter(langCode);
}

function activateDefaultAlphabetLetter(langCode) {
  const block = document.querySelector(`.lang-alphabet-block.lang-${langCode}`);
  if (!block) return;

  const preferredLetter = langCode === 'mk' ? '\u0410' : 'A';
  const preferredLink = block.querySelector(`.letter-nav a[data-letter="${preferredLetter}"]`);
  const firstLink = block.querySelector('.letter-nav a[data-letter]');
  const targetLetter = preferredLink
    ? preferredLetter
    : (firstLink ? firstLink.getAttribute('data-letter') : null);

  if (targetLetter) {
    showLetter(targetLetter, langCode);
  }
}

function getBasePath() {
  if (document.body && document.body.dataset.rootRelative === '1') return '/';
  const isSubfolder = /\/(natprevaruvanja|natprevari|igracki|timovi|sudii|stadioni|staff)\//.test(window.location.pathname);
  return isSubfolder ? '../' : './';
}

function generateLink(target_id) {
    const basePath = getBasePath();
    const parts = target_id.split('-');
    const type = parts[0];
    const id = parts.slice(1).join('-');
    const paths = {
        'jugadora': 'igracki', 'equipo': 'timovi', 'arbitro': 'sudii',
        '\u0441\u0442\u0430\u0434\u0438\u043e\u043d': 'stadioni', 'staff': 'staff', 'menu-competicion': 'natprevaruvanja'
    };
    if (paths[type]) return `${basePath}${paths[type]}/${id}.html`;
    return '#';
}

// ==========================================================================
// BUSCADOR UNIVERSAL
// ==========================================================================
function normalizeForSearch(text) {
  if (!text) return '';
  let s = text.toLowerCase();
  const cyrMap = {'\u0430':'a','\u0431':'b','\u0432':'v','\u0433':'g','\u0434':'d','\u0453':'gj','\u0435':'e','\u0436':'z','\u0437':'z','\u0455':'dz','\u0438':'i','\u0458':'j','\u043a':'k','\u043b':'l','\u0459':'lj','\u043c':'m','\u043d':'n','\u045a':'nj','\u043e':'o','\u043f':'p','\u0440':'r','\u0441':'s','\u0442':'t','\u045c':'kj','\u0443':'u','\u0444':'f','\u0445':'h','\u0446':'c','\u0447':'c','\u0448':'s','\u045f':'dz'};
  s = s.replace(/[\u0430-\u045f]/g, ch => cyrMap[ch] || ch);
  const diaMap = {'\u010d':'c','\u0161':'s','\u017e':'z','\u0111':'d','\u0107':'c','\u01f5':'g','\u1e31':'k','\u0144':'n','\u013a':'l','\u00f1':'n','\u00eb':'e','\u00e7':'c','\u00df':'s','\u00fc':'u','\u00f6':'o','\u00e4':'a','\u00e1':'a','\u00e9':'e','\u00ed':'i','\u00f3':'o','\u00fa':'u','\u00e0':'a','\u00e8':'e','\u00ec':'i','\u00f2':'o','\u00f9':'u','\u00e2':'a','\u00ea':'e','\u00ee':'i','\u00f4':'o','\u00fb':'u'};
  s = s.replace(/[\u00df-\u01f5\u1e31]/g, ch => diaMap[ch] || ch);
  s = s.replace(/dzh/g,'z').replace(/sch/g,'s').replace(/tch/g,'c').replace(/dgh/g,'g');
  s = s.replace(/xh/g,'z').replace(/sh/g,'s').replace(/ch/g,'c').replace(/zh/g,'z');
  s = s.replace(/gj/g,'g').replace(/kj/g,'k').replace(/nj/g,'n').replace(/lj/g,'l');
  s = s.replace(/dj/g,'d').replace(/dz/g,'z').replace(/dh/g,'d').replace(/th/g,'t');
  s = s.replace(/ah/g,'a').replace(/ph/g,'f');
  s = s.replace(/ll/g,'l').replace(/ss/g,'s').replace(/rr/g,'r').replace(/tt/g,'t');
  s = s.replace(/ff/g,'f').replace(/nn/g,'n').replace(/mm/g,'m').replace(/pp/g,'p');
  s = s.replace(/bb/g,'b').replace(/dd/g,'d').replace(/gg/g,'g').replace(/cc/g,'c').replace(/zz/g,'z');
  return s;
}

const SEARCH_TYPE_FOLDERS = {
  p: 'igracki',
  t: 'timovi',
  r: 'sudii',
  c: 'natprevaruvanja',
  s: 'stadioni',
  f: 'staff'
};

function escapeSearchHtml(str) {
  return String(str || '')
    .replace(/&/g, '&amp;')
    .replace(/</g, '&lt;')
    .replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;');
}

function getSearchItemHref(item) {
  if (item._v2) {
    const folder = SEARCH_TYPE_FOLDERS[item._t];
    return folder ? `${getBasePath()}${folder}/${item._id}.html` : '#';
  }
  return generateLink(item.target_id);
}

function getSearchItemLabelHtml(item) {
  if (!item._v2) return item.Ime || '';
  if (currentLang === 'mk') return escapeSearchHtml(item._mk);
  if (Array.isArray(item._lat)) {
    const idx = currentLang === 'sq' ? 0 : (currentLang === 'es' ? 1 : 2);
    return escapeSearchHtml(item._lat[idx] || item._mk);
  }
  return escapeSearchHtml(item._lat || item._mk);
}

function getSearchItemTypeHtml(item) {
  if (!item._v2) return item.Tip || '';
  const map = searchTypeLabels[item._t] || {};
  return escapeSearchHtml(map[currentLang] || map.mk || map.en || '');
}

function ensureSearchDataLoaded() {
  if (searchDataLoaded) return Promise.resolve(searchData);
  if (searchDataPromise) return searchDataPromise;
  const basePath = getBasePath();
  const cdnUrl = "__CDN_SEARCH_DATA_URL__";
  const jsonUrl = cdnUrl.startsWith("http") ? cdnUrl : `${basePath}assets/search_data.json`;
  searchDataPromise = fetch(jsonUrl)
    .then(r => r.json())
    .then(data => {
      if (data && data.v === 2 && Array.isArray(data.items)) {
        searchTypeLabels = data.types || {};
        searchData = data.items.map(row => ({
          _v2: true,
          _t: row[0],
          _id: row[1],
          _mk: row[2] || '',
          _lat: row[3] !== undefined ? row[3] : (row[2] || ''),
          _n: row[4] || ''
        }));
      } else if (Array.isArray(data)) {
        searchData = data.map(item => Object.assign({}, item, {
          _v2: false,
          _n: normalizeForSearch(item.search_terms)
        }));
      } else {
        searchData = [];
      }
      searchDataLoaded = true;
      return searchData;
    })
    .catch(err => {
      console.error('Error loading search data:', err);
      searchDataPromise = null;
      return [];
    });
  return searchDataPromise;
}

const SEARCH_TYPE_ORDER = ['t', 'c', 'p', 'r', 's', 'f'];
let searchActiveIndex = -1;

function getSearchClubCrestHtml(item) {
  if (!item || !item._v2 || item._t !== 't' || !item._mk) return '';
  const src = `https://cdn.jsdelivr.net/gh/MarcosMarinM/zfudbalmk@main/Logos/64/${encodeURIComponent(item._mk)}.webp`;
  return `<img class="search-item-crest" src="${src}" width="18" height="18" loading="lazy" decoding="async" alt="" onerror="this.style.display='none'">`;
}

function getSearchItemTypeCode(item) {
  if (item._v2) return item._t || 'p';
  const tid = String(item.target_id || '');
  if (tid.startsWith('equipo-')) return 't';
  if (tid.startsWith('menu-competicion-')) return 'c';
  if (tid.startsWith('jugadora-')) return 'p';
  if (tid.startsWith('arbitro-')) return 'r';
  if (tid.startsWith('staff-')) return 'f';
  return 's';
}

function groupSearchMatches(matches, limitTotal) {
  const buckets = new Map();
  SEARCH_TYPE_ORDER.forEach(code => buckets.set(code, []));
  matches.forEach(item => {
    const code = getSearchItemTypeCode(item);
    if (!buckets.has(code)) buckets.set(code, []);
    buckets.get(code).push(item);
  });
  const nonEmpty = SEARCH_TYPE_ORDER.filter(c => (buckets.get(c) || []).length > 0);
  const groups = [];
  if (!limitTotal) {
    nonEmpty.forEach(c => groups.push({ code: c, items: buckets.get(c) }));
    return groups;
  }
  const perGroupCap = nonEmpty.length <= 1 ? limitTotal : Math.max(3, Math.ceil(limitTotal / nonEmpty.length));
  let remaining = limitTotal;
  nonEmpty.forEach(c => {
    if (remaining <= 0) return;
    const take = buckets.get(c).slice(0, Math.min(perGroupCap, remaining));
    if (take.length > 0) {
      groups.push({ code: c, items: take });
      remaining -= take.length;
    }
  });
  return groups;
}

function closeSearchResultsPanel() {
  const panel = document.getElementById('search-results-panel');
  const mainContent = document.getElementById('main-content');
  if (panel) {
    panel.style.display = 'none';
    panel.innerHTML = '';
  }
  if (mainContent) mainContent.style.display = '';
}

function setSearchSuggestionsOpen(isOpen) {
  const suggestions = document.getElementById('search-suggestions');
  const searchInput = document.getElementById('search-input');
  if (suggestions) suggestions.style.display = isOpen ? 'block' : 'none';
  if (searchInput) searchInput.setAttribute('aria-expanded', isOpen ? 'true' : 'false');
}

function updateSearchActiveHighlight(suggestionsContainer) {
  if (!suggestionsContainer) return;
  const links = suggestionsContainer.querySelectorAll('a.search-suggestion-item');
  links.forEach((a, idx) => {
    const isActive = idx === searchActiveIndex;
    a.classList.toggle('is-active', isActive);
    a.setAttribute('aria-selected', isActive ? 'true' : 'false');
    if (isActive) a.scrollIntoView({ block: 'nearest' });
  });
}

const RECENT_SEARCH_KEY = 'zfudbalmk-recent-v1';
const RECENT_SEARCH_LABELS = {
  title: {
    mk: 'Последно прегледани',
    sq: 'Të shikuara së fundmi',
    es: 'Visitados recientemente',
    en: 'Recently viewed'
  },
  clear: {
    mk: 'Исчисти',
    sq: 'Pastro',
    es: 'Borrar',
    en: 'Clear'
  }
};

function readRecentVisits() {
  try {
    const raw = localStorage.getItem(RECENT_SEARCH_KEY);
    const arr = raw ? JSON.parse(raw) : [];
    return Array.isArray(arr) ? arr.filter((x) => x && x.rel && x.titles) : [];
  } catch (_e) {
    return [];
  }
}

function recordCurrentPageVisit() {
  try {
    const m = window.location.pathname.match(/\/(igracki|timovi|natprevari|natprevaruvanja|sudii|stadioni|staff)\/([^/?#]+\.html)$/);
    if (!m) return;
    const rel = `${m[1]}/${m[2]}`;
    const typeMap = { igracki: 'p', timovi: 't', natprevari: 'm', natprevaruvanja: 'c', sudii: 'r', stadioni: 's', staff: 'f' };
    const code = typeMap[m[1]] || '';
    let titles = null;
    const rawAttr = document.body ? document.body.getAttribute('data-page-title') : null;
    if (rawAttr) {
      try { titles = JSON.parse(rawAttr); } catch (_e) {}
    }
    if (!titles) {
      const h = document.querySelector('#main-content h2');
      const fallback = (h ? h.textContent : document.title || '').replace(/\s*\|\s*@zfudbalmk.*$/, '').trim();
      if (!fallback) return;
      titles = { mk: fallback, sq: fallback, es: fallback, en: fallback };
    }
    const list = readRecentVisits().filter((x) => x.rel !== rel);
    list.unshift({ rel, code, titles, ts: Date.now() });
    localStorage.setItem(RECENT_SEARCH_KEY, JSON.stringify(list.slice(0, 5)));
  } catch (_e) {}
}

function renderRecentSearchSuggestions() {
  const suggestionsContainer = document.getElementById('search-suggestions');
  if (!suggestionsContainer) return false;
  const items = readRecentVisits();
  if (!items.length) {
    setSearchSuggestionsOpen(false);
    return false;
  }
  const lg = currentLang || 'mk';
  const hdrTitle = RECENT_SEARCH_LABELS.title[lg] || RECENT_SEARCH_LABELS.title.en;
  const clearLbl = RECENT_SEARCH_LABELS.clear[lg] || RECENT_SEARCH_LABELS.clear.en;
  const base = getBasePath();
  let html = `<div class="search-group-header search-recent-header"><span>${escapeSearchHtml(hdrTitle)}</span><button type="button" class="search-recent-clear-btn" id="search-recent-clear-btn">${escapeSearchHtml(clearLbl)}</button></div>`;
  items.forEach((it) => {
    const label = (it.titles && (it.titles[lg] || it.titles.mk || it.titles.en)) || it.rel;
    const typeLbl = (it.code && searchTypeLabels[it.code] && (searchTypeLabels[it.code][lg] || searchTypeLabels[it.code].mk)) || '';
    html += `<a class="search-suggestion-item" role="option" aria-selected="false" href="${escapeSearchHtml(base + it.rel)}"><span>${escapeSearchHtml(label)}</span>${typeLbl ? `<span class="search-recent-type">${escapeSearchHtml(typeLbl)}</span>` : ''}</a>`;
  });
  suggestionsContainer.innerHTML = html;
  const clrBtn = document.getElementById('search-recent-clear-btn');
  if (clrBtn) {
    clrBtn.addEventListener('mousedown', (ev) => {
      ev.preventDefault();
      try { localStorage.removeItem(RECENT_SEARCH_KEY); } catch (_e) {}
      setSearchSuggestionsOpen(false);
    });
  }
  searchActiveIndex = -1;
  setSearchSuggestionsOpen(true);
  return true;
}

function initializeSearch() {
  recordCurrentPageVisit();
  const searchInput = document.getElementById('search-input');

  if (searchInput) {
    searchInput.addEventListener('focus', () => {
      ensureSearchDataLoaded();
      if (searchInput.value.trim().length < 2) {
        renderRecentSearchSuggestions();
      }
    });
    searchInput.addEventListener('mouseenter', ensureSearchDataLoaded, { once: true });
    searchInput.addEventListener('keydown', function(event) {
      const suggestionsContainer = document.getElementById('search-suggestions');
      const isOpen = suggestionsContainer && suggestionsContainer.style.display === 'block';
      const links = isOpen ? suggestionsContainer.querySelectorAll('a.search-suggestion-item') : [];
      if (event.key === 'ArrowDown' && links.length > 0) {
        event.preventDefault();
        searchActiveIndex = (searchActiveIndex + 1) % links.length;
        updateSearchActiveHighlight(suggestionsContainer);
        return;
      }
      if (event.key === 'ArrowUp' && links.length > 0) {
        event.preventDefault();
        searchActiveIndex = (searchActiveIndex <= 0 ? links.length - 1 : searchActiveIndex - 1);
        updateSearchActiveHighlight(suggestionsContainer);
        return;
      }
      if (event.key === 'Enter') {
        event.preventDefault();
        if (isOpen && searchActiveIndex >= 0 && links[searchActiveIndex]) {
          window.location.href = links[searchActiveIndex].href;
          return;
        }
        showSearchResults();
        return;
      }
      if (event.key === 'Escape') {
        setSearchSuggestionsOpen(false);
        searchActiveIndex = -1;
        closeSearchResultsPanel();
      }
    });
    searchInput.addEventListener('input', function(event) { handleSearchInput(event); });
  }

  document.addEventListener('keydown', function(event) {
    const isCmdK = (event.key === 'k' || event.key === 'K') && (event.metaKey || event.ctrlKey) && !event.altKey;
    const isSlash = event.key === '/' && !event.ctrlKey && !event.metaKey && !event.altKey;
    if (isCmdK && searchInput) {
      event.preventDefault();
      ensureSearchDataLoaded();
      searchInput.focus();
      searchInput.select();
      return;
    }
    if (isSlash) {
      const target = event.target;
      const tag = (target && target.tagName || '').toLowerCase();
      const editable = Boolean(target && target.isContentEditable);
      if (tag !== 'input' && tag !== 'textarea' && tag !== 'select' && !editable && searchInput) {
        event.preventDefault();
        ensureSearchDataLoaded();
        searchInput.focus();
        searchInput.select();
      }
    } else if (event.key === 'Escape') {
      const panel = document.getElementById('search-results-panel');
      if (panel && panel.style.display === 'block') closeSearchResultsPanel();
    }
  });

  document.addEventListener('click', function(event) {
      const searchContainer = document.querySelector('.search-container');
      if (searchContainer && !searchContainer.contains(event.target)) {
        setSearchSuggestionsOpen(false);
        searchActiveIndex = -1;
      }
      const closeBtn = event.target.closest('#search-close-btn');
      if (closeBtn) {
        closeSearchResultsPanel();
        return;
      }
      const clickableRow = event.target.closest('.clickable-row, .sp-clickable-row, .player-roster-table tbody tr');
      if (clickableRow && clickableRow.dataset.href) {
          if (event.defaultPrevented || event.button !== 0 || event.shiftKey || event.altKey) return;
          if (event.target.closest('a, button, input, select')) return;
          if (event.metaKey || event.ctrlKey) {
              window.open(clickableRow.dataset.href, '_blank', 'noopener');
              return;
          }
          window.location.href = clickableRow.dataset.href;
      }
  });
}

function matchesSearchQuery(item, normalizedInput) {
  if (!normalizedInput || !item || !item._n) return false;
  const tokens = normalizedInput.split(/\s+/).filter(Boolean);
  if (tokens.length === 0) return false;
  return tokens.every(tok => item._n.includes(tok));
}

function getGroupHeaderLabel(code) {
  const map = searchTypeLabels[code] || {};
  return escapeSearchHtml(map[currentLang] || map.mk || map.en || '');
}

function renderSearchSuggestionsForValue(rawInput) {
  const suggestionsContainer = document.getElementById('search-suggestions');
  if (!suggestionsContainer) return;
  searchActiveIndex = -1;
  if (rawInput.length < 2) { setSearchSuggestionsOpen(false); return; }
  const normalizedInput = normalizeForSearch(rawInput);
  const allMatches = searchData.filter(item => matchesSearchQuery(item, normalizedInput));
  const groups = groupSearchMatches(allMatches, 12);
  if (groups.length > 0) {
    let html = '';
    groups.forEach(g => {
      const hdr = getGroupHeaderLabel(g.code);
      if (hdr) html += `<div class="search-group-header">${hdr}</div>`;
      g.items.forEach(item => {
        html += `<a class="search-suggestion-item" role="option" aria-selected="false" href="${getSearchItemHref(item)}">${getSearchClubCrestHtml(item)}<span>${getSearchItemLabelHtml(item)}</span></a>`;
      });
    });
    suggestionsContainer.innerHTML = html;
    setSearchSuggestionsOpen(true);
  } else {
    setSearchSuggestionsOpen(false);
  }
}

function handleSearchInput(event) {
    const inputEl = event.target || document.getElementById('search-input');
    const rawInput = inputEl ? inputEl.value.trim() : '';
    if (event.key === 'Enter') { if (event.preventDefault) event.preventDefault(); showSearchResults(); return; }
    if (rawInput.length < 2) {
      if (document.activeElement === inputEl && rawInput.length === 0) {
        renderRecentSearchSuggestions();
      } else {
        setSearchSuggestionsOpen(false);
      }
      searchActiveIndex = -1;
      return;
    }
    if (!searchDataLoaded) {
      ensureSearchDataLoaded().then(() => {
        const curVal = inputEl ? inputEl.value.trim() : '';
        if (curVal.length >= 2) renderSearchSuggestionsForValue(curVal);
      });
      return;
    }
    renderSearchSuggestionsForValue(rawInput);
}

function showSearchResults() {
    const inputEl = document.getElementById('search-input');
    const rawInput = inputEl ? inputEl.value.trim() : '';
    const panel = document.getElementById('search-results-panel');
    const mainContent = document.getElementById('main-content');
    const targetEl = panel || mainContent;
    const body = document.body;
    setSearchSuggestionsOpen(false);
    searchActiveIndex = -1;
    const titleObj = JSON.parse(body.dataset.searchResultsTitle || '{"mk":"Search"}');
    const noResultsObj = JSON.parse(body.dataset.noSearchResultsMsg || '{"mk":"No results"}');
    const promptObj = JSON.parse(body.dataset.searchPromptMsg || '{"mk":"Type more"}');
    const closeObj = JSON.parse(body.dataset.searchCloseLabel || '{"mk":"Close"}');
    const closeLabel = escapeSearchHtml(closeObj[currentLang] || closeObj.mk || 'Close');
    const closeBtnHtml = panel ? `<button type="button" id="search-close-btn" class="search-close-btn">${closeLabel}</button>` : '';

    if (rawInput.length < 2) {
      targetEl.innerHTML = `<div class="search-results-header"><h2>${promptObj[currentLang] || 'Please enter at least 2 characters'}</h2>${closeBtnHtml}</div>`;
      if (panel && mainContent) { panel.style.display = 'block'; mainContent.style.display = 'none'; }
      return;
    }
    if (!searchDataLoaded) {
      ensureSearchDataLoaded().then(() => { showSearchResults(); });
      return;
    }
    const normalizedInput = normalizeForSearch(rawInput);
    const matches = searchData.filter(item => matchesSearchQuery(item, normalizedInput));
    const groups = groupSearchMatches(matches, 0);
    let resultsHtml = `<div class="search-results-header"><h2>${titleObj[currentLang] || 'Search results for'}: "${escapeSearchHtml(rawInput)}" (${matches.length})</h2>${closeBtnHtml}</div>`;
    if (groups.length > 0) {
      resultsHtml += '<div id="search-results-list">';
      groups.forEach(g => {
        const hdr = getGroupHeaderLabel(g.code);
        if (hdr) resultsHtml += `<h3 class="search-results-group-title">${hdr} (${g.items.length})</h3>`;
        resultsHtml += '<ul>';
        g.items.forEach(item => {
          resultsHtml += `<li>${getSearchClubCrestHtml(item)}<a href="${getSearchItemHref(item)}">${getSearchItemLabelHtml(item)}</a></li>`;
        });
        resultsHtml += '</ul>';
      });
      resultsHtml += '</div>';
    } else {
      resultsHtml += `<p>${noResultsObj[currentLang] || 'No results found.'}</p>`;
    }
    targetEl.innerHTML = resultsHtml;
    if (panel && mainContent) {
      panel.style.display = 'block';
      mainContent.style.display = 'none';
    }
}

// ==========================================================================
// PORTADA: PROXIMA JORNADA (DESDE 1 DIA ANTES) Y CARRUSEL CON FLECHAS
// ==========================================================================
function getTodaySkopjeEpochDay() {
  try {
    const ymd = new Intl.DateTimeFormat('en-CA', {
      timeZone: 'Europe/Skopje', year: 'numeric', month: '2-digit', day: '2-digit'
    }).format(new Date());
    const m = /^(\d{4})-(\d{2})-(\d{2})$/.exec(ymd);
    if (m) return Math.floor(Date.UTC(Number(m[1]), Number(m[2]) - 1, Number(m[3])) / 86400000);
  } catch (e) {}
  const now = new Date();
  return Math.floor(Date.UTC(now.getFullYear(), now.getMonth(), now.getDate()) / 86400000);
}

function initializeHomePage() {
  const blocks = document.querySelectorAll('.competition-results-block');
  if (!blocks.length) return;
  const todayDay = getTodaySkopjeEpochDay();

  const syncCarouselArrows = (block) => {
    const scroller = block.querySelector('.home-results-panel.active .results-scroll-container');
    const navWrap = block.querySelector('.results-carousel-nav');
    const prevBtn = block.querySelector('.results-scroll-prev');
    const nextBtn = block.querySelector('.results-scroll-next');
    if (!scroller || !navWrap || !prevBtn || !nextBtn) return;
    const overflows = scroller.scrollWidth > scroller.clientWidth + 6;
    navWrap.classList.toggle('visible', overflows);
    if (overflows) {
      prevBtn.disabled = scroller.scrollLeft <= 2;
      nextBtn.disabled = scroller.scrollLeft + scroller.clientWidth >= scroller.scrollWidth - 2;
    }
  };

  blocks.forEach(block => {
    const toggle = block.querySelector('.home-round-toggle');
    const activatePanel = (targetName) => {
      block.querySelectorAll('.home-results-panel').forEach(p => {
        p.classList.toggle('active', p.dataset.homePanel === targetName);
      });
      if (toggle) {
        toggle.querySelectorAll('[data-home-target]').forEach(btn => {
          btn.classList.toggle('active', btn.dataset.homeTarget === targetName);
        });
      }
      syncCarouselArrows(block);
    };

    const nextYmd = block.dataset.nextStartYmd;
    if (toggle && nextYmd) {
      const m = /^(\d{4})-(\d{2})-(\d{2})$/.exec(nextYmd);
      if (m) {
        const nextDay = Math.floor(Date.UTC(Number(m[1]), Number(m[2]) - 1, Number(m[3])) / 86400000);
        const deltaDays = nextDay - todayDay;
        if (deltaDays <= 1 && deltaDays >= -2) {
          activatePanel('next');
        }
      }
    }

    if (toggle) {
      toggle.addEventListener('click', (e) => {
        const btn = e.target.closest('[data-home-target]');
        if (!btn) return;
        activatePanel(btn.dataset.homeTarget);
      });
    }

    const prevBtn = block.querySelector('.results-scroll-prev');
    const nextBtn = block.querySelector('.results-scroll-next');
    if (prevBtn) {
      prevBtn.addEventListener('click', () => {
        const scroller = block.querySelector('.home-results-panel.active .results-scroll-container');
        if (scroller) scroller.scrollBy({ left: -260, behavior: 'smooth' });
      });
    }
    if (nextBtn) {
      nextBtn.addEventListener('click', () => {
        const scroller = block.querySelector('.home-results-panel.active .results-scroll-container');
        if (scroller) scroller.scrollBy({ left: 260, behavior: 'smooth' });
      });
    }
    block.querySelectorAll('.results-scroll-container').forEach(scroller => {
      scroller.addEventListener('scroll', () => syncCarouselArrows(block), { passive: true });
    });
    syncCarouselArrows(block);
  });

  window.addEventListener('resize', () => {
    document.querySelectorAll('.competition-results-block').forEach(syncCarouselArrows);
  });
}

// ==========================================================================
// DIRECTORIO DE CLUBES (CUADRICULA COMPLETA CON FILTRO Y ORDEN POR IDIOMA)
// ==========================================================================
function initializeClubsDirectory() {
  const grid = document.getElementById('clubs-directory-grid');
  if (!grid) return;
  const toggle = document.getElementById('clubs-scope-toggle');
  const filterInput = document.getElementById('clubs-filter-input');
  const countMeta = document.getElementById('clubs-count-meta');
  let scope = 'all';

  const refresh = () => {
    const cards = Array.from(grid.querySelectorAll('.club-dir-card'));
    const qNorm = normalizeForSearch(filterInput ? filterInput.value.trim() : '');
    const tokens = qNorm ? qNorm.split(/\s+/).filter(Boolean) : [];
    const sortAttr = currentLang === 'mk' ? 'sortMk' : 'sortLat';
    cards.sort((a, b) => (a.dataset[sortAttr] || '').localeCompare(b.dataset[sortAttr] || '', currentLang));
    let visibleCount = 0;
    cards.forEach(card => {
      const matchScope = (scope === 'all') || (card.dataset.active === '1');
      const hay = card.dataset.q || '';
      const matchQuery = tokens.length === 0 || tokens.every(tok => hay.includes(tok));
      const show = matchScope && matchQuery;
      card.style.display = show ? '' : 'none';
      if (show) visibleCount++;
      grid.appendChild(card);
    });
    if (countMeta) countMeta.textContent = String(visibleCount);
  };

  if (toggle) {
    toggle.addEventListener('click', (e) => {
      const btn = e.target.closest('[data-clubs-scope]');
      if (!btn) return;
      scope = btn.dataset.clubsScope || 'all';
      toggle.querySelectorAll('[data-clubs-scope]').forEach(b => b.classList.toggle('active', b === btn));
      refresh();
    });
  }
  if (filterInput) {
    filterInput.addEventListener('input', refresh);
  }
  window.refreshClubsDirectory = refresh;
  refresh();
}

// ==========================================================================
// DIRECTORIO LIGERO DE JUGADORAS (SOLO NOMBRES, JSON COMPACTO + FILTRO)
// ==========================================================================
function initializePlayersDirectory() {
  const dataEl = document.getElementById('players-directory-data');
  const letterNav = document.getElementById('players-letter-nav');
  const listEl = document.getElementById('players-directory-list');
  if (!dataEl || !letterNav || !listEl) return;

  const filterInput = document.getElementById('players-filter-input');
  const countMeta = document.getElementById('players-count-meta');
  const rawItems = JSON.parse(dataEl.textContent || '[]');
  const scopeToggle = document.getElementById('players-scope-toggle');
  const posSelect = document.getElementById('players-pos-filter');
  const clubSelect = document.getElementById('players-club-filter');

  const players = rawItems.map(row => {
    const mk = row[1] || row[0];
    const lat = row[2] !== undefined ? row[2] : mk;
    const sq = Array.isArray(lat) ? (lat[0] || mk) : lat;
    const es = Array.isArray(lat) ? (lat[1] || mk) : lat;
    const en = Array.isArray(lat) ? (lat[2] || mk) : lat;
    const norm = normalizeForSearch(`${mk} ${sq} ${es} ${en}`);
    return {
      id: row[0],
      mk, sq, es, en,
      _n: norm,
      active: row.length > 3 ? Boolean(row[3]) : false,
      pos: row.length > 4 ? (row[4] || '') : '',
      clubs: Array.isArray(row[5]) ? row[5] : [],
      activeClubs: Array.isArray(row[6]) ? row[6] : []
    };
  });

  let activeLetter = null;
  let activeScope = 'all';

  const getPlayerLabel = (p, lang) => p[lang] || p.mk || p.id;
  const getSurname = (name) => {
    const parts = String(name || '').trim().split(/\s+/);
    return parts.length > 0 ? parts[parts.length - 1] : '';
  };

  const render = () => {
    const lang = currentLang || 'mk';
    const qRaw = filterInput ? filterInput.value.trim() : '';
    const qNorm = normalizeForSearch(qRaw);
    const tokens = qNorm.length >= 2 ? qNorm.split(/\s+/).filter(Boolean) : [];
    const posVal = posSelect ? posSelect.value : '';
    const clubVal = clubSelect && clubSelect.value !== '' ? Number(clubSelect.value) : null;

    const baseFiltered = players.filter(p => {
      if (activeScope === 'active' && !p.active) return false;
      if (posVal && p.pos !== posVal) return false;
      if (clubVal !== null) {
        const clubPool = activeScope === 'active' ? p.activeClubs : p.clubs;
        if (!clubPool.includes(clubVal)) return false;
      }
      if (tokens.length > 0 && !tokens.every(tok => p._n.includes(tok))) return false;
      return true;
    });

    const keyed = baseFiltered.map(p => {
      const disp = getPlayerLabel(p, lang);
      const sur = getSurname(disp);
      const letter = (sur.charAt(0) || disp.charAt(0) || '').toUpperCase();
      return { p, disp, sur, letter };
    });
    keyed.sort((a, b) => a.sur.localeCompare(b.sur, lang) || a.disp.localeCompare(b.disp, lang));

    if (countMeta) countMeta.textContent = String(keyed.length);

    const hasFilter = tokens.length > 0 || activeScope !== 'all' || Boolean(posVal) || clubVal !== null;
    if (keyed.length === 0) {
      letterNav.style.display = 'none';
      listEl.innerHTML = '<p style="text-align:center;color:var(--text-muted);padding:16px;">-</p>';
      return;
    }

    if (tokens.length > 0 || (hasFilter && keyed.length <= 120)) {
      letterNav.style.display = 'none';
      listEl.innerHTML = '<ul>' + keyed.map(x =>
        `<li><a href="igracki/${x.p.id}.html">${escapeSearchHtml(x.disp)}</a></li>`
      ).join('') + '</ul>';
      return;
    }

    letterNav.style.display = '';
    const letters = [];
    const groups = new Map();
    keyed.forEach(x => {
      if (!/^\p{L}$/u.test(x.letter)) return;
      if (!groups.has(x.letter)) {
        groups.set(x.letter, []);
        letters.push(x.letter);
      }
      groups.get(x.letter).push(x);
    });
    letters.sort((a, b) => a.localeCompare(b, lang));

    const preferred = lang === 'mk' ? '\u0410' : 'A';
    if (!activeLetter || !groups.has(activeLetter)) {
      activeLetter = groups.has(preferred) ? preferred : (letters[0] || null);
    }

    letterNav.innerHTML = letters.map(l =>
      `<a href="javascript:void(0);" class="letter-link${l === activeLetter ? ' active' : ''}" data-p-letter="${l}">${l}</a>`
    ).join('');

    const curList = activeLetter ? (groups.get(activeLetter) || []) : [];
    listEl.innerHTML = activeLetter
      ? `<h3>${escapeSearchHtml(activeLetter)}</h3><ul>` + curList.map(x =>
          `<li><a href="igracki/${x.p.id}.html">${escapeSearchHtml(x.disp)}</a></li>`
        ).join('') + '</ul>'
      : '';
  };

  letterNav.addEventListener('click', (e) => {
    const a = e.target.closest('[data-p-letter]');
    if (!a) return;
    activeLetter = a.dataset.pLetter;
    render();
  });
  if (scopeToggle) {
    scopeToggle.addEventListener('click', (e) => {
      const btn = e.target.closest('[data-players-scope]');
      if (!btn) return;
      activeScope = btn.dataset.playersScope || 'all';
      scopeToggle.querySelectorAll('[data-players-scope]').forEach(b => b.classList.toggle('active', b === btn));
      activeLetter = null;
      render();
    });
  }
  if (posSelect) {
    posSelect.addEventListener('change', () => { activeLetter = null; render(); });
  }
  if (clubSelect) {
    clubSelect.addEventListener('change', () => { activeLetter = null; render(); });
  }
  if (filterInput) {
    filterInput.addEventListener('input', render);
  }
  window.refreshPlayersDirectory = () => {
    activeLetter = null;
    syncSelectOptionLabels(currentLang);
    render();
  };
  syncSelectOptionLabels(currentLang);
  render();
}

// ==========================================================================
// UTILIDADES UI
// ==========================================================================
function initializeStandingsSplitToggle() {
  document.querySelectorAll('.standings-split-widget').forEach(widget => {
    const dimGroups = widget.querySelectorAll('[data-split-dim]');
    if (dimGroups.length >= 2) {
      const getKey = () => Array.from(dimGroups).map(g => {
        const act = g.querySelector('[data-standings-split].active');
        return act ? act.dataset.standingsSplit : 'all';
      }).join('|');
      dimGroups.forEach(group => {
        group.addEventListener('click', (e) => {
          const btn = e.target.closest('[data-standings-split]');
          if (!btn || !group.contains(btn)) return;
          group.querySelectorAll('[data-standings-split]').forEach(b => b.classList.toggle('active', b === btn));
          const key = getKey();
          widget.querySelectorAll('.standings-split-panel').forEach(p => p.classList.toggle('active', p.dataset.splitPanel === key));
        });
      });
      return;
    }
    const toggle = widget.querySelector('.standings-split-toggle');
    if (!toggle) return;
    toggle.addEventListener('click', (e) => {
      const btn = e.target.closest('[data-standings-split]');
      if (!btn) return;
      const target = btn.dataset.standingsSplit;
      toggle.querySelectorAll('[data-standings-split]').forEach(b => b.classList.toggle('active', b === btn));
      widget.querySelectorAll('.standings-split-panel').forEach(p => p.classList.toggle('active', p.dataset.splitPanel === target));
    });
  });
}

function initializeMobileMenu() {
  const hamburger = document.getElementById('hamburger-icon');
  const nav = document.querySelector('.navbar');
  const closeBtn = document.getElementById('close-nav-btn');
  const dropdownBtn = document.querySelector('.dropdown .dropbtn');
  if (hamburger && nav && closeBtn) {
    hamburger.addEventListener('click', () => { nav.classList.add('mobile-active'); });
    closeBtn.addEventListener('click', () => { nav.classList.remove('mobile-active'); });
  }
  if (dropdownBtn) {
    dropdownBtn.addEventListener('click', (event) => {
      if (window.innerWidth <= 850) { event.preventDefault(); dropdownBtn.parentElement.classList.toggle('open'); }
    });
  }
  document.querySelectorAll('.sub-dropbtn').forEach(btn => {
    btn.addEventListener('click', (event) => {
      if (window.innerWidth <= 850) { event.preventDefault(); event.stopPropagation(); btn.parentElement.classList.toggle('open'); }
    });
  });
}

function initializePlayerProfileInteractions() {
    const contribBtn = document.getElementById('player-contribute-btn');
    if (contribBtn && !contribBtn.dataset.bound) {
        contribBtn.dataset.bound = '1';
        contribBtn.addEventListener('click', () => {
            if (typeof window.zfOpenPlayerContribute === 'function') {
                window.zfOpenPlayerContribute(contribBtn);
                return;
            }
            const base = (contribBtn.dataset.assetsBase || '../assets').replace(/\/+$/, '');
            const existing = document.getElementById('zf-player-contribute-script');
            if (existing) return;
            const s = document.createElement('script');
            s.id = 'zf-player-contribute-script';
            const ver = resolveLazyAssetVersion(ASSET_VER_CONTRIBUTE);
            s.src = base + '/player-contribute.js' + (ver ? '?v=' + ver : '');
            s.onload = () => {
                if (typeof window.zfOpenPlayerContribute === 'function') {
                    window.zfOpenPlayerContribute(contribBtn);
                }
            };
            document.head.appendChild(s);
        });
    }
    const compareBox = document.getElementById('player-compare-box');
    if (compareBox && !compareBox.dataset.bound) {
        compareBox.dataset.bound = '1';
        const loadCompareWidget = () => {
            if (typeof window.zfInitPlayerCompare === 'function') {
                window.zfInitPlayerCompare(compareBox);
                return;
            }
            const base = (compareBox.dataset.assetsBase || '../assets').replace(/\/+$/, '');
            const existing = document.getElementById('zf-player-compare-script');
            if (existing) return;
            const s = document.createElement('script');
            s.id = 'zf-player-compare-script';
            const ver = resolveLazyAssetVersion(ASSET_VER_COMPARE);
            s.src = base + '/player-compare.js' + (ver ? '?v=' + ver : '');
            s.onload = () => {
                if (typeof window.zfInitPlayerCompare === 'function') {
                    window.zfInitPlayerCompare(compareBox);
                }
            };
            document.head.appendChild(s);
        };
        compareBox.addEventListener('toggle', () => {
            if (compareBox.open) loadCompareWidget();
        });
        const compareParam = new URLSearchParams(window.location.search).get('compare');
        if (compareParam && compareParam.trim()) {
            compareBox.open = true;
            loadCompareWidget();
            setTimeout(() => {
                compareBox.scrollIntoView({ behavior: 'smooth', block: 'start' });
            }, 120);
        }
    }
    const accordions = document.querySelectorAll('.season-accordion');
    if (!accordions.length) return;
    accordions.forEach(accordion => {
        const header = accordion.querySelector('.season-header');
        header.addEventListener('click', () => {
            accordion.classList.toggle('active');
            const content = accordion.querySelector('.season-content');
            content.style.display = accordion.classList.contains('active') ? 'block' : 'none';
        });
    });
    document.querySelectorAll('.tab-button').forEach(button => {
        button.addEventListener('click', (event) => {
            const clickedButton = event.currentTarget;
            const seasonId = clickedButton.dataset.seasonId;
            const tabTarget = clickedButton.dataset.tabTarget;
            const seasonContent = clickedButton.closest('.season-content');
            if (!seasonContent) return;
            seasonContent.querySelectorAll('.tab-panel').forEach(panel => panel.classList.remove('active'));
            seasonContent.querySelectorAll('.tab-button').forEach(btn => btn.classList.remove('active'));
            const panelToShow = seasonContent.querySelector(`#${tabTarget}-${seasonId}`);
            if (panelToShow) panelToShow.classList.add('active');
            clickedButton.classList.add('active');
        });
    });

    document.querySelectorAll('.sub-tab-button').forEach(button => {
        button.addEventListener('click', (event) => {
            const clickedButton = event.currentTarget;
            const seasonId = clickedButton.dataset.seasonId;
            const subtabTarget = clickedButton.dataset.subtabTarget;
            const seasonContent = clickedButton.closest('.season-content');
            if (!seasonContent) return;
            seasonContent.querySelectorAll('.sub-tab-panel').forEach(panel => panel.classList.remove('active'));
            seasonContent.querySelectorAll('.sub-tab-button').forEach(btn => btn.classList.remove('active'));
            // In 13_html_generation.R it's id = paste0("matches-", season_id_safe, "-", target)
            const panelToShow = seasonContent.querySelector(`#matches-${seasonId}-${subtabTarget}`);
            if (panelToShow) panelToShow.classList.add('active');
            clickedButton.classList.add('active');
        });
    });
}

function showLetter(letter, lang = currentLang) {
  const selectedLang = lang || currentLang || 'mk';
  const activeBlock = document.querySelector(`.lang-alphabet-block.lang-${selectedLang}`);

  const groupsScope = activeBlock || document;
  groupsScope.querySelectorAll('.letter-group').forEach(group => group.classList.remove('active'));

  let activeGroup = document.getElementById(`group-${selectedLang}-${letter}`);
  if (!activeGroup && !activeBlock) {
    activeGroup = document.getElementById(`group-${letter}`);
  }

  if (activeGroup && (!activeBlock || activeBlock.contains(activeGroup))) {
    activeGroup.classList.add('active');
  }

  const linksScope = activeBlock || document;
  linksScope.querySelectorAll('.letter-nav a').forEach(link => {
    const shouldActivate = link.getAttribute('data-letter') === letter;
    link.classList.toggle('active', shouldActivate);
  });
}

function toggleDetails(elementId) {
  var row = document.getElementById(elementId);
  if (!row) return;
  var isVisible = row.style.display === 'table-row';
  row.style.display = isVisible ? 'none' : 'table-row';
  var summaryRow = row.previousElementSibling;
  if (summaryRow) summaryRow.classList.toggle('active', !isVisible);
}

function sortTable(tableId, columnIndex, defaultDir) {
  var table = document.getElementById(tableId);
  if (!table) return;
  var tbody = table.getElementsByTagName("tbody")[0];
  var rows = Array.from(tbody.getElementsByTagName("tr"));
  for (var r = 0; r < rows.length; r++) {
    if (rows[r].dataset && rows[r].dataset.origIdx === undefined) {
      rows[r].dataset.origIdx = String(r);
    }
  }
  var ths = table.getElementsByTagName("th");
  var currentSortCol = table.getAttribute("data-sort-col");
  var currentSortDir = table.getAttribute("data-sort-dir");
  var firstDir = (defaultDir === "desc") ? "desc" : "asc";
  var direction;
  if (currentSortCol == columnIndex) {
    direction = (currentSortDir === "asc") ? "desc" : "asc";
  } else {
    direction = firstDir;
  }
  rows.sort(function(a, b) {
    var cellA = a.getElementsByTagName("td")[columnIndex];
    var cellB = b.getElementsByTagName("td")[columnIndex];
    var valA = cellA ? cellA.textContent.trim() : "";
    var valB = cellB ? cellB.textContent.trim() : "";
    var emptyA = (!valA || valA === "-");
    var emptyB = (!valB || valB === "-");
    if (emptyA && emptyB) return 0;
    if (emptyA) return 1;
    if (emptyB) return -1;
    var numA = parseFloat(valA); var numB = parseFloat(valB);
    var cmp = 0;
    if (!isNaN(numA) && !isNaN(numB)) cmp = direction === "asc" ? numA - numB : numB - numA;
    else cmp = direction === "asc" ? valA.localeCompare(valB) : valB.localeCompare(valA);
    if (cmp !== 0) return cmp;
    var idxA = a.dataset && a.dataset.origIdx !== undefined ? parseInt(a.dataset.origIdx, 10) : 0;
    var idxB = b.dataset && b.dataset.origIdx !== undefined ? parseInt(b.dataset.origIdx, 10) : 0;
    return direction === "asc" ? (idxA - idxB) : (idxB - idxA);
  });
  rows.forEach(function(row) { tbody.appendChild(row); });
  table.setAttribute("data-sort-col", columnIndex);
  table.setAttribute("data-sort-dir", direction);
  for (var i = 0; i < ths.length; i++) { ths[i].classList.remove("asc", "desc"); if (i == columnIndex) ths[i].classList.add(direction); }
}

// ==============================================================================
// RENDERIZADO DINAMICO (Team y Competition Hub)
// ==============================================================================
function hydrateTeamPageData(raw) {
  if (!raw || raw.v !== 2) return raw;
  const teamsMap = raw.teams || {};
  const compsMap = raw.comps || {};
  const stadiumsMap = raw.stadiums || {};
  const rawNames = raw.player_names || {};
  const playerNamesNorm = {};
  Object.keys(rawNames).forEach(pid => {
    const entry = rawNames[pid];
    if (Array.isArray(entry)) {
      if (entry.length === 2) {
        playerNamesNorm[pid] = { mk: entry[0], sq: entry[1], es: entry[1], en: entry[1] };
      } else {
        playerNamesNorm[pid] = { mk: entry[0] || pid, sq: entry[1] || entry[0] || pid, es: entry[2] || entry[0] || pid, en: entry[3] || entry[0] || pid };
      }
    } else if (entry && typeof entry === 'object') {
      playerNamesNorm[pid] = entry;
    }
  });
  const resolvePlayer = (pid) => playerNamesNorm[String(pid)] || { mk: String(pid || ''), sq: String(pid || ''), es: String(pid || ''), en: String(pid || '') };

  const cleanNullable = (v) => (v === null || v === undefined || typeof v === 'object') ? null : v;
  const roster_data = (raw.roster_data || []).map(r => {
    const pNames = resolvePlayer(r[0]);
    const cInfo = compsMap[r[3]] || ['', 0];
    return {
      id: r[0],
      competicion_temporada: r[1],
      category_key: r[2],
      competicion_id: r[3],
      CompeticionLang: cInfo[0],
      dorsal_principal: cleanNullable(r[4]),
      posicion_final_unificada: r[5],
      Played: r[6],
      Minutes: r[7],
      Goals: r[8],
      Yellows: r[9],
      Reds: r[10],
      PlayerName_mk: pNames.mk,
      PlayerName_sq: pNames.sq,
      PlayerName_es: pNames.es,
      PlayerName_en: pNames.en
    };
  });

  const matches_data = (raw.matches_data || []).map(m => {
    const homeT = teamsMap[m[7]] || ['', '', '', m[7]];
    const awayT = teamsMap[m[8]] || ['', '', '', m[8]];
    const cInfo = compsMap[m[3]] || ['', 0];
    const flags = Number(m[15]) || 0;
    return {
      id_partido: m[0],
      competicion_temporada: m[1],
      category_key: m[2],
      category_name: m[2],
      competicion_id: m[3],
      CompeticionLang: cInfo[0],
      es_copa: !!cInfo[1],
      jornada: m[4],
      fecha: m[5],
      hora: m[6],
      local_slug: homeT[3] || m[7],
      local: homeT[0],
      local_lang: homeT[1],
      home_logo_url: homeT[2],
      visitante_slug: awayT[3] || m[8],
      visitante: awayT[0],
      visitante_lang: awayT[1],
      away_logo_url: awayT[2],
      goles_local: cleanNullable(m[9]),
      goles_visitante: cleanNullable(m[10]),
      penales_local: cleanNullable(m[11]),
      penales_visitante: cleanNullable(m[12]),
      duracion_partido: cleanNullable(m[13]),
      estadio_lang: m[14] ? (stadiumsMap[m[14]] || '') : '',
      es_resultado_oficial: !!(flags & 1),
      es_cancelado: !!(flags & 2),
      es_programado: !!(flags & 4)
    };
  });

  const goals_data = (raw.goals_data || []).map(g => Array.isArray(g)
    ? { m: g[0], t: cleanNullable(g[1]), f: g[2], p: cleanNullable(g[3]), og: g[4] }
    : g
  );

  const shared_players = (raw.shared_players || []).map(s => Array.isArray(s)
    ? { cat: s[0], rival_slug: s[1], id: s[2], apps_team: s[3], goals_team: s[4], apps_rival: s[5], goals_rival: s[6] }
    : s
  );

  const rivals_recent_form = (raw.rivals_recent_form || []).map(f => {
    if (!Array.isArray(f)) return f;
    const oppT = teamsMap[f[10]] || ['', '', ''];
    return {
      cat: f[0],
      team_slug: f[1],
      id_partido: f[2],
      fecha: f[3],
      jornada: f[4],
      result: f[5],
      gf: f[6],
      ga: f[7],
      is_home: !!f[8],
      es_resultado_oficial: !!f[9],
      opp_lang: oppT[1]
    };
  });

  return {
    team_mk: raw.team_mk,
    team_slug: raw.team_slug,
    team_lang: raw.team_lang,
    team_logo_url: raw.team_logo_url,
    teams: teamsMap,
    roster_data,
    matches_data,
    goals_data,
    player_names: playerNamesNorm,
    shared_players,
    rivals_recent_form,
    translations: raw.translations || {}
  };
}

function initializeTeamProfilePage() {
  const dataEl = document.getElementById('team-page-data');
  if (!dataEl) return;
  const pageData = hydrateTeamPageData(JSON.parse(dataEl.textContent));
  const translationsByLang = pageData.translations || {};
  const getTeamTranslations = () => translationsByLang[currentLang] || translationsByLang.mk || translationsByLang.en || {};
  const getCompetitionId = (item) => {
    const explicitId = item.competicion_id || item['competicion_id.x'] || item['competicion_id.y'];
    if (explicitId) return String(explicitId);
    const compName = (item.competicion_nombre || '').trim();
    const season = (item.competicion_temporada || '').trim();
    if (compName && season) return `${compName}__${season}`;
    if (compName) return compName;
    return null;
  };
  let rosterSortColumn = 'dorsal_principal';
  let rosterSortDirection = 'asc';
  const rosterSeason = document.getElementById('roster-season-filter');
  const rosterCategory = document.getElementById('roster-category-filter');
  const rosterPillsContainer = document.getElementById('roster-competition-pills');
  const rosterTableContainer = document.getElementById('roster-table-container');
  const scheduleSeason = document.getElementById('schedule-season-filter');
  const scheduleCategory = document.getElementById('schedule-category-filter');
  const schedulePillsContainer = document.getElementById('schedule-competition-pills');
  const teamFormContainer = document.getElementById('team-form-container');
  const scheduleTableContainer = document.getElementById('schedule-table-container');
  const h2hCategory = document.getElementById('h2h-category-filter');
  const h2hCompGroup = document.getElementById('h2h-comp-group');
  const h2hCompPills = document.getElementById('h2h-comp-pills');
  const h2hVenuePills = document.getElementById('h2h-venue-pills');
  const h2hContentContainer = document.getElementById('h2h-content-container');

  let formWindowSize = 5;
  let h2hSelectedRival = '__ALL__';
  let h2hCompScope = 'all';
  let h2hVenueScope = 'all';
  let h2hSummarySortKey = 'played';
  let h2hSummarySortDir = 'desc';
  let h2hShowAllShared = false;
  let lastH2HStoryPayload = null;

  const CATEGORY_ORDER = {
    category_senior: 1,
    category_youth: 2,
    category_cadet: 3,
    category_pioneri: 4,
    category_mladi_pioneri: 5,
    category_petlinja: 6,
    category_pomali_petlinja: 7
  };

  const extractLangText = (htmlStr) => {
    if (!htmlStr) return '';
    const tmp = document.createElement('div');
    tmp.innerHTML = htmlStr;
    const sp = tmp.querySelector(`.lang-${currentLang}`)
      || (currentLang !== 'mk' ? tmp.querySelector('.lang-lat') : null)
      || tmp.querySelector('.lang-mk')
      || tmp.querySelector('.lang-en');
    return (sp ? sp.textContent : tmp.textContent || '').trim();
  };

  const getPlayerNameById = (pid) => {
    const map = pageData.player_names || {};
    const entry = map[String(pid)];
    if (!entry) return String(pid || '');
    return entry[currentLang] || entry.mk || entry.en || String(pid);
  };

  const normalizeField = (val) => {
    if (val === null || val === undefined) return '';
    const s = String(val).trim();
    return (s === '' || s.toUpperCase() === 'NA') ? '' : s;
  };
  const normalizeHora = (val) => {
    const s = normalizeField(val);
    return (s === '00:00' || s === '00:00:00') ? '' : s;
  };
  const parseDateMs = (dStr) => {
    const clean = normalizeField(dStr);
    if (!clean) return -Infinity;
    const parts = clean.split('.');
    if (parts.length !== 3) return -Infinity;
    const ms = Date.UTC(Number(parts[2]), Number(parts[1]) - 1, Number(parts[0]));
    return Number.isFinite(ms) ? ms : -Infinity;
  };
  const parseHoraSec = (hStr) => {
    const clean = normalizeHora(hStr);
    if (!clean) return Number.POSITIVE_INFINITY;
    const m = /^(\d{1,2}):(\d{2})/.exec(clean);
    if (!m) return Number.POSITIVE_INFINITY;
    return Number(m[1]) * 3600 + Number(m[2]) * 60;
  };
  const parseRoundOrder = (jVal) => {
    const s = normalizeField(jVal);
    const n = Number(s);
    return Number.isFinite(n) && /^\d+$/.test(s) ? n : Number.POSITIVE_INFINITY;
  };
  const compareMatchesAsc = (a, b) => {
    const da = parseDateMs(a.fecha);
    const db = parseDateMs(b.fecha);
    const fa = Number.isFinite(da) ? da : Number.POSITIVE_INFINITY;
    const fb = Number.isFinite(db) ? db : Number.POSITIVE_INFINITY;
    if (fa !== fb) return fa < fb ? -1 : 1;
    const ha = parseHoraSec(a.hora);
    const hb = parseHoraSec(b.hora);
    if (ha !== hb) return ha < hb ? -1 : 1;
    const ra = parseRoundOrder(a.jornada);
    const rb = parseRoundOrder(b.jornada);
    if (ra !== rb) return ra < rb ? -1 : 1;
    return (Number(a.id_partido) || 0) - (Number(b.id_partido) || 0);
  };
  const isPlayedMatch = (m) => {
    if (!m || !m.id_partido) return false;
    if (m.es_programado) return false;
    if (m.es_cancelado && !m.es_resultado_oficial) return false;
    const gl = Number(m.goles_local);
    const gv = Number(m.goles_visitante);
    return Number.isFinite(gl) && Number.isFinite(gv);
  };
  const getMatchOutcomeForClub = (m) => {
    const isHome = (m.local === pageData.team_mk) || (m.local_slug && m.local_slug === pageData.team_slug);
    const gl = Number(m.goles_local);
    const gv = Number(m.goles_visitante);
    const gf = isHome ? gl : gv;
    const ga = isHome ? gv : gl;
    const res = gf > ga ? 'W' : (gf < ga ? 'L' : 'D');
    return { isHome, gf, ga, res };
  };
  const decodeBaseMinute = (minVal) => {
    const m = Number(minVal);
    if (!Number.isFinite(m) || m <= 0) return null;
    if (m <= 120) return m;
    if (m >= 900 && m < 1000) return 90;
    if (m >= 800 && m < 900) return 80;
    if (m >= 600 && m < 700) return 60;
    if (m >= 450 && m < 500) return 45;
    if (m >= 400 && m < 450) return 40;
    if (m >= 300 && m < 350) return 30;
    return Math.floor(m / 10);
  };
  const getMinuteBucketsForDuration = (dur) => {
    const d = Number(dur);
    const u = currentLang === 'mk' ? '\u043c\u0438\u043d' : 'min';
    if (d === 60) {
      return [
        { label: `1-15 ${u}`, min: 1, max: 15 },
        { label: `16-30+ ${u}`, min: 16, max: 30 },
        { label: `31-45 ${u}`, min: 31, max: 45 },
        { label: `46-60+ ${u}`, min: 46, max: 999 }
      ];
    }
    if (d === 80) {
      return [
        { label: `1-20 ${u}`, min: 1, max: 20 },
        { label: `21-40+ ${u}`, min: 21, max: 40 },
        { label: `41-60 ${u}`, min: 41, max: 60 },
        { label: `61-80+ ${u}`, min: 61, max: 999 }
      ];
    }
    return [
      { label: `1-15 ${u}`, min: 1, max: 15 },
      { label: `16-30 ${u}`, min: 16, max: 30 },
      { label: `31-45+ ${u}`, min: 31, max: 45 },
      { label: `46-60 ${u}`, min: 46, max: 60 },
      { label: `61-75 ${u}`, min: 61, max: 75 },
      { label: `76-90+ ${u}`, min: 76, max: 999 }
    ];
  };
  const renderMiniFormChipsHtml = (items, t, basePath) => {
    const arr = Array.isArray(items) ? items.slice(-5) : [];
    const letterMap = { W: t.form_w || 'W', D: t.form_d || 'D', L: t.form_l || 'L' };
    let out = '<div class="form-chips">';
    arr.forEach((it) => {
      const code = it.result || it.res || 'D';
      const cls = `form-chip form-chip--${code.toLowerCase()}`;
      const oppName = it.opp_lang ? extractLangText(it.opp_lang) : (it.oppName || '');
      const suf = it.es_resultado_oficial ? '*' : '';
      const scoreTxt = `${it.gf}-${it.ga}${suf}`;
      const fTxt = normalizeField(it.fecha);
      const tip = `${fTxt ? fTxt + ' · ' : ''}${scoreTxt}${oppName ? ' vs ' + oppName : ''}`.replace(/"/g, '&quot;');
      if (it.id_partido) {
        out += `<a class="${cls}" href="${basePath}natprevari/${it.id_partido}.html" title="${tip}">${letterMap[code] || code}</a>`;
      } else {
        out += `<span class="${cls}" title="${tip}">${letterMap[code] || code}</span>`;
      }
    });
    for (let k = arr.length; k < 5; k++) {
      out += '<span class="form-chip form-chip--empty" aria-hidden="true">&#183;</span>';
    }
    out += '</div>';
    return out;
  };
  const activateTabById = (targetPanelId) => {
    const targetPanel = document.getElementById(targetPanelId);
    if (!targetPanel) return;
    document.querySelectorAll('.tab-panel').forEach(p => p.classList.remove('active'));
    targetPanel.classList.add('active');
    document.querySelectorAll('.tab-button-v4').forEach(b => {
      b.classList.toggle('active', b.dataset.tabTarget === targetPanelId);
    });
  };

  document.querySelectorAll('.tab-button-v4').forEach(button => {
    button.addEventListener('click', (event) => {
      const targetPanelId = event.currentTarget.dataset.tabTarget;
      document.querySelectorAll('.tab-panel').forEach(p => p.classList.remove('active'));
      document.getElementById(targetPanelId).classList.add('active');
      document.querySelectorAll('.tab-button-v4').forEach(b => b.classList.remove('active'));
      event.currentTarget.classList.add('active');
    });
  });

  if (rosterSeason) rosterSeason.addEventListener('change', updateRosterCategoryFilter);
  if (rosterCategory) rosterCategory.addEventListener('change', updateRosterCompetitionFilter);
  if (rosterPillsContainer) rosterPillsContainer.addEventListener('click', e => {
    const pill = e.target.closest('.competition-pill');
    if (pill) {
      rosterPillsContainer.querySelectorAll('.competition-pill').forEach(p => p.classList.remove('active'));
      pill.classList.add('active');
      updateRosterView();
    }
  });

  if (rosterTableContainer) rosterTableContainer.addEventListener('click', e => {
    const th = e.target.closest('th.sortable');
    if (!th) return;
    const key = th.dataset.sortKey;
    if (!key) return;
    if (rosterSortColumn === key) {
      rosterSortDirection = rosterSortDirection === 'asc' ? 'desc' : 'asc';
    } else {
      rosterSortColumn = key;
      rosterSortDirection = (key === 'dorsal_principal' || key === 'PlayerName') ? 'asc' : 'desc';
    }
    updateRosterView();
  });

  if (scheduleSeason) scheduleSeason.addEventListener('change', updateScheduleCategoryFilter);
  if (scheduleCategory) scheduleCategory.addEventListener('change', updateScheduleCompetitionFilter);
  if (schedulePillsContainer) schedulePillsContainer.addEventListener('click', e => {
    const pill = e.target.closest('.competition-pill');
    if (pill) {
      schedulePillsContainer.querySelectorAll('.competition-pill').forEach(p => p.classList.remove('active'));
      pill.classList.add('active');
      updateScheduleView();
    }
  });

  function updateRosterCategoryFilter() {
    const t = getTeamTranslations();
    const season = rosterSeason.value;
    const categories = [...new Set(pageData.roster_data.filter(p => p.competicion_temporada === season).map(p => JSON.stringify({ key: p.category_key })))].map(s => JSON.parse(s));
    const order = {"category_senior":1,"category_youth":2,"category_cadet":3,"category_pioneri":4,"category_mladi_pioneri":5,"category_petlinja":6,"category_pomali_petlinja":7};
    categories.sort((a, b) => (order[a.key] || 99) - (order[b.key] || 99));
    rosterCategory.innerHTML = '';
    categories.forEach(c => { rosterCategory.innerHTML += `<option value="${c.key}">${t[c.key] || c.key}</option>`; });
    updateRosterCompetitionFilter();
  }

  function updateRosterCompetitionFilter() {
    rosterPillsContainer.innerHTML = '';
    if(!rosterSeason.value || !rosterCategory.value) { updateRosterView(); return; }
    const season = rosterSeason.value; const category = rosterCategory.value;
    const competitions = [...new Set(pageData.roster_data
      .filter(p => p.competicion_temporada === season && p.category_key === category)
      .map(p => JSON.stringify({id: getCompetitionId(p), name: p.CompeticionLang || p.competicion_nombre})))
    ].map(s => JSON.parse(s)).filter(c => !!c.id);
    competitions.forEach(c => { rosterPillsContainer.innerHTML += `<button class="competition-pill" data-competition-id="${c.id}">${c.name}</button>`; });
    const firstPill = rosterPillsContainer.querySelector('.competition-pill');
    if (firstPill) firstPill.classList.add('active');
    updateRosterView();
  }

  function updateRosterView() {
    const t = getTeamTranslations();
    const activePill = rosterPillsContainer.querySelector('.competition-pill.active');
    if (!activePill) { rosterTableContainer.innerHTML = `<p style="text-align:center; padding: 20px;">${t.no_players_found}</p>`; return; }
    const season = rosterSeason.value; const category = rosterCategory.value; const competition = activePill.dataset.competitionId;
    let filteredData = pageData.roster_data.filter(p => p.competicion_temporada === season && p.category_key === category && getCompetitionId(p) === competition);
    if (filteredData.length === 0) { rosterTableContainer.innerHTML = `<p style="text-align:center; padding: 20px;">${t.no_players_found}</p>`; return; }
    const direction = rosterSortDirection === 'asc' ? 1 : -1;
    filteredData.sort((a, b) => {
      let valA, valB;
      if (rosterSortColumn === 'dorsal_principal') { valA = parseInt(a.dorsal_principal) || 999; valB = parseInt(b.dorsal_principal) || 999;
      } else if (rosterSortColumn === 'PlayerName') {
        const nameA = a[`PlayerName_${currentLang}`] || a.PlayerName_mk || '';
        const nameB = b[`PlayerName_${currentLang}`] || b.PlayerName_mk || '';
        return nameA.localeCompare(nameB, currentLang) * direction;
      } else { valA = parseInt(a[rosterSortColumn]) || 0; valB = parseInt(b[rosterSortColumn]) || 0; }
      return (valA - valB) * direction;
    });
    let html = `<div class="table-scroll-wrapper"><table class="player-roster-table"><thead><tr>
      <th class="sortable" data-sort-key="dorsal_principal" style="width:5%;">${t.col_dorsal}</th>
      <th class="sortable" data-sort-key="PlayerName">${t.col_player}</th>
      <th class="sortable" data-sort-key="Played" style="width:8%;">${t.col_apps}</th>
      <th class="sortable" data-sort-key="Minutes" style="width:8%;">${t.col_mins}</th>
      <th class="sortable" data-sort-key="Goals" style="width:8%;">${t.col_goals}</th>
      <th class="sortable" data-sort-key="Yellows" style="width:12%;">${t.col_cards}</th>
    </tr></thead><tbody>`;
    filteredData.forEach(player => {
      const position = t["position_" + player.posicion_final_unificada] || player.posicion_final_unificada || '';
      const playerName = player[`PlayerName_${currentLang}`] || player.PlayerName_mk || '';
      const playerURL = `${getBasePath()}igracki/${player.id}.html`;
      html += `<tr data-href="${playerURL}">
        <td>${player.dorsal_principal || '-'}</td>
        <td><div class="player-info-cell"><div class="player-name"><a href="${playerURL}" class="player-name-link">${playerName}</a></div><div class="player-position">${position}</div></div></td>
        <td style="text-align:center;">${player.Played || 0}</td><td style="text-align:center;">${player.Minutes || 0}</td>
        <td style="text-align:center;">${player.Goals || 0}</td>
        <td style="text-align:center;"><span class="card-icon-table yellow"></span> ${player.Yellows || 0}&nbsp;/&nbsp;<span class="card-icon-table red"></span> ${player.Reds || 0}</td>
      </tr>`;
    });
    html += '</tbody></table></div>';
    rosterTableContainer.innerHTML = html;
    const currentHeader = rosterTableContainer.querySelector(`[data-sort-key="${rosterSortColumn}"]`);
    if (currentHeader) currentHeader.classList.add(rosterSortDirection === 'asc' ? 'sort-asc' : 'sort-desc');
  }

  function updateScheduleCategoryFilter() {
    const t = getTeamTranslations();
    const season = scheduleSeason.value;
    const categories = [...new Set(pageData.matches_data.filter(m => m.competicion_temporada === season).map(m => JSON.stringify({key: m.category_key, name: m.category_name})))].map(s => JSON.parse(s));
    const order = {"category_senior":1,"category_youth":2,"category_cadet":3,"category_pioneri":4,"category_mladi_pioneri":5,"category_petlinja":6,"category_pomali_petlinja":7};
    categories.sort((a, b) => (order[a.key] || 99) - (order[b.key] || 99));
    scheduleCategory.innerHTML = '';
    categories.forEach(c => { scheduleCategory.innerHTML += `<option value="${c.key}">${t[c.key] || c.name}</option>`; });
    updateScheduleCompetitionFilter();
  }

  function updateScheduleCompetitionFilter() {
      const t = getTeamTranslations();
      schedulePillsContainer.innerHTML = '';
      if(!scheduleSeason.value || !scheduleCategory.value) { updateScheduleView(); return; }
      const season = scheduleSeason.value; const category = scheduleCategory.value;
      const competitions = [...new Set(pageData.matches_data
        .filter(m => m.competicion_temporada === season && m.category_key === category)
        .map(m => JSON.stringify({id: getCompetitionId(m), name: m.CompeticionLang})))
      ].map(s => JSON.parse(s)).filter(c => !!c.id);
      if (competitions.length > 1) {
        schedulePillsContainer.innerHTML += `<button class="competition-pill" data-competition-id="__ALL__">${t.form_all_competitions_cat || 'All in category'}</button>`;
      }
      competitions.forEach(c => { schedulePillsContainer.innerHTML += `<button class="competition-pill" data-competition-id="${c.id}">${c.name}</button>`; });
      const firstRealPill = schedulePillsContainer.querySelector('.competition-pill:not([data-competition-id="__ALL__"])') || schedulePillsContainer.querySelector('.competition-pill');
      if (firstRealPill) firstRealPill.classList.add('active');
      updateScheduleView();
  }

  function renderTeamFormAndStreaks(filteredMatches, category) {
    if (!teamFormContainer) return;
    const t = getTeamTranslations();
    const played = filteredMatches.filter(isPlayedMatch).sort(compareMatchesAsc);
    if (played.length === 0) {
      teamFormContainer.innerHTML = '';
      return;
    }

    const basePath = getBasePath();
    const letterMap = { W: t.form_w || 'W', D: t.form_d || 'D', L: t.form_l || 'L' };
    const sliceMatches = played.slice(-formWindowSize);

    // Calcular rachas actuales y mejores rachas
    let curType = getMatchOutcomeForClub(played[played.length - 1]).res;
    let curCount = 0;
    for (let i = played.length - 1; i >= 0; i--) {
      if (getMatchOutcomeForClub(played[i]).res === curType) curCount++;
      else break;
    }
    let curUnbeaten = 0;
    for (let i = played.length - 1; i >= 0; i--) {
      if (getMatchOutcomeForClub(played[i]).res !== 'L') curUnbeaten++;
      else break;
    }
    let curScoring = 0;
    for (let i = played.length - 1; i >= 0; i--) {
      if (getMatchOutcomeForClub(played[i]).gf > 0) curScoring++;
      else break;
    }
    let curCleanSheet = 0;
    for (let i = played.length - 1; i >= 0; i--) {
      if (getMatchOutcomeForClub(played[i]).ga === 0) curCleanSheet++;
      else break;
    }

    let bestWin = 0, runWin = 0;
    let bestUnbeaten = 0, runUnbeaten = 0;
    const split = { hw: 0, hd: 0, hl: 0, aw: 0, ad: 0, al: 0 };
    played.forEach(m => {
      const o = getMatchOutcomeForClub(m);
      if (o.res === 'W') { runWin++; if (runWin > bestWin) bestWin = runWin; } else { runWin = 0; }
      if (o.res !== 'L') { runUnbeaten++; if (runUnbeaten > bestUnbeaten) bestUnbeaten = runUnbeaten; } else { runUnbeaten = 0; }
      if (o.isHome) {
        if (o.res === 'W') split.hw++; else if (o.res === 'D') split.hd++; else split.hl++;
      } else {
        if (o.res === 'W') split.aw++; else if (o.res === 'D') split.ad++; else split.al++;
      }
    });

    let curStreakText = '';
    if (curType === 'W') curStreakText = `${curCount} ${t.form_wins_in_row || 'wins in a row'}`;
    else if (curType === 'D') curStreakText = `${curCount} ${t.form_draws_in_row || 'draws in a row'}`;
    else curStreakText = `${curCount} ${t.form_losses_in_row || 'losses in a row'}`;
    const curStreakSub = (curType !== 'L' && curUnbeaten > curCount) ? `${curUnbeaten} ${t.form_unbeaten_in_row || 'unbeaten'}` : '';

    const formWinCtrlHtml = played.length > 5
      ? `<div class="segmented-control" role="group">
          <button type="button" class="seg-btn team-form-win-btn${formWindowSize === 5 ? ' active' : ''}" data-win="5">${t.form_last_5 || 'Last 5'}</button>
          <button type="button" class="seg-btn team-form-win-btn${formWindowSize === 10 ? ' active' : ''}" data-win="10">${t.form_last_10 || 'Last 10'}</button>
        </div>`
      : '';

    let html = `<div class="team-form-card">
      <div class="team-form-header">
        <h4 class="team-form-title">${t.standings_form || 'Form'}</h4>
        ${formWinCtrlHtml}
      </div>
      <div class="team-form-strip">`;

    sliceMatches.forEach((m) => {
      const o = getMatchOutcomeForClub(m);
      const oppLogo = o.isHome ? m.away_logo_url : m.home_logo_url;
      const oppLangHtml = o.isHome ? m.visitante_lang : m.local_lang;
      const oppPlain = extractLangText(oppLangHtml);
      const venueTag = o.isHome ? (t.form_home_short || 'H') : (t.form_away_short || 'A');
      const suf = m.es_resultado_oficial ? '*' : '';
      const scoreTxt = `${o.gf}-${o.ga}${suf}`;
      const matchURL = `${basePath}natprevari/${m.id_partido}.html`;
      const fTxt = normalizeField(m.fecha);
      const tileTip = `${fTxt ? fTxt + ' · ' : ''}${oppPlain} · ${scoreTxt}`.replace(/"/g, '&quot;');
      html += `<a class="team-form-tile" href="${matchURL}" title="${tileTip}">
        <div class="team-form-tile-top">
          <span class="team-form-venue-badge">${venueTag}</span>
          <span class="form-chip form-chip--${o.res.toLowerCase()}">${letterMap[o.res]}</span>
        </div>
        <div class="team-form-tile-opp">
          <img src="${oppLogo}" class="team-form-tile-logo" loading="lazy" alt="">
          <span class="team-form-tile-score">${scoreTxt}</span>
        </div>
        <div class="team-form-tile-name">${oppPlain}</div>
      </a>`;
    });

    html += `</div><div class="team-streaks-grid">
      <div class="team-streak-kpi">
        <span class="team-streak-kpi-label">${t.form_current_streak || 'Current streak'}</span>
        <span class="team-streak-kpi-val">${curStreakText}</span>
        ${curStreakSub ? `<span class="team-streak-kpi-sub">${curStreakSub}</span>` : ''}
      </div>
      <div class="team-streak-kpi">
        <span class="team-streak-kpi-label">${t.form_best_win_streak || 'Best win streak'}</span>
        <span class="team-streak-kpi-val">${bestWin}</span>
        <span class="team-streak-kpi-sub">${t.form_best_unbeaten || 'Best unbeaten'}: ${bestUnbeaten}</span>
      </div>
      <div class="team-streak-kpi">
        <span class="team-streak-kpi-label">${curCleanSheet >= 2 ? (t.form_clean_sheet_streak || 'Clean sheets') : (t.form_scoring_streak || 'Scoring streak')}</span>
        <span class="team-streak-kpi-val">${curCleanSheet >= 2 ? curCleanSheet : curScoring}</span>
        <span class="team-streak-kpi-sub">${curCleanSheet >= 2 ? `${t.form_scoring_streak || 'Scoring'}: ${curScoring}` : `${t.form_clean_sheet_streak || 'Clean sheets'}: ${curCleanSheet}`}</span>
      </div>
      <div class="team-streak-kpi">
        <span class="team-streak-kpi-label">${t.form_home_away_split || 'Home / Away'}</span>
        <span class="team-streak-kpi-val">${t.form_home_short || 'H'} ${split.hw}-${split.hd}-${split.hl}</span>
        <span class="team-streak-kpi-sub">${t.form_away_short || 'A'} ${split.aw}-${split.ad}-${split.al}</span>
      </div>
    </div>`;

    // Radiografía de goles por tramos de minuto (adaptada a 60', 80' o 90')
    const goalsList = Array.isArray(pageData.goals_data) ? pageData.goals_data : [];
    const matchIdSet = new Set(played.map(m => String(m.id_partido)));
    const matchingGoals = goalsList.filter(g => matchIdSet.has(String(g.m)) && g.t !== null && g.t !== undefined);
    if (matchingGoals.length > 0) {
      let dur = 90;
      const sampleDur = played.find(m => Number(m.duracion_partido) > 0);
      if (sampleDur) dur = Number(sampleDur.duracion_partido);
      else if (category === 'category_cadet') dur = 60;
      else if (category === 'category_youth') dur = 80;

      const buckets = getMinuteBucketsForDuration(dur).map(b => ({ label: b.label, min: b.min, max: b.max, gf: 0, ga: 0 }));
      matchingGoals.forEach(g => {
        const bm = decodeBaseMinute(g.t);
        if (bm === null) return;
        const b = buckets.find(bk => bm >= bk.min && bm <= bk.max) || buckets[buckets.length - 1];
        if (Number(g.f) === 1) b.gf++; else b.ga++;
      });
      const maxBucket = Math.max(1, ...buckets.map(b => Math.max(b.gf, b.ga)));
      html += `<div class="goal-timing-block">
        <div class="goal-timing-header">
          <span class="goal-timing-title">${t.form_goal_timing || 'Goals by minute'}</span>
          <span class="goal-timing-legend">
            <span><span class="goal-timing-dot goal-timing-dot--for"></span>${t.form_goals_scored_label || 'Scored'}</span>
            <span><span class="goal-timing-dot goal-timing-dot--against"></span>${t.form_goals_conceded_label || 'Conceded'}</span>
          </span>
        </div>
        <div class="goal-timing-grid">`;
      buckets.forEach(b => {
        const pctFor = Math.round((b.gf / maxBucket) * 100);
        const pctAg = Math.round((b.ga / maxBucket) * 100);
        html += `<div class="goal-timing-bucket">
          <div class="goal-timing-bucket-label">${b.label}</div>
          <div class="goal-timing-bar-row"><div class="goal-timing-track"><div class="goal-timing-fill--for" style="width:${pctFor}%"></div></div><span class="goal-timing-num">${b.gf}</span></div>
          <div class="goal-timing-bar-row"><div class="goal-timing-track"><div class="goal-timing-fill--against" style="width:${pctAg}%"></div></div><span class="goal-timing-num">${b.ga}</span></div>
        </div>`;
      });
      html += '</div></div>';
    }

    html += '</div>';
    teamFormContainer.innerHTML = html;
  }

  if (teamFormContainer) {
    teamFormContainer.addEventListener('click', (e) => {
      const btn = e.target.closest('.team-form-win-btn');
      if (!btn) return;
      formWindowSize = Number(btn.dataset.win) === 10 ? 10 : 5;
      updateScheduleView();
    });
  }

  function updateScheduleView() {
    const t = getTeamTranslations();
    const activePill = schedulePillsContainer.querySelector('.competition-pill.active');
    if(!activePill) {
      if (teamFormContainer) teamFormContainer.innerHTML = '';
      scheduleTableContainer.innerHTML = `<p style="text-align:center; padding: 20px;">${t.no_matches_found}</p>`;
      return;
    }
    const season = scheduleSeason.value; const category = scheduleCategory.value; const competition = activePill.dataset.competitionId;
    let filteredMatches = pageData.matches_data.filter(m =>
      m.competicion_temporada === season &&
      m.category_key === category &&
      (competition === '__ALL__' || getCompetitionId(m) === competition)
    );
    if (filteredMatches.length === 0) {
      if (teamFormContainer) teamFormContainer.innerHTML = '';
      scheduleTableContainer.innerHTML = `<p style="text-align:center; padding: 20px;">${t.no_matches_found}</p>`;
      return;
    }
    renderTeamFormAndStreaks(filteredMatches, category);

    const undatedFutureMatches = [];
    const mainMatches = [];
    filteredMatches.forEach(match => {
      const isCancelledOnly = !!match.es_cancelado && !match.es_resultado_oficial;
      const isScheduled = !!match.es_programado;
      const cleanFecha = normalizeField(match.fecha);
      const cleanHora = normalizeHora(match.hora);
      if (isScheduled && !isCancelledOnly && !cleanFecha && !cleanHora) {
        undatedFutureMatches.push(match);
      } else {
        mainMatches.push(match);
      }
    });

    let html = '';

    if (undatedFutureMatches.length > 0) {
      undatedFutureMatches.sort((a, b) => {
        const ra = parseRoundOrder(a.jornada);
        const rb = parseRoundOrder(b.jornada);
        if (ra !== rb) return ra < rb ? -1 : 1;
        return (Number(a.id_partido) || 0) - (Number(b.id_partido) || 0);
      });
      const openAttr = mainMatches.length === 0 ? ' open' : '';
      const toggleLabel = t.future_undated_toggle || 'Upcoming fixtures (date TBD)';
      const roundPrefix = t.round_prefix_short || 'R';
      html += `<details class="team-future-undated"${openAttr}>
        <summary class="team-future-summary">
          <span class="team-future-summary-left">
            <span class="team-future-title">${toggleLabel}</span>
            <span class="team-future-count">${undatedFutureMatches.length}</span>
          </span>
          <svg class="team-future-chevron" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><polyline points="6 9 12 15 18 9"></polyline></svg>
        </summary>
        <div class="team-future-grid">`;
      undatedFutureMatches.forEach(match => {
        const jStr = normalizeField(match.jornada);
        const roundLabel = jStr ? (/^\d+$/.test(jStr) ? `${roundPrefix} ${jStr}` : jStr) : '-';
        html += `<div class="team-future-item">
          <span class="team-future-round">${roundLabel}</span>
          <div class="team-future-matchup">
            <span class="team-future-side team-future-home">${match.local_lang}<img src="${match.home_logo_url}" class="team-future-logo" loading="lazy"></span>
            <span class="team-future-vs">-</span>
            <span class="team-future-side team-future-away"><img src="${match.away_logo_url}" class="team-future-logo" loading="lazy">${match.visitante_lang}</span>
          </div>
        </div>`;
      });
      html += '</div></details>';
    }

    if (mainMatches.length > 0) {
      mainMatches.sort((a, b) => {
        const da = parseDateMs(a.fecha);
        const db = parseDateMs(b.fecha);
        if (da !== db) return db > da ? 1 : -1;
        const ra = parseRoundOrder(a.jornada);
        const rb = parseRoundOrder(b.jornada);
        const fa = Number.isFinite(ra) ? ra : -1;
        const fb = Number.isFinite(rb) ? rb : -1;
        if (fa !== fb) return fb > fa ? 1 : -1;
        return (Number(b.id_partido) || 0) - (Number(a.id_partido) || 0);
      });
      html += `<div class="match-list-container match-list--team"><div class="match-list-header"><div>${t.col_date}</div><div>${t.col_match}</div><div>${t.col_competition || 'Competition'}</div></div>`;
      mainMatches.forEach(match => {
          const isCancelled = !!match.es_cancelado;
          const isOfficial = !!match.es_resultado_oficial;
          const isScheduled = !!match.es_programado;
          const hasLink = match.id_partido && !isScheduled && (!isCancelled || isOfficial);
          const matchURL = hasLink ? `${getBasePath()}natprevari/${match.id_partido}.html` : '';
          const rowTag = hasLink ? 'a' : 'div';
          const hrefAttr = hasLink ? ` href="${matchURL}"` : '';
          const rowClass = (isCancelled && !isOfficial) ? 'match-list-row cancelled' : (hasLink ? 'match-list-row clickable-row' : 'match-list-row');
          const scoreSuffix = isOfficial ? '*' : '';
          const hasPen = match.penales_local !== null && match.penales_local !== undefined && typeof match.penales_local !== 'object'
            && match.penales_visitante !== null && match.penales_visitante !== undefined && typeof match.penales_visitante !== 'object'
            && String(match.penales_local).trim() !== '' && String(match.penales_visitante).trim() !== '';
          const penTxt = hasPen ? ` (${match.penales_local}-${match.penales_visitante})` : '';
          const cleanHora = normalizeHora(match.hora);
          const scoreText = (isCancelled && !isOfficial)
            ? t.match_cancelled
            : (isScheduled ? (cleanHora || '-') : `${match.goles_local}-${match.goles_visitante}${scoreSuffix}${penTxt}`);
          html += `<${rowTag} class="${rowClass}"${hrefAttr}>
            <div class="cell-date">${normalizeField(match.fecha) || '-'}</div>
            <div class="cell-match"><span class="team-home">${match.local_lang} <img src="${match.home_logo_url}" class="team-logo-small" loading="lazy"></span><span class="match-score">${scoreText}</span><span class="team-away"><img src="${match.away_logo_url}" class="team-logo-small" loading="lazy"> ${match.visitante_lang}</span></div>
            <div class="cell-competition">${match.CompeticionLang}</div></${rowTag}>`;
      });
      html += '</div>';
    }
    scheduleTableContainer.innerHTML = html;
  }

  // ========================================================================
  // PESTAÑA CARA A CARA POR CATEGORIA (DENTRO DEL PERFIL DE EQUIPO)
  // ========================================================================
  function categoryHasCupMatches(catKey) {
    return (pageData.matches_data || []).some(m =>
      m.category_key === catKey &&
      !!m.es_copa &&
      !(m.es_cancelado && !m.es_resultado_oficial)
    );
  }

  function renderH2HSubfilterPills(catKey) {
    const t = getTeamTranslations();
    const hasCup = catKey ? categoryHasCupMatches(catKey) : false;
    if (!hasCup && h2hCompScope !== 'all') {
      h2hCompScope = 'all';
    }
    if (h2hCompGroup) {
      h2hCompGroup.style.display = hasCup ? '' : 'none';
    }
    if (h2hCompPills) {
      if (hasCup) {
        const compOpts = [
          { id: 'all', label: t.h2h_comp_all || 'All' },
          { id: 'league', label: t.h2h_comp_league || 'League' },
          { id: 'cup', label: t.h2h_comp_cup || 'Cup' }
        ];
        h2hCompPills.innerHTML = compOpts.map(o =>
          `<button type="button" class="seg-btn${h2hCompScope === o.id ? ' active' : ''}" data-h2h-comp="${o.id}">${o.label}</button>`
        ).join('');
      } else {
        h2hCompPills.innerHTML = '';
      }
    }
    if (h2hVenuePills) {
      const venueOpts = [
        { id: 'all', label: t.h2h_venue_all || 'All' },
        { id: 'home', label: t.h2h_venue_home || 'Home' },
        { id: 'away', label: t.h2h_venue_away || 'Away' }
      ];
      h2hVenuePills.innerHTML = venueOpts.map(o =>
        `<button type="button" class="seg-btn${h2hVenueScope === o.id ? ' active' : ''}" data-h2h-venue="${o.id}">${o.label}</button>`
      ).join('');
    }
  }

  function populateH2HCategoryFilter(preserveSelected = true) {
    if (!h2hCategory) return;
    const t = getTeamTranslations();
    const prevVal = preserveSelected ? h2hCategory.value : '';
    const catKeys = [...new Set((pageData.matches_data || []).map(m => m.category_key).filter(Boolean))];
    catKeys.sort((a, b) => (CATEGORY_ORDER[a] || 99) - (CATEGORY_ORDER[b] || 99));
    h2hCategory.innerHTML = catKeys.map(k => `<option value="${k}">${t[k] || k}</option>`).join('');
    if (prevVal && catKeys.includes(prevVal)) {
      h2hCategory.value = prevVal;
    } else if (!preserveSelected) {
      h2hSelectedRival = '__ALL__';
    }
    updateH2HView();
  }

  function getOpponentInfoForMatch(m) {
    const isHome = (m.local === pageData.team_mk) || (m.local_slug && m.local_slug === pageData.team_slug);
    const rivalSlug = isHome ? m.visitante_slug : m.local_slug;
    const canonT = (pageData.teams && rivalSlug && pageData.teams[rivalSlug]) ? pageData.teams[rivalSlug] : null;
    return {
      isHome: isHome,
      rivalMk: canonT ? canonT[0] : (isHome ? m.visitante : m.local),
      rivalSlug: rivalSlug,
      rivalLang: canonT ? canonT[1] : (isHome ? m.visitante_lang : m.local_lang),
      rivalLogo: canonT ? canonT[2] : (isHome ? m.away_logo_url : m.home_logo_url)
    };
  }

  function filterH2HMatchesByCategory(catKey, includeScheduled = false) {
    return (pageData.matches_data || []).filter(m => {
      if (m.category_key !== catKey) return false;
      if (m.es_cancelado && !m.es_resultado_oficial) return false;
      if (h2hCompScope === 'cup' && !m.es_copa) return false;
      if (h2hCompScope === 'league' && m.es_copa) return false;
      const opp = getOpponentInfoForMatch(m);
      if (h2hVenueScope === 'home' && !opp.isHome) return false;
      if (h2hVenueScope === 'away' && opp.isHome) return false;
      if (!includeScheduled && !isPlayedMatch(m)) return false;
      return true;
    });
  }

  function updateH2HView() {
    if (!h2hContentContainer || !h2hCategory) return;
    const t = getTeamTranslations();
    const catKey = h2hCategory.value;
    renderH2HSubfilterPills(catKey);
    if (!catKey) {
      h2hContentContainer.innerHTML = `<p style="text-align:center; padding: 20px;">${t.h2h_no_matches || t.no_matches_found}</p>`;
      return;
    }

    const basePath = getBasePath();
    const selectedRival = h2hSelectedRival || '__ALL__';
    const playedCatMatches = filterH2HMatchesByCategory(catKey, false).sort(compareMatchesAsc);

    if (selectedRival === '__ALL__') {
      if (playedCatMatches.length === 0) {
        h2hContentContainer.innerHTML = `<p style="text-align:center; padding: 20px;">${t.h2h_no_matches || t.no_matches_found}</p>`;
        return;
      }
      const statsMap = new Map();
      playedCatMatches.forEach(m => {
        const opp = getOpponentInfoForMatch(m);
        if (!opp.rivalSlug) return;
        const o = getMatchOutcomeForClub(m);
        if (!statsMap.has(opp.rivalSlug)) {
          statsMap.set(opp.rivalSlug, {
            slug: opp.rivalSlug, lang: opp.rivalLang, logo: opp.rivalLogo,
            played: 0, w: 0, d: 0, l: 0, gf: 0, ga: 0, matches: []
          });
        }
        const s = statsMap.get(opp.rivalSlug);
        s.played++;
        if (o.res === 'W') s.w++; else if (o.res === 'D') s.d++; else s.l++;
        s.gf += o.gf;
        s.ga += o.ga;
        s.matches.push({ id_partido: m.id_partido, fecha: m.fecha, res: o.res, gf: o.gf, ga: o.ga, es_resultado_oficial: !!m.es_resultado_oficial, opp_lang: opp.rivalLang });
      });

      const rows = [...statsMap.values()].map(r => Object.assign(r, {
        winPct: r.played > 0 ? Math.round((r.w / r.played) * 100) : 0,
        gd: r.gf - r.ga
      }));

      const dir = h2hSummarySortDir === 'asc' ? 1 : -1;
      rows.sort((a, b) => {
        if (h2hSummarySortKey === 'name') return extractLangText(a.lang).localeCompare(extractLangText(b.lang), currentLang) * dir;
        if (a[h2hSummarySortKey] !== b[h2hSummarySortKey]) return (a[h2hSummarySortKey] - b[h2hSummarySortKey]) * dir;
        return b.played - a.played;
      });

      let html = `<div class="table-scroll-wrapper"><table class="h2h-summary-table"><thead><tr>
        <th class="h2h-col-rival sortable" data-h2h-sort="name">${t.h2h_opponent || 'Opponent'}</th>
        <th class="sortable" data-h2h-sort="played">${t.standings_p || 'P'}</th>
        <th class="sortable" data-h2h-sort="w">${t.standings_w || 'W'}</th>
        <th class="sortable" data-h2h-sort="d">${t.standings_d || 'D'}</th>
        <th class="sortable" data-h2h-sort="l">${t.standings_l || 'L'}</th>
        <th class="sortable" data-h2h-sort="gd">${t.h2h_goals_balance || 'Goals'}</th>
        <th class="sortable" data-h2h-sort="winPct">${t.h2h_win_pct || 'Win %'}</th>
        <th>${t.standings_form || 'Form'}</th>
      </tr></thead><tbody>`;

      rows.forEach(r => {
        html += `<tr class="h2h-summary-row" data-rival-slug="${r.slug}">
          <td><div class="h2h-rival-cell"><img src="${r.logo}" class="h2h-rival-logo" loading="lazy" alt=""><span>${r.lang}</span></div></td>
          <td>${r.played}</td>
          <td>${r.w}</td>
          <td>${r.d}</td>
          <td>${r.l}</td>
          <td>${r.gf}:${r.ga}</td>
          <td>${r.winPct}%</td>
          <td class="form-cell">${renderMiniFormChipsHtml(r.matches, t, basePath)}</td>
        </tr>`;
      });
      html += '</tbody></table></div>';
      h2hContentContainer.innerHTML = html;
      return;
    }

    // --- VISTA DETALLADA DE DUELO CONTRA UN RIVAL EN LA CATEGORIA ---
    const allVsRival = filterH2HMatchesByCategory(catKey, true).filter(m => getOpponentInfoForMatch(m).rivalSlug === selectedRival);
    const playedVsRival = allVsRival.filter(isPlayedMatch).sort(compareMatchesAsc);
    const upcomingVsRival = allVsRival.filter(m => !!m.es_programado).sort(compareMatchesAsc);

    const sampleMatch = allVsRival[0] || (pageData.matches_data || []).find(m => m.category_key === catKey && getOpponentInfoForMatch(m).rivalSlug === selectedRival);
    if (!sampleMatch) {
      h2hContentContainer.innerHTML = `<button type="button" class="h2h-back-btn" id="h2h-back-all-btn">${t.h2h_back_to_all || '← All opponents'}</button><p style="text-align:center; padding: 20px;">${t.h2h_no_matches || t.no_matches_found}</p>`;
      return;
    }
    const rivalMeta = getOpponentInfoForMatch(sampleMatch);

    let w = 0, d = 0, l = 0, gf = 0, ga = 0, csTeam = 0, csRival = 0;
    let hw = 0, hd = 0, hl = 0, aw = 0, ad = 0, al = 0;
    let bestWin = null, worstLoss = null;

    playedVsRival.forEach(m => {
      const o = getMatchOutcomeForClub(m);
      gf += o.gf; ga += o.ga;
      if (o.ga === 0) csTeam++;
      if (o.gf === 0) csRival++;
      if (o.res === 'W') {
        w++;
        if (o.isHome) hw++; else aw++;
        const diff = o.gf - o.ga;
        if (!bestWin || diff > bestWin.diff || (diff === bestWin.diff && o.gf > bestWin.gf)) {
          bestWin = { diff, gf: o.gf, ga: o.ga, m };
        }
      } else if (o.res === 'D') {
        d++;
        if (o.isHome) hd++; else ad++;
      } else {
        l++;
        if (o.isHome) hl++; else al++;
        const diff = o.ga - o.gf;
        if (!worstLoss || diff > worstLoss.diff || (diff === worstLoss.diff && o.ga > worstLoss.ga)) {
          worstLoss = { diff, gf: o.gf, ga: o.ga, m };
        }
      }
    });

    const totalPlayed = playedVsRival.length;
    const pctW = totalPlayed > 0 ? (w / totalPlayed) * 100 : 0;
    const pctD = totalPlayed > 0 ? (d / totalPlayed) * 100 : 0;
    const pctL = totalPlayed > 0 ? (l / totalPlayed) * 100 : 0;

    // Racha actual en el duelo
    let duelStreakText = '-';
    if (totalPlayed > 0) {
      const lastRes = getMatchOutcomeForClub(playedVsRival[totalPlayed - 1]).res;
      let cnt = 0;
      for (let i = totalPlayed - 1; i >= 0; i--) {
        if (getMatchOutcomeForClub(playedVsRival[i]).res === lastRes) cnt++; else break;
      }
      let unb = 0;
      for (let i = totalPlayed - 1; i >= 0; i--) {
        if (getMatchOutcomeForClub(playedVsRival[i]).res !== 'L') unb++; else break;
      }
      if (lastRes === 'W') duelStreakText = `${cnt} ${t.form_wins_in_row || 'wins in a row'}` + (unb > cnt ? ` (${unb} ${t.form_unbeaten_in_row || 'unbeaten'})` : '');
      else if (lastRes === 'D') duelStreakText = `${cnt} ${t.form_draws_in_row || 'draws in a row'}` + (unb > cnt ? ` (${unb} ${t.form_unbeaten_in_row || 'unbeaten'})` : '');
      else duelStreakText = `${cnt} ${t.form_losses_in_row || 'losses in a row'}`;
    }

    // Forma reciente en la categoría de ambos equipos
    const recentAll = Array.isArray(pageData.rivals_recent_form) ? pageData.rivals_recent_form : [];
    const teamRecent = recentAll.filter(r => r.cat === catKey && r.team_slug === pageData.team_slug);
    const rivalRecent = recentAll.filter(r => r.cat === catKey && r.team_slug === rivalMeta.rivalSlug);

    const teamNamePlain = extractLangText(pageData.team_lang);
    const rivalNamePlain = extractLangText(rivalMeta.rivalLang);
    const recentForStory = [...playedVsRival].reverse().slice(0, 5).map(m => {
      const suf = m.es_resultado_oficial ? '*' : '';
      return {
        date: normalizeField(m.fecha) || '',
        home: extractLangText(m.local_lang),
        away: extractLangText(m.visitante_lang),
        score: `${m.goles_local}:${m.goles_visitante}${suf}`
      };
    });
    const compLblStory = h2hCompScope === 'league' ? (t.h2h_comp_league || '') : (h2hCompScope === 'cup' ? (t.h2h_comp_cup || '') : '');
    const venueLblStory = h2hVenueScope === 'home' ? (t.h2h_venue_home || '') : (h2hVenueScope === 'away' ? (t.h2h_venue_away || '') : '');
    lastH2HStoryPayload = totalPlayed > 0 ? {
      slugA: pageData.team_slug,
      slugB: rivalMeta.rivalSlug,
      title: t.story_h2h_title || 'HEAD TO HEAD',
      subtitle: [t[catKey] || catKey, compLblStory, venueLblStory].filter(Boolean).join('  |  '),
      nameA: teamNamePlain,
      nameB: rivalNamePlain,
      logoUrlA: String(pageData.team_logo_url || '').replace('/Logos/64/', '/Logos/'),
      logoUrlB: String(rivalMeta.rivalLogo || '').replace('/Logos/64/', '/Logos/'),
      totalPlayed,
      matchesLabel: t.standings_p || 'MP',
      w,
      d,
      l,
      lblWins: t.h2h_wins || 'Wins',
      lblDraws: t.h2h_draws || 'Draws',
      lblLosses: t.h2h_losses || 'Losses',
      kpis: [
        { label: t.h2h_goals_balance || 'Goals', value: `${gf} : ${ga}` },
        { label: t.h2h_clean_sheets || 'Clean sheets', value: `${csTeam} : ${csRival}` },
        { label: t.h2h_biggest_win || 'Biggest win', value: bestWin ? `${bestWin.gf}-${bestWin.ga}` : '-' },
        { label: t.h2h_biggest_loss || 'Heaviest defeat', value: worstLoss ? `${worstLoss.gf}-${worstLoss.ga}` : '-' }
      ],
      recentTitle: t.h2h_match_history || 'Match history',
      recentMatches: recentForStory
    } : null;

    const h2hStoryBtnHtml = totalPlayed > 0
      ? `<button type="button" class="player-contribute-btn zf-action-btn h2h-story-btn" id="h2h-story-btn">${t.share_story_btn || 'Summary image'}</button>`
      : '';
    let html = `<div class="h2h-duel-toolbar">
      <button type="button" class="h2h-back-btn" id="h2h-back-all-btn">${t.h2h_back_to_all || '← All opponents'}</button>
      <div class="h2h-duel-actions">
        ${h2hStoryBtnHtml}
        <button type="button" class="player-contribute-btn zf-action-btn" id="h2h-copy-link-btn">${t.copy_link_btn || 'Copy link'}</button>
      </div>
    </div>`;

    // Próximo enfrentamiento programado (si existe)
    if (upcomingVsRival.length > 0) {
      const nxt = upcomingVsRival[0];
      const fStr = normalizeField(nxt.fecha) || '-';
      const hStr = normalizeHora(nxt.hora);
      const estStr = nxt.estadio_lang ? extractLangText(nxt.estadio_lang) : '';
      html += `<div class="h2h-upcoming-banner">
        <div>
          <div class="h2h-upcoming-label">${t.h2h_upcoming_match || 'Next meeting'}</div>
          <div class="h2h-upcoming-meta">${nxt.local_lang} vs ${nxt.visitante_lang}</div>
        </div>
        <div class="h2h-upcoming-meta">${fStr}${hStr ? ' · ' + hStr : ''}${estStr ? ' · ' + estStr : ''}</div>
      </div>`;
    }

    // Cabecera de duelo + barra tricolor
    html += `<div class="h2h-duel-card">
      <div class="h2h-duel-cat-badge">${t[catKey] || catKey}</div>
      <div class="h2h-duel-header">
        <div class="h2h-duel-side">
          <img src="${pageData.team_logo_url}" class="h2h-duel-logo" alt="">
          <span class="h2h-duel-team-name">${pageData.team_lang}</span>
          ${teamRecent.length > 0 ? `<div class="h2h-recent-form-block"><span class="h2h-recent-form-caption">${t.h2h_recent_form_cat || 'Recent form'}</span>${renderMiniFormChipsHtml(teamRecent, t, basePath)}</div>` : ''}
        </div>
        <div class="h2h-duel-center">
          <div class="h2h-big-stat"><span class="h2h-big-num h2h-big-num--w">${w}</span><span class="h2h-big-lbl">${t.h2h_wins || 'Wins'}</span></div>
          <div class="h2h-big-stat"><span class="h2h-big-num h2h-big-num--d">${d}</span><span class="h2h-big-lbl">${t.h2h_draws || 'Draws'}</span></div>
          <div class="h2h-big-stat"><span class="h2h-big-num h2h-big-num--l">${l}</span><span class="h2h-big-lbl">${t.h2h_losses || 'Losses'}</span></div>
        </div>
        <div class="h2h-duel-side">
          <img src="${String(rivalMeta.rivalLogo || '').replace('/Logos/64/', '/Logos/')}" class="h2h-duel-logo" width="50" height="50" decoding="async" alt="">
          <a class="h2h-duel-team-name" href="${basePath}timovi/${rivalMeta.rivalSlug}.html?tab=h2h&cat=${encodeURIComponent(catKey)}&rival=${encodeURIComponent(pageData.team_slug)}">${rivalMeta.rivalLang}</a>
          ${rivalRecent.length > 0 ? `<div class="h2h-recent-form-block"><span class="h2h-recent-form-caption">${t.h2h_recent_form_cat || 'Recent form'}</span>${renderMiniFormChipsHtml(rivalRecent, t, basePath)}</div>` : ''}
        </div>
      </div>
      ${totalPlayed > 0 ? `<div class="h2h-tug-bar">
        ${pctW > 0 ? `<div class="h2h-tug-seg--w" style="width:${pctW}%"></div>` : ''}
        ${pctD > 0 ? `<div class="h2h-tug-seg--d" style="width:${pctD}%"></div>` : ''}
        ${pctL > 0 ? `<div class="h2h-tug-seg--l" style="width:${pctL}%"></div>` : ''}
      </div>` : ''}
    </div>`;

    if (totalPlayed === 0) {
      html += `<p style="text-align:center; padding: 16px;">${t.h2h_no_matches || t.no_matches_found}</p>`;
      h2hContentContainer.innerHTML = html;
      return;
    }

    const avgGf = (gf / totalPlayed).toFixed(2);
    const avgGa = (ga / totalPlayed).toFixed(2);
    const bestWinHtml = bestWin
      ? `<a class="h2h-kpi-link" href="${basePath}natprevari/${bestWin.m.id_partido}.html">${bestWin.gf}-${bestWin.ga}${bestWin.m.es_resultado_oficial ? '*' : ''}</a><span class="h2h-kpi-sub">${normalizeField(bestWin.m.fecha)}</span>`
      : '<span class="h2h-kpi-value">-</span>';
    const worstLossHtml = worstLoss
      ? `<a class="h2h-kpi-link" href="${basePath}natprevari/${worstLoss.m.id_partido}.html">${worstLoss.gf}-${worstLoss.ga}${worstLoss.m.es_resultado_oficial ? '*' : ''}</a><span class="h2h-kpi-sub">${normalizeField(worstLoss.m.fecha)}</span>`
      : '<span class="h2h-kpi-value">-</span>';

    html += `<div class="h2h-kpi-grid">
      <div class="h2h-kpi-box">
        <span class="h2h-kpi-label">${t.h2h_goals_balance || 'Goals'}</span>
        <span class="h2h-kpi-value">${gf} : ${ga}</span>
        <span class="h2h-kpi-sub">${t.h2h_goals_per_match || 'Goals / match'}: ${avgGf} : ${avgGa}</span>
      </div>
      <div class="h2h-kpi-box">
        <span class="h2h-kpi-label">${t.form_home_away_split || 'Home / Away'}</span>
        <span class="h2h-kpi-value">${t.form_home_short || 'H'} ${hw}-${hd}-${hl}</span>
        <span class="h2h-kpi-sub">${t.form_away_short || 'A'} ${aw}-${ad}-${al}</span>
      </div>
      <div class="h2h-kpi-box">
        <span class="h2h-kpi-label">${t.h2h_clean_sheets || 'Clean sheets'}</span>
        <span class="h2h-kpi-value">${csTeam} : ${csRival}</span>
        <span class="h2h-kpi-sub">${t.h2h_current_h2h_streak || 'Duel streak'}: ${duelStreakText}</span>
      </div>
      <div class="h2h-kpi-box">
        <span class="h2h-kpi-label">${t.h2h_biggest_win || 'Biggest win'}</span>
        ${bestWinHtml}
      </div>
      <div class="h2h-kpi-box">
        <span class="h2h-kpi-label">${t.h2h_biggest_loss || 'Heaviest defeat'}</span>
        ${worstLossHtml}
      </div>
    </div>`;

    // Máximas goleadoras del duelo + Jugaron en ambos clubes
    const playedIds = new Set(playedVsRival.map(m => String(m.id_partido)));
    const scorerCounts = new Map();
    (pageData.goals_data || []).forEach(g => {
      if (!playedIds.has(String(g.m)) || Number(g.og) === 1 || !g.p) return;
      const pid = String(g.p);
      if (!scorerCounts.has(pid)) scorerCounts.set(pid, { id: pid, total: 0, forTeam: 0, forRival: 0 });
      const sc = scorerCounts.get(pid);
      sc.total++;
      if (Number(g.f) === 1) sc.forTeam++; else sc.forRival++;
    });
    const topScorers = [...scorerCounts.values()].sort((a, b) => b.total - a.total || b.forTeam - a.forTeam).slice(0, 5);
    const sharedAll = (pageData.shared_players || []).filter(sp => sp.cat === catKey && sp.rival_slug === rivalMeta.rivalSlug);
    const sharedList = h2hShowAllShared ? sharedAll : sharedAll.slice(0, 8);

    if (topScorers.length > 0 || sharedAll.length > 0) {
      html += '<div class="h2h-two-col">';
      if (topScorers.length > 0) {
        html += `<div class="h2h-list-card">
          <h4 class="h2h-list-title">${t.h2h_top_scorers || 'Top scorers'}</h4>
          <table class="h2h-mini-table">
            <thead><tr><th class="h2h-mt-name">${t.col_player || 'Player'}</th><th>${t.col_goals || 'Goals'}</th></tr></thead>
            <tbody>`;
        topScorers.forEach(sc => {
          const pName = getPlayerNameById(sc.id);
          const crestHtml = sc.forTeam > 0 && sc.forRival > 0
            ? `<img src="${pageData.team_logo_url}" class="h2h-mini-crest" alt=""><img src="${rivalMeta.rivalLogo}" class="h2h-mini-crest" alt="">`
            : `<img src="${sc.forTeam > 0 ? pageData.team_logo_url : rivalMeta.rivalLogo}" class="h2h-mini-crest" alt="">`;
          html += `<tr>
            <td class="h2h-mt-name"><span class="h2h-person-left">${crestHtml}<a class="h2h-person-name" href="${basePath}igracki/${sc.id}.html">${pName}</a></span></td>
            <td class="h2h-mt-num-strong">${sc.total}</td>
          </tr>`;
        });
        html += '</tbody></table></div>';
      }
      if (sharedAll.length > 0) {
        const appsHdr = t.col_apps || 'Apps';
        const goalsHdr = t.col_goals || 'Goals';
        const teamPlain = extractLangText(pageData.team_lang).replace(/"/g, '&quot;');
        const rivalPlain = extractLangText(rivalMeta.rivalLang).replace(/"/g, '&quot;');
        html += `<div class="h2h-list-card">
          <h4 class="h2h-list-title">${t.h2h_shared_players || 'Played for both clubs'}</h4>
          <table class="h2h-mini-table">
            <thead>
              <tr>
                <th rowspan="2" class="h2h-mt-name">${t.col_player || 'Player'}</th>
                <th colspan="2" class="h2h-mt-club h2h-mt-sep" title="${teamPlain}"><img src="${pageData.team_logo_url}" class="h2h-mini-crest" alt="${teamPlain}"></th>
                <th colspan="2" class="h2h-mt-club h2h-mt-sep" title="${rivalPlain}"><img src="${rivalMeta.rivalLogo}" class="h2h-mini-crest" alt="${rivalPlain}"></th>
              </tr>
              <tr>
                <th class="h2h-mt-sep">${appsHdr}</th>
                <th>${goalsHdr}</th>
                <th class="h2h-mt-sep">${appsHdr}</th>
                <th>${goalsHdr}</th>
              </tr>
            </thead>
            <tbody>`;
        sharedList.forEach(sp => {
          const pName = getPlayerNameById(sp.id);
          html += `<tr>
            <td class="h2h-mt-name"><a class="h2h-person-name" href="${basePath}igracki/${sp.id}.html">${pName}</a></td>
            <td class="h2h-mt-sep h2h-mt-num-strong">${sp.apps_team}</td>
            <td class="h2h-mt-num-muted">${sp.goals_team}</td>
            <td class="h2h-mt-sep h2h-mt-num-strong">${sp.apps_rival}</td>
            <td class="h2h-mt-num-muted">${sp.goals_rival}</td>
          </tr>`;
        });
        html += '</tbody></table>';
        if (sharedAll.length > 8 && !h2hShowAllShared) {
          html += `<button type="button" class="h2h-expand-link" id="h2h-show-all-shared-btn">${t.h2h_show_all_players || 'Show all'} (${sharedAll.length})</button>`;
        }
        html += '</div>';
      }
      html += '</div>';
    }

    // Historial cronológico completo (más reciente primero)
    const historyDesc = [...playedVsRival].reverse();
    html += `<h4 class="h2h-history-title">${t.h2h_match_history || 'Match history'} (${totalPlayed})</h4>`;
    html += `<div class="match-list-container match-list--team"><div class="match-list-header"><div>${t.col_date}</div><div>${t.col_match}</div><div>${t.col_competition || 'Competition'}</div></div>`;
    historyDesc.forEach(match => {
      const o = getMatchOutcomeForClub(match);
      const isOfficial = !!match.es_resultado_oficial;
      const suf = isOfficial ? '*' : '';
      const hasPen = match.penales_local !== null && match.penales_local !== undefined && typeof match.penales_local !== 'object'
        && match.penales_visitante !== null && match.penales_visitante !== undefined && typeof match.penales_visitante !== 'object'
        && String(match.penales_local).trim() !== '' && String(match.penales_visitante).trim() !== '';
      const penTxt = hasPen ? ` (${match.penales_local}-${match.penales_visitante})` : '';
      const scoreText = `${match.goles_local}-${match.goles_visitante}${suf}${penTxt}`;
      const matchURL = `${basePath}natprevari/${match.id_partido}.html`;
      const letterMap = { W: t.form_w || 'W', D: t.form_d || 'D', L: t.form_l || 'L' };
      html += `<a class="match-list-row clickable-row" href="${matchURL}">
        <div class="cell-date">${normalizeField(match.fecha) || '-'}</div>
        <div class="cell-match"><span class="team-home">${match.local_lang} <img src="${match.home_logo_url}" class="team-logo-small" loading="lazy"></span><span class="match-score">${scoreText}</span><span class="team-away"><img src="${match.away_logo_url}" class="team-logo-small" loading="lazy"> ${match.visitante_lang}</span></div>
        <div class="cell-competition" style="display:flex;align-items:center;justify-content:flex-end;gap:8px;"><span>${match.CompeticionLang}</span><span class="form-chip form-chip--${o.res.toLowerCase()}">${letterMap[o.res]}</span></div></a>`;
    });
    html += '</div>';
    h2hContentContainer.innerHTML = html;
  }

  if (h2hCategory) {
    h2hCategory.addEventListener('change', () => {
      h2hSelectedRival = '__ALL__';
      h2hShowAllShared = false;
      updateH2HView();
    });
  }
  if (h2hCompPills) {
    h2hCompPills.addEventListener('click', (e) => {
      const btn = e.target.closest('[data-h2h-comp]');
      if (!btn) return;
      h2hCompScope = btn.dataset.h2hComp;
      updateH2HView();
    });
  }
  if (h2hVenuePills) {
    h2hVenuePills.addEventListener('click', (e) => {
      const btn = e.target.closest('[data-h2h-venue]');
      if (!btn) return;
      h2hVenueScope = btn.dataset.h2hVenue;
      updateH2HView();
    });
  }
  if (h2hContentContainer) {
    h2hContentContainer.addEventListener('click', (e) => {
      if (e.target.closest('a')) return;
      const showAllBtn = e.target.closest('#h2h-show-all-shared-btn');
      if (showAllBtn) {
        h2hShowAllShared = true;
        updateH2HView();
        return;
      }
      const storyBtn = e.target.closest('#h2h-story-btn');
      if (storyBtn && lastH2HStoryPayload) {
        runSnapshotAction('shareClubH2HStorySnapshot', storyBtn, lastH2HStoryPayload);
        return;
      }
      const copyH2HBtn = e.target.closest('#h2h-copy-link-btn');
      if (copyH2HBtn) {
        const u = new URL(window.location.href);
        u.searchParams.set('lang', currentLang || 'mk');
        u.searchParams.set('tab', 'h2h');
        if (h2hCategory && h2hCategory.value) u.searchParams.set('cat', h2hCategory.value);
        if (h2hSelectedRival && h2hSelectedRival !== '__ALL__') u.searchParams.set('rival', h2hSelectedRival);
        const t = getTeamTranslations();
        copyUrlWithFeedback(u.toString(), copyH2HBtn, t.link_copied_msg || 'Copied');
        return;
      }
      const backBtn = e.target.closest('#h2h-back-all-btn');
      if (backBtn) {
        h2hSelectedRival = '__ALL__';
        h2hShowAllShared = false;
        updateH2HView();
        return;
      }
      const sortTh = e.target.closest('th[data-h2h-sort]');
      if (sortTh) {
        const key = sortTh.dataset.h2hSort;
        if (h2hSummarySortKey === key) h2hSummarySortDir = h2hSummarySortDir === 'asc' ? 'desc' : 'asc';
        else { h2hSummarySortKey = key; h2hSummarySortDir = key === 'name' ? 'asc' : 'desc'; }
        updateH2HView();
        return;
      }
      const rivalRow = e.target.closest('.h2h-summary-row[data-rival-slug]');
      if (rivalRow) {
        h2hSelectedRival = rivalRow.dataset.rivalSlug;
        h2hShowAllShared = false;
        updateH2HView();
      }
    });
  }

  function updateTeamLangViews() {
    if (rosterSeason && rosterSeason.options.length > 0) {
      const prevCat = rosterCategory ? rosterCategory.value : '';
      const prevComp = rosterPillsContainer && rosterPillsContainer.querySelector('.competition-pill.active')
        ? rosterPillsContainer.querySelector('.competition-pill.active').dataset.competitionId : '';
      updateRosterCategoryFilter();
      if (prevCat && rosterCategory && [...rosterCategory.options].some(o => o.value === prevCat)) {
        rosterCategory.value = prevCat;
        updateRosterCompetitionFilter();
        if (prevComp) {
          const targetPill = rosterPillsContainer.querySelector(`.competition-pill[data-competition-id="${prevComp}"]`);
          if (targetPill) {
            rosterPillsContainer.querySelectorAll('.competition-pill').forEach(p => p.classList.remove('active'));
            targetPill.classList.add('active');
            updateRosterView();
          }
        }
      }
    }
    if (scheduleSeason && scheduleSeason.options.length > 0) {
      const prevCat = scheduleCategory ? scheduleCategory.value : '';
      const prevComp = schedulePillsContainer && schedulePillsContainer.querySelector('.competition-pill.active')
        ? schedulePillsContainer.querySelector('.competition-pill.active').dataset.competitionId : '';
      updateScheduleCategoryFilter();
      if (prevCat && scheduleCategory && [...scheduleCategory.options].some(o => o.value === prevCat)) {
        scheduleCategory.value = prevCat;
        updateScheduleCompetitionFilter();
        if (prevComp) {
          const targetPill = schedulePillsContainer.querySelector(`.competition-pill[data-competition-id="${prevComp}"]`);
          if (targetPill) {
            schedulePillsContainer.querySelectorAll('.competition-pill').forEach(p => p.classList.remove('active'));
            targetPill.classList.add('active');
            updateScheduleView();
          }
        }
      }
    }
    populateH2HCategoryFilter(true);
  }

  if (rosterSeason && rosterSeason.options.length > 0) updateRosterCategoryFilter();
  if (scheduleSeason && scheduleSeason.options.length > 0) updateScheduleCategoryFilter();
  populateH2HCategoryFilter(false);

  // Filtro de categoría en la pestaña Trayectoria
  const historyPanelEl = document.getElementById('history-panel');
  if (historyPanelEl) {
    historyPanelEl.addEventListener('click', (e) => {
      const btn = e.target.closest('.history-cat-btn');
      if (!btn) return;
      const targetCat = btn.dataset.historyCat;
      historyPanelEl.querySelectorAll('.history-cat-btn').forEach(b => b.classList.toggle('active', b === btn));
      historyPanelEl.querySelectorAll('.history-cat-panel').forEach(p => p.classList.toggle('active', p.dataset.historyCat === targetCat));
    });
  }

  // Abrir directamente la pestaña Cara a cara o Trayectoria si llega por enlace
  try {
    const teamParams = new URLSearchParams(window.location.search);
    if (teamParams.get('tab') === 'h2h') {
      activateTabById('h2h-panel');
      const reqCat = teamParams.get('cat');
      const reqRival = teamParams.get('rival');
      if (reqCat && h2hCategory && [...h2hCategory.options].some(o => o.value === reqCat)) {
        h2hCategory.value = reqCat;
      }
      if (reqRival) {
        h2hSelectedRival = reqRival;
      }
      updateH2HView();
    } else if (teamParams.get('tab') === 'history' && historyPanelEl) {
      activateTabById('history-panel');
    }
  } catch (e) {}

  // Expose global functions for switchLanguage
  window.updateRosterView = updateRosterView;
  window.updateScheduleView = updateScheduleView;
  window.updateH2HView = updateH2HView;
  window.updateTeamLangViews = updateTeamLangViews;
}


function initializeCompetitionHub() {
  const dataEl = document.getElementById('competition-hub-data');
  if (!dataEl) return;
  const hubData = JSON.parse(dataEl.textContent);
  const t = hubData.translations;
  let currentRoundIndex = 0;
  const roundTitleEl = document.getElementById('comp-hub-round-title');
  const roundSelectEl = document.getElementById('comp-hub-round-select');
  const matchesContainerEl = document.getElementById('comp-hub-schedule-matches');
  const prevRoundBtn = document.getElementById('comp-hub-prev-round');
  const nextRoundBtn = document.getElementById('comp-hub-next-round');
  const statsTabsContainer = document.querySelector('.comp-hub-stats-tabs');
  const statsTabButtons = document.querySelectorAll('.comp-hub-tab-btn');
  const statsPanels = { goleadoras: document.getElementById('comp-hub-stats-content-goleadoras'), tarjetas: document.getElementById('comp-hub-stats-content-tarjetas'), porteras: document.getElementById('comp-hub-stats-content-porteras') };

  function getLocalizedRoundOptionText(htmlStr, lang) {
    if (!htmlStr) return '';
    const keepLat = lang !== 'mk';
    const stripped = String(htmlStr).replace(
      /<span[^>]*class="[^"]*\blang-(mk|sq|es|en|lat)\b[^"]*"[^>]*>[\s\S]*?<\/span>/gi,
      (full, code) => (code === lang || (keepLat && code === 'lat')) ? full : ''
    );
    const tmp = document.createElement('div');
    tmp.innerHTML = stripped;
    return (tmp.textContent || '').replace(/\s+/g, ' ').trim();
  }

  function syncHubRoundSelect() {
    if (!roundSelectEl) return;
    if (!Array.isArray(hubData.jornadas_data) || hubData.jornadas_data.length <= 1) {
      roundSelectEl.style.display = 'none';
      if (roundTitleEl) roundTitleEl.style.display = '';
      return;
    }
    roundSelectEl.innerHTML = hubData.jornadas_data.map((r, idx) => {
      const label = getLocalizedRoundOptionText(r.jornada_nombre || '', currentLang) || String(r.jornada_id_raw || idx + 1);
      return `<option value="${idx}">${escapeSearchHtml(label)}</option>`;
    }).join('');
    roundSelectEl.value = String(currentRoundIndex);
    roundSelectEl.style.display = '';
    if (roundTitleEl) roundTitleEl.style.display = 'none';
  }

  function renderScheduleRound(roundIndex) {
    const roundData = hubData.jornadas_data[roundIndex];
    if (!roundData) return;
    if (roundTitleEl) roundTitleEl.innerHTML = roundData.jornada_nombre;
    if (roundSelectEl && roundSelectEl.style.display !== 'none') {
      roundSelectEl.value = String(roundIndex);
    }
    prevRoundBtn.disabled = (roundIndex === 0);
    nextRoundBtn.disabled = (roundIndex === hubData.jornadas_data.length - 1);
    matchesContainerEl.innerHTML = '';
    if (roundData.partidos.length === 0) { matchesContainerEl.innerHTML = `<p class="comp-hub-no-matches">${t.no_matches_in_round}</p>`; return; }
    roundData.partidos.forEach(partido => {
      const isCancelled = !!partido.es_cancelado;
      const isOfficial = !!partido.es_resultado_oficial;
      const isScheduled = !!partido.es_programado;
      const hasLink = partido.id_partido && (!isCancelled || isOfficial) && (!isScheduled || !!partido.has_page);
      const matchLink = hasLink ? `${getBasePath()}natprevari/${partido.id_partido}.html` : 'javascript:void(0)';
      const wrapperTag = hasLink ? 'a' : 'div';
      const hrefAttr = hasLink ? `href="${matchLink}"` : '';
      const isClickable = hasLink ? 'clickable' : '';
      const scoreText = (isCancelled && !isOfficial) ? t.match_cancelled : (partido.resultado ? partido.resultado : '-');
      const stadiumLabel = String(t.stadium || '').replace(/>\s+</g, '><').trim();
      const stadiumInfo = partido.lugar_lang ? `<div class="comp-hub-match-stadium">${stadiumLabel}: ${partido.lugar_lang}</div>` : '';
      const dateInfo = partido.fecha ? `<div class="comp-hub-match-date">${partido.fecha}</div>` : '';
      const h2hShortcut = (!hasLink && isScheduled && partido.local_slug && partido.visitante_slug)
        ? `<a class="comp-hub-h2h-link" href="${getBasePath()}timovi/${partido.local_slug}.html?tab=h2h&cat=${encodeURIComponent(hubData.category_key || 'category_senior')}&rival=${encodeURIComponent(partido.visitante_slug)}">${t.h2h_label || 'H2H'}</a>`
        : '';
      matchesContainerEl.innerHTML += `<${wrapperTag} class="comp-hub-match-row ${isClickable}" ${hrefAttr}><div class="comp-hub-match-time">${dateInfo} ${stadiumInfo} ${h2hShortcut}</div><div class="comp-hub-match-teams"><span class="comp-hub-team-home">${partido.local_lang} <img src="${partido.local_logo_path}" class="comp-hub-team-logo" loading="lazy"></span><span class="comp-hub-match-score">${scoreText}</span><span class="comp-hub-team-away"><img src="${partido.visitante_logo_path}" class="comp-hub-team-logo" loading="lazy"> ${partido.visitante_lang}</span></div></${wrapperTag}>`;
    });
  }

  function renderStatsTable(tabName) {
    let data, container, html;
    switch (tabName) {
      case 'goleadoras': data = hubData.stats_goleadoras; container = statsPanels.goleadoras;
        html = `<div class="comp-hub-stats-list">`;
        if (data.length > 0) { data.forEach(item => { html += `<div class="comp-hub-stat-row"><span class="stat-pos">${item.Pos}</span><div class="stat-player-team"><a class="stat-player" href="${item.link_jugadora}">${item.PlayerName}</a><a class="stat-team" href="${item.link_equipo}">${item.TeamName}</a></div><span class="stat-value">${item.Goals}</span></div>`; }); html += `</div><a class="comp-hub-see-all-link stats-see-all" href="${hubData.links.goleadoras}">${t.see_all} ></a>`; }
        else html = `<p class="comp-hub-no-stats">${t.no_matches_in_round}</p>`;
        container.innerHTML = html; break;
      case 'tarjetas': data = hubData.stats_tarjetas; container = statsPanels.tarjetas;
        html = `<div class="comp-hub-stats-list">`;
        if (data.length > 0) { data.forEach(item => { html += `<div class="comp-hub-stat-row"><span class="stat-pos">${item.Pos}</span><div class="stat-player-team"><a class="stat-player" href="${item.link_jugadora}">${item.PlayerName}</a><a class="stat-team" href="${item.link_equipo}">${item.TeamName}</a></div><span class="stat-value cards"><span class="card-icon-table yellow"></span> ${item.YellowCards} <span class="card-icon-table red"></span> ${item.RedCards}</span></div>`; }); html += `</div><a class="comp-hub-see-all-link stats-see-all" href="${hubData.links.tarjetas}">${t.see_all} ></a>`; }
        else html = `<p class="comp-hub-no-stats">${t.no_matches_in_round}</p>`;
        container.innerHTML = html; break;
      case 'porteras': data = hubData.stats_porteras; container = statsPanels.porteras;
        html = `<div class="comp-hub-stats-list">`;
        if (data.length > 0) { data.forEach(item => { html += `<div class="comp-hub-stat-row"><span class="stat-pos">${item.Pos}</span><div class="stat-player-team"><a class="stat-player" href="${item.link_jugadora}">${item.PlayerName}</a><a class="stat-team" href="${item.link_equipo}">${item.TeamName}</a></div><span class="stat-value">${parseFloat(item.GA90).toFixed(2)}</span></div>`; }); html += `</div><a class="comp-hub-see-all-link stats-see-all" href="${hubData.links.porteras}">${t.see_all} ></a>`; }
        else html = `<p class="comp-hub-no-stats">${t.no_matches_in_round}</p>`;
        container.innerHTML = html; break;
    }
  }

  prevRoundBtn.addEventListener('click', () => { if (currentRoundIndex > 0) { currentRoundIndex--; window.currentRoundIndex = currentRoundIndex; renderScheduleRound(currentRoundIndex); } });
  nextRoundBtn.addEventListener('click', () => { if (currentRoundIndex < hubData.jornadas_data.length - 1) { currentRoundIndex++; window.currentRoundIndex = currentRoundIndex; renderScheduleRound(currentRoundIndex); } });
  if (roundSelectEl) {
    roundSelectEl.addEventListener('change', () => {
      const idx = parseInt(roundSelectEl.value, 10);
      if (!isNaN(idx) && idx >= 0 && idx < hubData.jornadas_data.length) {
        currentRoundIndex = idx;
        window.currentRoundIndex = currentRoundIndex;
        renderScheduleRound(currentRoundIndex);
      }
    });
  }
  if (statsTabsContainer) {
    statsTabsContainer.addEventListener('click', (e) => {
      const targetButton = e.target.closest('.comp-hub-tab-btn');
      if (!targetButton) return;
      const tabName = targetButton.dataset.tab;
      statsTabButtons.forEach(btn => btn.classList.remove('active'));
      Object.values(statsPanels).forEach(panel => panel.classList.remove('active'));
      targetButton.classList.add('active');
      if (statsPanels[tabName]) statsPanels[tabName].classList.add('active');
      renderStatsTable(tabName);
    });
  }
  function resolveDefaultRoundRaw(data, refDateOverride) {
    const rounds = Array.isArray(data && data.jornadas_data) ? data.jornadas_data : [];
    if (rounds.length === 0) return data ? data.jornada_por_defecto_raw : null;

    const toEpochDayYmd = (ymd) => {
      const m = /^(\d{4})-(\d{2})-(\d{2})$/.exec(String(ymd || '').trim());
      if (!m) return null;
      return Math.floor(Date.UTC(Number(m[1]), Number(m[2]) - 1, Number(m[3])) / 86400000);
    };
    const toEpochDayDmy = (dmy) => {
      const m = /^(\d{2})\.(\d{2})\.(\d{4})$/.exec(String(dmy || '').trim());
      if (!m) return null;
      return Math.floor(Date.UTC(Number(m[3]), Number(m[2]) - 1, Number(m[1])) / 86400000);
    };

    let todayDay = null;
    try {
      if (refDateOverride) {
        todayDay = toEpochDayYmd(refDateOverride);
      } else {
        const skopjeYmd = new Intl.DateTimeFormat('en-CA', {
          timeZone: 'Europe/Skopje',
          year: 'numeric',
          month: '2-digit',
          day: '2-digit'
        }).format(new Date());
        todayDay = toEpochDayYmd(skopjeYmd);
      }
    } catch (e) {
      todayDay = null;
    }
    if (todayDay === null) return data.jornada_por_defecto_raw;

    const summary = rounds.map((r) => {
      const matches = Array.isArray(r.partidos) ? r.partidos : [];
      let nValid = 0;
      let nPlayed = 0;
      let nSched = 0;
      let minFechaProg = null;
      let maxFechaProg = null;
      let minFechaPlayed = null;
      let maxFechaPlayed = null;

      matches.forEach((p) => {
        const isCancelledOnly = !!p.es_cancelado && !p.es_resultado_oficial;
        const isScheduled = !!p.es_programado;
        const isPlaceholder = !p.id_partido;
        const hasScore = typeof p.resultado === 'string' && /\d+\s*-\s*\d+/.test(p.resultado);
        const isPlayed = !isPlaceholder && !isScheduled && !isCancelledOnly && hasScore;
        const dayVal = toEpochDayDmy(p.fecha);

        if (!isCancelledOnly) nValid++;
        if (isPlayed) {
          nPlayed++;
          if (dayVal !== null) {
            if (minFechaPlayed === null || dayVal < minFechaPlayed) minFechaPlayed = dayVal;
            if (maxFechaPlayed === null || dayVal > maxFechaPlayed) maxFechaPlayed = dayVal;
          }
        }
        if (isScheduled && !isCancelledOnly) {
          nSched++;
          if (dayVal !== null) {
            if (minFechaProg === null || dayVal < minFechaProg) minFechaProg = dayVal;
            if (maxFechaProg === null || dayVal > maxFechaProg) maxFechaProg = dayVal;
          }
        }
      });

      let minFechaInicio = minFechaProg;
      if (minFechaInicio !== null && minFechaPlayed !== null && maxFechaPlayed !== null && maxFechaPlayed >= (todayDay - 3)) {
        if (minFechaPlayed < minFechaInicio) minFechaInicio = minFechaPlayed;
      }

      return {
        idRaw: r.jornada_id_raw,
        nValid: nValid,
        nPlayed: nPlayed,
        nSched: nSched,
        minFechaProg: minFechaProg,
        maxFechaProg: maxFechaProg,
        minFechaInicio: minFechaInicio
      };
    });

    let idxPrev = -1;
    let idxPrevAny = -1;
    for (let i = 0; i < summary.length; i++) {
      const s = summary[i];
      if (s.nPlayed > 0) {
        idxPrevAny = i;
        if (s.nPlayed >= Math.ceil(s.nValid / 2)) {
          idxPrev = i;
        }
      }
    }
    if (idxPrev === -1) idxPrev = idxPrevAny;

    let idxNext = -1;
    const startSearch = idxPrev === -1 ? 0 : idxPrev + 1;
    for (let i = startSearch; i < summary.length; i++) {
      const s = summary[i];
      if (s.nSched > 0 && s.minFechaProg !== null && s.maxFechaProg >= (todayDay - 3)) {
        idxNext = i;
        break;
      }
    }

    if (idxPrev === -1) {
      return idxNext !== -1 ? summary[idxNext].idRaw : summary[0].idRaw;
    }
    if (idxNext === -1) {
      return summary[idxPrev].idRaw;
    }

    const deltaDays = summary[idxNext].minFechaInicio - todayDay;
    if (deltaDays <= 2) {
      return summary[idxNext].idRaw;
    }
    return summary[idxPrev].idRaw;
  }

  const defaultRoundRaw = resolveDefaultRoundRaw(hubData) || hubData.jornada_por_defecto_raw;
  let initialIndex = 0;
  if (defaultRoundRaw) { const foundIndex = hubData.jornadas_data.findIndex(j => j.jornada_id_raw === defaultRoundRaw); if (foundIndex !== -1) initialIndex = foundIndex; }
  currentRoundIndex = initialIndex;
  window.currentRoundIndex = currentRoundIndex; // Store globally for switchLanguage
  window.syncHubRoundSelect = syncHubRoundSelect;
  window.renderScheduleRound = renderScheduleRound;
  syncHubRoundSelect();
  window.renderStatsTable = renderStatsTable;
  window.hubData = hubData; // Expose for snapshot
  window.resolveDefaultRoundRaw = resolveDefaultRoundRaw;
  renderScheduleRound(currentRoundIndex);
  renderStatsTable('goleadoras');

  const shareBtn = document.getElementById('comp-hub-share-btn');
  if (shareBtn) {
    shareBtn.addEventListener('click', () => runSnapshotAction('shareRoundSnapshot', shareBtn, hubData, currentRoundIndex, shareBtn));
  }

}

function syncSelectOptionLabels(langCode) {
  document.querySelectorAll('option[data-i18n-labels]').forEach((opt) => {
    try {
      const map = JSON.parse(opt.getAttribute('data-i18n-labels') || '{}');
      if (map && (map[langCode] || map.mk)) {
        opt.textContent = map[langCode] || map.mk;
      }
    } catch (_e) {}
  });
}

function initializeCalendarSubscribeMenus() {
  const menus = document.querySelectorAll('.cal-sub-menu');
  if (!menus.length) return;
  document.addEventListener('click', (ev) => {
    menus.forEach((m) => {
      if (m.open && !m.contains(ev.target)) m.open = false;
    });
  });
  document.querySelectorAll('.cal-sub-copy').forEach((btn) => {
    btn.addEventListener('click', async () => {
      const url = btn.getAttribute('data-cal-url') || '';
      if (!url) return;
      try {
        if (navigator.clipboard && navigator.clipboard.writeText) {
          await navigator.clipboard.writeText(url);
        } else {
          const ta = document.createElement('textarea');
          ta.value = url;
          document.body.appendChild(ta);
          ta.select();
          document.execCommand('copy');
          document.body.removeChild(ta);
        }
        btn.classList.add('is-copied');
        const prev = btn.dataset.origHtml || btn.innerHTML;
        btn.dataset.origHtml = prev;
        const okMap = { mk: '✓ Копирано!', sq: '✓ U kopjua!', es: '✓ ¡Enlace copiado!', en: '✓ Copied!' };
        btn.textContent = okMap[currentLang] || okMap.en;
        setTimeout(() => {
          btn.classList.remove('is-copied');
          btn.innerHTML = prev;
        }, 1800);
      } catch (_e) {}
    });
  });
}

function initializeAgendaWidgets() {
  const todayYmd = (() => {
    const d = new Date();
    const y = d.getFullYear();
    const m = String(d.getMonth() + 1).padStart(2, '0');
    const day = String(d.getDate()).padStart(2, '0');
    return `${y}-${m}-${day}`;
  })();
  const addDaysYmd = (ymd, delta) => {
    const [y, m, d] = ymd.split('-').map(Number);
    const dt = new Date(Date.UTC(y, m - 1, d + delta));
    return dt.toISOString().slice(0, 10);
  };

  // 1. Homepage upcoming strip: show matches from yesterday through next 10 days (or next upcoming window)
  const homeList = document.getElementById('home-agenda-list');
  if (homeList) {
    const rows = Array.from(homeList.querySelectorAll('.agenda-match-row'));
    const minKeep = addDaysYmd(todayYmd, -1);
    const futureRows = rows.filter((r) => (r.dataset.ymd || '') >= minKeep);
    const sourceRows = futureRows.length ? futureRows : rows;
    const firstYmd = sourceRows.length ? (sourceRows[0].dataset.ymd || '') : '';
    const windowEnd = firstYmd ? addDaysYmd(firstYmd, 7) : '';
    let shown = 0;
    rows.forEach((r) => {
      const ymd = r.dataset.ymd || '';
      const inWin = ymd >= minKeep && (!windowEnd || ymd <= windowEnd);
      const keep = (futureRows.length ? inWin : true) && shown < 8;
      r.style.display = keep ? '' : 'none';
      if (keep) shown += 1;
    });
  }

  // 2. Dedicated raspored.html filters (competition pills + All / This week toggle)
  const page = document.getElementById('agenda-page');
  if (!page) return;
  let activeComp = 'all';
  let activeWin = 'all';

  function applyAgendaFilters() {
    const minWeek = addDaysYmd(todayYmd, -1);
    const maxWeek = addDaysYmd(todayYmd, 7);

    page.querySelectorAll('.agenda-day-group').forEach((grp) => {
      const isTbc = grp.classList.contains('agenda-tbc-group');
      const grpYmd = grp.dataset.ymd || '';
      let visibleInGrp = 0;
      grp.querySelectorAll('.agenda-match-row').forEach((row) => {
        const compOk = activeComp === 'all' || row.dataset.compId === activeComp;
        const winOk = activeWin === 'all' || (!isTbc && grpYmd >= minWeek && grpYmd <= maxWeek);
        const show = compOk && winOk;
        row.style.display = show ? '' : 'none';
        if (show) visibleInGrp += 1;
      });
      grp.style.display = visibleInGrp > 0 ? '' : 'none';
    });

    const tbcSec = page.querySelector('.agenda-tbc-section');
    if (tbcSec) {
      const anyTbc = Array.from(tbcSec.querySelectorAll('.agenda-tbc-group')).some((g) => g.style.display !== 'none');
      tbcSec.style.display = anyTbc ? '' : 'none';
    }
  }

  page.querySelectorAll('.agenda-comp-btn').forEach((btn) => {
    btn.addEventListener('click', () => {
      activeComp = btn.dataset.agendaComp || 'all';
      page.querySelectorAll('.agenda-comp-btn').forEach((b) => b.classList.toggle('active', b === btn));
      applyAgendaFilters();
    });
  });

  page.querySelectorAll('[data-agenda-window]').forEach((btn) => {
    btn.addEventListener('click', () => {
      activeWin = btn.dataset.agendaWindow || 'all';
      page.querySelectorAll('[data-agenda-window]').forEach((b) => b.classList.toggle('active', b === btn));
      applyAgendaFilters();
    });
  });
}

function initializeProfileHistoryFilters() {
  document.querySelectorAll('.sp-history-section').forEach((sec) => {
    const seasonSel = sec.querySelector('.sp-hist-season-filter');
    const catSel = sec.querySelector('.sp-hist-cat-filter');
    const badge = sec.querySelector('.sp-hist-count-badge');
    if (!seasonSel && !catSel) return;
    const summaryRows = Array.from(sec.querySelectorAll('tbody > tr.summary-row'));

    function applyFilter() {
      const sVal = seasonSel ? seasonSel.value : 'all';
      const cVal = catSel ? catSel.value : 'all';
      let visibleMatches = 0;
      let totalMatches = 0;
      summaryRows.forEach((tr) => {
        const mCnt = parseInt(tr.dataset.matches || '0', 10) || 0;
        totalMatches += mCnt;
        const ok = (sVal === 'all' || tr.dataset.season === sVal) && (cVal === 'all' || tr.dataset.cat === cVal);
        tr.style.display = ok ? '' : 'none';
        const detId = tr.dataset.detailsId;
        const detRow = detId ? document.getElementById(detId) : null;
        if (detRow && !ok) {
          detRow.classList.remove('open');
          detRow.style.display = 'none';
        } else if (detRow) {
          detRow.style.display = '';
        }
        if (ok) visibleMatches += mCnt;
      });
      if (badge) {
        badge.textContent = (sVal === 'all' && cVal === 'all') ? '' : `${visibleMatches} / ${totalMatches}`;
      }
    }

    if (seasonSel) seasonSel.addEventListener('change', applyFilter);
    if (catSel) catSel.addEventListener('change', applyFilter);
    syncSelectOptionLabels(currentLang);
  });
}

function initializeBumpCharts() {
  document.querySelectorAll('.bump-chart-card').forEach((card) => {
    let lockedSlug = null;
    const setActive = (slug) => {
      card.classList.toggle('has-active', Boolean(slug));
      card.querySelectorAll('[data-bump-team]').forEach((el) => {
        const match = Boolean(slug) && el.getAttribute('data-bump-team') === slug;
        el.classList.toggle('is-active', match);
        if (match && el.tagName.toLowerCase() === 'g' && el.parentNode) {
          el.parentNode.appendChild(el);
        }
      });
    };
    card.addEventListener('click', (e) => {
      const target = e.target.closest('[data-bump-team]');
      if (!target) {
        if (lockedSlug) {
          lockedSlug = null;
          setActive(null);
        }
        return;
      }
      const slug = target.getAttribute('data-bump-team');
      lockedSlug = lockedSlug === slug ? null : slug;
      setActive(lockedSlug);
    });
    card.addEventListener('mouseover', (e) => {
      if (lockedSlug) return;
      const target = e.target.closest('[data-bump-team]');
      if (target) setActive(target.getAttribute('data-bump-team'));
    });
    card.addEventListener('mouseleave', () => {
      if (!lockedSlug) setActive(null);
    });
  });
}

function initializeTodayWidget() {
  const sec = document.getElementById('today-on-this-day');
  const grid = document.getElementById('today-grid');
  if (!sec || !grid) return;

  let todayDataCache = null;
  const parseJsonAttr = (attr) => {
    try { return JSON.parse(sec.getAttribute(attr) || '{}'); } catch (_e) { return {}; }
  };
  const lblBday = parseJsonAttr('data-lbl-bday');
  const lblBdayUp = parseJsonAttr('data-lbl-bday-up');
  const lblMatches = parseJsonAttr('data-lbl-matches');
  const lblAge = parseJsonAttr('data-lbl-age');

  const getSkopjeDateParts = (offsetDays = 0) => {
    const dt = new Date(Date.now() + offsetDays * 86400000);
    try {
      const parts = new Intl.DateTimeFormat('en-CA', {
        timeZone: 'Europe/Skopje',
        year: 'numeric',
        month: '2-digit',
        day: '2-digit'
      }).formatToParts(dt);
      const map = {};
      parts.forEach((p) => { map[p.type] = p.value; });
      return { year: Number(map.year), md: `${map.month}-${map.day}`, dm: `${map.day}.${map.month}` };
    } catch (_e) {
      const m = String(dt.getMonth() + 1).padStart(2, '0');
      const d = String(dt.getDate()).padStart(2, '0');
      return { year: dt.getFullYear(), md: `${m}-${d}`, dm: `${d}.${m}` };
    }
  };

  const pickPlayerName = (row, lang) => {
    const mk = row[1] || row[0];
    const lat = row[2];
    if (lang === 'mk' || lat === undefined) return mk;
    if (Array.isArray(lat)) {
      if (lang === 'sq') return lat[0] || mk;
      if (lang === 'es') return lat[1] || mk;
      return lat[2] || mk;
    }
    return lat || mk;
  };
  const pickClubName = (cRow, lang) => {
    if (!cRow) return '';
    if (lang === 'sq') return cRow[1] || cRow[0];
    if (lang === 'es') return cRow[2] || cRow[0];
    if (lang === 'en') return cRow[3] || cRow[0];
    return cRow[0];
  };
  const pickCompName = (cRow, lang) => {
    if (!cRow) return '';
    if (lang === 'sq') return cRow[1] || cRow[0];
    if (lang === 'es') return cRow[2] || cRow[0];
    if (lang === 'en') return cRow[3] || cRow[0];
    return cRow[0];
  };

  const render = () => {
    if (!todayDataCache) return;
    const lang = currentLang || 'mk';
    const todayP = getSkopjeDateParts(0);
    const bdaysToday = (todayDataCache.b && todayDataCache.b[todayP.md]) || [];
    const matches = (todayDataCache.m && todayDataCache.m[todayP.md]) || [];
    const clubs = todayDataCache.clubs || [];
    const comps = todayDataCache.comps || [];

    let bdayList = bdaysToday.map((b) => ({ b, year: todayP.year, dm: null }));
    let isUpcomingBdays = false;
    if (bdayList.length === 0 && todayDataCache.b) {
      isUpcomingBdays = true;
      for (let off = 1; off <= 7 && bdayList.length < 6; off++) {
        const dp = getSkopjeDateParts(off);
        const dayRows = todayDataCache.b[dp.md] || [];
        const sortedDay = [...dayRows].sort((a, b) => (b[5] || 0) - (a[5] || 0) || a[3] - b[3]);
        for (const b of sortedDay) {
          bdayList.push({ b, year: dp.year, dm: dp.dm });
          if (bdayList.length >= 6) break;
        }
      }
    } else {
      bdayList.sort((x, y) => (y.b[5] || 0) - (x.b[5] || 0) || x.b[3] - y.b[3]);
    }

    if (bdayList.length === 0 && matches.length === 0) {
      sec.style.display = 'none';
      return;
    }

    const cards = [];
    if (bdayList.length > 0) {
      const rowsHtml = bdayList.map(({ b, year, dm }) => {
        const age = year - b[3];
        const nm = pickPlayerName(b, lang);
        const club = b[4] !== null && b[4] !== undefined ? clubs[b[4]] : null;
        const crestHtml = club && club[4]
          ? `<img class="mini-logo" src="${escapeSearchHtml(club[4])}" width="18" height="18" loading="lazy" decoding="async" alt=""/>`
          : '';
        const clubSub = club ? `<span class="today-bday-club">${escapeSearchHtml(pickClubName(club, lang))}</span>` : '';
        const ageLbl = lblAge[lang] || lblAge.en || 'years old';
        const pillText = dm ? `${dm} · ${age} ${ageLbl}` : `${age} ${ageLbl}`;
        return `<a class="today-bday-row" href="igracki/${encodeURIComponent(b[0])}.html">
          <span class="today-bday-left">${crestHtml}<span class="today-bday-info"><span class="today-bday-name">${escapeSearchHtml(nm)}</span>${clubSub}</span></span>
          <span class="today-age-pill">${escapeSearchHtml(pillText)}</span>
        </a>`;
      }).join('');
      const cardTitle = isUpcomingBdays
        ? (lblBdayUp[lang] || lblBdayUp.mk || 'Upcoming birthdays')
        : (lblBday[lang] || lblBday.mk || 'Birthdays today');
      cards.push(`<div class="today-card">
        <h4 class="today-card-title">${escapeSearchHtml(cardTitle)}</h4>
        <div class="today-list">${rowsHtml}</div>
      </div>`);
    }

    if (matches.length > 0) {
      const rowsHtml = matches.map((m) => {
        const loc = clubs[m[3]];
        const vis = clubs[m[4]];
        const comp = comps[m[2]];
        const suf = m[7] === 1 ? '*' : '';
        const pen = (m[8] !== null && m[9] !== null) ? ` (${m[8]}-${m[9]})` : '';
        const score = `${m[5]}-${m[6]}${suf}${pen}`;
        const locLogoHtml = loc && loc[4]
          ? `<img class="mini-logo" src="${escapeSearchHtml(loc[4])}" width="16" height="16" loading="lazy" alt=""/>`
          : '';
        const visLogoHtml = vis && vis[4]
          ? `<img class="mini-logo" src="${escapeSearchHtml(vis[4])}" width="16" height="16" loading="lazy" alt=""/>`
          : '';
        return `<a class="today-match-row" href="natprevari/${encodeURIComponent(m[0])}.html">
          <div class="today-match-meta">
            <span class="today-year-badge">${m[1]}</span>
            <span class="today-match-comp">${escapeSearchHtml(pickCompName(comp, lang))}</span>
          </div>
          <div class="today-match-line">
            <span class="today-team today-team--home">${escapeSearchHtml(pickClubName(loc, lang))}${locLogoHtml}</span>
            <span class="today-score">${escapeSearchHtml(score)}</span>
            <span class="today-team today-team--away">${visLogoHtml}${escapeSearchHtml(pickClubName(vis, lang))}</span>
          </div>
        </a>`;
      }).join('');
      cards.push(`<div class="today-card">
        <h4 class="today-card-title">${escapeSearchHtml(lblMatches[lang] || lblMatches.mk || 'Matches on this day')}</h4>
        <div class="today-list">${rowsHtml}</div>
      </div>`);
    }

    grid.classList.toggle('today-grid--single', cards.length === 1);
    grid.innerHTML = cards.join('');
    sec.style.display = '';
  };

  window.zfRefreshTodayWidget = render;

  fetch(`${getBasePath()}assets/today.json`)
    .then((r) => (r.ok ? r.json() : null))
    .then((d) => {
      if (!d) return;
      todayDataCache = d;
      render();
    })
    .catch(() => {});
}
