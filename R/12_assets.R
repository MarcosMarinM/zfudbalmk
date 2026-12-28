#### 12. EXTERNALIZATION OF ASSETS (CSS AND JAVASCRIPT) ####

### 12.1. Save Stylesheet (style.css)
# 12.1.1. The entire CSS is defined as a string and written to an external file.
estilo_css <- r"(
:root {
  color-scheme: light;

  /* Tipografía y ritmo */
  --font-sans: 'Inter', -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, 'Noto Sans', Helvetica, Arial, sans-serif;
  --radius-sm: 4px;
  --radius-md: 8px;
  --radius-lg: 12px;
  --radius-pill: 999px;

  /* Superficies (jerarquía de elevación) */
  --bg-canvas: #f3f5f7;
  --bg-surface: #ffffff;
  --bg-surface-raised: #f8f9fb;
  --bg-surface-muted: #eef1f5;
  --bg-surface-hover: #e5e9f0;
  --bg-nav: #23272f;
  --bg-overlay: rgba(15, 18, 24, 0.96);

  /* Textos (contraste >= 4.5:1) */
  --text-primary: #181c22;
  --text-secondary: #4a5260;
  --text-muted: #636d7e;
  --text-disabled: #9aa3af;
  --text-on-accent: #ffffff;
  --nav-text: #f3f4f6;

  /* Identidad y acentos (Rojo macedonio calibrado) */
  --accent-brand: #8B0000;
  --accent-brand-hover: #6b0000;
  --accent-strong: #b80000;
  --accent-soft-bg: #fff1f1;
  --accent-focus: rgba(184, 0, 0, 0.28);
  --nav-hover-bg: #b80000;
  --dropdown-bg: #7a0000;
  --dropdown-hover-bg: #a30000;
  --dropdown-border: rgba(255, 255, 255, 0.18);
  --btn-secondary-bg: #5c6470;
  --btn-secondary-hover: #49505a;
  --share-btn-bg: linear-gradient(135deg, #8B0000, #b80000);
  --share-btn-bg-hover: linear-gradient(135deg, #a00000, #d40000);
  --share-btn-shadow: 0 2px 8px rgba(139, 0, 0, 0.25);
  --share-btn-shadow-hover: 0 4px 14px rgba(139, 0, 0, 0.38);

  /* Bordes y sombras */
  --border-subtle: #eaedf1;
  --border-default: #d8dee6;
  --border-strong: #bcc5d1;
  --shadow-sm: 0 1px 3px rgba(16, 24, 40, 0.06);
  --shadow-md: 0 6px 20px rgba(16, 24, 40, 0.06);
  --shadow-dropdown: 0 10px 25px rgba(15, 18, 24, 0.18);

  /* Estados deportivos, clasificación y tarjetas */
  --zone-ucl: #15803d;
  --zone-playoff: #ca8a04;
  --zone-relegation: #dc2626;
  --status-sub-in: #15803d;
  --status-sub-out: #dc2626;
  --card-yellow-bg: #facc15;
  --card-yellow-border: #ca8a04;
  --card-red-bg: #ef4444;
  --card-red-border: #b91c1c;
  --note-bg: #fffbeb;
  --note-border: #d97706;

  /* Tratamiento de escudos */
  --crest-halo: none;
  --crest-plate-bg: transparent;
}

html[data-theme="dark"] {
  color-scheme: dark;

  /* Superficies de pizarra grafito (sin negro puro #000) */
  --bg-canvas: #0f1216;
  --bg-surface: #161b22;
  --bg-surface-raised: #1d232c;
  --bg-surface-muted: #252d38;
  --bg-surface-hover: #2c3644;
  --bg-nav: #1f2630;
  --bg-overlay: rgba(10, 13, 18, 0.97);

  /* Textos (blanco hueso suave #e6edf3 para lectura densa en cirílico) */
  --text-primary: #e6edf3;
  --text-secondary: #b1bac4;
  --text-muted: #8b949e;
  --text-disabled: #5c6673;
  --text-on-accent: #ffffff;
  --nav-text: #e6edf3;

  /* Acentos separados: superficie carmesí vs. texto/enlace coral luminoso */
  --accent-brand: #9e1c1c;
  --accent-brand-hover: #b92525;
  --accent-strong: #ff6b6b;
  --accent-soft-bg: rgba(255, 107, 107, 0.10);
  --accent-focus: rgba(255, 107, 107, 0.35);
  --nav-hover-bg: #b92525;
  --dropdown-bg: #222934;
  --dropdown-hover-bg: #303a49;
  --dropdown-border: #364152;
  --btn-secondary-bg: #374151;
  --btn-secondary-hover: #4b5563;
  --share-btn-bg: linear-gradient(135deg, #9e1c1c, #c42828);
  --share-btn-bg-hover: linear-gradient(135deg, #b52424, #d93838);
  --share-btn-shadow: 0 2px 10px rgba(0, 0, 0, 0.45);
  --share-btn-shadow-hover: 0 4px 16px rgba(0, 0, 0, 0.60);

  /* Bordes y sombras */
  --border-subtle: #242c37;
  --border-default: #303946;
  --border-strong: #424e5e;
  --shadow-sm: 0 1px 3px rgba(0, 0, 0, 0.35);
  --shadow-md: 0 8px 24px rgba(0, 0, 0, 0.40);
  --shadow-dropdown: 0 12px 28px rgba(0, 0, 0, 0.55);

  /* Estados deportivos luminosos en oscuro */
  --zone-ucl: #3fb950;
  --zone-playoff: #e3b341;
  --zone-relegation: #f85149;
  --status-sub-in: #3fb950;
  --status-sub-out: #f85149;
  --card-yellow-bg: #eab308;
  --card-yellow-border: #fde047;
  --card-red-bg: #ef4444;
  --card-red-border: #fca5a5;
  --note-bg: rgba(227, 179, 65, 0.10);
  --note-border: #e3b341;

  /* Tratamiento de escudos con borde oscuro */
  --crest-halo: drop-shadow(0 0 1px rgba(255, 255, 255, 0.65)) drop-shadow(0 0 2px rgba(255, 255, 255, 0.25));
  --crest-plate-bg: rgba(255, 255, 255, 0.06);
}

*, *::before, *::after { box-sizing: border-box; }

body {
  font-family: var(--font-sans);
  line-height: 1.55;
  background-color: var(--bg-canvas);
  color: var(--text-primary);
  margin: 0;
  transition: background-color 0.2s ease, color 0.2s ease;
}
html[data-theme="dark"] body {
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}

.container {
  max-width: 1200px;
  margin: 18px auto;
  padding: 24px 28px;
  background-color: var(--bg-surface);
  border: 1px solid var(--border-subtle);
  border-radius: 6px;
  box-shadow: var(--shadow-md);
}
@media (max-width: 1240px) {
  .container {
    margin: 12px 16px;
    padding: 22px 22px;
  }
}
@media (max-width: 600px) {
  .container {
    margin: 0;
    border-radius: 0;
    border-left: none;
    border-right: none;
    padding: 14px;
  }
}

.page { display: none; } #portal { display: block; }
h1, h2, h3 { color: var(--accent-strong); border-bottom: 2px solid var(--border-default); padding-bottom: 10px; }
h1 { font-size: 2.3rem; text-align: center; }
h2 { font-size: 1.65rem; margin-top: 32px; }
h3 { font-size: 1.35rem; }
a { color: var(--accent-strong); text-decoration: none; font-weight: 600; }
a:hover { text-decoration: underline; }

/* Tablas normalizadas con divisores horizontales y cifras tabulares */
.table-scroll-wrapper {
  width: 100%;
  overflow-x: auto;
  -webkit-overflow-scrolling: touch;
  border-radius: var(--radius-md);
}
table {
  width: 100%;
  border-collapse: collapse;
  margin-top: 16px;
  font-variant-numeric: tabular-nums;
}
th, td {
  padding: 10px 12px;
  border: none;
  border-bottom: 1px solid var(--border-subtle);
  text-align: left;
  vertical-align: middle;
}
th {
  background-color: var(--bg-surface-muted);
  color: var(--text-secondary);
  font-size: 0.82rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.03em;
  border-bottom: 2px solid var(--border-default);
}
tbody tr:last-child td { border-bottom: none; }

.summary-row { cursor: pointer; transition: background-color 0.15s ease; }
.summary-row:hover { background-color: var(--accent-soft-bg); }
.details-row { display: none; }
.details-row > td { padding: 0; }
.details-content { padding: 16px 20px; background-color: var(--bg-surface-raised); border-top: 2px solid var(--accent-brand); }
.details-content h4 { font-size: 1.15rem; color: var(--accent-strong); margin-top: 10px; border-bottom: 1px solid var(--border-default); padding-bottom: 5px; }

.back-link, .menu-button, .portal-button {
  display: inline-block;
  margin-top: 20px;
  padding: 10px 16px;
  background-color: var(--btn-secondary-bg);
  color: var(--text-on-accent);
  border-radius: var(--radius-sm);
  font-weight: 600;
  text-decoration: none;
  text-align: center;
  transition: background-color 0.2s ease;
}
.back-link:hover, .menu-button:hover, .portal-button:hover { background-color: var(--btn-secondary-hover); text-decoration: none; }
.menu-container, .portal-container { text-align: center; padding: 20px 0; display: flex; flex-wrap: wrap; justify-content: center; gap: 14px; }
.menu-button { padding: 14px 28px; font-size: 1.05rem; background-color: var(--accent-brand); color: var(--text-on-accent); }
.menu-button:hover { background-color: var(--accent-brand-hover); }
.portal-button { width: 80%; padding: 18px; font-size: 1.2rem; background-color: var(--accent-brand); color: var(--text-on-accent); }
.portal-button:hover { background-color: var(--accent-brand-hover); }

.sortable-header { cursor: pointer; user-select: none; }
.sortable-header::after { content: ' '; display: inline-block; margin-left: 5px; }
.sortable-header.asc::after { content: '\25B2'; }
.sortable-header.desc::after { content: '\25BC'; }

.partido-link {
  display: flex;
  align-items: center;
  padding: 14px;
  margin: 10px 0;
  background-color: var(--bg-surface-raised);
  border: 1px solid var(--border-subtle);
  border-radius: var(--radius-md);
  color: var(--text-primary);
  transition: background-color 0.2s ease, border-color 0.2s ease;
}
.partido-link:hover { background-color: var(--bg-surface-hover); border-color: var(--border-default); text-decoration: none; }
.partido-link-placeholder, .partido-link-cancelled {
  display: flex;
  text-decoration: none;
  padding: 14px;
  margin: 10px 0;
  border: 1px solid var(--border-subtle);
  border-radius: var(--radius-md);
  background-color: var(--bg-surface-raised);
  color: var(--text-muted);
  align-items: center;
  justify-content: center;
  gap: 15px;
  cursor: default;
}
.partido-link-cancelled { background-color: var(--bg-surface-muted); font-style: italic; opacity: 0.72; }
.partido-link span.equipo, .partido-link-placeholder span.equipo, .partido-link-cancelled span.equipo { flex: 1; display: flex; align-items: center; font-weight: 600; }
.partido-link span.equipo-local, .partido-link-placeholder span.equipo-local, .partido-link-cancelled span.equipo-local { justify-content: flex-end; flex-direction: row-reverse; }
.partido-link span.equipo-visitante, .partido-link-placeholder span.equipo-visitante, .partido-link-cancelled span.equipo-visitante { justify-content: flex-start; flex-direction: row-reverse; }
.partido-link span.resultado, .partido-link-placeholder span.resultado, .partido-link-cancelled span.resultado { flex: 0 0 14%; font-size: 1.15rem; font-weight: 700; text-align: center; font-variant-numeric: tabular-nums; color: var(--accent-strong); }

.jornada-header { background-color: var(--accent-brand); color: var(--text-on-accent); padding: 10px 14px; border-radius: var(--radius-md); margin-top: 28px; }
.timeline { list-style: none; padding-left: 0; }
.timeline li { padding: 8px 0; border-bottom: 1px dotted var(--border-default); display: flex; align-items: center; }
.timeline .icon { margin-right: 10px; font-size: 1.2em; width: 24px; text-align: center; }
.alineaciones-container, .penales-container { display: flex; gap: 30px; align-items: flex-start; }
.columna-alineacion, .columna-penales { flex: 1; }
.columna-alineacion h4, .columna-penales h4 { margin-top: 15px; margin-bottom: 10px; font-size: 1.15rem; color: var(--text-primary); border-bottom: 1px solid var(--border-default); padding-bottom: 5px; }
.columna-alineacion ul, .columna-penales ul { list-style: none; padding: 0; margin: 0 0 20px 0; }
.columna-alineacion li, .columna-penales li { padding: 6px 3px; border-bottom: 1px solid var(--border-subtle); }

.player-event { margin-left: 8px; font-size: 0.9em; color: var(--text-secondary); vertical-align: middle; font-variant-numeric: tabular-nums; }
.player-event.goal { font-weight: 700; color: var(--text-primary); }
.player-event.own-goal { font-weight: 600; color: var(--accent-strong); }
.sub-in { color: var(--status-sub-in); font-style: italic; vertical-align: middle; }
.sub-out { color: var(--status-sub-out); font-style: italic; vertical-align: middle; }
.card-yellow, .card-red { display: inline-block; width: 12px; height: 16px; border-radius: 2px; vertical-align: middle; margin-left: 4px; }
.card-yellow { background-color: var(--card-yellow-bg); border: 1px solid var(--card-yellow-border); }
.card-red { background-color: var(--card-red-bg); border: 1px solid var(--card-red-border); }
.card-yellow-red {
  position: relative;
  display: inline-block;
  width: 15px;
  height: 16px;
  vertical-align: middle;
  margin-left: 4px;
}
.card-yellow-red::before,
.card-yellow-red::after {
  content: "";
  position: absolute;
  width: 10px;
  height: 14px;
  border-radius: 1.5px;
}
.card-yellow-red::before {
  left: 0;
  top: 2px;
  background-color: var(--card-yellow-bg);
  border: 1px solid var(--card-yellow-border);
}
.card-yellow-red::after {
  right: 0;
  top: 0;
  background-color: var(--card-red-bg);
  border: 1px solid var(--card-red-border);
}

/* Buscador */
.search-container { position: relative; margin: 22px 0; }
.search-container form { display: flex; }
.search-input {
  flex-grow: 1;
  font-size: 1rem;
  padding: 11px 14px;
  border: 1px solid var(--border-default);
  border-right: none;
  border-radius: var(--radius-md) 0 0 var(--radius-md);
  background-color: var(--bg-surface-raised);
  color: var(--text-primary);
  font-family: inherit;
  transition: border-color 0.2s ease, box-shadow 0.2s ease, background-color 0.2s ease;
}
.search-input::placeholder { color: var(--text-muted); }
.search-input:focus {
  outline: none;
  border-color: var(--accent-strong);
  background-color: var(--bg-surface);
  box-shadow: 0 0 0 3px var(--accent-focus);
}
.search-button {
  font-size: 1rem;
  font-weight: 600;
  padding: 11px 20px;
  border: 1px solid var(--accent-brand);
  background-color: var(--accent-brand);
  color: var(--text-on-accent);
  cursor: pointer;
  border-radius: 0 var(--radius-md) var(--radius-md) 0;
  font-family: inherit;
  transition: background-color 0.2s ease;
}
.search-button:hover { background-color: var(--accent-brand-hover); }
#search-suggestions {
  display: none;
  position: absolute;
  top: 100%;
  left: 0;
  right: 0;
  background-color: var(--bg-surface);
  border: 1px solid var(--border-default);
  border-top: none;
  border-radius: 0 0 var(--radius-md) var(--radius-md);
  z-index: 1000;
  max-height: 320px;
  overflow-y: auto;
  box-shadow: var(--shadow-dropdown);
}
#search-suggestions a {
  display: block;
  padding: 11px 14px;
  color: var(--text-primary);
  text-decoration: none;
  border-bottom: 1px solid var(--border-subtle);
  font-weight: 500;
}
#search-suggestions a:last-child { border-bottom: none; }
#search-suggestions a:hover { background-color: var(--bg-surface-hover); }
#search-suggestions a strong { color: var(--accent-strong); }
#search-results-list ul { list-style-type: none; padding: 0; }
#search-results-list li {
  margin-bottom: 10px;
  padding: 12px 14px;
  background-color: var(--bg-surface-raised);
  border: 1px solid var(--border-subtle);
  border-radius: var(--radius-md);
}
#search-results-list a { font-size: 1.1rem; text-decoration: none; }
#search-results-list a:hover { text-decoration: underline; }
.search-result-type { font-size: 0.85em; color: var(--text-muted); margin-left: 8px; }

.clickable-row { cursor: pointer; transition: background-color 0.15s ease; }
.clickable-row:hover { background-color: var(--bg-surface-hover); }

/* Leyenda y zonas de clasificación */
.legend { margin-top: 16px; padding: 10px 4px; text-align: left; font-size: 0.88rem; color: var(--text-secondary); }
.legend-item { display: inline-flex; align-items: center; margin-right: 18px; margin-bottom: 6px; }
.legend-color-box { width: 14px; height: 14px; border-radius: 3px; border: 1px solid var(--border-default); margin-right: 8px; flex-shrink: 0; }
.zone-ucl { border-left: 4px solid var(--zone-ucl); font-weight: 700; }
.zone-playoff { border-left: 4px solid var(--zone-playoff); font-weight: 700; }
.zone-relegation { border-left: 4px solid var(--zone-relegation); font-weight: 700; }
.legend-color-box.zone-ucl { border-left: none; background-color: var(--zone-ucl); }
.legend-color-box.zone-playoff { border-left: none; background-color: var(--zone-playoff); }
.legend-color-box.zone-relegation { border-left: none; background-color: var(--zone-relegation); }
.points-deducted { color: var(--accent-strong); font-weight: 500; font-size: 0.85em; margin-left: 4px; white-space: nowrap; }

/* Escudos y banderas */
.team-logo { width: 24px; height: 24px; object-fit: contain; flex-shrink: 0; }
.team-logo:not(.national-team-flag),
.logo,
.mini-logo,
.comp-hub-team-logo,
.sp-table-logo,
.team-logo-small:not(.national-team-flag),
.mp-lineup-header img {
  filter: var(--crest-halo);
  border-radius: 3px;
}
.team-logo.national-team-flag, .team-logo-small.national-team-flag { border-radius: 50%; border: 1px solid var(--border-default); }
.team-cell { display: flex; align-items: center; gap: 10px; }
.partido-link .team-logo { max-height: 28px; max-width: 28px; height: auto; width: auto; }
.partido-link .equipo-local .team-logo, .partido-link-placeholder .equipo-local .team-logo, .partido-link-cancelled .equipo-local .team-logo { margin-left: 10px; }
.partido-link .equipo-visitante .team-logo, .partido-link-placeholder .equipo-visitante .team-logo, .partido-link-cancelled .equipo-visitante .team-logo { margin-right: 10px; }
.alineacion-header { text-align: center; margin-bottom: 20px; }
.alineacion-header .match-page-crest, .team-page-crest { width: 120px; height: 120px; object-fit: contain; margin: 10px auto; display: block; filter: var(--crest-halo); }
.alineacion-header h3 { border-bottom: none; padding-bottom: 0; margin-bottom: 5px; }
.alineacion-header h3 a { color: var(--accent-strong); }

/* Cabecera principal */
.header-main { display: flex; justify-content: space-between; align-items: center; gap: 16px; border-bottom: 2px solid var(--border-default); padding-bottom: 12px; }
.header-main h1 { border-bottom: none; padding-bottom: 0; margin: 0; text-align: left; }
.site-brand-link { color: inherit; text-decoration: none; }
.site-brand-link:hover { text-decoration: none; opacity: 0.9; }
.main-content-title { text-align: left; font-size: 1.4rem; color: var(--text-primary); margin-bottom: 18px; }

/* Barra superior de utilidades (selector de idioma + modo oscuro) */
.top-utility-bar {
  display: flex;
  justify-content: space-between;
  align-items: center;
  gap: 10px 14px;
  flex-wrap: wrap;
  margin-bottom: 14px;
  padding-bottom: 10px;
  border-bottom: 1px solid var(--border-subtle);
}
.language-selector {
  display: inline-flex;
  align-items: center;
  flex-wrap: wrap;
  gap: 4px;
  background-color: var(--bg-surface-muted);
  padding: 3px;
  border-radius: var(--radius-pill);
  border: 1px solid var(--border-subtle);
}
.theme-toggle-btn {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  padding: 5px 12px;
  min-height: 32px;
  border-radius: var(--radius-pill);
  border: 1px solid var(--border-default);
  background-color: var(--bg-surface-raised);
  color: var(--text-primary);
  font-family: inherit;
  font-size: 0.82rem;
  font-weight: 600;
  cursor: pointer;
  transition: background-color 0.18s ease, border-color 0.18s ease, color 0.18s ease;
}
.theme-toggle-btn:hover {
  background-color: var(--bg-surface-hover);
  border-color: var(--border-strong);
}
.theme-toggle-btn:focus-visible {
  outline: none;
  box-shadow: 0 0 0 3px var(--accent-focus);
}
.theme-icon { width: 15px; height: 15px; flex-shrink: 0; }
.theme-toggle-btn .icon-sun,
.theme-toggle-btn .theme-label-light { display: none; }
html[data-theme="dark"] .theme-toggle-btn .icon-moon,
html[data-theme="dark"] .theme-toggle-btn .theme-label-dark { display: none; }
html[data-theme="dark"] .theme-toggle-btn .icon-sun,
html[data-theme="dark"] .theme-toggle-btn .theme-label-light { display: inline; }
@media (max-width: 520px) {
  .theme-toggle-btn { padding: 6px 9px; }
  .theme-toggle-btn .theme-label { display: none; }
  html[data-theme="dark"] .theme-toggle-btn .theme-label-light { display: none; }
}

/* Portada */
.competition-results-block { margin-bottom: 44px; }
.results-header { display: flex; justify-content: space-between; align-items: flex-end; gap: 12px; flex-wrap: wrap; }
.competition-title-link { text-decoration: none; }
.competition-title { color: var(--accent-strong); font-size: 1.55rem; margin: 0; padding: 0; border: none; }
.results-link { color: var(--text-muted); font-weight: 600; text-decoration: none; font-size: 0.9rem; white-space: nowrap; }
.results-link:hover { color: var(--accent-strong); }
.separator { border: 0; border-top: 2px solid var(--accent-brand); margin: 6px 0 16px 0; }
.results-scroll-container { overflow-x: auto; overflow-y: hidden; white-space: nowrap; padding-bottom: 14px; }
.results-row { display: flex; flex-wrap: nowrap; gap: 14px; }
.match-block {
  display: inline-flex;
  flex-direction: column;
  text-decoration: none;
  color: var(--text-primary);
  background-color: var(--bg-surface-raised);
  border-radius: var(--radius-md);
  padding: 11px 12px;
  transition: background-color 0.2s ease, border-color 0.2s ease, transform 0.15s ease;
  border: 1px solid var(--border-subtle);
  flex-shrink: 0;
}
.match-block:not(.placeholder):hover { background-color: var(--bg-surface-hover); border-color: var(--border-default); text-decoration: none; }
.match-round { font-size: 0.78rem; color: var(--text-muted); text-align: center; margin-bottom: 8px; font-weight: 600; }
.match-content { display: flex; flex-direction: column; align-items: center; }
.match-row { display: flex; justify-content: space-between; align-items: center; width: 100%; padding: 4px 0; gap: 8px; }
.team-info { display: flex; align-items: center; overflow: hidden; flex: 1; min-width: 0; }
.logo { width: 20px; height: 20px; object-fit: contain; margin-right: 8px; flex-shrink: 0; }
.name { font-weight: 600; font-size: 0.92rem; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; color: var(--text-primary); }
.score { font-weight: 700; font-size: 1.05rem; color: var(--accent-strong); font-variant-numeric: tabular-nums; flex-shrink: 0; }
.score-separator, .score-separator-placeholder, .score-separator-cancelled { font-size: 1rem; color: var(--accent-strong); line-height: 0.5; }
.score-separator-placeholder { visibility: hidden; }
.score-separator-scheduled { font-size: 0.78rem; font-weight: 700; color: var(--text-muted); line-height: 1.1; margin: 2px 0; font-variant-numeric: tabular-nums; }
.score-separator-cancelled { font-style: italic; font-size: 0.78rem; color: var(--text-muted); margin: 8px 0; }
.match-block.cancelled { opacity: 0.7; pointer-events: none; cursor: default; }
.match-block.scheduled { cursor: default; }
.match-row.is-winner .name { font-weight: 700; color: var(--text-primary); }
.match-row.is-winner .score { color: var(--accent-strong); font-weight: 800; }
.match-row.is-loser .name { font-weight: 500; color: var(--text-secondary); }
.match-row.is-loser .score { color: var(--text-muted); font-weight: 600; }
.results-header-actions { display: inline-flex; align-items: center; gap: 12px; flex-wrap: wrap; }
.home-round-toggle .seg-btn { padding: 4px 10px; font-size: 0.78rem; }
.home-results-panel { display: none; }
.home-results-panel.active { display: block; }
.results-carousel-wrap { position: relative; width: 100%; }
.results-carousel-wrap .results-scroll-container { width: 100%; min-width: 0; }
.results-carousel-nav { display: none; align-items: center; gap: 4px; flex-shrink: 0; }
.results-carousel-nav.visible { display: inline-flex; }
.results-scroll-btn {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  width: 26px;
  height: 26px;
  flex-shrink: 0;
  border: 1px solid var(--border-default);
  border-radius: 3px;
  background: var(--bg-surface);
  color: var(--text-primary);
  font-size: 1.05rem;
  font-weight: 700;
  line-height: 1;
  cursor: pointer;
  padding: 0;
  transition: background-color 0.12s ease, border-color 0.12s ease;
}
.results-scroll-btn:hover { background: var(--bg-surface-hover); border-color: var(--accent-strong); color: var(--accent-strong); }
.results-scroll-btn:disabled { opacity: 0.35; cursor: default; border-color: var(--border-subtle); color: var(--text-disabled); }
@media (max-width: 680px) { .results-carousel-nav.visible { display: none; } }
.results-scroll-container::-webkit-scrollbar { height: 8px; }
.results-scroll-container::-webkit-scrollbar-track { background: var(--bg-surface-muted); border-radius: 4px; }
.results-scroll-container::-webkit-scrollbar-thumb { background: var(--border-strong); border-radius: 4px; }
.results-scroll-container::-webkit-scrollbar-thumb:hover { background: var(--text-muted); }

/* Mini clasificaciones en portada */
.standings-grid-container { display: grid; grid-template-columns: repeat(4, 1fr); gap: 18px; margin-top: 18px; }
.mini-standings-container { background-color: var(--bg-surface-raised); border: 1px solid var(--border-subtle); border-radius: var(--radius-md); padding: 12px; }
.mini-standings-table { width: 100%; border-collapse: collapse; font-size: 0.84rem; margin-top: 0; }
.mini-standings-table th { text-align: center; color: var(--text-muted); background-color: transparent; font-weight: 700; padding: 4px 2px 8px; border-bottom: 1px solid var(--border-default); font-size: 0.75rem; }
.mini-standings-table td { text-align: center; padding: 6px 2px; border-bottom: 1px solid var(--border-subtle); color: var(--text-primary); }
.mini-standings-table tr:last-child td { border-bottom: none; }
.mini-logo { width: 16px; height: 16px; object-fit: contain; vertical-align: middle; }
.mini-standings-table .pos-cell { font-weight: 700; text-align: left; padding-left: 6px; }
.mini-standings-table .pos-cell.zone-ucl,
.mini-standings-table .pos-cell.zone-playoff,
.mini-standings-table .pos-cell.zone-relegation { border-left-width: 3px; }
.mini-standings-table .logo-cell { width: 20px; padding-right: 4px; padding-left: 0; }
.mini-standings-table .abbr-cell { text-align: left; font-weight: 600; }
.mini-standings-club-link { color: var(--text-primary); text-decoration: none; font-weight: 600; }
.mini-standings-club-link:hover { color: var(--accent-strong); text-decoration: underline; }
.mini-standings-table .pts-cell { font-weight: 700; }
@media (max-width: 1024px) { .standings-grid-container { grid-template-columns: repeat(2, 1fr); } }
@media (max-width: 500px) {
  .standings-grid-container { grid-template-columns: 1fr; }
  .competition-title { font-size: 1.3rem; }
}
.standings-grid-title { margin-top: 36px; }
.mini-standings-title-link { text-decoration: none; color: inherit; }
.mini-standings-title { font-size: 0.98rem; text-align: center; margin: 0 0 10px 0; padding-bottom: 8px; border-bottom: 1px solid var(--border-default); font-weight: 700; color: var(--text-primary); }
.mini-standings-title-link:hover .mini-standings-title { color: var(--accent-strong); }

/* Navegación */
.navbar { background-color: transparent; position: relative; font-family: var(--font-sans); }
.nav-links { list-style-type: none; margin: 0; padding: 3px; display: flex; gap: 2px; background-color: var(--bg-nav); border-radius: var(--radius-md); }
.nav-links li a { display: block; color: var(--nav-text); text-align: center; padding: 9px 13px; text-decoration: none; transition: background-color 0.2s ease; border-radius: 6px; font-weight: 600; font-size: 0.92rem; }
.dropbtn { display: block; color: var(--nav-text); text-align: center; padding: 9px 13px; text-decoration: none; transition: background-color 0.2s ease; border-radius: 6px; width: 100%; font-weight: 600; font-size: 0.92rem; }
.nav-links li > a:hover, .dropdown:hover .dropbtn { background-color: var(--nav-hover-bg); color: var(--text-on-accent); text-decoration: none; }
.nav-links li a.active { background-color: var(--accent-brand); color: var(--text-on-accent); font-weight: 700; }
.dropdown { position: relative; }
.dropdown-content { display: none; position: absolute; right: 0; left: auto; background-color: var(--dropdown-bg); min-width: 220px; box-shadow: var(--shadow-dropdown); z-index: 1001; border-radius: var(--radius-md); border: 1px solid var(--dropdown-border); padding: 4px; }
.dropdown-content a { color: var(--text-on-accent); font-weight: 600; padding: 10px 14px; text-decoration: none; display: block; text-align: left; border-radius: var(--radius-sm); white-space: nowrap; }
.dropdown-content a:hover { background-color: var(--dropdown-hover-bg); text-decoration: none; }
.dropdown:hover .dropdown-content { display: block; }
.dropdown-content hr { border: 0; border-top: 1px solid var(--dropdown-border); margin: 5px 4px; }
.hamburger-icon { display: none; }
.close-btn-li { display: none; }
@media screen and (max-width: 850px) {
  .header-main { border-bottom: 1px solid var(--border-subtle); }
  .navbar { background-color: transparent; }
  .nav-links { display: none; flex-direction: column; position: fixed; top: 0; left: 0; width: 100%; height: 100%; background-color: var(--bg-overlay); justify-content: flex-start; align-items: center; padding: 64px 20px 32px; overflow-y: auto; -webkit-overflow-scrolling: touch; z-index: 2000; border-radius: 0; }
  .navbar.mobile-active .nav-links { display: flex; }
  .nav-links li { margin: 8px 0; width: 100%; max-width: 340px; text-align: center; }
  .nav-links li a { font-size: 1.25rem; background-color: transparent; }
  .dropdown-content { position: static; right: auto; left: auto; display: none; background-color: transparent; box-shadow: none; padding: 4px 0 4px 16px; border: none; min-width: 0; }
  .dropdown-content a { white-space: normal; text-align: center; }
  .dropdown:hover .dropdown-content { display: none; }
  .dropdown.open .dropdown-content { display: block; }
  .dropdown .dropbtn { display: flex; align-items: center; justify-content: center; }
  .hamburger-icon { display: block; cursor: pointer; padding: 8px; z-index: 2001; }
  .hamburger-icon .bar { display: block; width: 25px; height: 3px; margin: 5px auto; background-color: var(--text-primary); border-radius: 2px; transition: all 0.3s ease-in-out; }
  .close-btn-li { display: block; position: fixed; top: 14px; right: 18px; width: auto; margin: 0; z-index: 2002; }
  .close-btn-li a { font-size: 2rem; line-height: 1; padding: 6px 12px; }
  .dropdown-submenu .dropdown-submenu-content { position: static; right: auto; left: auto; display: none; padding: 4px 0 4px 16px; background-color: transparent; box-shadow: none; border: none; min-width: 0; }
  .dropdown-submenu:hover > .dropdown-submenu-content { display: none; }
  .dropdown-submenu.open > .dropdown-submenu-content { display: block; }
}
.dropdown-submenu { position: relative; }
.dropdown-submenu .dropdown-submenu-content { display: none; position: absolute; right: 100%; left: auto; top: 0; background-color: var(--dropdown-bg); min-width: 220px; box-shadow: var(--shadow-dropdown); border: 1px solid var(--dropdown-border); border-radius: var(--radius-md); padding: 4px; z-index: 1002; }
.dropdown-submenu:hover > .dropdown-submenu-content { display: block; }
.dropdown-submenu .sub-dropbtn { color: var(--text-on-accent); cursor: default; display: flex; justify-content: space-between; align-items: center; text-align: left; padding: 10px 14px; width: 100%; border-radius: var(--radius-sm); }
.dropdown-submenu .sub-dropbtn:hover { background-color: var(--dropdown-hover-bg); }

/* Archivo y listados alfabéticos */
.archive-season-container { margin-left: 15px; margin-bottom: 24px; }
.archive-season-container ul { list-style: disc; padding-left: 20px; }
.archive-season-container li { margin-bottom: 8px; }
.letter-nav { text-align: center; margin-bottom: 20px; padding: 10px; background: var(--bg-surface-raised); border: 1px solid var(--border-subtle); border-radius: var(--radius-md); }
.letter-nav a { display: inline-block; padding: 5px 10px; margin: 2px; background-color: var(--bg-surface); border: 1px solid var(--border-default); border-radius: var(--radius-sm); color: var(--text-primary); text-decoration: none; font-weight: 600; transition: all 0.15s ease; }
.letter-nav a:hover { background-color: var(--accent-brand-hover); color: var(--text-on-accent); border-color: var(--accent-brand-hover); text-decoration: none; }
.letter-nav a.active { background-color: var(--accent-brand); color: var(--text-on-accent); border-color: var(--accent-brand); }
.letter-group { display: none; }
.letter-group.active { display: block; }
.player-list ul, .team-list ul, .players-alphabetical-list ul { list-style: none; padding: 0; columns: 4; column-gap: 20px; }
.player-list li, .team-list li, .players-alphabetical-list li { padding: 5px 0; break-inside: avoid; }
.team-list-link { display: flex; align-items: center; gap: 8px; }
@media (max-width: 980px) { .player-list ul, .team-list ul, .players-alphabetical-list ul { columns: 3; } }
@media (max-width: 768px) { .player-list ul, .team-list ul, .players-alphabetical-list ul { columns: 2; } }
@media (max-width: 480px) { .player-list ul, .team-list ul, .players-alphabetical-list ul { columns: 1; } }

/* Perfil de jugadora */
.player-profile-header-new { display: flex; align-items: center; background-color: var(--bg-surface-raised); border-radius: var(--radius-md); padding: 20px; gap: 28px; margin-bottom: 28px; border: 1px solid var(--border-subtle); flex-wrap: wrap; }
.player-name-container { flex: 1 1 40%; }
.player-name-new { font-size: 2.2rem; color: var(--text-primary); margin: 0; padding: 0; border: none; font-weight: 700; line-height: 1.2; }
.player-bio { flex: 1 1 50%; display: grid; grid-template-columns: repeat(auto-fit, minmax(190px, 1fr)); gap: 12px; }
.bio-item { display: flex; align-items: center; gap: 10px; }
.bio-icon { color: var(--accent-strong); flex-shrink: 0; }
.bio-text { display: flex; flex-direction: column; }
.bio-label { font-size: 0.78rem; color: var(--text-muted); }
.bio-value { font-size: 0.98rem; font-weight: 600; color: var(--text-primary); }

.stats-summary-card { position: relative; background-color: var(--bg-surface-raised); border-radius: var(--radius-md); box-shadow: var(--shadow-sm); padding: 26px 20px 20px; margin-bottom: 36px; border: 1px solid var(--border-subtle); }
.season-tag { position: absolute; top: -12px; left: 50%; transform: translateX(-50%); background-color: var(--accent-brand); color: var(--text-on-accent); font-weight: 700; padding: 4px 16px; border-radius: var(--radius-pill); font-size: 0.85rem; }
.stats-grid { display: grid; grid-template-columns: repeat(6, minmax(0, 1fr)); gap: 12px 10px; text-align: center; align-items: start; }
.stat-item { display: grid; grid-template-rows: 30px 34px minmax(2.4em, auto); row-gap: 6px; justify-items: center; align-items: center; padding: 8px 4px; }
.stat-icon { display: block; height: 28px; width: 28px; margin: 0; color: var(--accent-strong); }
.stat-icon.card-icon { height: 24px; width: 18px; border-radius: 3px; box-sizing: border-box; }
.stat-icon.card-icon.yellow { background-color: var(--card-yellow-bg); border: 1px solid var(--card-yellow-border); }
.stat-icon.card-icon.red { background-color: var(--card-red-bg); border: 1px solid var(--card-red-border); }
.stat-value { font-size: 1.85rem; font-weight: 700; color: var(--text-primary); display: flex; align-items: center; justify-content: center; height: 34px; line-height: 1; margin: 0; font-variant-numeric: tabular-nums; }
.stat-label { font-size: 0.8rem; line-height: 1.2; color: var(--text-muted); margin: 0; display: block; align-self: start; }

.season-accordion-container h3 { text-align: center; border: none; color: var(--text-primary); }
.season-accordion { border: 1px solid var(--border-default); border-radius: var(--radius-md); margin-bottom: 10px; overflow: hidden; background-color: var(--bg-surface); }
.season-header { cursor: pointer; padding: 14px 16px; background-color: var(--bg-surface-raised); color: var(--text-primary); display: flex; justify-content: space-between; align-items: center; font-weight: 600; transition: background-color 0.15s ease; }
.season-header:hover { background-color: var(--bg-surface-hover); }
.season-header h3, .season-header h4 { margin: 0; padding: 0; border: none; color: var(--text-primary); font-size: 1.05rem; }
.season-arrow { transition: transform 0.25s ease; }
.season-accordion.active .season-arrow { transform: rotate(180deg); }
.season-arrow::before { content: '\25bc'; font-size: 0.8em; color: var(--text-muted); }
.season-content { display: none; padding: 15px; border-top: 1px solid var(--border-default); background-color: var(--bg-surface); }

.tab-nav { display: flex; gap: 4px; margin-bottom: 16px; border-bottom: 1px solid var(--border-default); }
.tab-button { background: none; border: none; padding: 10px 16px; cursor: pointer; font-size: 0.95rem; color: var(--text-muted); font-weight: 600; border-bottom: 3px solid transparent; font-family: inherit; transition: color 0.15s ease, border-color 0.15s ease; }
.tab-button:hover { color: var(--text-primary); }
.tab-button.active { color: var(--accent-strong); border-bottom-color: var(--accent-strong); }
.tab-panel { display: none; }
.tab-panel.active { display: block; }
.stats-table-season th, .matches-table-season th { font-size: 0.82rem; padding: 8px 10px; }
.stats-table-season td, .matches-table-season td { font-size: 0.9rem; padding: 9px 10px; }
.team-cell-with-logo { display: flex; align-items: center; gap: 10px; }
.team-cell-with-logo img { max-height: 20px; max-width: 20px; height: auto; width: auto; flex-shrink: 0; }
.team-cell-with-logo a { font-weight: 500; }
@media (max-width: 768px) {
  .player-profile-header-new { flex-direction: column; align-items: flex-start; gap: 18px; }
  .player-name-new { font-size: 1.75rem; text-align: left; }
  .player-bio { width: 100%; }
  .stats-grid { grid-template-columns: repeat(3, minmax(0, 1fr)); }
}
@media (max-width: 480px) {
  .stats-grid { grid-template-columns: repeat(2, minmax(0, 1fr)); }
}

.sub-tab-nav { display: flex; flex-wrap: wrap; gap: 6px; margin-bottom: 15px; padding-bottom: 10px; border-bottom: 1px solid var(--border-subtle); }
.sub-tab-button { background-color: var(--bg-surface-muted); border: 1px solid var(--border-default); border-radius: var(--radius-pill); padding: 6px 13px; cursor: pointer; font-size: 0.84rem; font-weight: 600; color: var(--text-secondary); font-family: inherit; transition: all 0.18s ease; }
.sub-tab-button:hover { background-color: var(--bg-surface-hover); color: var(--text-primary); }
.sub-tab-button.active { background-color: var(--accent-brand); color: var(--text-on-accent); border-color: var(--accent-brand); }
.sub-tab-panel { display: none; }
.sub-tab-panel.active { display: block; }
.card-icon-header { display: inline-block; width: 10px; height: 14px; border-radius: 2px; vertical-align: middle; }
.card-icon-header.yellow { background-color: var(--card-yellow-bg); border: 1px solid var(--card-yellow-border); }
.card-icon-header.red { background-color: var(--card-red-bg); border: 1px solid var(--card-red-border); }

/* Lista de partidos (grid por variante: team=3 cols, club=5 cols, national=6 cols) */
.match-list-container { font-size: 0.9rem; }
.match-list-header { display: grid; grid-template-columns: 95px minmax(0, 1fr) 90px 60px 64px 60px; gap: 10px; font-weight: 700; font-size: 0.78rem; text-transform: uppercase; letter-spacing: 0.03em; color: var(--text-muted); padding: 10px; border-bottom: 2px solid var(--border-default); margin-bottom: 4px; }
.match-list-header > div { text-align: center; }
.match-list-header > div:first-child { text-align: left; }
.match-list-row { display: grid; grid-template-columns: 95px minmax(0, 1fr) 90px 60px 64px 60px; gap: 10px; align-items: center; padding: 11px 10px; border-bottom: 1px solid var(--border-subtle); transition: background-color 0.15s ease; font-variant-numeric: tabular-nums; }
.match-list--team .match-list-header,
.match-list--team .match-list-row { grid-template-columns: 95px minmax(0, 2.2fr) minmax(150px, 1fr); }
.match-list--club .match-list-header,
.match-list--club .match-list-row { grid-template-columns: 95px minmax(0, 1fr) 64px 70px 64px; }
.match-list--national .match-list-header,
.match-list--national .match-list-row { grid-template-columns: 95px minmax(0, 1fr) 90px 60px 64px 60px; }
.match-list-row.clickable-row { cursor: pointer; }
a.match-list-row { text-decoration: none; color: inherit; }
a.match-list-row:hover { text-decoration: none; }
.match-list-row.clickable-row:hover { background-color: var(--bg-surface-hover); }
.match-list-row.cancelled { opacity: 0.6; font-style: italic; cursor: default; }
.cell-date { color: var(--text-muted); font-size: 0.85rem; white-space: nowrap; }
.cell-competition { text-align: center; color: var(--text-secondary); font-size: 0.85rem; }
.cell-match { display: flex; align-items: center; justify-content: space-between; min-width: 0; }
.team-home, .team-away { display: flex; align-items: center; gap: 8px; flex: 1; font-weight: 500; min-width: 0; color: var(--text-primary); }
.team-home { justify-content: flex-end; text-align: right; }
.team-away { justify-content: flex-start; text-align: left; }
.team-home .team-logo-small, .team-away .team-logo-small { max-height: 20px; max-width: 20px; height: auto; width: auto; flex-shrink: 0; }
.match-score { background-color: var(--bg-surface-muted); color: var(--accent-strong); font-weight: 700; padding: 4px 10px; border-radius: var(--radius-sm); margin: 0 10px; white-space: nowrap; font-variant-numeric: tabular-nums; flex-shrink: 0; }
.cell-goals, .cell-minutes, .cell-link { text-align: center; }
.cell-cards { text-align: center; display: flex; gap: 4px; justify-content: center; align-items: center; }
.card-icon-table { display: inline-block; width: 8px; height: 12px; border-radius: 1px; vertical-align: middle; }
.card-icon-table.yellow { background-color: var(--card-yellow-bg); }
.card-icon-table.red { background-color: var(--card-red-bg); }
.card-icon-table.yellow-red {
  position: relative;
  width: 11px;
  height: 12px;
  background: transparent;
}
.card-icon-table.yellow-red::before,
.card-icon-table.yellow-red::after {
  content: "";
  position: absolute;
  width: 7px;
  height: 10px;
  border-radius: 1px;
}
.card-icon-table.yellow-red::before {
  left: 0;
  top: 2px;
  background-color: var(--card-yellow-bg);
}
.card-icon-table.yellow-red::after {
  right: 0;
  top: 0;
  background-color: var(--card-red-bg);
}
@media (max-width: 680px) {
  .match-list-header { display: none; }
  .match-list-row,
  .match-list--team .match-list-row,
  .match-list--club .match-list-row,
  .match-list--national .match-list-row {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: space-between;
    gap: 6px 10px;
    padding: 12px 8px;
  }
  .match-list-row .cell-date { order: 1; font-size: 0.8rem; }
  .match-list-row .cell-competition { order: 2; font-size: 0.8rem; text-align: right; color: var(--text-muted); }
  .match-list-row .cell-match { order: 3; width: 100%; font-size: 0.88rem; }
  .match-list-row .match-score { margin: 0 7px; padding: 3px 8px; font-size: 0.88rem; }
  .match-list-row .cell-goals,
  .match-list-row .cell-cards,
  .match-list-row .cell-minutes {
    order: 4;
    font-size: 0.8rem;
    color: var(--text-secondary);
    background-color: var(--bg-surface-muted);
    padding: 2px 9px;
    border-radius: var(--radius-pill);
  }
  .match-list-row .cell-goals::before { content: "\26bd "; font-size: 0.85em; }
  .match-list-row .cell-minutes::after { content: "'"; }
  .match-list-row .cell-cards:empty { display: none; }
}

/* Cabecera discreta plegable de partidos futuros sin fecha en ficha de club */
.team-future-undated {
  margin-bottom: 12px;
  border: 1px solid var(--border-subtle);
  border-radius: var(--radius-md);
  background-color: var(--bg-surface-raised);
  overflow: hidden;
}
.team-future-summary {
  list-style: none;
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 10px;
  padding: 8px 12px;
  cursor: pointer;
  user-select: none;
  font-size: 0.84rem;
  font-weight: 600;
  color: var(--text-secondary);
  transition: background-color 0.15s ease, color 0.15s ease;
}
.team-future-summary::-webkit-details-marker { display: none; }
.team-future-summary:hover { background-color: var(--bg-surface-hover); color: var(--text-primary); }
.team-future-summary-left { display: inline-flex; align-items: center; gap: 8px; min-width: 0; }
.team-future-count {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  min-width: 22px;
  height: 20px;
  padding: 0 7px;
  border-radius: var(--radius-pill);
  background-color: var(--bg-surface-muted);
  color: var(--text-secondary);
  font-size: 0.76rem;
  font-weight: 700;
  font-variant-numeric: tabular-nums;
}
.team-future-chevron {
  width: 16px;
  height: 16px;
  color: var(--text-muted);
  flex-shrink: 0;
  transition: transform 0.18s ease;
}
.team-future-undated[open] .team-future-chevron { transform: rotate(180deg); }
.team-future-grid {
  display: grid;
  grid-template-columns: repeat(auto-fill, minmax(260px, 1fr));
  gap: 6px;
  padding: 8px 10px 10px;
  border-top: 1px solid var(--border-subtle);
  background-color: var(--bg-surface);
}
.team-future-item {
  display: flex;
  align-items: center;
  gap: 8px;
  padding: 6px 9px;
  border: 1px solid var(--border-subtle);
  border-radius: var(--radius-sm);
  background-color: var(--bg-surface-raised);
  font-size: 0.8rem;
  min-width: 0;
}
.team-future-round {
  font-size: 0.72rem;
  font-weight: 700;
  color: var(--text-muted);
  background-color: var(--bg-surface-muted);
  padding: 2px 6px;
  border-radius: var(--radius-sm);
  white-space: nowrap;
  flex-shrink: 0;
  font-variant-numeric: tabular-nums;
}
.team-future-matchup {
  display: flex;
  align-items: center;
  gap: 5px;
  flex: 1;
  min-width: 0;
}
.team-future-side {
  display: inline-flex;
  align-items: center;
  gap: 4px;
  flex: 1;
  min-width: 0;
  color: var(--text-primary);
  font-weight: 500;
  line-height: 1.2;
}
.team-future-home { justify-content: flex-end; text-align: right; }
.team-future-away { justify-content: flex-start; text-align: left; }
.team-future-logo { width: 16px; height: 16px; object-fit: contain; flex-shrink: 0; }
.team-future-vs { color: var(--text-muted); font-weight: 700; flex-shrink: 0; padding: 0 2px; }
@media (max-width: 680px) {
  .team-future-grid { grid-template-columns: 1fr; }
}

/* --- PERFIL DE EQUIPO --- */
.team-header-container-v5 { display: flex; align-items: center; gap: 24px; padding-bottom: 20px; border-bottom: 1px solid var(--border-default); margin-bottom: 20px; }
.team-logo-main { background-color: var(--crest-plate-bg); padding: 6px; border-radius: var(--radius-md); flex-shrink: 0; }
.team-logo-main img { width: 88px; height: 88px; object-fit: contain; display: block; filter: var(--crest-halo); }
.team-header-info { flex-grow: 1; min-width: 0; }
.team-name-v3 { font-size: 2.3rem; color: var(--text-primary); margin: 0 0 12px 0; font-weight: 700; line-height: 1.15; text-align: left; padding: 0; border: none; }
.team-formerly-note { font-size: 0.85rem; color: var(--text-muted); margin: -6px 0 12px 0; line-height: 1.35; }
.history-alias-note { display: block; font-size: 0.74rem; color: var(--text-muted); font-weight: 400; margin-top: 2px; }
.info-item { display: flex; align-items: center; gap: 10px; }
.info-icon svg { fill: var(--text-muted); width: 20px; height: 20px; flex-shrink: 0; }
.info-text { display: flex; flex-direction: column; min-width: 0; }
.info-label { font-size: 0.72rem; color: var(--text-muted); text-transform: uppercase; font-weight: 600; letter-spacing: 0.03em; }
.info-value { font-size: 0.92rem; font-weight: 600; color: var(--text-primary); overflow-wrap: break-word; }
.info-value a.team-stadium-link { color: var(--accent-strong); text-decoration: none; transition: color 0.15s ease; }
.info-value a.team-stadium-link:hover { text-decoration: underline; }
@media (max-width: 640px) {
  .team-header-container-v5 { gap: 16px; }
  .team-logo-main img { width: 64px; height: 64px; }
  .team-name-v3 { font-size: 1.65rem; margin-bottom: 8px; }
}

.tab-nav-v4 { display: flex; gap: 6px; border-bottom: 1px solid var(--border-default); }
.tab-button-v4 { background: none; border: 1px solid transparent; border-bottom: none; padding: 9px 16px; cursor: pointer; font-size: 0.92rem; color: var(--text-muted); font-weight: 600; margin-bottom: -1px; border-radius: var(--radius-sm) var(--radius-sm) 0 0; font-family: inherit; transition: color 0.15s ease, background-color 0.15s ease; }
.tab-button-v4:hover { color: var(--text-primary); }
.tab-button-v4.active { color: var(--accent-strong); border-color: var(--border-default); background-color: var(--bg-surface); }

.filters-and-pills-container { background-color: var(--bg-surface-raised); border: 1px solid var(--border-subtle); border-radius: var(--radius-md); margin-top: 20px; padding: 14px; }
.filter-bar-v2 { display: flex; flex-wrap: wrap; gap: 14px; margin: 0 0 12px 0; }
.filter-group { display: flex; flex-direction: column; gap: 5px; min-width: 150px; flex: 1 1 160px; }
.filter-group label { font-size: 0.76rem; font-weight: 700; text-transform: uppercase; letter-spacing: 0.03em; color: var(--text-muted); }
.filter-group select {
  padding: 8px 10px;
  border-radius: var(--radius-sm);
  border: 1px solid var(--border-default);
  background-color: var(--bg-surface);
  color: var(--text-primary);
  font-family: inherit;
  font-size: 0.92rem;
  cursor: pointer;
}
.filter-group select:focus { outline: none; border-color: var(--accent-strong); box-shadow: 0 0 0 3px var(--accent-focus); }

.competition-pills-container { display: flex; flex-wrap: wrap; gap: 8px; padding-top: 6px; }
.competition-pill { background-color: var(--bg-surface-muted); color: var(--text-secondary); border: 1px solid var(--border-default); border-radius: var(--radius-pill); padding: 6px 14px; font-size: 0.84rem; font-weight: 600; cursor: pointer; font-family: inherit; transition: all 0.18s ease; }
.competition-pill:hover { background-color: var(--bg-surface-hover); color: var(--text-primary); }
.competition-pill.active { background-color: var(--accent-brand); color: var(--text-on-accent); border-color: var(--accent-brand); }
@media (max-width: 640px) {
  .sub-tab-nav,
  .competition-pills-container {
    flex-wrap: nowrap;
    overflow-x: auto;
    -webkit-overflow-scrolling: touch;
    scrollbar-width: thin;
    padding-bottom: 8px;
  }
  .sub-tab-button,
  .competition-pill {
    flex-shrink: 0;
    white-space: nowrap;
  }
}

.player-roster-table { width: 100%; min-width: 560px; border-collapse: collapse; font-size: 0.9rem; margin-top: 18px; }
.player-roster-table th { padding: 10px; border-bottom: 2px solid var(--border-default); text-align: left; color: var(--text-secondary); font-size: 0.78rem; text-transform: uppercase; background-color: var(--bg-surface-muted); white-space: nowrap; }
.player-roster-table th.sortable { cursor: pointer; user-select: none; }
.player-roster-table th.sortable:hover { color: var(--text-primary); }
.player-roster-table th.sort-asc::after, .player-roster-table th.sort-desc::after { content: ''; display: inline-block; width: 0; height: 0; border-left: 4px solid transparent; border-right: 4px solid transparent; margin-left: 5px; vertical-align: middle; }
.player-roster-table th.sort-asc::after { border-bottom: 5px solid var(--accent-strong); }
.player-roster-table th.sort-desc::after { border-top: 5px solid var(--accent-strong); }
.player-roster-table td { padding: 11px 10px; border-bottom: 1px solid var(--border-subtle); }
.player-roster-table td:not(.player-info-cell) { white-space: nowrap; }
.player-roster-table tbody tr { cursor: pointer; transition: background-color 0.15s ease; }
.player-roster-table tbody tr:hover { background-color: var(--bg-surface-hover); }
.player-roster-table tr:last-child td { border-bottom: none; }
.player-info-cell .player-name { color: var(--accent-strong); font-weight: 700; }
.player-name-link { color: inherit; text-decoration: none; }
.player-name-link:hover { text-decoration: underline; }
.player-info-cell .player-position { font-size: 0.85em; color: var(--text-muted); }

.schedule-match-table { width: 100%; border-collapse: collapse; font-size: 0.9rem; margin-top: 18px; }
.schedule-match-table th { padding: 10px; border-bottom: 2px solid var(--border-default); color: var(--text-secondary); font-size: 0.78rem; text-transform: uppercase; text-align: left; }
.schedule-match-table td { padding: 11px 10px; border-bottom: 1px solid var(--border-subtle); vertical-align: middle; }
.schedule-match-table tbody tr { cursor: pointer; transition: background-color 0.15s ease; }
.schedule-match-table tbody tr:hover { background-color: var(--bg-surface-hover); }
.schedule-match-table tr:last-child td { border-bottom: none; }
.schedule-match-table .th-match { text-align: center; }
.schedule-match-table .td-home { text-align: right; }
.schedule-match-table .td-away { text-align: left; }
.schedule-match-table .td-score { text-align: center; width: 80px; }
.schedule-team-in-table { display: flex; align-items: center; gap: 8px; font-weight: 500; }
.td-home .schedule-team-in-table { justify-content: flex-end; }
.td-away .schedule-team-in-table { justify-content: flex-start; }
.schedule-score-in-table { display: inline-block; font-size: 0.95rem; font-weight: 700; background-color: var(--bg-surface-muted); padding: 4px 10px; border-radius: var(--radius-sm); white-space: nowrap; }

/* --- COMPETITION HUB --- */
.nat-match-date {
  text-align: center;
  margin: 16px 0 4px;
  font-size: 0.88rem;
  color: var(--text-muted);
  font-variant-numeric: tabular-nums;
}
.comp-schedule-round-header { margin-top: 28px; }
.comp-hub-container {
  display: grid;
  grid-template-columns: minmax(0, 1.75fr) minmax(280px, 1fr);
  gap: 24px;
  margin-top: 22px;
  margin-bottom: 36px;
}

.comp-hub-left-col, .comp-hub-right-col, .comp-hub-bottom-row {
  background-color: var(--bg-surface-raised);
  border: 1px solid var(--border-subtle);
  border-radius: var(--radius-md);
  padding: 18px;
}

.comp-hub-section-header {
  display: flex;
  justify-content: space-between;
  align-items: center;
  gap: 8px 12px;
  flex-wrap: wrap;
  border-bottom: 2px solid var(--border-default);
  padding-bottom: 10px;
  margin-bottom: 15px;
}

.comp-hub-section-title {
  margin: 0;
  padding: 0;
  border: none;
  color: var(--text-primary);
  font-size: 1.35rem;
}

.comp-hub-see-all-link {
  font-size: 0.88rem;
  font-weight: 600;
  color: var(--text-muted);
  text-decoration: none;
}
.comp-hub-see-all-link:hover {
  color: var(--accent-strong);
}

.comp-hub-schedule-nav {
  display: flex;
  justify-content: space-between;
  align-items: center;
  margin-bottom: 14px;
  background-color: var(--bg-surface-muted);
  border-radius: var(--radius-md);
  padding: 5px;
}

#comp-hub-round-title {
  margin: 0;
  padding: 0 8px;
  font-size: 1.05rem;
  color: var(--accent-strong);
  text-align: center;
  flex-grow: 1;
}

.comp-hub-nav-arrow {
  background-color: var(--bg-surface);
  border: 1px solid var(--border-default);
  color: var(--text-primary);
  font-size: 1.4rem;
  font-weight: 700;
  border-radius: var(--radius-sm);
  cursor: pointer;
  width: 34px;
  height: 34px;
  line-height: 32px;
  text-align: center;
  padding: 0;
  transition: background-color 0.15s ease;
}
.comp-hub-nav-arrow:hover { background-color: var(--bg-surface-hover); }
.comp-hub-nav-arrow:disabled { background-color: var(--bg-surface-muted); color: var(--text-disabled); border-color: var(--border-subtle); cursor: not-allowed; }

/* Botones de compartir (Hub y Partido) */
.comp-hub-share-btn, .mp-share-btn {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  background: var(--share-btn-bg);
  color: var(--text-on-accent);
  border: none;
  border-radius: var(--radius-pill);
  padding: 7px 16px;
  font-size: 0.84rem;
  font-weight: 600;
  font-family: inherit;
  cursor: pointer;
  transition: all 0.2s ease;
  box-shadow: var(--share-btn-shadow);
  white-space: nowrap;
}
.comp-hub-share-btn:hover, .mp-share-btn:hover {
  background: var(--share-btn-bg-hover);
  box-shadow: var(--share-btn-shadow-hover);
  transform: translateY(-1px);
}
.comp-hub-share-btn:active, .mp-share-btn:active {
  transform: translateY(0);
}
.comp-hub-share-btn svg, .mp-share-btn svg {
  width: 15px;
  height: 15px;
  flex-shrink: 0;
}

.comp-hub-match-row {
  display: block;
  text-decoration: none;
  color: var(--text-primary);
  padding: 13px 10px;
  border-bottom: 1px solid var(--border-subtle);
  border-radius: var(--radius-sm);
  transition: background-color 0.15s ease;
}
.comp-hub-match-row.clickable:hover { background-color: var(--bg-surface-hover); text-decoration: none; }
.comp-hub-match-row:last-child { border-bottom: none; }

.comp-hub-match-teams {
  display: flex;
  align-items: center;
  justify-content: space-between;
  font-size: 1rem;
  font-weight: 500;
}

.comp-hub-team-home, .comp-hub-team-away {
  display: flex;
  align-items: center;
  gap: 9px;
  flex: 1;
  min-width: 0;
}
.comp-hub-team-home { justify-content: flex-end; text-align: right; }
.comp-hub-team-away { justify-content: flex-start; text-align: left; }

.comp-hub-team-logo { width: 24px; height: 24px; object-fit: contain; flex-shrink: 0; }

.comp-hub-match-score {
  font-size: 1.02rem;
  font-weight: 700;
  color: var(--accent-strong);
  background-color: var(--bg-surface-muted);
  padding: 4px 11px;
  border-radius: var(--radius-sm);
  margin: 0 12px;
  min-width: 58px;
  text-align: center;
  font-variant-numeric: tabular-nums;
  flex-shrink: 0;
}

.comp-hub-match-time {
  font-size: 0.82rem;
  color: var(--text-muted);
  text-align: center;
  margin-bottom: 7px;
  display: flex;
  justify-content: space-between;
  gap: 4px 10px;
  flex-wrap: wrap;
}
.comp-hub-match-date { padding-right: 8px; }
.comp-hub-match-stadium { flex-grow: 1; text-align: right; }

.comp-hub-no-matches, .comp-hub-no-stats { padding: 20px; text-align: center; color: var(--text-muted); font-style: italic; }

.comp-hub-right-col { padding: 0; overflow: hidden; }
.comp-hub-stats-tabs { display: flex; background-color: var(--bg-surface-muted); border-bottom: 1px solid var(--border-default); }
.comp-hub-tab-btn {
  flex: 1;
  background: none;
  border: none;
  border-bottom: 3px solid transparent;
  padding: 10px 6px;
  font-size: 0.84rem;
  line-height: 1.2;
  font-weight: 600;
  color: var(--text-muted);
  cursor: pointer;
  font-family: inherit;
  transition: color 0.18s ease, border-color 0.18s ease;
  text-align: center;
}
.comp-hub-tab-btn:hover { color: var(--text-primary); }
.comp-hub-tab-btn.active { color: var(--accent-strong); border-bottom-color: var(--accent-strong); }
.comp-hub-tab-panel { display: none; padding: 15px; }
.comp-hub-tab-panel.active { display: block; }
.comp-hub-stats-list { display: flex; flex-direction: column; gap: 12px; }
.comp-hub-stat-row { display: grid; grid-template-columns: 20px 1fr auto; gap: 10px; align-items: center; font-size: 0.92rem; font-variant-numeric: tabular-nums; }
.comp-hub-stat-row .stat-pos { font-weight: 700; color: var(--text-muted); text-align: right; }
.comp-hub-stat-row .stat-player-team { display: flex; flex-direction: column; min-width: 0; }
.comp-hub-stat-row .stat-player { font-weight: 700; color: var(--accent-strong); text-decoration: none; }
.comp-hub-stat-row .stat-player:hover { text-decoration: underline; }
.comp-hub-stat-row .stat-team { font-size: 0.86rem; color: var(--text-muted); text-decoration: none; }
.comp-hub-stat-row .stat-team:hover { text-decoration: underline; }
.comp-hub-stat-row .stat-value { font-weight: 700; font-size: 1.05rem; text-align: right; color: var(--text-primary); }
.comp-hub-stat-row .stat-value.cards { font-size: 0.88rem; font-weight: 600; white-space: nowrap; }
.stats-see-all { display: block; text-align: right; margin-top: 14px; font-size: 0.88rem; }

.comp-hub-bottom-row { grid-column: 1 / -1; padding: 18px; }

@media (max-width: 850px) {
  .comp-hub-container { grid-template-columns: 1fr; }
  .comp-hub-match-teams { font-size: 0.94rem; }
  .comp-hub-match-score { margin: 0 8px; font-size: 0.95rem; min-width: 50px; padding: 4px 8px; }
  .comp-hub-tab-btn { font-size: 0.82rem; }
}

.comp-hub-title-link { text-decoration: none; color: inherit; }
.comp-hub-title-link:hover .comp-hub-section-title { color: var(--accent-strong); text-decoration: underline; }
.comp-hub-bottom-row .comp-hub-see-all-link { display: none; }

/* ============================== */
/* --- MATCH PAGE REDESIGN ---    */
/* ============================== */
.mp-container { max-width: 100%; margin: 0 auto; }

.mp-scoreboard { display: flex; justify-content: center; align-items: center; margin-bottom: 36px; }
.mp-team { display: flex; align-items: center; flex: 1; }
.mp-team-home { justify-content: flex-end; }
.mp-team-away { justify-content: flex-start; }
.mp-team-name { background-color: var(--accent-brand); color: var(--text-on-accent); padding: 13px 22px; font-weight: 700; font-size: 0.92rem; letter-spacing: 0.02em; border-radius: var(--radius-sm); }
.mp-team-name a, .mp-team-name span { color: var(--text-on-accent); text-decoration: none; }
.mp-team-name a:hover { text-decoration: underline; }
.mp-team-logo { margin: 0 16px; background-color: var(--crest-plate-bg); padding: 6px; border-radius: var(--radius-md); flex-shrink: 0; }
.mp-team-logo img { width: 50px; height: 50px; object-fit: contain; display: block; filter: var(--crest-halo); }
.mp-score-container { display: flex; flex-direction: column; align-items: center; background-color: var(--bg-surface-muted); border: 1px solid var(--border-subtle); padding: 10px 26px; border-radius: var(--radius-md); flex-shrink: 0; }
.mp-score { font-size: 2rem; font-weight: 800; color: var(--text-primary); font-variant-numeric: tabular-nums; line-height: 1.1; }
.mp-status { font-size: 0.76rem; font-weight: 700; margin-top: 4px; color: var(--text-secondary); }
.mp-penalties-note { font-size: 0.76rem; color: var(--text-muted); margin-top: 2px; }
.mp-official-result { color: var(--accent-strong); font-weight: 700; font-size: 0.76rem; margin-top: 3px; }
.mp-share-section { display: flex; justify-content: center; align-items: center; gap: 10px; flex-wrap: wrap; margin: -20px 0 30px; }
.mp-h2h-btn {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  background: var(--bg-surface-raised);
  color: var(--text-primary);
  border: 1px solid var(--border-default);
  border-radius: var(--radius-sm);
  padding: 7px 14px;
  font-size: 0.84rem;
  font-weight: 600;
  text-decoration: none;
  white-space: nowrap;
  transition: background-color 0.15s ease, border-color 0.15s ease, color 0.15s ease;
}
.mp-h2h-btn:hover {
  background: var(--bg-surface-hover);
  border-color: var(--accent-strong);
  color: var(--accent-strong);
  text-decoration: none;
}
.mp-h2h-btn svg { width: 15px; height: 15px; flex-shrink: 0; }
.mp-empty-note { color: var(--text-muted); font-style: italic; font-size: 0.9rem; margin: 8px 0; }

.mp-match-info { display: grid; grid-template-columns: 1fr 1fr; gap: 18px; margin-bottom: 34px; }
.mp-info-box { background-color: var(--bg-surface-raised); border: 1px solid var(--border-subtle); border-radius: var(--radius-md); padding: 18px; }

.mp-goals-summary { display: flex; flex-direction: column; }
.mp-goals-title { font-size: 0.8rem; font-weight: 800; text-align: center; margin-bottom: 14px; text-transform: uppercase; color: var(--text-muted); letter-spacing: 0.04em; }
.mp-goals-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 0; height: 100%; }
.mp-goals-home { text-align: right; border-right: 1px solid var(--border-default); padding-right: 16px; }
.mp-goals-away { text-align: left; padding-left: 16px; }
.mp-goal-row { font-size: 0.9rem; margin-bottom: 8px; color: var(--text-primary); }
.mp-goal-row a { color: inherit; text-decoration: none; }
.mp-goal-row a:hover { text-decoration: underline; color: var(--accent-strong); }
.mp-goal-player { font-weight: 600; }
.mp-goals-home .mp-goal-minute { margin-left: 6px; font-weight: 700; color: var(--text-secondary); font-variant-numeric: tabular-nums; }
.mp-goals-away .mp-goal-minute { margin-right: 6px; font-weight: 700; color: var(--text-secondary); font-variant-numeric: tabular-nums; }
.mp-og-label { font-size: 0.75rem; color: var(--accent-strong); font-weight: 700; margin-left: 4px; }

.mp-detail-row { display: flex; justify-content: space-between; gap: 10px; padding: 10px 0; border-bottom: 1px solid var(--border-subtle); font-size: 0.9rem; font-weight: 500; color: var(--text-primary); }
.mp-detail-row:last-child { border-bottom: none; }
.mp-detail-row a { color: inherit; text-decoration: none; }
.mp-detail-row a:hover { text-decoration: underline; color: var(--accent-strong); }

.mp-referees-list { padding: 0; margin: 0; list-style: none; column-count: 2; column-gap: 18px; }
.mp-referees-list li { padding: 5px 0; font-size: 0.84rem; break-inside: avoid; color: var(--text-secondary); }
.mp-referees-list li a { color: var(--text-primary); text-decoration: none; font-weight: 600; }
.mp-referees-list li a:hover { text-decoration: underline; color: var(--accent-strong); }

.mp-staff-section { border-top: 2px solid var(--border-subtle); padding-top: 28px; margin-top: 24px; }
.mp-staff-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 36px; }
.mp-staff-list { padding: 0; margin: 0; list-style: none; }
.mp-staff-list li { padding: 8px 0; border-bottom: 1px solid var(--border-subtle); font-size: 0.9rem; display: flex; align-items: center; flex-wrap: wrap; gap: 5px; color: var(--text-secondary); }
.mp-staff-list li a { color: var(--text-primary); text-decoration: none; font-weight: 600; }
.mp-staff-list li a:hover { text-decoration: underline; color: var(--accent-strong); }

.mp-competition-header { text-align: center; margin-bottom: 32px; }
.mp-competition-header h2 { font-size: 1.35rem; font-weight: 700; border-bottom: none; margin-top: 0; padding-bottom: 0; }
.mp-competition-header h2 a { color: var(--accent-strong); text-decoration: none; }
.mp-competition-header p { color: var(--text-muted); font-size: 0.9rem; margin-top: 4px; }

.mp-timeline-container { position: relative; padding: 44px 20px; border: 1px solid var(--border-subtle); margin-bottom: 36px; overflow-x: auto; background: var(--bg-surface-raised); border-radius: var(--radius-md); box-shadow: var(--shadow-sm); }
.mp-timeline-inner { position: relative; display: flex; align-items: stretch; justify-content: flex-start; gap: 16px; min-width: max-content; padding: 0 24px; }
.mp-timeline-line { position: absolute; top: 50%; left: 0; right: 0; height: 3px; background-color: var(--accent-brand); transform: translateY(-50%); z-index: 1; }
.mp-timeline-event { display: grid; grid-template-rows: minmax(96px, 1fr) auto minmax(96px, 1fr); justify-items: center; align-items: stretch; min-width: 148px; max-width: 185px; padding: 0 6px; z-index: 2; position: relative; }
.mp-event-content, .mp-event-spacer { min-height: 96px; height: auto; width: 100%; display: flex; flex-direction: column; align-items: center; justify-content: center; }
.mp-event-content { font-size: 0.84rem; font-weight: 700; text-align: center; }
.mp-event-content a { color: var(--text-primary); text-decoration: none; }
.mp-event-content a:hover { text-decoration: underline; color: var(--accent-strong); }
.mp-timeline-event.home .mp-event-content { justify-content: flex-end; padding-bottom: 14px; }
.mp-timeline-event.visitor .mp-event-content { justify-content: flex-start; padding-top: 14px; }
.event-icon { font-size: 1.3em; margin-bottom: 3px; line-height: 1; }
.player-name { font-size: 0.86rem; font-weight: 700; display: block; color: var(--text-primary); line-height: 1.25; overflow-wrap: anywhere; }
.player-stack { display: flex; flex-direction: column; align-items: center; line-height: 1.2; gap: 2px; }
.sub-name { font-size: 0.78rem; font-weight: 400; color: var(--text-muted); overflow-wrap: anywhere; }
.mp-minute { background-color: var(--bg-surface); font-weight: 800; font-size: 1rem; padding: 4px 10px; z-index: 3; color: var(--text-primary); border: 2px solid var(--accent-brand); border-radius: var(--radius-md); min-width: 40px; text-align: center; line-height: 1.1; font-variant-numeric: tabular-nums; align-self: center; }
.mp-timeline-no-events { text-align: center; color: var(--text-muted); font-size: 0.95rem; padding: 28px 0; font-style: italic; }

.mp-lineups-section { border-top: 2px solid var(--border-subtle); padding-top: 28px; }
.mp-section-title { text-align: center; font-size: 1.35rem; margin-bottom: 26px; border-bottom: none; padding-bottom: 0; color: var(--text-primary); }
.mp-lineups-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 36px; }
.mp-lineup-header { display: flex; align-items: center; gap: 14px; margin-bottom: 14px; padding-bottom: 6px; border-bottom: 2px solid var(--accent-brand); }
.mp-lineup-header img { width: 38px; height: 38px; object-fit: contain; }
.mp-lineup-header h4 { font-size: 1.1rem; margin: 0; }
.mp-lineup-header h4 a { color: var(--accent-strong); text-decoration: none; }
.mp-lineup ul { list-style: none; padding: 0; margin: 0; }
.mp-lineup li { padding: 8px 0; border-bottom: 1px solid var(--border-subtle); font-size: 0.94rem; color: var(--text-primary); }
.mp-lineup li a { color: inherit; text-decoration: none; font-weight: 500; }
.mp-lineup li a:hover { text-decoration: underline; color: var(--accent-strong); }
.mp-lineup .mp-lineup-sub-header { margin-top: 18px; font-size: 0.8rem; font-weight: 800; color: var(--text-muted); text-transform: uppercase; letter-spacing: 0.04em; padding-bottom: 6px; border-bottom: 2px solid var(--accent-brand); display: inline-block; }

.mp-notes { background-color: var(--note-bg); border-left: 3px solid var(--note-border); padding: 10px 14px; margin: 12px 0 4px; border-radius: 0 var(--radius-sm) var(--radius-sm) 0; }
.mp-notes-label { display: block; margin-bottom: 4px; font-size: 0.82rem; color: var(--text-secondary); text-transform: uppercase; letter-spacing: 0.04em; }
.mp-notes-text { margin: 0; font-size: 0.92rem; line-height: 1.5; color: var(--text-primary); }

.mp-penales-section { border-top: 2px solid var(--border-subtle); padding-top: 28px; margin-top: 16px; }
.mp-penales-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 36px; }
.mp-penales-grid h4 { font-size: 1.1rem; margin-bottom: 14px; color: var(--text-primary); }
.mp-penales-grid ul { list-style: none; padding: 0; }
.mp-penales-grid li { padding: 8px 0; border-bottom: 1px solid var(--border-subtle); font-size: 0.94rem; }
.mp-penales-grid li a { color: inherit; text-decoration: none; }
.mp-penales-grid li a:hover { text-decoration: underline; color: var(--accent-strong); }

@media (max-width: 768px) {
  .mp-scoreboard {
    display: grid;
    grid-template-columns: minmax(0, 1fr) auto minmax(0, 1fr);
    gap: 8px;
    align-items: start;
    margin-bottom: 28px;
  }
  .mp-team {
    flex-direction: column;
    align-items: center;
    justify-content: flex-start;
    gap: 8px;
    min-width: 0;
  }
  .mp-team-home .mp-team-logo { order: 1; }
  .mp-team-home .mp-team-name { order: 2; }
  .mp-team-logo { margin: 0; }
  .mp-team-logo img { width: 44px; height: 44px; }
  .mp-team-name { padding: 7px 10px; font-size: 0.8rem; text-align: center; width: 100%; overflow-wrap: break-word; }
  .mp-score-container { padding: 8px 12px; }
  .mp-score { font-size: 1.5rem; }
  .mp-share-section { margin: -10px 0 24px; }
  .mp-match-info { grid-template-columns: 1fr; }
  .mp-lineups-grid, .mp-penales-grid, .mp-staff-grid { grid-template-columns: 1fr; }

  /* Cronología vertical de eje central en móvil */
  .mp-timeline-container { overflow-x: visible; padding: 22px 12px; }
  .mp-timeline-inner { flex-direction: column; min-width: 0; width: 100%; padding: 8px 0; gap: 14px; }
  .mp-timeline-line { top: 0; bottom: 0; left: 50%; right: auto; width: 2px; height: auto; transform: translateX(-50%); }
  .mp-timeline-event {
    display: grid;
    grid-template-columns: minmax(0, 1fr) auto minmax(0, 1fr);
    grid-template-rows: auto;
    width: 100%;
    min-width: 0;
    max-width: none;
    gap: 10px;
    align-items: center;
    padding: 0;
  }
  .mp-event-content, .mp-event-spacer { height: auto; min-height: 0; }
  .mp-timeline-event.home .mp-event-content { justify-content: center; align-items: flex-end; text-align: right; padding-bottom: 0; }
  .mp-timeline-event.visitor .mp-event-content { justify-content: center; align-items: flex-start; text-align: left; padding-top: 0; }
  .mp-timeline-event.home .player-stack { align-items: flex-end; }
  .mp-timeline-event.visitor .player-stack { align-items: flex-start; }
  .mp-minute { font-size: 0.92rem; min-width: 36px; padding: 3px 7px; }
}
@media (max-width: 640px) {
  .mp-referees-list { column-count: 1; }
}

/* ============================== */
/* --- STADIUM / REF / STAFF ---  */
/* ============================== */
.sp-container { max-width: 100%; margin: 0 auto; }
.sp-header { text-align: center; margin-bottom: 28px; padding-bottom: 18px; border-bottom: 2px solid var(--border-subtle); }
.sp-header h2 { font-size: 1.7rem; color: var(--accent-strong); border-bottom: none; padding-bottom: 0; margin: 0 0 5px 0; }
.sp-header .sp-subtitle { font-size: 0.9rem; color: var(--text-muted); }
.sp-city-subtitle { font-size: 0.62em; color: var(--text-secondary); vertical-align: middle; font-weight: 500; margin-left: 6px; }
.sp-match-row-cancelled { opacity: 0.6; font-style: italic; }

.sp-history-section { padding-top: 4px; }
.sp-section-title { text-align: center; font-size: 1.25rem; margin-bottom: 18px; border-bottom: none; padding-bottom: 0; color: var(--text-primary); }
.sp-table { width: 100%; border-collapse: collapse; font-size: 0.9rem; }
.sp-table th { background-color: var(--bg-surface-muted); color: var(--text-secondary); padding: 10px 12px; text-align: left; font-weight: 700; font-size: 0.8rem; text-transform: uppercase; letter-spacing: 0.03em; border-bottom: 2px solid var(--border-default); }
.sp-table th.sp-col-match,
.sp-table .details-row .sp-table th.sp-col-match { text-align: center; }
.sp-table td { padding: 10px 12px; border-bottom: 1px solid var(--border-subtle); vertical-align: middle; color: var(--text-primary); }
.sp-table tr:hover { background-color: var(--bg-surface-hover); }
.sp-table a { color: inherit; text-decoration: none; }
.sp-table a:hover { text-decoration: underline; color: var(--accent-strong); }
.sp-table a.sp-match-link,
.sp-table a.sp-match-link:hover { text-decoration: none; color: inherit; }
.sp-table a.sp-match-link:hover .sp-team-name { text-decoration: underline; color: var(--accent-strong); }
.sp-clickable-row { cursor: pointer; }
.sp-clickable-row:hover { background-color: var(--accent-soft-bg); }
.sp-match-cell {
  display: grid;
  grid-template-columns: minmax(0, 1fr) auto minmax(0, 1fr);
  align-items: center;
  gap: 8px;
  width: 100%;
  min-width: 240px;
}
.sp-team-side { display: inline-flex; align-items: center; gap: 7px; min-width: 0; }
.sp-team-home { justify-content: flex-end; text-align: right; }
.sp-team-away { justify-content: flex-start; text-align: left; }
.sp-table-logo { width: 20px; height: 20px; object-fit: contain; flex-shrink: 0; }
.sp-team-name { font-weight: 600; white-space: normal; overflow-wrap: break-word; line-height: 1.25; }
.sp-result { font-weight: 700; text-align: center; padding: 3px 8px; background-color: var(--bg-surface-muted); border-radius: var(--radius-sm); font-variant-numeric: tabular-nums; color: var(--accent-strong); white-space: nowrap; }

.sp-table .summary-row { cursor: pointer; }
.sp-table .summary-row:hover { background-color: var(--accent-soft-bg); }
.sp-table .summary-row td:first-child::before { content: '\25B6 '; font-size: 0.8em; color: var(--accent-strong); }
.sp-table .summary-row.active td:first-child::before { content: '\25BC '; }
.sp-table .details-row { display: none; }
.sp-table .details-row > td { padding: 0; border-bottom: 2px solid var(--accent-brand); }
.sp-table .details-row .details-content { padding: 14px 16px; background-color: var(--bg-surface-raised); }
.sp-table .details-row .sp-table { margin: 0; }
.sp-table .details-row .sp-table th { background-color: var(--bg-surface-muted); color: var(--text-secondary); }

@media (max-width: 768px) {
  .sp-table { font-size: 0.84rem; }
  .sp-table th, .sp-table td { padding: 8px 6px; }
  .sp-match-cell { min-width: 210px; gap: 6px; }
  .sp-team-name { font-size: 0.8rem; }
}

/* ============================================================
   MULTI-LANGUAGE SPA SYSTEM
   Each element can contain multiple .lang-XX spans.
   Only the span matching html[lang] is shown.
   ============================================================ */
.lang-mk, .lang-sq, .lang-es, .lang-en, .lang-lat { display: none; }
html[lang="mk"] .lang-mk { display: inline; }
html[lang="sq"] .lang-sq, html[lang="sq"] .lang-lat { display: inline; }
html[lang="es"] .lang-es, html[lang="es"] .lang-lat { display: inline; }
html[lang="en"] .lang-en, html[lang="en"] .lang-lat { display: inline; }

/* Language selector buttons */
.lang-btn {
  appearance: none;
  border: none;
  background: transparent;
  color: var(--text-secondary);
  font-family: inherit;
  font-size: 0.82rem;
  font-weight: 600;
  padding: 5px 10px;
  min-height: 28px;
  border-radius: var(--radius-pill);
  cursor: pointer;
  transition: background-color 0.16s ease, color 0.16s ease;
}
.lang-btn:hover { background-color: var(--bg-surface-hover); color: var(--text-primary); }
.lang-btn.active { background-color: var(--accent-brand); color: var(--text-on-accent); font-weight: 700; }
.lang-btn:focus-visible { outline: none; box-shadow: 0 0 0 2px var(--accent-focus); }
@media (max-width: 520px) {
  .top-utility-bar { gap: 8px; }
  .language-selector { gap: 2px; padding: 2px; }
  .lang-btn { font-size: 0.76rem; padding: 4px 7px; }
  .theme-toggle-btn { padding: 6px 8px; flex-shrink: 0; }
}

/* Footer global de última actualización */
.site-footer {
  margin-top: 44px;
  padding-top: 18px;
  border-top: 1px solid var(--border-subtle);
  display: flex;
  justify-content: space-between;
  align-items: center;
  gap: 14px 24px;
  flex-wrap: wrap;
  font-size: 0.84rem;
  color: var(--text-muted);
}
.site-footer-meta { display: flex; flex-direction: column; gap: 4px; }
.site-footer-updated {
  display: inline-flex;
  align-items: center;
  flex-wrap: wrap;
  gap: 6px;
  color: var(--text-secondary);
  font-weight: 500;
}
.site-footer-updated time {
  color: var(--text-primary);
  font-weight: 600;
  font-variant-numeric: tabular-nums;
}
.site-footer-clock { width: 14px; height: 14px; color: var(--accent-strong); flex-shrink: 0; }
.site-footer-source { font-size: 0.8rem; color: var(--text-muted); }
.site-footer-links {
  display: inline-flex;
  align-items: center;
  flex-wrap: wrap;
  gap: 14px;
}
.site-footer-links a {
  color: var(--text-secondary);
  font-weight: 600;
  text-decoration: none;
  transition: color 0.15s ease;
}
.site-footer-links a:hover { color: var(--accent-strong); text-decoration: underline; }
@media (max-width: 640px) {
  .site-footer {
    flex-direction: column;
    align-items: center;
    text-align: center;
    margin-top: 32px;
  }
  .site-footer-updated, .site-footer-links { justify-content: center; }
}

/* ==========================================================================
   FORMA RECIENTE EN CLASIFICACION, RACHAS Y CARA A CARA (PERFIL DE EQUIPO)
   ========================================================================== */
.form-cell { white-space: nowrap; text-align: center; }
.form-chips {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  gap: 3px;
  vertical-align: middle;
}
.form-chip {
  position: relative;
  display: inline-flex;
  align-items: center;
  justify-content: center;
  width: 21px;
  height: 21px;
  border-radius: 3px;
  font-size: 0.72rem;
  font-weight: 700;
  line-height: 1;
  text-decoration: none;
  color: #ffffff;
  transition: opacity 0.12s ease;
  flex-shrink: 0;
}
a.form-chip:hover { opacity: 0.85; text-decoration: none; color: #ffffff; }
.form-chip--w { background-color: #16a34a; }
.form-chip--d { background-color: #ca8a04; }
.form-chip--l { background-color: #dc2626; }
.form-chip--empty {
  background-color: var(--bg-surface-muted);
  color: var(--text-disabled);
  border: 1px solid var(--border-subtle);
}
html[data-theme='dark'] .form-chip--w { background-color: #15803d; }
html[data-theme='dark'] .form-chip--d { background-color: #a16207; }
html[data-theme='dark'] .form-chip--l { background-color: #b91c1c; }

.comp-hub-h2h-link {
  display: inline-flex;
  align-items: center;
  padding: 2px 7px;
  border-radius: 3px;
  border: 1px solid var(--border-default);
  background: var(--bg-surface);
  color: var(--accent-strong);
  font-size: 0.72rem;
  font-weight: 700;
  text-decoration: none;
  margin-left: auto;
  transition: border-color 0.12s ease, background-color 0.12s ease;
}
.comp-hub-h2h-link:hover {
  background: var(--bg-surface-hover);
  border-color: var(--accent-strong);
  text-decoration: none;
}

/* Interruptor segmentado sobrio (usado en forma y cara a cara) */
.segmented-control {
  display: inline-flex;
  align-items: stretch;
  border: 1px solid var(--border-default);
  border-radius: 4px;
  background: var(--bg-surface);
  overflow: hidden;
}
.seg-btn {
  border: none;
  border-right: 1px solid var(--border-subtle);
  background: transparent;
  color: var(--text-secondary);
  font-family: inherit;
  font-size: 0.84rem;
  font-weight: 600;
  line-height: 1.25;
  padding: 8px 12px;
  cursor: pointer;
  white-space: nowrap;
  transition: background-color 0.12s ease, color 0.12s ease;
}
.seg-btn:last-child { border-right: none; }
.seg-btn:hover { background: var(--bg-surface-hover); color: var(--text-primary); }
.seg-btn.active {
  background: var(--accent-brand);
  color: var(--text-on-accent);
}
.team-form-header .seg-btn {
  padding: 4px 10px;
  font-size: 0.78rem;
}

/* Bloque de forma y rachas en el perfil de equipo */
.team-form-card {
  background: var(--bg-surface-raised);
  border: 1px solid var(--border-default);
  border-radius: 4px;
  padding: 14px 16px;
  margin: 16px 0;
}
.team-form-header {
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 12px;
  flex-wrap: wrap;
  margin-bottom: 12px;
}
.team-form-title {
  margin: 0;
  font-size: 0.94rem;
  font-weight: 700;
  color: var(--text-primary);
}
.team-form-strip {
  display: grid;
  grid-template-columns: repeat(auto-fill, minmax(110px, 1fr));
  gap: 8px;
  margin-bottom: 12px;
}
.team-form-tile {
  display: flex;
  flex-direction: column;
  align-items: center;
  gap: 5px;
  padding: 8px 7px;
  border-radius: 4px;
  background: var(--bg-surface);
  border: 1px solid var(--border-subtle);
  text-decoration: none;
  color: var(--text-primary);
  transition: border-color 0.12s ease, background-color 0.12s ease;
}
.team-form-tile:hover {
  border-color: var(--border-strong);
  background: var(--bg-surface-hover);
  text-decoration: none;
}
.team-form-tile-top {
  width: 100%;
  display: flex;
  align-items: center;
  justify-content: space-between;
  font-size: 0.7rem;
  color: var(--text-muted);
  font-weight: 600;
}
.team-form-venue-badge {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  min-width: 18px;
  height: 18px;
  padding: 0 4px;
  border-radius: 3px;
  background: var(--bg-surface-muted);
  color: var(--text-secondary);
  font-size: 0.68rem;
  font-weight: 700;
}
.team-form-tile-opp {
  display: flex;
  align-items: center;
  gap: 5px;
  max-width: 100%;
}
.team-form-tile-logo {
  width: 22px;
  height: 22px;
  object-fit: contain;
  flex-shrink: 0;
}
.team-form-tile-score {
  font-size: 0.86rem;
  font-weight: 700;
  font-variant-numeric: tabular-nums;
  color: var(--text-primary);
}
.team-form-tile-name {
  font-size: 0.72rem;
  color: var(--text-secondary);
  white-space: nowrap;
  overflow: hidden;
  text-overflow: ellipsis;
  max-width: 100%;
  text-align: center;
}
.team-streaks-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(150px, 1fr));
  gap: 8px;
}
.team-streak-kpi {
  background: var(--bg-surface);
  border: 1px solid var(--border-subtle);
  border-radius: 4px;
  padding: 9px 11px;
  display: flex;
  flex-direction: column;
  gap: 3px;
}
.team-streak-kpi-label {
  font-size: 0.72rem;
  font-weight: 600;
  color: var(--text-muted);
}
.team-streak-kpi-val {
  font-size: 0.94rem;
  font-weight: 700;
  color: var(--text-primary);
  font-variant-numeric: tabular-nums;
}
.team-streak-kpi-sub {
  font-size: 0.74rem;
  color: var(--text-secondary);
}

/* Radiografía de goles por tramos de minuto */
.goal-timing-block {
  margin-top: 12px;
  padding-top: 12px;
  border-top: 1px solid var(--border-subtle);
}
.goal-timing-header {
  display: flex;
  align-items: center;
  justify-content: space-between;
  flex-wrap: wrap;
  gap: 8px;
  margin-bottom: 8px;
}
.goal-timing-title {
  font-size: 0.82rem;
  font-weight: 700;
  color: var(--text-secondary);
}
.goal-timing-legend {
  display: inline-flex;
  align-items: center;
  gap: 12px;
  font-size: 0.74rem;
  color: var(--text-muted);
}
.goal-timing-dot {
  display: inline-block;
  width: 9px;
  height: 9px;
  border-radius: 2px;
  margin-right: 4px;
  vertical-align: middle;
}
.goal-timing-dot--for { background: #16a34a; }
.goal-timing-dot--against { background: #dc2626; }
.goal-timing-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(92px, 1fr));
  gap: 8px;
}
.goal-timing-bucket {
  background: var(--bg-surface);
  border: 1px solid var(--border-subtle);
  border-radius: 4px;
  padding: 7px 8px;
  display: flex;
  flex-direction: column;
  gap: 4px;
}
.goal-timing-bucket-label {
  font-size: 0.72rem;
  font-weight: 700;
  color: var(--text-muted);
  text-align: center;
  font-variant-numeric: tabular-nums;
}
.goal-timing-bar-row {
  display: flex;
  align-items: center;
  gap: 5px;
  font-size: 0.72rem;
  font-variant-numeric: tabular-nums;
}
.goal-timing-track {
  flex: 1;
  height: 6px;
  border-radius: 2px;
  background: var(--bg-surface-muted);
  overflow: hidden;
}
.goal-timing-fill--for { height: 100%; background: #16a34a; }
.goal-timing-fill--against { height: 100%; background: #dc2626; }
.goal-timing-num { min-width: 18px; text-align: right; font-weight: 700; color: var(--text-primary); }

/* Pestaña Cara a cara en el perfil de equipo */
.h2h-controls { margin-bottom: 16px; }
.h2h-toolbar { align-items: flex-end; gap: 14px 18px; margin-bottom: 0; }
.h2h-toolbar > .filter-group:first-child { flex: 0 1 220px; }
.h2h-seg-group { flex: 0 0 auto; min-width: 0; }
.h2h-seg-label {
  font-size: 0.76rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.03em;
  color: var(--text-muted);
}

.h2h-summary-table { width: 100%; border-collapse: collapse; font-size: 0.88rem; }
.h2h-summary-table th {
  text-align: center;
  padding: 9px 8px;
  font-size: 0.78rem;
  color: var(--text-muted);
  border-bottom: 2px solid var(--border-default);
  white-space: nowrap;
}
.h2h-summary-table th.h2h-col-rival { text-align: left; }
.h2h-summary-table th.sortable { cursor: pointer; user-select: none; }
.h2h-summary-table th.sortable:hover { color: var(--accent-strong); }
.h2h-summary-table td {
  text-align: center;
  padding: 9px 8px;
  border-bottom: 1px solid var(--border-subtle);
  font-variant-numeric: tabular-nums;
}
.h2h-summary-row { cursor: pointer; transition: background-color 0.12s ease; }
.h2h-summary-row:hover { background-color: var(--bg-surface-hover); }
.h2h-rival-cell {
  display: flex;
  align-items: center;
  gap: 9px;
  text-align: left;
  font-weight: 600;
  color: var(--text-primary);
}
.h2h-rival-logo { width: 24px; height: 24px; object-fit: contain; flex-shrink: 0; }

.h2h-back-btn {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  border: 1px solid var(--border-default);
  background: var(--bg-surface);
  color: var(--text-primary);
  font-family: inherit;
  font-size: 0.82rem;
  font-weight: 600;
  padding: 6px 12px;
  border-radius: 4px;
  cursor: pointer;
  margin-bottom: 14px;
  transition: border-color 0.12s ease, color 0.12s ease;
}
.h2h-back-btn:hover { border-color: var(--accent-strong); color: var(--accent-strong); }

.h2h-duel-card {
  background: var(--bg-surface-raised);
  border: 1px solid var(--border-default);
  border-radius: 4px;
  padding: 16px 18px;
  margin-bottom: 14px;
}
.h2h-duel-cat-badge {
  display: inline-block;
  font-size: 0.72rem;
  font-weight: 700;
  padding: 2px 8px;
  border-radius: 3px;
  border: 1px solid var(--border-default);
  background: var(--bg-surface);
  color: var(--text-secondary);
  margin-bottom: 12px;
}
.h2h-duel-header {
  display: grid;
  grid-template-columns: 1fr auto 1fr;
  align-items: center;
  gap: 16px;
  margin-bottom: 14px;
}
.h2h-duel-side {
  display: flex;
  flex-direction: column;
  align-items: center;
  text-align: center;
  gap: 6px;
}
.h2h-duel-logo { width: 50px; height: 50px; object-fit: contain; }
.h2h-duel-team-name {
  font-size: 0.98rem;
  font-weight: 700;
  color: var(--text-primary);
  text-decoration: none;
}
a.h2h-duel-team-name:hover { color: var(--accent-strong); text-decoration: underline; }
.h2h-duel-center {
  display: flex;
  align-items: center;
  justify-content: center;
  gap: 16px;
  text-align: center;
}
.h2h-big-stat { display: flex; flex-direction: column; align-items: center; }
.h2h-big-num {
  font-size: 1.7rem;
  font-weight: 800;
  line-height: 1.1;
  font-variant-numeric: tabular-nums;
}
.h2h-big-num--w { color: #16a34a; }
.h2h-big-num--d { color: #ca8a04; }
.h2h-big-num--l { color: #dc2626; }
.h2h-big-lbl { font-size: 0.72rem; font-weight: 600; color: var(--text-muted); margin-top: 2px; }
.h2h-tug-bar {
  display: flex;
  height: 6px;
  border-radius: 2px;
  overflow: hidden;
  background: var(--bg-surface-muted);
  gap: 2px;
}
.h2h-tug-seg--w { background: #16a34a; }
.h2h-tug-seg--d { background: #ca8a04; }
.h2h-tug-seg--l { background: #dc2626; }
.h2h-recent-form-block {
  display: flex;
  flex-direction: column;
  align-items: center;
  gap: 4px;
  margin-top: 4px;
}
.h2h-recent-form-caption {
  font-size: 0.7rem;
  color: var(--text-muted);
  font-weight: 600;
}

.h2h-kpi-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(160px, 1fr));
  gap: 8px;
  margin-bottom: 14px;
}
.h2h-kpi-box {
  background: var(--bg-surface);
  border: 1px solid var(--border-default);
  border-radius: 4px;
  padding: 10px 12px;
  display: flex;
  flex-direction: column;
  gap: 3px;
}
.h2h-kpi-label { font-size: 0.73rem; color: var(--text-muted); font-weight: 600; }
.h2h-kpi-value { font-size: 0.96rem; font-weight: 700; color: var(--text-primary); font-variant-numeric: tabular-nums; }
.h2h-kpi-link { color: var(--accent-strong); text-decoration: none; font-weight: 700; }
.h2h-kpi-link:hover { text-decoration: underline; }
.h2h-kpi-sub { font-size: 0.74rem; color: var(--text-secondary); }

.h2h-upcoming-banner {
  display: flex;
  align-items: center;
  justify-content: space-between;
  flex-wrap: wrap;
  gap: 10px;
  padding: 10px 14px;
  border-radius: 4px;
  background: var(--bg-surface-raised);
  border: 1px solid var(--border-default);
  border-left: 3px solid var(--accent-strong);
  margin-bottom: 14px;
}
.h2h-upcoming-label {
  font-size: 0.74rem;
  font-weight: 700;
  color: var(--accent-strong);
}
.h2h-upcoming-meta { font-size: 0.85rem; font-weight: 600; color: var(--text-primary); }

.h2h-two-col {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(310px, 1fr));
  gap: 14px;
  margin-bottom: 16px;
}
.h2h-list-card {
  background: var(--bg-surface-raised);
  border: 1px solid var(--border-default);
  border-radius: 4px;
  padding: 12px 14px;
  overflow-x: auto;
}
.h2h-list-title {
  margin: 0 0 8px 0;
  font-size: 0.88rem;
  font-weight: 700;
  color: var(--text-primary);
}
.h2h-mini-table {
  width: 100%;
  border-collapse: collapse;
  font-size: 0.82rem;
  font-variant-numeric: tabular-nums;
}
.h2h-mini-table th {
  padding: 5px 8px;
  font-size: 0.72rem;
  font-weight: 600;
  color: var(--text-muted);
  border-bottom: 1px solid var(--border-default);
  text-align: center;
  white-space: nowrap;
}
.h2h-mini-table th:not(.h2h-mt-name),
.h2h-mini-table td:not(.h2h-mt-name) { width: 1%; white-space: nowrap; }
.h2h-mini-table th.h2h-mt-name { text-align: left; }
.h2h-mini-table th.h2h-mt-club { border-bottom: none; padding-bottom: 2px; }
.h2h-mini-table td {
  padding: 6px 8px;
  border-bottom: 1px solid var(--border-subtle);
  text-align: center;
  color: var(--text-primary);
}
.h2h-mini-table tbody tr:last-child td { border-bottom: none; }
.h2h-mini-table td.h2h-mt-name { text-align: left; }
.h2h-mini-table .h2h-mt-sep { border-left: 1px solid var(--border-subtle); }
.h2h-mini-table .h2h-mt-num-strong { font-weight: 700; }
.h2h-mini-table .h2h-mt-num-muted { color: var(--text-secondary); }
.h2h-person-left { display: inline-flex; align-items: center; gap: 6px; min-width: 0; }
.h2h-person-name {
  color: var(--text-primary);
  font-weight: 600;
  text-decoration: none;
}
.h2h-person-name:hover { color: var(--accent-strong); text-decoration: underline; }
.h2h-mini-crest { width: 16px; height: 16px; object-fit: contain; vertical-align: middle; }
.h2h-expand-link {
  display: inline-block;
  margin-top: 8px;
  padding: 0;
  border: none;
  background: none;
  color: var(--accent-strong);
  font-family: inherit;
  font-size: 0.78rem;
  font-weight: 600;
  cursor: pointer;
}
.h2h-expand-link:hover { text-decoration: underline; }
.h2h-history-title {
  margin: 4px 0 10px 0;
  font-size: 0.92rem;
  font-weight: 700;
  color: var(--text-primary);
}

@media (max-width: 680px) {
  .form-chip { width: 19px; height: 19px; font-size: 0.66rem; }
  .h2h-duel-header { grid-template-columns: 1fr; gap: 12px; }
  .h2h-duel-logo { width: 42px; height: 42px; }
  .team-form-strip { grid-template-columns: repeat(auto-fill, minmax(96px, 1fr)); }
}

/* ==========================================================================
   MIGAS DE PAN, SUBNAVEGACION DE COMPETICION, BUSCADOR Y DIRECTORIOS SOBRIOS
   ========================================================================== */
.breadcrumb-bar {
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 10px 16px;
  flex-wrap: wrap;
  padding: 8px 0 10px;
  margin-bottom: 12px;
  border-bottom: 1px solid var(--border-subtle);
  font-size: 0.8rem;
  color: var(--text-muted);
}
.breadcrumb-trail { display: inline-flex; align-items: center; flex-wrap: wrap; gap: 6px; min-width: 0; }
.breadcrumb-link { color: var(--text-secondary); font-weight: 500; text-decoration: none; }
.breadcrumb-link:hover { color: var(--accent-strong); text-decoration: underline; }
.breadcrumb-parent { color: var(--text-muted); font-weight: 500; }
.breadcrumb-sep { color: var(--text-disabled); user-select: none; }
.breadcrumb-current { color: var(--text-primary); font-weight: 600; }
.breadcrumb-right { display: inline-flex; align-items: center; gap: 8px; flex-shrink: 0; }

.comp-season-switch-wrap { display: inline-flex; align-items: center; gap: 7px; }
.comp-season-switch-lbl {
  font-size: 0.74rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.03em;
  color: var(--text-muted);
}
.comp-season-select {
  padding: 4px 8px;
  border: 1px solid var(--border-default);
  border-radius: 3px;
  background: var(--bg-surface);
  color: var(--text-primary);
  font-family: inherit;
  font-size: 0.82rem;
  font-weight: 600;
  font-variant-numeric: tabular-nums;
  cursor: pointer;
}
.comp-season-select:focus { outline: none; border-color: var(--accent-strong); }

.comp-subnav {
  display: flex;
  align-items: stretch;
  gap: 2px;
  border-bottom: 1px solid var(--border-default);
  margin: 0 0 18px 0;
  overflow-x: auto;
  -webkit-overflow-scrolling: touch;
  scrollbar-width: thin;
}
.comp-subnav-link {
  display: inline-flex;
  align-items: center;
  padding: 8px 14px;
  margin-bottom: -1px;
  border-bottom: 2px solid transparent;
  color: var(--text-secondary);
  font-size: 0.86rem;
  font-weight: 600;
  white-space: nowrap;
  text-decoration: none;
  transition: color 0.12s ease, border-color 0.12s ease;
}
.comp-subnav-link:hover { color: var(--text-primary); text-decoration: none; }
.comp-subnav-link.active {
  color: var(--accent-strong);
  border-bottom-color: var(--accent-strong);
  font-weight: 700;
}

/* Buscador agrupado y panel no destructivo */
.search-group-header {
  padding: 6px 12px 4px;
  font-size: 0.7rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.04em;
  color: var(--text-muted);
  background: var(--bg-surface-raised);
  border-bottom: 1px solid var(--border-subtle);
}
#search-suggestions a.search-suggestion-item {
  display: flex;
  align-items: center;
  gap: 8px;
  padding: 8px 12px;
  font-size: 0.9rem;
}
#search-suggestions a.search-suggestion-item.is-active,
#search-suggestions a.search-suggestion-item:hover {
  background: var(--bg-surface-hover);
  color: var(--accent-strong);
}
.search-item-crest { width: 18px; height: 18px; object-fit: contain; flex-shrink: 0; }
.search-results-header {
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 12px;
  flex-wrap: wrap;
  border-bottom: 2px solid var(--border-default);
  padding-bottom: 10px;
  margin-bottom: 16px;
}
.search-results-header h2 { margin: 0; padding: 0; border: none; font-size: 1.35rem; }
.search-close-btn {
  padding: 6px 12px;
  border: 1px solid var(--border-default);
  border-radius: 4px;
  background: var(--bg-surface);
  color: var(--text-primary);
  font-family: inherit;
  font-size: 0.82rem;
  font-weight: 600;
  cursor: pointer;
}
.search-close-btn:hover { border-color: var(--accent-strong); color: var(--accent-strong); }
.search-results-group-title {
  margin: 18px 0 8px;
  padding: 0 0 4px;
  border-bottom: 1px solid var(--border-default);
  font-size: 0.82rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.03em;
  color: var(--text-muted);
}
#search-results-list ul { list-style: none; padding: 0; margin: 0; }
#search-results-list li {
  display: flex;
  align-items: center;
  gap: 8px;
  margin-bottom: 6px;
  padding: 8px 12px;
  background: var(--bg-surface-raised);
  border: 1px solid var(--border-subtle);
  border-radius: 4px;
}
#search-results-list a { font-size: 0.96rem; }

/* Directorios sobrios de clubes y jugadoras */
.directory-toolbar {
  display: flex;
  align-items: center;
  gap: 12px;
  flex-wrap: wrap;
  margin: 12px 0 18px;
}
.directory-filter-input {
  flex: 1 1 220px;
  max-width: 340px;
  padding: 7px 10px;
  border: 1px solid var(--border-default);
  border-radius: 4px;
  background: var(--bg-surface);
  color: var(--text-primary);
  font-family: inherit;
  font-size: 0.88rem;
}
.directory-filter-input:focus { outline: none; border-color: var(--accent-strong); }
.directory-count-meta {
  font-size: 0.8rem;
  font-weight: 600;
  color: var(--text-muted);
  font-variant-numeric: tabular-nums;
  margin-left: auto;
}
.clubs-grid {
  display: grid;
  grid-template-columns: repeat(auto-fill, minmax(215px, 1fr));
  gap: 8px;
}
.club-dir-card {
  display: flex;
  align-items: center;
  gap: 10px;
  padding: 9px 11px;
  border: 1px solid var(--border-default);
  border-radius: 4px;
  background: var(--bg-surface-raised);
  color: var(--text-primary);
  text-decoration: none;
  font-weight: 600;
  font-size: 0.9rem;
  transition: border-color 0.12s ease, background-color 0.12s ease;
}
.club-dir-card:hover {
  border-color: var(--accent-strong);
  background: var(--bg-surface-hover);
  color: var(--accent-strong);
  text-decoration: none;
}
.club-dir-logo { width: 32px; height: 32px; object-fit: contain; flex-shrink: 0; filter: var(--crest-halo); }
.club-dir-name { min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }

/* Archivo histórico con palmarés sobrio (un acordeón por temporada, categorías planas) */
.archive-season-accordion { border-radius: 4px; margin-bottom: 10px; }
.archive-season-body { padding: 8px 16px 12px; }
.archive-cat-group { margin-top: 12px; }
.archive-cat-group:first-child { margin-top: 0; }
.archive-cat-heading {
  font-size: 0.72rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.04em;
  color: var(--text-muted);
  padding: 2px 0 5px;
  border-bottom: 1px solid var(--border-default);
  margin-bottom: 2px;
}
.archive-season-container { margin-left: 0; margin-bottom: 0; }
.archive-season-container ul.archive-comp-list { list-style: none; padding: 0; margin: 0; }
.archive-comp-item {
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 10px 16px;
  flex-wrap: wrap;
  padding: 8px 4px;
  margin-bottom: 0;
  border-bottom: 1px solid var(--border-subtle);
}
.archive-comp-item:last-child { border-bottom: none; }
.archive-comp-link { font-weight: 600; color: var(--accent-strong); }
.archive-champ-link {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  padding: 2px 8px;
  border: 1px solid var(--border-default);
  border-radius: 3px;
  background: var(--bg-surface);
  color: var(--text-primary);
  font-size: 0.8rem;
  font-weight: 600;
  text-decoration: none;
}
.archive-champ-link:hover { border-color: var(--accent-strong); text-decoration: none; }
.archive-champ-label {
  font-size: 0.7rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.03em;
  color: var(--text-muted);
  padding-right: 4px;
  border-right: 1px solid var(--border-subtle);
}
.archive-champ-name { color: var(--text-primary); }
.archive-status-badge {
  display: inline-flex;
  align-items: center;
  padding: 2px 8px;
  border: 1px solid var(--border-default);
  border-radius: 3px;
  background: var(--bg-surface-muted);
  color: var(--text-muted);
  font-size: 0.72rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.03em;
}
.comp-abandoned-notice {
  margin: 10px 0 14px;
  padding: 8px 12px;
  border: 1px solid var(--border-default);
  border-left: 3px solid var(--text-muted);
  border-radius: 3px;
  background: var(--bg-surface-muted);
  color: var(--text-secondary);
  font-size: 0.88rem;
}
/* ==========================================================================
   REKORDI (RECORDS & HONOURS)
   ========================================================================== */
.records-toolbar {
  display: flex;
  align-items: center;
  justify-content: space-between;
  flex-wrap: wrap;
  gap: 10px;
  margin: 12px 0 18px;
}
.records-section-title {
  margin: 24px 0 10px;
  padding-bottom: 5px;
  border-bottom: 1px solid var(--border-default);
  font-size: 0.86rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.04em;
  color: var(--text-muted);
}
.records-grid {
  display: grid;
  grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 16px;
}
.records-grid--three {
  grid-template-columns: repeat(3, minmax(0, 1fr));
}
.records-box {
  background: var(--bg-surface);
  border: 1px solid var(--border-default);
  border-radius: 3px;
  overflow: hidden;
}
.records-box-header {
  padding: 9px 12px;
  background: var(--bg-surface-muted);
  border-bottom: 1px solid var(--border-default);
  font-size: 0.88rem;
  font-weight: 700;
  color: var(--text-primary);
  margin: 0;
}
.records-table {
  width: 100%;
  border-collapse: collapse;
  font-size: 0.85rem;
  font-variant-numeric: tabular-nums;
}
.records-table th {
  padding: 6px 10px;
  font-size: 0.72rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.03em;
  color: var(--text-muted);
  border-bottom: 1px solid var(--border-default);
  text-align: left;
  background: var(--bg-surface);
}
.records-table th.rec-num, .records-table th.rec-val { text-align: right; }
.records-table td {
  padding: 7px 10px;
  border-bottom: 1px solid var(--border-subtle);
  vertical-align: middle;
}
.records-table tr:last-child td { border-bottom: none; }
.records-table .rec-rank { width: 26px; color: var(--text-muted); font-weight: 700; text-align: right; padding-right: 6px; }
.records-table .rec-num { text-align: right; white-space: nowrap; font-variant-numeric: tabular-nums; color: var(--text-secondary); }
.records-table .rec-val { text-align: right; white-space: nowrap; font-weight: 700; color: var(--accent-strong); }
.records-table .rec-main { font-weight: 600; color: var(--text-primary); }
.records-table .rec-main a { color: var(--accent-strong); text-decoration: none; }
.records-table .rec-main a:hover { text-decoration: underline; }
.records-table .rec-sub { display: block; font-size: 0.76rem; color: var(--text-muted); font-weight: 400; margin-top: 1px; }
.records-table .rec-sub a { color: var(--text-muted); text-decoration: none; }
.records-table .rec-sub a:hover { text-decoration: underline; color: var(--text-secondary); }
.records-club-cell { display: inline-flex; align-items: center; gap: 6px; }
.records-club-cell .mini-logo { width: 18px; height: 18px; object-fit: contain; flex-shrink: 0; }
.records-score-line { display: inline-flex; align-items: center; gap: 5px; flex-wrap: wrap; }
.records-score-num { font-weight: 700; color: var(--accent-strong); white-space: nowrap; }
.records-empty { padding: 14px 12px; color: var(--text-muted); font-size: 0.85rem; font-style: italic; margin: 0; }
@media (max-width: 960px) {
  .records-grid, .records-grid--three { grid-template-columns: 1fr; }
}

/* ==========================================================================
   FASE 3: SELECTOR DE JORNADA, CUADRO DE COPA, CLASIFICACION CASA/FUERA,
           PARTIDO EDITORIAL Y PERFIL DE JUGADORA
   ========================================================================== */
.comp-hub-round-select {
  padding: 5px 10px;
  border: 1px solid var(--border-default);
  border-radius: 3px;
  background: var(--bg-surface);
  color: var(--text-primary);
  font-family: inherit;
  font-size: 0.9rem;
  font-weight: 700;
  max-width: 72%;
  text-align: center;
  cursor: pointer;
}
.comp-hub-round-select:focus { outline: none; border-color: var(--accent-strong); }

/* Clasificación: Total | Casa | Fuera + columna fija en móvil */
.standings-toolbar { display: flex; align-items: center; margin: 4px 0 12px; }
.standings-split-panel { display: none; }
.standings-split-panel.active { display: block; }
.standings-table .st-pts-col { font-weight: 700; color: var(--text-primary); }
@media (max-width: 768px) {
  .standings-table th:nth-child(1),
  .standings-table td:nth-child(1) {
    position: sticky;
    left: 0;
    min-width: 32px;
    width: 32px;
    z-index: 2;
    background: var(--bg-surface);
  }
  .standings-table th:nth-child(2),
  .standings-table td:nth-child(2) {
    position: sticky;
    left: 32px;
    min-width: 148px;
    z-index: 2;
    background: var(--bg-surface);
    border-right: 1px solid var(--border-default);
  }
  .standings-table thead th:nth-child(1),
  .standings-table thead th:nth-child(2) {
    background: var(--bg-surface-muted);
    z-index: 3;
  }
}

/* Cuadro eliminatorio de Copa */
.cup-bracket-scroll { overflow-x: auto; -webkit-overflow-scrolling: touch; padding-bottom: 6px; }
.cup-bracket-grid {
  display: grid;
  gap: 28px;
  min-width: 680px;
  align-items: stretch;
}
.cup-bracket-grid.cols-2 { grid-template-columns: repeat(2, minmax(240px, 1fr)); min-width: 500px; }
.cup-bracket-grid.cols-3 { grid-template-columns: repeat(3, minmax(220px, 1fr)); }
.cup-bracket-grid.cols-4 { grid-template-columns: repeat(4, minmax(215px, 1fr)); min-width: 920px; gap: 22px; }
.cup-bracket-grid.cols-4 .bracket-team { padding: 5px 7px; font-size: 0.81rem; }
.cup-bracket-grid.cols-4 .bracket-round-matches { gap: 8px; }
.bracket-round { display: flex; flex-direction: column; }
.bracket-round-title {
  font-size: 0.74rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.04em;
  color: var(--text-muted);
  text-align: center;
  padding-bottom: 8px;
  margin-bottom: 10px;
  border-bottom: 1px solid var(--border-default);
}
.bracket-round-matches {
  display: flex;
  flex-direction: column;
  justify-content: space-around;
  gap: 12px;
  flex: 1;
}
.bracket-match {
  position: relative;
  display: block;
  border: 1px solid var(--border-default);
  border-radius: 3px;
  background: var(--bg-surface);
  text-decoration: none;
  color: inherit;
  transition: border-color 0.12s ease;
}
a.bracket-match.is-clickable:hover { border-color: var(--accent-strong); text-decoration: none; }
.bracket-match-meta {
  font-size: 0.68rem;
  color: var(--text-muted);
  padding: 3px 8px;
  border-bottom: 1px solid var(--border-subtle);
  background: var(--bg-surface-raised);
  font-variant-numeric: tabular-nums;
}
.bracket-team {
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 8px;
  padding: 6px 8px;
  font-size: 0.84rem;
  border-bottom: 1px solid var(--border-subtle);
  color: var(--text-primary);
}
.bracket-team:last-child { border-bottom: none; }
.bracket-team.is-winner { font-weight: 700; color: var(--text-primary); background: var(--bg-surface-raised); }
.bracket-team.is-loser { color: var(--text-muted); font-weight: 500; }
.bracket-team-left { display: inline-flex; align-items: center; gap: 6px; min-width: 0; }
.bracket-crest { width: 16px; height: 16px; object-fit: contain; flex-shrink: 0; }
.bracket-team-name { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.bracket-team-score { display: inline-flex; align-items: baseline; flex-shrink: 0; font-variant-numeric: tabular-nums; }
.bracket-score-val { font-weight: 700; min-width: 14px; text-align: right; }
.bracket-score-val.is-empty { color: var(--text-disabled); font-weight: 500; }
.bracket-pen-val { font-size: 0.72rem; color: var(--text-muted); margin-left: 3px; font-weight: 600; }
.bracket-round-r16 .bracket-match::after,
.bracket-round-qf .bracket-match::after,
.bracket-round-sf .bracket-match::after {
  content: '';
  position: absolute;
  top: 50%;
  right: -12px;
  width: 11px;
  height: 1px;
  background: var(--border-strong);
}
.bracket-round-r16 + .bracket-round-qf .bracket-match::before,
.bracket-round-sf .bracket-match::before,
.bracket-round-final .bracket-match::before {
  content: '';
  position: absolute;
  top: 50%;
  left: -12px;
  width: 11px;
  height: 1px;
  background: var(--border-strong);
}
.bracket-round:last-child .bracket-match::after { display: none; }

/* Página de partido: marcador editorial, insignias sobrias y alineaciones tabulares */
.mp-scoreboard {
  padding: 18px 20px;
  border: 1px solid var(--border-default);
  border-radius: 4px;
  background: var(--bg-surface-raised);
  margin-bottom: 24px;
  gap: 12px;
}
.mp-team-name {
  background: transparent;
  color: var(--text-primary);
  padding: 0;
  font-size: 1.25rem;
  font-weight: 700;
  letter-spacing: -0.01em;
  border-radius: 0;
}
.mp-team-name a, .mp-team-name span { color: inherit; }
.mp-team.is-loser .mp-team-name { color: var(--text-secondary); font-weight: 600; }
a.mp-team-link {
  text-decoration: none;
  color: inherit;
  cursor: pointer;
  border-radius: 4px;
  padding: 6px 10px;
  transition: background-color 0.12s ease;
}
a.mp-team-link:hover {
  background-color: var(--bg-surface-hover);
  text-decoration: none;
}
a.mp-team-link:hover .mp-team-name { color: var(--accent-strong); }
.mp-score-container {
  background: var(--bg-surface);
  border: 1px solid var(--border-default);
  border-radius: 4px;
  padding: 10px 24px;
}
.mp-detail-with-icon { display: inline-flex; align-items: center; gap: 7px; }
.mp-detail-ico { width: 15px; height: 15px; color: var(--text-muted); flex-shrink: 0; }

.mp-role-badge {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  font-size: 0.65rem;
  font-weight: 700;
  letter-spacing: 0.03em;
  line-height: 1;
  padding: 2px 5px;
  border-radius: 2px;
  border: 1px solid var(--border-default);
  margin-left: 5px;
  text-transform: uppercase;
  flex-shrink: 0;
}
.mp-role-gk { background: var(--bg-surface-muted); color: var(--text-secondary); border-color: var(--border-strong); }
.mp-role-cap { background: var(--accent-soft-bg); color: var(--accent-strong); border-color: var(--accent-strong); }

.mp-lineup-list { list-style: none; padding: 0; margin: 0; }
.mp-lineup li.mp-lineup-row {
  display: grid;
  grid-template-columns: 28px minmax(0, 1fr) auto;
  align-items: center;
  gap: 8px;
  padding: 7px 4px;
  border-bottom: 1px solid var(--border-subtle);
  font-size: 0.91rem;
}
.mp-lu-num {
  text-align: right;
  font-variant-numeric: tabular-nums;
  font-weight: 600;
  font-size: 0.8rem;
  color: var(--text-muted);
}
.mp-lu-player { display: flex; align-items: center; flex-wrap: wrap; gap: 2px; min-width: 0; }
.mp-lu-name { color: var(--text-primary); font-weight: 500; }
.mp-lu-events {
  display: inline-flex;
  align-items: center;
  justify-content: flex-end;
  gap: 6px;
  flex-wrap: wrap;
  font-size: 0.78rem;
  font-variant-numeric: tabular-nums;
}
.mp-pen-row { display: flex; align-items: center; gap: 8px; }
.mp-pen-badge {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  width: 18px;
  height: 18px;
  border-radius: 2px;
  font-size: 0.78rem;
  font-weight: 700;
  flex-shrink: 0;
}
.mp-pen-badge.is-scored { background: rgba(22, 163, 74, 0.14); color: #16a34a; border: 1px solid rgba(22, 163, 74, 0.35); }
.mp-pen-badge.is-missed { background: rgba(220, 38, 38, 0.12); color: #dc2626; border: 1px solid rgba(220, 38, 38, 0.35); }
.mp-pen-num { margin-left: auto; font-size: 0.8rem; color: var(--text-muted); font-variant-numeric: tabular-nums; }

/* Distribución en 2 columnas: goles y detalles (izq.) + cronología vertical (der.) */
.mp-overview-grid {
  display: grid;
  grid-template-columns: minmax(330px, 1fr) minmax(0, 1.35fr);
  gap: 20px;
  align-items: start;
  margin-bottom: 30px;
}
.mp-timeline-col { min-width: 0; }
.mp-timeline-col .mp-timeline-container { margin-bottom: 0; }
.mp-side-col {
  display: flex;
  flex-direction: column;
  gap: 16px;
  min-width: 0;
  position: sticky;
  top: 16px;
}
.mp-side-col .mp-info-box { border-radius: 4px; border: 1px solid var(--border-default); padding: 14px 16px; }
.mp-side-col .mp-referees-list { column-count: 2; column-gap: 14px; }
.mp-match-info-single { grid-template-columns: 1fr; max-width: 680px; margin-left: auto; margin-right: auto; }
@media (max-width: 1020px) {
  .mp-side-col .mp-referees-list { column-count: 1; }
}
@media (max-width: 860px) {
  .mp-overview-grid { grid-template-columns: 1fr; gap: 16px; }
  .mp-side-col { position: static; }
}

/* Cronología vertical compacta en escritorio y móvil (bloque aislado para fácil ajuste) */
.mp-timeline-container {
  padding: 14px 16px 18px;
  border: 1px solid var(--border-default);
  border-radius: 4px;
  background: var(--bg-surface-raised);
  margin-bottom: 28px;
  box-shadow: none;
  overflow-x: visible;
}
.mp-timeline-teams-hdr {
  display: grid;
  grid-template-columns: minmax(0, 1fr) 44px minmax(0, 1fr);
  align-items: center;
  gap: 10px;
  max-width: 100%;
  margin: 0 auto 10px;
  padding-bottom: 9px;
  border-bottom: 1px solid var(--border-default);
  font-size: 0.8rem;
  font-weight: 700;
  color: var(--text-secondary);
}
.mp-tl-hdr-home { display: flex; align-items: center; justify-content: flex-end; gap: 7px; text-align: right; min-width: 0; }
.mp-tl-hdr-away { display: flex; align-items: center; justify-content: flex-start; gap: 7px; text-align: left; min-width: 0; }
.mp-tl-hdr-logo { width: 18px; height: 18px; object-fit: contain; flex-shrink: 0; }
.mp-timeline-inner {
  position: relative;
  display: flex;
  flex-direction: column;
  gap: 6px;
  max-width: 100%;
  min-width: 0;
  width: 100%;
  margin: 0 auto;
  padding: 4px 0;
}
.mp-timeline-line {
  position: absolute;
  top: 0;
  bottom: 0;
  left: 50%;
  right: auto;
  width: 1px;
  height: auto;
  background-color: var(--border-strong);
  transform: translateX(-50%);
  z-index: 1;
}
.mp-timeline-event {
  display: grid;
  grid-template-columns: minmax(0, 1fr) 44px minmax(0, 1fr);
  grid-template-rows: auto;
  align-items: center;
  gap: 10px;
  width: 100%;
  min-width: 0;
  max-width: none;
  padding: 3px 0;
}
.mp-event-content, .mp-event-spacer { min-height: 0; height: auto; width: 100%; }
.mp-timeline-event.home .mp-event-content {
  flex-direction: row-reverse;
  justify-content: flex-start;
  align-items: center;
  text-align: right;
  gap: 8px;
  padding: 0;
}
.mp-timeline-event.visitor .mp-event-content {
  flex-direction: row;
  justify-content: flex-start;
  align-items: center;
  text-align: left;
  gap: 8px;
  padding: 0;
}
.mp-timeline-event.home .player-stack { align-items: flex-end; }
.mp-timeline-event.visitor .player-stack { align-items: flex-start; }
.mp-timeline-event .event-icon { font-size: 0.95rem; margin: 0; flex-shrink: 0; display: inline-flex; align-items: center; }
.mp-timeline-event .player-name { font-size: 0.86rem; font-weight: 600; }
.mp-timeline-event .sub-name { font-size: 0.76rem; }
.mp-minute {
  font-size: 0.78rem;
  font-weight: 700;
  padding: 2px 5px;
  border: 1px solid var(--border-strong);
  border-radius: 3px;
  background: var(--bg-surface);
  color: var(--text-primary);
  min-width: 38px;
  justify-self: center;
}
@media (max-width: 768px) {
  .mp-scoreboard { padding: 14px 10px; }
  .mp-team-name { font-size: 0.88rem; }
}

/* Perfil de jugadora: club de temporada en vigor y tabla resumen de carrera */
.player-bio-club-logo { width: 24px; height: 24px; object-fit: contain; filter: var(--crest-halo); }
.player-bio-club-link { color: var(--accent-strong); text-decoration: none; }
.player-bio-club-link:hover { text-decoration: underline; }
.career-summary-section { margin: 0 0 28px; }
.career-summary-title {
  margin: 0 0 10px;
  padding-bottom: 6px;
  border-bottom: 1px solid var(--border-default);
  font-size: 1.05rem;
  color: var(--text-primary);
}
.career-summary-table .career-season-cell { font-weight: 700; white-space: nowrap; font-variant-numeric: tabular-nums; }
.career-summary-table tfoot td {
  border-top: 2px solid var(--border-default);
  border-bottom: none;
  font-weight: 700;
  background: var(--bg-surface-raised);
  color: var(--text-primary);
}

/* Rivales más goleados (plegable sobrio en perfil de jugadora) */
.player-rivals-details {
  margin: 0 0 24px;
  border: 1px solid var(--border-subtle);
  border-radius: var(--radius-sm);
  background: var(--bg-surface-raised);
}
.player-rivals-summary {
  padding: 10px 14px;
  font-size: 0.9rem;
  font-weight: 700;
  color: var(--text-primary);
  cursor: pointer;
  list-style: none;
  display: flex;
  align-items: center;
  justify-content: space-between;
}
.player-rivals-summary::-webkit-details-marker { display: none; }
.player-rivals-summary::after {
  content: "+";
  font-size: 1rem;
  font-weight: 600;
  color: var(--text-muted);
}
.player-rivals-details[open] .player-rivals-summary {
  border-bottom: 1px solid var(--border-subtle);
}
.player-rivals-details[open] .player-rivals-summary::after { content: "\2212"; }
.player-rivals-grid {
  display: grid;
  grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 0;
}
.player-rival-row {
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 10px;
  padding: 8px 14px;
  border-bottom: 1px solid var(--border-subtle);
  border-right: 1px solid var(--border-subtle);
  font-size: 0.88rem;
}
.player-rival-row:nth-child(2n) { border-right: none; }
.player-rival-left { display: flex; align-items: center; gap: 8px; min-width: 0; }
.player-rival-name { color: var(--text-primary); font-weight: 500; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.player-rival-val { font-weight: 700; color: var(--accent-strong); font-variant-numeric: tabular-nums; flex-shrink: 0; }

/* Pestaña Trayectoria en perfil de club */
.history-cat-bar { margin: 0 0 14px; display: flex; align-items: center; }
.history-cat-panel { display: none; }
.history-cat-panel.active { display: block; }
.history-table { font-variant-numeric: tabular-nums; }
.history-table th:nth-child(n+3),
.history-table td:nth-child(n+3) { text-align: center; }
.history-table .history-cup-cell { text-align: left; }
.history-season-cell { font-weight: 700; white-space: nowrap; }
.history-comp-link, .history-cup-link { color: var(--text-primary); text-decoration: none; font-weight: 500; }
.history-comp-link:hover, .history-cup-link:hover { color: var(--accent-strong); text-decoration: underline; }
.history-pos-champ {
  display: inline-block;
  min-width: 22px;
  padding: 1px 5px;
  border-radius: 2px;
  background: var(--accent-brand);
  color: var(--text-on-accent);
  font-weight: 700;
  font-size: 0.82rem;
}
.history-cup-champ { color: var(--accent-strong); font-weight: 700; }

/* Franja de resumen sobria en estadios, cuerpo técnico y árbitros */
.sp-summary-strip {
  margin: -10px 0 26px;
  padding: 14px 0;
  border-top: 1px solid var(--border-subtle);
  border-bottom: 1px solid var(--border-subtle);
  display: flex;
  flex-direction: column;
  gap: 12px;
}
.sp-summary-kpis {
  display: flex;
  flex-wrap: wrap;
  gap: 16px 28px;
  align-items: baseline;
}
.sp-summary-kpi { display: flex; flex-direction: column; gap: 2px; }
.sp-kpi-val { font-size: 1.2rem; font-weight: 700; color: var(--text-primary); font-variant-numeric: tabular-nums; line-height: 1.2; }
.sp-kpi-sub { font-size: 0.84rem; font-weight: 500; color: var(--text-muted); }
.sp-kpi-cards { display: inline-flex; align-items: center; gap: 10px; }
.sp-card-stat { display: inline-flex; align-items: center; gap: 4px; font-size: 1.05rem; }
.sp-kpi-lbl { font-size: 0.76rem; color: var(--text-muted); text-transform: uppercase; letter-spacing: 0.03em; font-weight: 600; }
.sp-summary-meta {
  display: flex;
  align-items: baseline;
  gap: 10px;
  flex-wrap: wrap;
  padding-top: 10px;
  border-top: 1px solid var(--border-subtle);
}
.sp-summary-meta-lbl {
  font-size: 0.76rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.03em;
  color: var(--text-muted);
  white-space: nowrap;
}
.sp-summary-chips { display: flex; flex-wrap: wrap; gap: 6px 10px; align-items: center; }
.sp-entity-chip, .sp-role-tag {
  display: inline-flex;
  align-items: center;
  gap: 5px;
  padding: 3px 8px;
  border: 1px solid var(--border-subtle);
  border-radius: 3px;
  background: var(--bg-surface-raised);
  color: var(--text-primary);
  font-size: 0.84rem;
  font-weight: 500;
  text-decoration: none;
}
a.sp-entity-chip:hover { border-color: var(--accent-strong); color: var(--accent-strong); text-decoration: none; }
.sp-chip-count { color: var(--text-muted); font-size: 0.78rem; font-variant-numeric: tabular-nums; }
.sp-current-club {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  flex-wrap: wrap;
  gap: 8px;
  margin-top: 8px;
  font-size: 0.92rem;
  color: var(--text-secondary);
}
.sp-current-club-lbl { color: var(--text-muted); font-size: 0.8rem; font-weight: 600; text-transform: uppercase; letter-spacing: 0.03em; }
.sp-current-club-link { display: inline-flex; align-items: center; gap: 6px; font-weight: 700; color: var(--text-primary); text-decoration: none; }
.sp-current-club-link:hover { color: var(--accent-strong); text-decoration: underline; }
.person-cross-links {
  display: flex;
  align-items: baseline;
  flex-wrap: wrap;
  gap: 6px 10px;
  margin-top: 8px;
  font-size: 0.88rem;
  color: var(--text-secondary);
}
.sp-header .person-cross-links { justify-content: center; margin-top: 10px; }
.person-cross-label {
  color: var(--text-muted);
  font-size: 0.78rem;
  font-weight: 600;
  text-transform: uppercase;
  letter-spacing: 0.03em;
}
.person-cross-link {
  color: var(--accent-strong);
  font-weight: 600;
  text-decoration: none;
  font-variant-numeric: tabular-nums;
}
.person-cross-link:hover { text-decoration: underline; }
.person-cross-sep { color: var(--text-muted); }
.subpage-header-row {
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 12px;
  flex-wrap: wrap;
  margin-bottom: 14px;
}
.subpage-header-row h2 { margin: 0; }

@media (max-width: 640px) {
  .player-rivals-grid { grid-template-columns: 1fr; }
  .player-rival-row { border-right: none; }
}

)"


estilo_css_out <- gsub("/\\*[^*]*\\*+(?:[^/*][^*]*\\*+)*/", "", estilo_css, perl = TRUE)
estilo_css_out <- gsub("(?m)^[ \t]+|[ \t]+$", "", estilo_css_out, perl = TRUE)
estilo_css_out <- gsub("\n{2,}", "\n", estilo_css_out, perl = TRUE)
writeLines(estilo_css_out, file.path(RUTA_ASSETS_COMPARTIDOS, "style.css"), useBytes = TRUE)


### 12.2. Save Functionality Script (script.js)
script_js <- r"(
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

  if (document.getElementById('team-page-data')) initializeTeamProfilePage();
  if (document.getElementById('competition-hub-data')) initializeCompetitionHub();
  if (document.getElementById('match-snapshot-data')) {
    const matchShareBtn = document.getElementById('mp-share-btn');
    if (matchShareBtn) {
      matchShareBtn.addEventListener('click', shareMatchSnapshot);
    }
  }
  if (document.getElementById('scorers-snapshot-data')) {
    const scorersShareBtn = document.getElementById('scorers-share-btn');
    if (scorersShareBtn) {
      scorersShareBtn.addEventListener('click', shareScorersSnapshot);
    }
  }
  if (document.getElementById('goalkeepers-snapshot-data')) {
    const gkShareBtn = document.getElementById('goalkeepers-share-btn');
    if (gkShareBtn) {
      gkShareBtn.addEventListener('click', shareGoalkeepersSnapshot);
    }
  }
  if (document.getElementById('standings-snapshot-data')) {
    const stShareBtn = document.getElementById('standings-share-btn');
    if (stShareBtn) {
      stShareBtn.addEventListener('click', shareStandingsSnapshot);
    }
  }
});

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

function updateSearchActiveHighlight(suggestionsContainer) {
  if (!suggestionsContainer) return;
  const links = suggestionsContainer.querySelectorAll('a.search-suggestion-item');
  links.forEach((a, idx) => {
    a.classList.toggle('is-active', idx === searchActiveIndex);
    if (idx === searchActiveIndex) a.scrollIntoView({ block: 'nearest' });
  });
}

function initializeSearch() {
  const searchInput = document.getElementById('search-input');

  if (searchInput) {
    searchInput.addEventListener('focus', ensureSearchDataLoaded, { once: true });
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
        if (suggestionsContainer) suggestionsContainer.style.display = 'none';
        searchActiveIndex = -1;
        closeSearchResultsPanel();
      }
    });
    searchInput.addEventListener('input', function(event) { handleSearchInput(event); });
  }

  document.addEventListener('keydown', function(event) {
    if (event.key === '/' && !event.ctrlKey && !event.metaKey && !event.altKey) {
      const tag = (event.target && event.target.tagName || '').toLowerCase();
      if (tag !== 'input' && tag !== 'textarea' && tag !== 'select' && searchInput) {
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
        const suggestions = document.getElementById('search-suggestions');
        if(suggestions) suggestions.style.display = 'none';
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
  if (rawInput.length < 2) { suggestionsContainer.style.display = 'none'; return; }
  const normalizedInput = normalizeForSearch(rawInput);
  const allMatches = searchData.filter(item => matchesSearchQuery(item, normalizedInput));
  const groups = groupSearchMatches(allMatches, 12);
  if (groups.length > 0) {
    let html = '';
    groups.forEach(g => {
      const hdr = getGroupHeaderLabel(g.code);
      if (hdr) html += `<div class="search-group-header">${hdr}</div>`;
      g.items.forEach(item => {
        html += `<a class="search-suggestion-item" role="option" href="${getSearchItemHref(item)}">${getSearchClubCrestHtml(item)}<span>${getSearchItemLabelHtml(item)}</span></a>`;
      });
    });
    suggestionsContainer.innerHTML = html;
    suggestionsContainer.style.display = 'block';
  } else {
    suggestionsContainer.style.display = 'none';
  }
}

function handleSearchInput(event) {
    const inputEl = event.target || document.getElementById('search-input');
    const rawInput = inputEl ? inputEl.value.trim() : '';
    const suggestionsContainer = document.getElementById('search-suggestions');
    if (event.key === 'Enter') { if (event.preventDefault) event.preventDefault(); showSearchResults(); return; }
    if (rawInput.length < 2) {
      if (suggestionsContainer) suggestionsContainer.style.display = 'none';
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
    const suggestionsContainer = document.getElementById('search-suggestions');
    const panel = document.getElementById('search-results-panel');
    const mainContent = document.getElementById('main-content');
    const targetEl = panel || mainContent;
    const body = document.body;
    if (suggestionsContainer) suggestionsContainer.style.display = 'none';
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
  const players = rawItems.map(row => {
    const mk = row[1] || row[0];
    const lat = row[2] !== undefined ? row[2] : mk;
    const sq = Array.isArray(lat) ? (lat[0] || mk) : lat;
    const es = Array.isArray(lat) ? (lat[1] || mk) : lat;
    const en = Array.isArray(lat) ? (lat[2] || mk) : lat;
    const norm = normalizeForSearch(`${mk} ${sq} ${es} ${en}`);
    return { id: row[0], mk, sq, es, en, _n: norm };
  });

  let activeLetter = null;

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

    const keyed = players.map(p => {
      const disp = getPlayerLabel(p, lang);
      const sur = getSurname(disp);
      const letter = (sur.charAt(0) || disp.charAt(0) || '').toUpperCase();
      return { p, disp, sur, letter };
    });
    keyed.sort((a, b) => a.sur.localeCompare(b.sur, lang) || a.disp.localeCompare(b.disp, lang));

    if (tokens.length > 0) {
      letterNav.style.display = 'none';
      const filtered = keyed.filter(x => tokens.every(tok => x.p._n.includes(tok)));
      if (countMeta) countMeta.textContent = String(filtered.length);
      if (filtered.length === 0) {
        listEl.innerHTML = '<p style="text-align:center;color:var(--text-muted);padding:16px;">-</p>';
        return;
      }
      listEl.innerHTML = '<ul>' + filtered.map(x =>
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
    if (countMeta) countMeta.textContent = String(players.length);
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
  if (filterInput) {
    filterInput.addEventListener('input', render);
  }
  window.refreshPlayersDirectory = () => {
    activeLetter = null;
    render();
  };
  render();
}

// ==========================================================================
// UTILIDADES UI
// ==========================================================================
function initializeStandingsSplitToggle() {
  document.querySelectorAll('.standings-split-widget').forEach(widget => {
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
    if (d === 60) {
      return [
        { label: "1-15'", min: 1, max: 15 },
        { label: "16-30+'", min: 16, max: 30 },
        { label: "31-45'", min: 31, max: 45 },
        { label: "46-60+'", min: 46, max: 999 }
      ];
    }
    if (d === 80) {
      return [
        { label: "1-20'", min: 1, max: 20 },
        { label: "21-40+'", min: 21, max: 40 },
        { label: "41-60'", min: 41, max: 60 },
        { label: "61-80+'", min: 61, max: 999 }
      ];
    }
    return [
      { label: "1-15'", min: 1, max: 15 },
      { label: "16-30'", min: 16, max: 30 },
      { label: "31-45+'", min: 31, max: 45 },
      { label: "46-60'", min: 46, max: 60 },
      { label: "61-75'", min: 61, max: 75 },
      { label: "76-90+'", min: 76, max: 999 }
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

    let html = `<div class="team-form-card">
      <div class="team-form-header">
        <h4 class="team-form-title">${t.standings_form || 'Form'}</h4>
        ${played.length > 5 ? `<div class="segmented-control" role="group">
          <button type="button" class="seg-btn team-form-win-btn${formWindowSize === 5 ? ' active' : ''}" data-win="5">${t.form_last_5 || 'Last 5'}</button>
          <button type="button" class="seg-btn team-form-win-btn${formWindowSize === 10 ? ' active' : ''}" data-win="10">${t.form_last_10 || 'Last 10'}</button>
        </div>` : ''}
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

    let html = `<button type="button" class="h2h-back-btn" id="h2h-back-all-btn">${t.h2h_back_to_all || '← All opponents'}</button>`;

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


// ========================================================================
// GLOBAL SNAPSHOT HELPERS (used by both hub and match profiles)
// ========================================================================


// ========================================================================
// SOCIAL MEDIA SNAPSHOT (9:16 canvas render)
// ========================================================================
// --- Helpers for snapshot ---
function extractCurrentLangText(htmlString, lang) {
    if (!htmlString) return '';
    const div = document.createElement('div');
    div.innerHTML = htmlString;
    const span = div.querySelector(`.lang-${lang}`) || (lang !== 'mk' ? div.querySelector('.lang-lat') : null);
    return span ? span.textContent : (div.textContent || div.innerText || '').trim();
}

function formatMatchDate(fechaStr) {
    if (!fechaStr) return '';
    const parts = fechaStr.split('.');
    if (parts.length !== 3) return fechaStr;
    const d = new Date(parseInt(parts[2]), parseInt(parts[1]) - 1, parseInt(parts[0]));
    const dayNames = {
      mk: ['\u041d\u0435\u0434', '\u041f\u043e\u043d', '\u0412\u0442\u043e', '\u0421\u0440\u0435', '\u0427\u0435\u0442', '\u041f\u0435\u0442', '\u0421\u0430\u0431'],
      sq: ['Die', 'H\u00ebn', 'Mar', 'M\u00ebr', 'Enj', 'Pre', 'Sht'],
      es: ['Dom', 'Lun', 'Mar', 'Mi\u00e9', 'Jue', 'Vie', 'S\u00e1b'],
      en: ['Sun', 'Mon', 'Tue', 'Wed', 'Thu', 'Fri', 'Sat']
    };
    const names = dayNames[currentLang] || dayNames.en;
    return `${names[d.getDay()]}, ${fechaStr}`;
}

// ========================================================================
// MATCH PROFILE SNAPSHOT (9:16 canvas render)
// ========================================================================

function wrapText(ctx, text, x, y, maxWidth, lineHeight) {
    const words = text.split(' ');
    let line = '';
    let currentY = y;
    for (let i = 0; i < words.length; i++) {
      const testLine = line + words[i] + ' ';
      const metrics = ctx.measureText(testLine);
      if (metrics.width > maxWidth && i > 0) {
        ctx.fillText(line.trim(), x, currentY);
        line = words[i] + ' ';
        currentY += lineHeight;
      } else {
        line = testLine;
      }
    }
    ctx.fillText(line.trim(), x, currentY);
}

function roundRect(ctx, x, y, w, h, r) {
    ctx.beginPath();
    ctx.moveTo(x + r, y);
    ctx.lineTo(x + w - r, y);
    ctx.quadraticCurveTo(x + w, y, x + w, y + r);
    ctx.lineTo(x + w, y + h - r);
    ctx.quadraticCurveTo(x + w, y + h, x + w - r, y + h);
    ctx.lineTo(x + r, y + h);
    ctx.quadraticCurveTo(x, y + h, x, y + h - r);
    ctx.lineTo(x, y + r);
    ctx.quadraticCurveTo(x, y, x + r, y);
    ctx.closePath();
}

// >>> MATCH_SNAPSHOT_RENDER_START
var MATCH_SNAPSHOT_FALLBACK_FONT = '-apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif';
var MATCH_SNAPSHOT_FONT = 'Rubik, ' + MATCH_SNAPSHOT_FALLBACK_FONT;

function ensureRubikFont() {
    if (window.__rubikReady && window.__rubikCyrillicLoaded) return window.__rubikReady;
    window.__rubikReady = new Promise(function (resolve) {
      var settled = false;
      var noop = function () {};
      var checkLoaded = function () {
        var cyr600 = false;
        var cyr400 = false;
        if (document.fonts && typeof document.fonts.forEach === 'function') {
          document.fonts.forEach(function (face) {
            var fam = String(face.family || '').replace(/["']/g, '').trim();
            var ur = String(face.unicodeRange || 'U+0-10FFFF');
            var hasCyr = /U\+0*400|U\+0-10FFFF/i.test(ur);
            if (fam === 'Rubik' && hasCyr && face.status === 'loaded') {
              var w = String(face.weight || '').trim();
              if (w === '600') cyr600 = true;
              if (w === '400' || w === 'normal') cyr400 = true;
            }
          });
        }
        window.__rubikCyrillicLoaded = cyr600 && cyr400;
        if (!window.__rubikCyrillicLoaded) {
          window.__rubikReady = null;
        }
      };
      var done = function () {
        if (!settled) {
          settled = true;
          checkLoaded();
          resolve();
        }
      };
      var loadFaces = function () {
        if (!document.fonts) { done(); return; }
        var promises = [];
        if (typeof document.fonts.forEach === 'function') {
          document.fonts.forEach(function (face) {
            var fam = String(face.family || '').replace(/["']/g, '').trim();
            var ur = String(face.unicodeRange || 'U+0-10FFFF');
            var needed = /U\+0*(?:0000|0-10FFFF|100|301|400|460)\b|U\+0-/i.test(ur);
            if (fam === 'Rubik' && needed && typeof face.load === 'function') {
              promises.push(face.load().then(noop, noop));
            }
          });
        }
        if (document.fonts.load) {
          var samples = ['R', '\u010c\u0161\u017e', '\u0420\u0403\u0409\u045c', '\u0462'];
          var specs = ['400 40px Rubik', '600 99px Rubik'];
          specs.forEach(function (spec) {
            samples.forEach(function (s) {
              promises.push(document.fonts.load(spec, s).then(noop, noop));
            });
          });
        }
        Promise.all(promises).then(function () {
          if (document.fonts && document.fonts.ready) {
            document.fonts.ready.then(done, done);
          } else {
            done();
          }
        }, done);
      };
      var scheduleLoadFaces = function () {
        setTimeout(loadFaces, 0);
      };
      try {
        var existing = document.getElementById('rubik-font-link');
        if (existing) {
          if (existing.sheet) {
            scheduleLoadFaces();
          } else {
            existing.addEventListener('load', scheduleLoadFaces, { once: true });
            existing.addEventListener('error', done, { once: true });
          }
        } else {
          var link = document.createElement('link');
          link.id = 'rubik-font-link';
          link.rel = 'stylesheet';
          link.href = 'https://fonts.googleapis.com/css2?family=Rubik:wght@400;600&display=swap';
          link.onload = scheduleLoadFaces;
          link.onerror = done;
          document.head.appendChild(link);
        }
        setTimeout(done, 5000);
      } catch (e) {
        done();
      }
    });
    return window.__rubikReady;
}

function buildScorerGroups(goals, extractName, ogLabel) {
    var order = [];
    var byKey = {};
    (goals || []).forEach(function (g) {
      var rawName = extractName(g.player || '') || '';
      var ownGoalText = String(ogLabel || '(OG)').replace(/[()]/g, '').trim();
      var isOg = !!g.is_autogol;
      var name = isOg ? ownGoalText : rawName;
      var key = (isOg ? 'og:' : 'p:') + name;
      var minute = String(g.minute || '').replace(/'/g, '').trim();
      if (!byKey[key]) { byKey[key] = { name: name, minutes: [], isOwnGoal: isOg }; order.push(key); }
      if (minute) byKey[key].minutes.push(minute);
    });
    return order.map(function (k) { return byKey[k]; });
}

function snapshotFont(ctx, weight, size) {
    var useRubik = (typeof document === 'undefined') || (typeof window !== 'undefined' && !!window.__rubikCyrillicLoaded);
    var family = useRubik ? MATCH_SNAPSHOT_FONT : MATCH_SNAPSHOT_FALLBACK_FONT;
    var effWeight = (!useRubik && String(weight) === '600') ? '700' : weight;
    ctx.font = effWeight + ' ' + size + 'px ' + family;
}

function snapshotText(ctx, text, x, y, maxWidth, size, weight, color, align, baseline, trackingEm) {
    var supportsTracking = typeof ctx.letterSpacing === 'string';
    var fontSize = size;
    var applyFont = function (fs) {
      snapshotFont(ctx, weight, fs);
      if (supportsTracking) ctx.letterSpacing = ((trackingEm || 0) * fs).toFixed(2) + 'px';
    };
    ctx.fillStyle = color;
    ctx.textAlign = align;
    ctx.textBaseline = baseline;
    applyFont(fontSize);
    while (fontSize > 12 && ctx.measureText(text).width > maxWidth) {
      fontSize -= 2;
      applyFont(fontSize);
    }
    ctx.fillText(text, x, y);
    if (supportsTracking) ctx.letterSpacing = '0px';
}

function snapshotFits(ctx, text, maxWidth, size, weight, trackingEm) {
    var supportsTracking = typeof ctx.letterSpacing === 'string';
    snapshotFont(ctx, weight, size);
    if (supportsTracking) ctx.letterSpacing = ((trackingEm || 0) * size).toFixed(2) + 'px';
    var fits = ctx.measureText(text).width <= maxWidth;
    if (supportsTracking) ctx.letterSpacing = '0px';
    return fits;
}

function withAlpha(hex, alpha) {
    var h = String(hex || '#ffffff').replace('#', '');
    if (h.length === 3) h = h.charAt(0) + h.charAt(0) + h.charAt(1) + h.charAt(1) + h.charAt(2) + h.charAt(2);
    var n = parseInt(h, 16);
    if (isNaN(n)) return hex;
    return 'rgba(' + ((n >> 16) & 255) + ', ' + ((n >> 8) & 255) + ', ' + (n & 255) + ', ' + alpha + ')';
}

function cleanSnapshotStadium(text) {
    var s = String(text || '').replace(/\s+/g, ' ').trim();
    if (!s || s.toUpperCase() === 'NA') return '';
    return s;
}

function wrapSnapshotLines(ctx, text, maxWidth, size, weight) {
    var clean = String(text || '').replace(/\s+/g, ' ').trim();
    if (!clean) return [];
    var supportsTracking = typeof ctx.letterSpacing === 'string';
    snapshotFont(ctx, weight, size);
    if (supportsTracking) ctx.letterSpacing = '0px';
    var words = clean.split(' ');
    var lines = [];
    var current = '';
    var pushBrokenWord = function (word) {
      var chars = Array.from(word);
      var piece = '';
      for (var ci = 0; ci < chars.length; ci++) {
        var next = piece + chars[ci];
        if (piece && ctx.measureText(next).width > maxWidth) {
          lines.push(piece);
          piece = chars[ci];
        } else {
          piece = next;
        }
      }
      return piece;
    };
    for (var i = 0; i < words.length; i++) {
      var w = words[i];
      var candidate = current ? current + ' ' + w : w;
      if (ctx.measureText(candidate).width <= maxWidth) {
        current = candidate;
      } else {
        if (current) lines.push(current);
        if (ctx.measureText(w).width <= maxWidth) {
          current = w;
        } else {
          current = pushBrokenWord(w);
        }
      }
    }
    if (current) lines.push(current);
    return lines;
}

function drawMatchSnapshot(ctx, W, H, data, logos) {
    var theme = data.theme || {};
    var OUTER = theme.outer || '#c2281b';
    var INNER = theme.inner || '#be372c';
    var ACCENT = theme.accent || '#fbe84d';
    var TEXT = theme.text || '#ffffff';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    var card = { x: 42, y: 129, w: 996, h: 1663, r: 42 };
    ctx.fillStyle = INNER;
    roundRect(ctx, card.x, card.y, card.w, card.h, card.r);
    ctx.fill();

    snapshotText(ctx, data.title || '', W / 2, 212, card.w - 120, 102, '600', ACCENT, 'center', 'middle', -0.02);

    var subtitle = [data.comp, data.round].filter(Boolean).join(' | ');
    snapshotText(ctx, subtitle, W / 2, 295, card.w - 140, 38, '600', ACCENT, 'center', 'middle', -0.02);

    var scoreY = 916;
    var tileCy = 916;
    var tile = 198;
    var tileR = 34;
    var pad = 2;
    var homeCx = 286;
    var awayCx = 798;

    var drawTile = function (img, cx) {
      ctx.fillStyle = '#ffffff';
      roundRect(ctx, cx - tile / 2, tileCy - tile / 2, tile, tile, tileR);
      ctx.fill();
      if (img) {
        var box = tile - pad * 2;
        var ratio = Math.min(box / img.width, box / img.height);
        var dw = img.width * ratio;
        var dh = img.height * ratio;
        ctx.drawImage(img, cx - dw / 2, tileCy - dh / 2, dw, dh);
      }
    };
    drawTile(logos && logos.home, homeCx);
    drawTile(logos && logos.away, awayCx);

    var scoreText = (data.homeScore || '0') + ':' + (data.awayScore || '0');
    snapshotText(ctx, scoreText, W / 2, scoreY, 520, 81, '600', TEXT, 'center', 'middle', -0.02);

    var drawCenteredTight = function (text, cx, y, maxW, baseSize, minTrack) {
      var str = String(text || '');
      var supportsTrack = typeof ctx.letterSpacing === 'string';
      var fs = baseSize;
      var tr = -0.02;
      var measure = function (sPx, tEm) {
        snapshotFont(ctx, '600', sPx);
        if (supportsTrack) ctx.letterSpacing = (tEm * sPx).toFixed(2) + 'px';
        return ctx.measureText(str).width;
      };
      if (measure(fs, tr) > maxW && supportsTrack) {
        while (tr > minTrack && measure(fs, tr) > maxW) {
          tr = Math.max(minTrack, +(tr - 0.005).toFixed(4));
        }
      }
      if (measure(fs, tr) > maxW) {
        tr = Math.max(minTrack, -0.055);
        while (fs > 14 && measure(fs, tr) > maxW) {
          fs -= 1;
        }
      }
      ctx.fillStyle = TEXT;
      ctx.textAlign = 'center';
      ctx.textBaseline = 'middle';
      snapshotFont(ctx, '600', fs);
      if (supportsTrack) ctx.letterSpacing = (tr * fs).toFixed(2) + 'px';
      ctx.fillText(str, cx, y);
      if (supportsTrack) ctx.letterSpacing = '0px';
    };
    drawCenteredTight(data.homeName, homeCx, 1040, 420, 44, -0.065);
    drawCenteredTight(data.awayName, awayCx, 1040, 420, 44, -0.065);

    var scorersTop = 1098;
    var scorerLead = 41;
    var scorerBarrier = W / 2;
    var scorerGap = 24;
    var homeColW = 2 * Math.max(140, scorerBarrier - scorerGap - homeCx);
    var awayColW = 2 * Math.max(140, awayCx - scorerBarrier - scorerGap);
    var drawScorers = function (groups, x, colW) {
      var y = scorersTop;
      (groups || []).forEach(function (g) {
        var minutes = g.minutes && g.minutes.length ? '(' + g.minutes.join(', ') + ')' : '';
        var oneLine = minutes ? g.name + ' ' + minutes : g.name;
        if (!minutes || snapshotFits(ctx, oneLine, colW, 36, '400', -0.04)) {
          snapshotText(ctx, oneLine, x, y, colW, 36, '400', TEXT, 'center', 'middle', -0.04);
          y += scorerLead;
        } else {
          snapshotText(ctx, g.name, x, y, colW, 36, '400', TEXT, 'center', 'middle', -0.04);
          y += scorerLead;
          snapshotText(ctx, minutes, x, y, colW, 36, '400', TEXT, 'center', 'middle', -0.04);
          y += scorerLead;
        }
      });
      return y;
    };
    var homeEndY = drawScorers(data.homeScorers, homeCx, homeColW);
    var awayEndY = drawScorers(data.awayScorers, awayCx, awayColW);
    var hasScorers = (data.homeScorers && data.homeScorers.length > 0) || (data.awayScorers && data.awayScorers.length > 0);
    var scorersBottom = hasScorers ? Math.max(homeEndY, awayEndY) - Math.round(scorerLead * 0.25) : 1082;

    var stadiumText = cleanSnapshotStadium(data.stadium);
    var noteText = String(data.refereeNote || '').replace(/\s+/g, ' ').trim();
    var noteTitle = String(data.refereeNoteTitle || '').trim();

    if (noteText) {
      var footerSafeY = 1712;
      var infoBlockH = (data.dateLine && stadiumText) ? 88 : ((data.dateLine || stadiumText) ? 38 : 0);
      var boxX = card.x + 68;
      var boxW = card.w - 136;
      var boxPadX = 32;
      var boxPadY = 22;
      var textMaxW = boxW - boxPadX * 2;
      var bandTop = scorersBottom + 28;
      var bandBottom = footerSafeY - (infoBlockH > 0 ? infoBlockH + 34 : 0);
      var availH = Math.max(96, bandBottom - bandTop);

      var sizes = [28, 26, 24, 22, 20, 18];
      var chosen = null;
      for (var si = 0; si < sizes.length; si++) {
        var fs = sizes[si];
        var ls = noteTitle ? Math.max(18, Math.min(23, fs - 3)) : 0;
        var lg = noteTitle ? 14 : 0;
        var lead = Math.round(fs * 1.34);
        var wrapped = wrapSnapshotLines(ctx, noteText, textMaxW, fs, '400');
        var bh = boxPadY * 2 + ls + lg + wrapped.length * lead;
        chosen = { fs: fs, ls: ls, lg: lg, lead: lead, lines: wrapped, bh: bh };
        if (bh <= availH) break;
      }
      if (chosen.bh > availH) {
        var maxLines = Math.max(1, Math.floor((availH - boxPadY * 2 - chosen.ls - chosen.lg) / chosen.lead));
        if (chosen.lines.length > maxLines) {
          var trimmed = chosen.lines.slice(0, maxLines);
          var lastLine = trimmed[maxLines - 1];
          snapshotFont(ctx, '400', chosen.fs);
          if (typeof ctx.letterSpacing === 'string') ctx.letterSpacing = '0px';
          var lastChars = Array.from(lastLine);
          while (lastChars.length > 1 && ctx.measureText(lastChars.join('') + '\u2026').width > textMaxW) {
            lastChars.pop();
          }
          trimmed[maxLines - 1] = lastChars.join('').replace(/[\s,.;:]+$/, '') + '\u2026';
          chosen.lines = trimmed;
          chosen.bh = boxPadY * 2 + chosen.ls + chosen.lg + chosen.lines.length * chosen.lead;
        }
      }

      var boxY = Math.round(bandTop + Math.max(0, (bandBottom - bandTop - chosen.bh) * 0.42));
      ctx.fillStyle = withAlpha(TEXT, 0.09);
      roundRect(ctx, boxX, boxY, boxW, chosen.bh, 22);
      ctx.fill();
      ctx.strokeStyle = withAlpha(TEXT, 0.20);
      ctx.lineWidth = 2;
      roundRect(ctx, boxX, boxY, boxW, chosen.bh, 22);
      ctx.stroke();

      var curY = boxY + boxPadY;
      if (noteTitle) {
        snapshotText(ctx, noteTitle.toUpperCase(), W / 2, curY + chosen.ls / 2, textMaxW, chosen.ls, '600', ACCENT, 'center', 'middle', 0.02);
        curY += chosen.ls + chosen.lg;
      }
      for (var li = 0; li < chosen.lines.length; li++) {
        snapshotText(ctx, chosen.lines[li], W / 2, curY + chosen.lead / 2, textMaxW, chosen.fs, '400', withAlpha(TEXT, 0.94), 'center', 'middle', 0);
        curY += chosen.lead;
      }

      var maxInfoStartY = footerSafeY - (data.dateLine && stadiumText ? 72 : 20);
      var infoYNote = Math.min(maxInfoStartY, Math.max(1480, boxY + chosen.bh + 44));
      if (data.dateLine) {
        snapshotText(ctx, data.dateLine, W / 2, infoYNote, card.w - 200, 34, '400', withAlpha(TEXT, 0.85), 'center', 'middle', 0);
        infoYNote += 54;
      }
      if (stadiumText) {
        snapshotText(ctx, stadiumText, W / 2, infoYNote, card.w - 200, 30, '400', withAlpha(TEXT, 0.62), 'center', 'middle', 0);
      }
    } else {
      var infoY = 1480;
      if (data.dateLine) {
        snapshotText(ctx, data.dateLine, W / 2, infoY, card.w - 200, 34, '400', withAlpha(TEXT, 0.85), 'center', 'middle', 0);
        infoY += 54;
      }
      if (stadiumText) {
        snapshotText(ctx, stadiumText, W / 2, infoY, card.w - 200, 30, '400', withAlpha(TEXT, 0.62), 'center', 'middle', 0);
      }
    }

    snapshotText(ctx, '@zfudbalmk', W / 2, 1757, card.w - 200, 28, '600', ACCENT, 'center', 'middle', -0.02);
}

function snapshotClamp(value, lo, hi) {
    return Math.max(lo, Math.min(hi, value));
}

function normalizeScorerToken(word) {
    return String(word || '').split('-').map(function (seg) {
      var chars = Array.from(seg);
      if (!chars.length) return '';
      var first = chars[0].toUpperCase();
      var rest = chars.slice(1).join('');
      var isAllUpper = seg.length > 1 && seg === seg.toUpperCase() && seg !== seg.toLowerCase();
      return first + (isAllUpper ? rest.toLowerCase() : rest);
    }).join('-');
}

function roundScorerNameGroups(groups) {
    var list = groups || [];
    var entries = list.map(function (g) {
      var raw = String(g.name || '').replace(/\s+/g, ' ').trim();
      if (g.isOwnGoal) return { parts: [raw], label: raw, isOwnGoal: true };
      var parts = raw ? raw.split(' ').filter(Boolean) : [];
      if (parts.length === 0) return { parts: [], label: '', isOwnGoal: false };
      var surname = normalizeScorerToken(parts[parts.length - 1]);
      if (parts.length === 1) return { parts: [surname], surname: surname, label: surname, isOwnGoal: false };
      var firstChars = Array.from(parts[0]);
      var initial = firstChars.length ? firstChars[0].toUpperCase() : '';
      var label = initial ? initial + '. ' + surname : surname;
      return { parts: parts, surname: surname, label: label, isOwnGoal: false };
    });
    var labelCount = {};
    entries.forEach(function (e) {
      if (!e.isOwnGoal && e.label) labelCount[e.label] = (labelCount[e.label] || 0) + 1;
    });
    return list.map(function (g, i) {
      var e = entries[i];
      var outName = e.label;
      if (!e.isOwnGoal && e.parts.length > 1 && labelCount[e.label] > 1) {
        outName = normalizeScorerToken(e.parts[0]) + ' ' + e.surname;
      }
      return { name: outName, minutes: g.minutes };
    });
}

function roundScorerLines(ctx, groups, colW, size) {
    var lines = [];
    (groups || []).forEach(function (g) {
      var minutes = g.minutes && g.minutes.length ? '(' + g.minutes.join(', ') + ')' : '';
      var oneLine = minutes ? g.name + ' ' + minutes : g.name;
      if (!minutes || snapshotFits(ctx, oneLine, colW, size, '400', -0.02)) {
        lines.push(oneLine);
      } else {
        lines.push(g.name);
        lines.push(minutes);
      }
    });
    return lines;
}

function snapshotChunkMatches(matches, maxPer) {
    var list = matches || [];
    var limit = maxPer || 6;
    if (list.length <= limit) return [list];
    var parts = Math.ceil(list.length / limit);
    var per = Math.ceil(list.length / parts);
    var chunks = [];
    for (var i = 0; i < list.length; i += per) chunks.push(list.slice(i, i + per));
    return chunks;
}

function drawRoundSnapshot(ctx, W, H, data) {
    var theme = data.theme || {};
    var OUTER = theme.outer || '#c2281b';
    var INNER = theme.inner || '#be372c';
    var ACCENT = theme.accent || '#fbe84d';
    var TEXT = theme.text || '#ffffff';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    var card = { x: 72, y: 72, w: W - 144, h: H - 144, r: 40 };
    ctx.fillStyle = INNER;
    roundRect(ctx, card.x, card.y, card.w, card.h, card.r);
    ctx.fill();

    snapshotText(ctx, data.title || '', W / 2, 145, card.w - 80, 99, '600', ACCENT, 'center', 'middle', -0.02);

    var subtitle = [data.comp, data.round, data.season].filter(Boolean).join(' | ');
    snapshotText(ctx, subtitle, W / 2, 220, card.w - 60, 31, '600', ACCENT, 'center', 'middle', -0.02);

    var matches = data.matches || [];
    var n = Math.max(matches.length, 1);
    var rowsTop = 250;
    var rowsBottom = 1167;
    var rowH = (rowsBottom - rowsTop) / n;

    var nameGap = 6;
    var tile = snapshotClamp(rowH * 0.77, 66, 126);
    var nameSize = Math.round(snapshotClamp(tile * 0.285, 20, 36));
    var nameBox = nameSize * 1.15;
    if (tile + nameBox + nameGap > rowH) {
      tile = snapshotClamp(rowH - nameBox - nameGap, 66, 126);
      nameSize = Math.round(snapshotClamp(tile * 0.285, 20, 36));
      nameBox = nameSize * 1.15;
    }
    var blockH = tile + nameGap + nameBox;
    var tileR = Math.round(tile * 0.17);
    var scoreSize = Math.round(snapshotClamp(tile * 0.45, 34, 57));
    var scorerSize = Math.round(snapshotClamp(tile * 0.17, 16, 22));
    var scorerLead = Math.round(scorerSize * 1.11);
    var homeCx = W / 2 - 128;
    var awayCx = W / 2 + 128;
    var sideGap = 12;
    var sidePad = 16;
    var nameW = Math.min(tile + 120, 246);
    var scoreW = Math.max(120, awayCx - homeCx - tile - 12);

    matches.forEach(function (m, i) {
      var centerY = rowsTop + (i + 0.5) * rowH;
      var blockTop = centerY - blockH / 2;
      var tileCy = blockTop + tile / 2;
      var nameY = blockTop + tile + nameGap + nameBox / 2;

      var drawTile = function (img, cx) {
        ctx.fillStyle = '#ffffff';
        roundRect(ctx, cx - tile / 2, tileCy - tile / 2, tile, tile, tileR);
        ctx.fill();
        if (img) {
          var box = tile - 4;
          var ratio = Math.min(box / img.width, box / img.height);
          var dw = img.width * ratio;
          var dh = img.height * ratio;
          ctx.drawImage(img, cx - dw / 2, tileCy - dh / 2, dw, dh);
        }
      };
      drawTile(m.homeImg, homeCx);
      drawTile(m.awayImg, awayCx);

      snapshotText(ctx, m.scoreText || '', W / 2, tileCy, scoreW, scoreSize, '600', TEXT, 'center', 'middle', -0.02);

      var measureRoundName = function (str, sPx, tEm) {
        var supportsTrack = typeof ctx.letterSpacing === 'string';
        snapshotFont(ctx, '600', sPx);
        if (supportsTrack) ctx.letterSpacing = (tEm * sPx).toFixed(2) + 'px';
        var w = ctx.measureText(str).width;
        if (supportsTrack) ctx.letterSpacing = '0px';
        return w;
      };
      var drawRoundCenteredTight = function (str, cx, maxW) {
        var supportsTrack = typeof ctx.letterSpacing === 'string';
        var fs = nameSize;
        var tr = -0.02;
        var minTr = -0.07;
        if (measureRoundName(str, fs, tr) > maxW && supportsTrack) {
          while (tr > minTr && measureRoundName(str, fs, tr) > maxW) {
            tr = Math.max(minTr, +(tr - 0.005).toFixed(4));
          }
        }
        if (measureRoundName(str, fs, tr) > maxW) {
          tr = -0.06;
          while (fs > 14 && measureRoundName(str, fs, tr) > maxW) {
            fs -= 1;
          }
        }
        ctx.fillStyle = TEXT;
        ctx.textAlign = 'center';
        ctx.textBaseline = 'middle';
        snapshotFont(ctx, '600', fs);
        if (supportsTrack) ctx.letterSpacing = (tr * fs).toFixed(2) + 'px';
        ctx.fillText(str, cx, nameY);
        if (supportsTrack) ctx.letterSpacing = '0px';
      };

      var homeStr = String(m.homeName || '');
      var awayStr = String(m.awayName || '');
      var distCenters = awayCx - homeCx;
      var pairGutter = 18;
      var homeEdgeMaxW = 2 * (homeCx - (card.x + sidePad));
      var awayEdgeMaxW = 2 * ((card.x + card.w - sidePad) - awayCx);
      var baseSymmetricW = distCenters - pairGutter;
      var homeBaseHalf = Math.min(homeEdgeMaxW / 2, measureRoundName(homeStr, nameSize, -0.02) / 2);
      var awayBaseHalf = Math.min(awayEdgeMaxW / 2, measureRoundName(awayStr, nameSize, -0.02) / 2);
      var homeMaxW = Math.min(homeEdgeMaxW, Math.max(baseSymmetricW, 2 * (distCenters - pairGutter - Math.min(awayBaseHalf, baseSymmetricW / 2))));
      var awayMaxW = Math.min(awayEdgeMaxW, Math.max(baseSymmetricW, 2 * (distCenters - pairGutter - Math.min(homeBaseHalf, baseSymmetricW / 2))));
      drawRoundCenteredTight(homeStr, homeCx, homeMaxW);
      drawRoundCenteredTight(awayStr, awayCx, awayMaxW);

      var homeAnchor = homeCx - tile / 2 - sideGap;
      var homeColW = homeAnchor - (card.x + sidePad);
      var awayAnchor = awayCx + tile / 2 + sideGap;
      var awayColW = (card.x + card.w - sidePad) - awayAnchor;

      var drawLines = function (lines, x, colW, align) {
        var startY = tileCy - (lines.length - 1) * scorerLead / 2;
        lines.forEach(function (t, li) {
          snapshotText(ctx, t, x, startY + li * scorerLead, colW, scorerSize, '400', TEXT, align, 'middle', -0.02);
        });
      };
      drawLines(roundScorerLines(ctx, roundScorerNameGroups(m.homeScorers), homeColW, scorerSize), homeAnchor, homeColW, 'right');
      drawLines(roundScorerLines(ctx, roundScorerNameGroups(m.awayScorers), awayColW, scorerSize), awayAnchor, awayColW, 'left');
    });

    snapshotText(ctx, data.footer || '@zfudbalmk', W / 2, 1235, card.w - 80, 23, '600', ACCENT, 'center', 'middle', -0.02);

    if (data.part) {
      snapshotText(ctx, data.part, card.x + card.w - sidePad, 1235, 120, 23, '600', withAlpha(TEXT, 0.7), 'right', 'middle', -0.02);
    }
}
// >>> MATCH_SNAPSHOT_RENDER_END

// >>> SCORERS_SNAPSHOT_RENDER_START
function drawScorersSnapshot(ctx, W, H, data) {
    var s = W / 4000;
    var theme = data.theme || {};
    var OUTER = theme.outer || '#791bc2';
    var INNER = theme.inner || '#852cbe';
    var TILE = theme.tile || '#b14af3';
    var ACCENT = theme.accent || '#fbe84d';
    var TEXT = theme.text || '#ffffff';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    ctx.fillStyle = INNER;
    roundRect(ctx, 254 * s, 319 * s, 3492 * s, 4362 * s, 100 * s);
    ctx.fill();

    snapshotText(ctx, data.title || '', 2000 * s, 560 * s, 3260 * s, 367 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var subtitle = [data.comp, data.round, data.season].filter(Boolean).join(' | ');
    snapshotText(ctx, subtitle, 2000 * s, 815 * s, 3360 * s, 113.5 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var items = (data.scorers || []).slice(0, 10);
    var goalSingular = data.goalSingular || 'goal';
    var goalPlural = data.goalPlural || 'goals';
    var rowY0 = 937 * s;
    var rowStride = 356.7 * s;
    var rowH = 339.5 * s;
    var tileR = 35 * s;

    for (var i = 0; i < items.length; i++) {
      var item = items[i];
      var rowY = rowY0 + i * rowStride;
      var prev = i > 0 ? items[i - 1] : null;
      var isTied = !!prev && (item.pos === prev.pos || item.goals === prev.goals);

      if (!isTied) {
        ctx.fillStyle = TILE;
        roundRect(ctx, 518 * s, rowY, 354 * s, rowH, tileR);
        ctx.fill();
        snapshotText(ctx, String(item.pos), 695 * s, rowY + 176.5 * s, 310 * s, 166.7 * s, '600', TEXT, 'center', 'middle', -0.02);
      }

      ctx.fillStyle = TILE;
      roundRect(ctx, 889 * s, rowY, 2211 * s, rowH, tileR);
      ctx.fill();

      snapshotText(ctx, item.name || '', 1827.5 * s, rowY + 176.5 * s, 1780 * s, 133.3 * s, '600', TEXT, 'center', 'middle', -0.02);

      var crestX = 2766 * s;
      var crestY = rowY + 1.5 * s;
      var crestSize = 336 * s;
      ctx.fillStyle = '#ffffff';
      roundRect(ctx, crestX, crestY, crestSize, crestSize, tileR);
      ctx.fill();
      if (item.logoImg) {
        var box = 326 * s;
        var ratio = Math.min(box / item.logoImg.width, box / item.logoImg.height);
        var dw = item.logoImg.width * ratio;
        var dh = item.logoImg.height * ratio;
        ctx.drawImage(item.logoImg, crestX + (crestSize - dw) / 2, crestY + (crestSize - dh) / 2, dw, dh);
      }

      ctx.fillStyle = TILE;
      roundRect(ctx, 3122 * s, rowY, 356 * s, rowH, tileR);
      ctx.fill();
      snapshotText(ctx, String(item.goals), 3300 * s, rowY + 120 * s, 320 * s, 166.7 * s, '600', TEXT, 'center', 'middle', -0.02);
      var lbl = Number(item.goals) === 1 ? goalSingular : goalPlural;
      snapshotText(ctx, lbl, 3300 * s, rowY + 246 * s, 326 * s, 91.7 * s, '600', TEXT, 'center', 'middle', -0.02);
    }

    snapshotText(ctx, data.footer || '@zfudbalmk', 2000 * s, 4574.5 * s, 3000 * s, 84.4 * s, '600', ACCENT, 'center', 'middle', -0.02);
}

function drawGoalkeepersSnapshot(ctx, W, H, data) {
    var s = W / 4000;
    var theme = data.theme || {};
    var OUTER = theme.outer || '#d95700';
    var INNER = theme.inner || '#e06c2d';
    var TILE = theme.tile || '#e17d47';
    var ACCENT = theme.accent || '#fbe84d';
    var TEXT = theme.text || '#ffffff';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    ctx.fillStyle = INNER;
    roundRect(ctx, 254 * s, 319 * s, 3492 * s, 4362 * s, 100 * s);
    ctx.fill();

    snapshotText(ctx, data.title || '', 2000 * s, 550 * s, 3260 * s, 367 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var subtitle = [data.comp, data.round, data.season].filter(Boolean).join(' | ');
    snapshotText(ctx, subtitle, 2000 * s, 813 * s, 3360 * s, 113.5 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var drawTwoLineHdr = function (raw, cx, maxW) {
      var parts = String(raw || '').split('|').map(function (p) { return p.trim(); }).filter(Boolean);
      if (parts.length >= 2) {
        snapshotText(ctx, parts[0], cx, 1132 * s, maxW, 74 * s, '600', TEXT, 'center', 'middle', -0.02);
        snapshotText(ctx, parts[1], cx, 1208 * s, maxW, 74 * s, '600', TEXT, 'center', 'middle', -0.02);
      } else if (parts.length === 1) {
        snapshotText(ctx, parts[0], cx, 1170 * s, maxW, 74 * s, '600', TEXT, 'center', 'middle', -0.02);
      }
    };
    drawTwoLineHdr(data.colCs || 'clean|sheets', 2823 * s, 330 * s);
    drawTwoLineHdr(data.colGa || 'goals /|90 min', 3181.5 * s, 330 * s);
    drawTwoLineHdr(data.colMins || 'minutes|played', 3540.5 * s, 340 * s);

    var items = (data.goalkeepers || []).slice(0, 5);
    var rowY0 = 1278 * s;
    var rowStride = 600 * s;
    var rowH = 340 * s;
    var tileR = 34 * s;

    for (var i = 0; i < items.length; i++) {
      var item = items[i];
      var rowY = rowY0 + i * rowStride;
      var prev = i > 0 ? items[i - 1] : null;
      var isExactTie = !!prev && item.pos === prev.pos;

      if (!isExactTie) {
        ctx.fillStyle = TILE;
        roundRect(ctx, 310 * s, rowY, 354 * s, rowH, tileR);
        ctx.fill();
        snapshotText(ctx, String(item.pos), 487 * s, rowY + 176.5 * s, 310 * s, 166.9 * s, '600', TEXT, 'center', 'middle', -0.02);
      }

      ctx.fillStyle = TILE;
      roundRect(ctx, 704 * s, rowY, 1918 * s, rowH, tileR);
      ctx.fill();

      snapshotText(ctx, item.name || '', 1494.5 * s, rowY + 176.5 * s, 1490 * s, 133.3 * s, '600', TEXT, 'center', 'middle', -0.02);

      var crestX = 2285 * s;
      var crestY = rowY + 2 * s;
      var crestSize = 336 * s;
      ctx.fillStyle = '#ffffff';
      roundRect(ctx, crestX, crestY, crestSize, crestSize, 35 * s);
      ctx.fill();
      if (item.logoImg) {
        var box = 326 * s;
        var ratio = Math.min(box / item.logoImg.width, box / item.logoImg.height);
        var dw = item.logoImg.width * ratio;
        var dh = item.logoImg.height * ratio;
        ctx.drawImage(item.logoImg, crestX + (crestSize - dw) / 2, crestY + (crestSize - dh) / 2, dw, dh);
      }

      ctx.fillStyle = TILE;
      roundRect(ctx, 2663 * s, rowY, 320 * s, rowH, tileR);
      ctx.fill();
      snapshotText(ctx, String(item.cs), 2823 * s, rowY + 174 * s, 290 * s, 130 * s, '600', TEXT, 'center', 'middle', -0.02);

      ctx.fillStyle = TILE;
      roundRect(ctx, 3022 * s, rowY, 319 * s, rowH, tileR);
      ctx.fill();
      snapshotText(ctx, String(item.ga90), 3181.5 * s, rowY + 174 * s, 290 * s, 130 * s, '600', TEXT, 'center', 'middle', -0.02);

      ctx.fillStyle = TILE;
      roundRect(ctx, 3381 * s, rowY, 319 * s, rowH, tileR);
      ctx.fill();
      snapshotText(ctx, String(item.mins), 3540.5 * s, rowY + 174 * s, 295 * s, 130 * s, '600', TEXT, 'center', 'middle', -0.02);
    }

    if (data.footnote) {
      snapshotText(ctx, data.footnote, 2000 * s, 4287 * s, 3360 * s, 91.8 * s, '400', TEXT, 'center', 'middle', -0.02);
    }

    snapshotText(ctx, data.footer || '@zfudbalmk', 2000 * s, 4574.5 * s, 3000 * s, 84.4 * s, '600', ACCENT, 'center', 'middle', -0.02);
}

function drawStandingsSnapshot(ctx, W, H, data) {
    var s = W / 4000;
    var theme = data.theme || {};
    var OUTER = theme.outer || '#1b23c2';
    var INNER = theme.inner || '#2c33be';
    var ROW = theme.row || '#646bfe';
    var GREEN = theme.green || '#58b742';
    var YELLOW = theme.yellow || '#ffcb10';
    var RED = theme.red || '#fe647e';
    var ACCENT = theme.accent || '#fbe84d';
    var TEXT = theme.text || '#ffffff';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    ctx.fillStyle = INNER;
    roundRect(ctx, 254 * s, 319 * s, 3492 * s, 4362 * s, 100 * s);
    ctx.fill();

    snapshotText(ctx, data.title || '', 2000 * s, 545 * s, 3260 * s, 367 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var subtitle = [data.comp, data.round, data.season].filter(Boolean).join(' | ');
    snapshotText(ctx, subtitle, 2000 * s, 813 * s, 3360 * s, 113.5 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var rows = data.rows || [];
    var n = rows.length;
    var rowH = 274;
    var gap = 56.5;
    var y0 = 1126;
    var headerY = 1035;

    if (n === 8) {
      rowH = 274; gap = 109; y0 = 1256; headerY = 1165;
    } else if (n < 10) {
      rowH = 274;
      gap = n === 9 ? 80 : 118;
      var headerGap = 91;
      var totalBlockH = headerGap + n * rowH + Math.max(0, n - 1) * gap;
      headerY = Math.max(1020, Math.round(2690 - totalBlockH / 2 + 28));
      y0 = headerY + headerGap;
    } else if (n > 10) {
      y0 = 1090;
      headerY = 1012;
      var availH = 3330;
      gap = Math.max(20, Math.round(availH * 0.14 / (n - 1)));
      rowH = (availH - (n - 1) * gap) / n;
    }

    var rf = rowH / 274;
    var colCxs = [2247.5, 2520, 2792.5, 3065, 3337.5, 3610];
    var divXs = [2111, 2384, 2656, 2929, 3201, 3474];
    var cols = data.cols || ['PTS', 'P', 'W', 'D', 'L', 'GD'];

    for (var ci = 0; ci < 6; ci++) {
      var hdrWeight = ci === 0 ? '600' : '400';
      snapshotText(ctx, cols[ci] || '', colCxs[ci] * s, headerY * s, 240 * s, 78.9 * s, hdrWeight, TEXT, 'center', 'middle', -0.02);
    }

    var crestX = 602 * s;
    var crestSize = rowH * s;
    var nameX = (602 + rowH + 65) * s;
    var maxTeamW = (2085 - (602 + rowH + 65)) * s;
    var rowR = Math.max(18, 35 * rf) * s;
    var crestR = Math.max(14, 24 * rf) * s;
    var supportsTracking = typeof ctx.letterSpacing === 'string';

    for (var i = 0; i < n; i++) {
      var r = rows[i];
      var ry = (y0 + i * (rowH + gap)) * s;
      var rh = rowH * s;
      var fillCol = ROW;
      if (r.zone === 'green') fillCol = GREEN;
      else if (r.zone === 'yellow') fillCol = YELLOW;
      else if (r.zone === 'red') fillCol = RED;

      ctx.fillStyle = fillCol;
      roundRect(ctx, 255 * s, ry, 3489 * s, rh, rowR);
      ctx.fill();

      // Rank number
      snapshotText(ctx, String(r.pos), 428 * s, ry + rh * 0.525, 315 * s, 268 * rf * s, '600', TEXT, 'center', 'middle', -0.03);

      // White crest square
      ctx.fillStyle = '#ffffff';
      roundRect(ctx, crestX, ry, crestSize, crestSize, crestR);
      ctx.fill();
      if (r.logoImg) {
        var cbox = crestSize * 0.94;
        var cratio = Math.min(cbox / r.logoImg.width, cbox / r.logoImg.height);
        var dw = r.logoImg.width * cratio;
        var dh = r.logoImg.height * cratio;
        ctx.drawImage(r.logoImg, crestX + (crestSize - dw) / 2, ry + (crestSize - dh) / 2, dw, dh);
      }

      // Team name + optional smaller italic lighter-weight point deduction suffix e.g. (-12)
      var teamStr = r.team || '';
      var ded = Number(r.deduction || 0);
      var dedStr = ded > 0 ? (' (\u2013' + ded + ')') : '';
      var fs = 127 * rf * s;
      var measureTeam = function (sizePx) {
        snapshotFont(ctx, '600', sizePx);
        if (supportsTracking) ctx.letterSpacing = (-0.02 * sizePx).toFixed(2) + 'px';
        var w1 = ctx.measureText(teamStr).width;
        var w2 = 0;
        if (dedStr) {
          var dedFsM = Math.max(10, sizePx * 0.78);
          snapshotFont(ctx, '400', dedFsM);
          if (supportsTracking) ctx.letterSpacing = (-0.01 * dedFsM).toFixed(2) + 'px';
          w2 = ctx.measureText(dedStr).width + sizePx * 0.08;
        }
        return { w1: w1, total: w1 + w2 };
      };
      var mTeam = measureTeam(fs);
      while (fs > 12 && mTeam.total > maxTeamW) {
        fs -= 1.5;
        mTeam = measureTeam(fs);
      }
      ctx.fillStyle = TEXT;
      ctx.textAlign = 'left';
      ctx.textBaseline = 'middle';
      snapshotFont(ctx, '600', fs);
      if (supportsTracking) ctx.letterSpacing = (-0.02 * fs).toFixed(2) + 'px';
      ctx.fillText(teamStr, nameX, ry + rh * 0.515);
      if (dedStr) {
        var dedFs = Math.max(10, fs * 0.78);
        ctx.save();
        ctx.translate(nameX + mTeam.w1 + fs * 0.06, ry + rh * 0.525);
        ctx.transform(1, 0, -0.18, 1, 0, 0);
        ctx.fillStyle = withAlpha(TEXT, 0.88);
        snapshotFont(ctx, '400', dedFs);
        if (supportsTracking) ctx.letterSpacing = (-0.01 * dedFs).toFixed(2) + 'px';
        ctx.fillText(dedStr, 0, 0);
        ctx.restore();
      }
      if (supportsTracking) ctx.letterSpacing = '0px';

      // 6 vertical column dividers across the row bar
      ctx.fillStyle = INNER;
      for (var di = 0; di < 6; di++) {
        ctx.fillRect(divXs[di] * s, ry, 5 * s, rh);
      }

      // 6 stat columns
      var gdNum = Number(r.gd || 0);
      var gdStr = gdNum > 0 ? ('+' + gdNum) : (gdNum < 0 ? ('\u2013' + Math.abs(gdNum)) : '0');
      var vals = [String(r.pts), String(r.p), String(r.w), String(r.d), String(r.l), gdStr];
      for (var vi = 0; vi < 6; vi++) {
        var vw = vi === 0 ? '600' : '400';
        var vmaxW = vi === 5 ? 250 * s : 240 * s;
        snapshotText(ctx, vals[vi], colCxs[vi] * s, ry + rh * 0.515, vmaxW, 125 * rf * s, vw, TEXT, 'center', 'middle', -0.02);
      }
    }

    snapshotText(ctx, data.footer || '@zfudbalmk', 2000 * s, 4574.5 * s, 3000 * s, 84.4 * s, '600', ACCENT, 'center', 'middle', -0.02);
}

function formatNextRoundDate(dateStr, lang) {
    var raw = String(dateStr || '').trim();
    if (!raw || raw.toUpperCase() === 'NA') return '';
    var day, month, year;
    var mDmy = /^(\d{1,2})\.(\d{1,2})\.(\d{4})$/.exec(raw);
    var mYmd = /^(\d{4})-(\d{1,2})-(\d{1,2})$/.exec(raw);
    if (mDmy) {
      day = parseInt(mDmy[1], 10);
      month = parseInt(mDmy[2], 10);
      year = parseInt(mDmy[3], 10);
    } else if (mYmd) {
      year = parseInt(mYmd[1], 10);
      month = parseInt(mYmd[2], 10);
      day = parseInt(mYmd[3], 10);
    } else {
      return raw;
    }
    var dt = new Date(Date.UTC(year, month - 1, day));
    if (isNaN(dt.getTime())) return raw;
    var wd = dt.getUTCDay();
    var weekdays = {
      mk: ['\u041d\u0435\u0434\u0435\u043b\u0430', '\u041f\u043e\u043d\u0435\u0434\u0435\u043b\u043d\u0438\u043a', '\u0412\u0442\u043e\u0440\u043d\u0438\u043a', '\u0421\u0440\u0435\u0434\u0430', '\u0427\u0435\u0442\u0432\u0440\u0442\u043e\u043a', '\u041f\u0435\u0442\u043e\u043a', '\u0421\u0430\u0431\u043e\u0442\u0430'],
      sq: ['E diel', 'E h\u00ebn\u00eb', 'E mart\u00eb', 'E m\u00ebrkur\u00eb', 'E enjte', 'E premte', 'E shtun\u00eb'],
      es: ['Domingo', 'Lunes', 'Martes', 'Mi\u00e9rcoles', 'Jueves', 'Viernes', 'S\u00e1bado'],
      en: ['Sunday', 'Monday', 'Tuesday', 'Wednesday', 'Thursday', 'Friday', 'Saturday']
    };
    var months = {
      mk: ['\u0458\u0430\u043d\u0443\u0430\u0440\u0438', '\u0444\u0435\u0432\u0440\u0443\u0430\u0440\u0438', '\u043c\u0430\u0440\u0442', '\u0430\u043f\u0440\u0438\u043b', '\u043c\u0430\u0458', '\u0458\u0443\u043d\u0438', '\u0458\u0443\u043b\u0438', '\u0430\u0432\u0433\u0443\u0441\u0442', '\u0441\u0435\u043f\u0442\u0435\u043c\u0432\u0440\u0438', '\u043e\u043a\u0442\u043e\u043c\u0432\u0440\u0438', '\u043d\u043e\u0435\u043c\u0432\u0440\u0438', '\u0434\u0435\u043a\u0435\u043c\u0432\u0440\u0438'],
      sq: ['janar', 'shkurt', 'mars', 'prill', 'maj', 'qershor', 'korrik', 'gusht', 'shtator', 'tetor', 'n\u00ebntor', 'dhjetor'],
      es: ['enero', 'febrero', 'marzo', 'abril', 'mayo', 'junio', 'julio', 'agosto', 'septiembre', 'octubre', 'noviembre', 'diciembre'],
      en: ['January', 'February', 'March', 'April', 'May', 'June', 'July', 'August', 'September', 'October', 'November', 'December']
    };
    var l = weekdays[lang] ? lang : 'mk';
    var wdName = weekdays[l][wd];
    var mName = months[l][month - 1] || '';
    if (l === 'es') return wdName + ', ' + day + ' de ' + mName;
    return wdName + ', ' + day + ' ' + mName;
}

function formatNextRoundTime(timeStr, lang) {
    var raw = String(timeStr || '').trim();
    if (!raw || raw.toUpperCase() === 'NA') return '';
    var m = /^(\d{1,2}):(\d{2})(?::\d{2})?/.exec(raw);
    if (!m) return '';
    var hh = m[1].length === 1 ? '0' + m[1] : m[1];
    var mm = m[2];
    if (hh === '00' && mm === '00') return '';
    var hm = hh + ':' + mm;
    if (lang === 'mk') return hm + ' \u0447';
    if (lang === 'es') return hm + ' h';
    return hm;
}

function formatNextRoundStadium(rawStadium, lang) {
    var raw = String(rawStadium || '').replace(/\s+/g, ' ').trim();
    if (!raw || raw.toUpperCase() === 'NA' || raw.replace(/[\s,.\-–—]/g, '').length < 2) {
      return { line1: '', line2: '' };
    }
    var l = (lang === 'mk' || lang === 'sq' || lang === 'es' || lang === 'en') ? lang : 'mk';

    // Split trailing parenthetical location
    var main = raw;
    var paren = '';
    var pm = /^(.*?)\s*\(([^()]+)\)\s*$/.exec(raw);
    if (pm) {
      main = pm[1].trim();
      paren = pm[2].trim();
    }

    // Extract last city from comma-separated parenthetical location
    var parenParts = paren ? paren.split(',').map(function (p) { return p.trim(); }).filter(Boolean) : [];
    var city = parenParts.length > 0 ? parenParts[parenParts.length - 1] : '';

    var prepSpecs = {
      mk: { re: /^(.*?)\s+\u0432\u043e\s+(.+)$/i, prep: '\u0432\u043e', generic: /^(\u0438\u0433\u0440\u0430\u043b\u0438\u0448\u0442\u0435|\u0441\u0442\u0430\u0434\u0438\u043e\u043d|\u0442\u0435\u0440\u0435\u043d|\u0444\u0443\u0434\u0431\u0430\u043b\u0441\u043a\u0438 \u0442\u0435\u0440\u0435\u043d|\u0433\u0440\u0430\u0434\u0441\u043a\u0438 \u0441\u0442\u0430\u0434\u0438\u043e\u043d|\u0433\u0440\u0430\u0434\u0441\u043a\u043e \u0438\u0433\u0440\u0430\u043b\u0438\u0448\u0442\u0435)$/i },
      es: { re: /^(.*?)\s+en\s+(.+)$/i, prep: 'en', generic: /^(campo de f\u00fatbol|campo|estadio|estadio municipal|campo de f\u00fatbol municipal)$/i },
      sq: { re: /^(.*?)\s+n\u00eb\s+(.+)$/i, prep: 'n\u00eb', generic: /^(fusha e futbollit|fusha|stadiumi|stadiumi i qytetit|fusha e futbollit e qytetit)$/i },
      en: { re: /^(.*?)\s+in\s+(.+)$/i, prep: 'in', generic: /^(football pitch|pitch|stadium|city stadium|city football pitch)$/i }
    };
    var spec = prepSpecs[l];
    var venueRaw = main;
    var locationRaw = paren;
    var prepMatch = spec.re.exec(main);

    if (prepMatch) {
      var beforePrep = prepMatch[1].trim();
      var subPlace = prepMatch[2].trim();
      var isGeneric = spec.generic.test(beforePrep);
      if (isGeneric) {
        venueRaw = beforePrep + ' ' + spec.prep + ' ' + subPlace;
      } else {
        venueRaw = beforePrep;
      }
      if (city) {
        var subLow = subPlace.toLowerCase();
        var cityLow = city.toLowerCase();
        if (subLow === cityLow || subLow.indexOf(cityLow) !== -1) {
          locationRaw = subPlace;
        } else {
          locationRaw = subPlace + ', ' + city;
        }
      } else {
        locationRaw = subPlace;
      }
    } else if (parenParts.length >= 2) {
      // Avoid repeating district when it is already part of the stadium name
      var firstPart = parenParts[0];
      if (venueRaw.toLowerCase().indexOf(firstPart.toLowerCase()) !== -1) {
        locationRaw = parenParts.slice(1).join(', ');
      }
    }

    // Abbreviate standard venue prefixes when followed by a specific name
    var v = venueRaw;
    if (l === 'mk') {
      if (/^\u0413\u0440\u0430\u0434\u0441\u043a\u0438 \u0441\u0442\u0430\u0434\u0438\u043e\u043d\s+(.+)$/i.test(v)) {
        v = v.replace(/^\u0413\u0440\u0430\u0434\u0441\u043a\u0438 \u0441\u0442\u0430\u0434\u0438\u043e\u043d\s+/i, '\u0413.\u0421. ');
      } else if (/^\u0413\u0440\u0430\u0434\u0441\u043a\u043e \u0438\u0433\u0440\u0430\u043b\u0438\u0448\u0442\u0435\s+(.+)$/i.test(v)) {
        v = v.replace(/^\u0413\u0440\u0430\u0434\u0441\u043a\u043e \u0438\u0433\u0440\u0430\u043b\u0438\u0448\u0442\u0435\s+/i, '\u0413.\u0418. ');
      } else if (/^\u0422\u0440\u0435\u043d\u0438\u043d\u0433 \u0446\u0435\u043d\u0442\u0430\u0440\s+(.+)$/i.test(v)) {
        v = v.replace(/^\u0422\u0440\u0435\u043d\u0438\u043d\u0433 \u0446\u0435\u043d\u0442\u0430\u0440\s+/i, '\u0422.\u0426. ');
      } else if (/^\u0422\u0435\u0440\u0435\u043d \u0441\u043e \u0432\u0435\u0448\u0442\u0430\u0447\u043a\u0430 \u0442\u0440\u0435\u0432\u0430\s+(.+)$/i.test(v)) {
        v = v.replace(/^\u0422\u0435\u0440\u0435\u043d \u0441\u043e \u0432\u0435\u0448\u0442\u0430\u0447\u043a\u0430 \u0442\u0440\u0435\u0432\u0430\s+/i, '\u0422. ');
      } else if (/^\u0421\u0442\u0430\u0434\u0438\u043e\u043d\s+(?!\u0432\u043e\s)(?:\u043d\u0430\s+)?(.+)$/i.test(v)) {
        v = v.replace(/^\u0421\u0442\u0430\u0434\u0438\u043e\u043d\s+(?:\u043d\u0430\s+)?/i, '\u0421. ');
      } else if (/^\u0418\u0433\u0440\u0430\u043b\u0438\u0448\u0442\u0435\s+(?!\u0432\u043e\s|\u043d\u0430\s+\u0410\u041c\u0421(?:\s|$)|\u0441\u043e\s+\u0432\u0435\u0448\u0442\u0430\u0447\u043a\u0430)(.+)$/i.test(v)) {
        v = v.replace(/^\u0418\u0433\u0440\u0430\u043b\u0438\u0448\u0442\u0435\s+/i, '\u0418. ');
      } else if (/^\u0422\u0435\u0440\u0435\u043d\s+(?!\u0432\u043e\s)(.+)$/i.test(v)) {
        v = v.replace(/^\u0422\u0435\u0440\u0435\u043d\s+/i, '\u0422. ');
      } else if (/^\u0424\u0443\u0434\u0431\u0430\u043b\u0441\u043a\u0438 \u0442\u0435\u0440\u0435\u043d\s+\u0432\u043e\s+(.+)$/i.test(v)) {
        v = v.replace(/^\u0424\u0443\u0434\u0431\u0430\u043b\u0441\u043a\u0438 \u0442\u0435\u0440\u0435\u043d\s+/i, '\u0422\u0435\u0440\u0435\u043d ');
      }
    } else if (l === 'es') {
      if (/^Estadio Municipal\s+(.+)$/i.test(v)) {
        v = v.replace(/^Estadio Municipal\s+/i, 'E.M. ');
      } else if (/^Centro de entrenamiento\s+(.+)$/i.test(v)) {
        v = v.replace(/^Centro de entrenamiento\s+/i, 'C.E. ');
      } else if (/^Campo de f\u00fatbol de c\u00e9sped artificial\s+(.+)$/i.test(v)) {
        v = v.replace(/^Campo de f\u00fatbol de c\u00e9sped artificial\s+/i, 'C. ');
      } else if (/^Campo de f\u00fatbol de c\u00e9sped artificial$/i.test(v)) {
        v = 'Campo de c\u00e9sped artificial';
      } else if (/^Campo de f\u00fatbol municipal$/i.test(v)) {
        v = 'Campo municipal';
      } else if (/^Campo de f\u00fatbol\s+AMS$/i.test(v)) {
        v = 'Campo AMS';
      } else if (/^Campo de f\u00fatbol\s+en\s+(.+)$/i.test(v)) {
        v = v.replace(/^Campo de f\u00fatbol\s+/i, 'Campo ');
      } else if (/^Campo de f\u00fatbol\s+(.+)$/i.test(v)) {
        v = v.replace(/^Campo de f\u00fatbol\s+/i, 'C. ');
      } else if (/^Estadio\s+(?!Municipal\b|en\s)(.+)$/i.test(v)) {
        v = v.replace(/^Estadio\s+/i, 'E. ');
      }
    } else if (l === 'sq') {
      if (/^Stadiumi i qytetit\s+(.+)$/i.test(v)) {
        v = v.replace(/^Stadiumi i qytetit\s+/i, 'S.Q. ');
      } else if (/^Qendra st\u00ebrvitore\s+(.+)$/i.test(v)) {
        v = v.replace(/^Qendra st\u00ebrvitore\s+/i, 'Q.S. ');
      } else if (/^Fusha e futbollit me bar artificial\s+(.+)$/i.test(v)) {
        v = v.replace(/^Fusha e futbollit me bar artificial\s+/i, 'F. ');
      } else if (/^Fusha e futbollit me bar artificial$/i.test(v)) {
        v = 'Fusha me bar artificial';
      } else if (/^Fusha e futbollit e qytetit$/i.test(v)) {
        v = 'Fusha e qytetit';
      } else if (/^Fusha e futbollit e AMS-s\u00eb$/i.test(v)) {
        v = 'Fusha e AMS-s\u00eb';
      } else if (/^Fusha e futbollit\s+n\u00eb\s+(.+)$/i.test(v)) {
        v = v.replace(/^Fusha e futbollit\s+/i, 'Fusha ');
      } else if (/^Fusha e futbollit\s+(.+)$/i.test(v)) {
        v = v.replace(/^Fusha e futbollit\s+/i, 'F. ');
      } else if (/^Stadiumi\s+(?!i qytetit\b|n\u00eb\s)(?:i\s+)?(.+)$/i.test(v)) {
        v = v.replace(/^Stadiumi\s+(?:i\s+)?/i, 'S. ');
      }
    } else if (l === 'en') {
      if (/^(.+?)\s+City Stadium$/i.test(v)) {
        v = v.replace(/\s+City Stadium$/i, ' City St.');
      } else if (/^(.+?)\s+Training Centre$/i.test(v)) {
        v = v.replace(/\s+Training Centre$/i, ' T.C.');
      } else if (/^Artificial Turf Football Pitch\s+(.+)$/i.test(v)) {
        v = v.replace(/^Artificial Turf Football Pitch\s+/i, '') + ' Pitch';
      } else if (/^Artificial Turf Football Pitch$/i.test(v)) {
        v = 'Artificial Turf Pitch';
      } else if (/^Football Pitch\s+in\s+(.+)$/i.test(v)) {
        v = v.replace(/^Football Pitch\s+/i, 'Pitch ');
      } else if (/^(.+?)\s+Football Pitch$/i.test(v)) {
        v = v.replace(/\s+Football Pitch$/i, ' Pitch');
      } else if (/^(.+?)\s+Stadium$/i.test(v) && v.length > 22) {
        v = v.replace(/\s+Stadium$/i, ' St.');
      }
    }

    return { line1: v.trim(), line2: locationRaw.trim() };
}

function drawNextRoundSnapshot(ctx, W, H, data) {
    var s = W / 4000;
    var theme = data.theme || {};
    var OUTER = theme.outer || '#1bc242';
    var INNER = theme.inner || '#339a25';
    var CARD = theme.card || '#c2ff9d';
    var ACCENT = theme.accent || '#fbe84d';
    var TEXT = theme.text || '#000000';
    var lang = data.lang || 'mk';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    ctx.fillStyle = INNER;
    roundRect(ctx, 254 * s, 319 * s, 3492 * s, 4362 * s, 100 * s);
    ctx.fill();

    snapshotText(ctx, data.title || '', 2000 * s, 560 * s, 3260 * s, 367 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var subtitle = [data.comp, data.round, data.season, data.part].filter(Boolean).join(' | ');
    snapshotText(ctx, subtitle, 2000 * s, 813 * s, 3360 * s, 113.5 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var matches = data.matches || [];
    var n = matches.length;
    var cardH = 543;
    var gap = 145.5;
    var y0 = 1059;

    if (n === 5) {
      cardH = 543; gap = 145.5; y0 = 1059;
    } else if (n === 4) {
      cardH = 543; gap = 212.5; y0 = 1283;
    } else if (n >= 1 && n <= 3) {
      cardH = 543; gap = 215;
      var blockH = n * cardH + (n - 1) * gap;
      y0 = Math.round(2700 - blockH / 2);
    } else if (n === 6) {
      cardH = 490; gap = 102; y0 = 980;
    } else if (n > 6) {
      var availH = 3470;
      gap = 72;
      cardH = (availH - (n - 1) * gap) / n;
      y0 = 975;
    }

    var cf = cardH / 543;
    var cardX = 487 * s;
    var cardW = 3026 * s;
    var cardR = 75 * cf * s;
    var crestSize = 424 * cf * s;
    var crestR = 46 * cf * s;
    var padX = 121 * cf * s;
    var homeCrestX = cardX + padX;
    var awayCrestX = cardX + cardW - padX - crestSize;
    var nameGap = 36 * cf * s;
    var homeNameX = homeCrestX + crestSize + nameGap;
    var awayNameX = awayCrestX - nameGap;
    var supportsTracking = typeof ctx.letterSpacing === 'string';

    var measureTrack = function (str, weight, sizePx, trackEm) {
      snapshotFont(ctx, weight, sizePx);
      if (supportsTracking) ctx.letterSpacing = (trackEm * sizePx).toFixed(2) + 'px';
      var w = ctx.measureText(str).width;
      if (supportsTracking) ctx.letterSpacing = '0px';
      return w;
    };

    var drawClubSide = function (name, xAnchor, cy, maxW, align) {
      var text = String(name || '').trim();
      if (!text) return;
      var baseFs = 108 * cf * s;
      var tokens = text.split(/\s+/);
      var singleW = measureTrack(text, '600', baseFs, -0.02);

      // Prefer 1 line when it fits naturally, or when a short prefix/year makes 1 line cleaner
      var hasShortToken = tokens.length === 2 && (tokens[0].length <= 4 || tokens[1].length <= 4);
      var useSingle = tokens.length === 1 || singleW <= maxW;
      var chosenFs = baseFs;
      var chosenTrack = -0.02;

      if (!useSingle && hasShortToken) {
        var tightTrack = -0.02;
        var tightW = singleW;
        while (tightW > maxW && tightTrack > -0.055) {
          tightTrack -= 0.01;
          tightW = measureTrack(text, '600', baseFs, tightTrack);
        }
        if (tightW <= maxW) {
          useSingle = true;
          chosenTrack = tightTrack;
        } else {
          var scaledFs = baseFs * (maxW / tightW);
          if (scaledFs >= baseFs * 0.86) {
            useSingle = true;
            chosenFs = scaledFs;
            chosenTrack = tightTrack;
          }
        }
      }

      ctx.fillStyle = TEXT;
      ctx.textAlign = align;
      ctx.textBaseline = 'middle';

      if (useSingle) {
        var fs = chosenFs;
        var tr = chosenTrack;
        while (measureTrack(text, '600', fs, tr) > maxW && tr > -0.065) {
          tr -= 0.01;
        }
        while (measureTrack(text, '600', fs, tr) > maxW && fs > 14) {
          fs -= 1.5;
        }
        snapshotFont(ctx, '600', fs);
        if (supportsTracking) ctx.letterSpacing = (tr * fs).toFixed(2) + 'px';
        ctx.fillText(text, xAnchor, cy);
        if (supportsTracking) ctx.letterSpacing = '0px';
        return;
      }

      // Split into 2 balanced lines
      var bestSplit = 1;
      var bestMax = Infinity;
      for (var sp = 1; sp < tokens.length; sp++) {
        var l1 = tokens.slice(0, sp).join(' ');
        var l2 = tokens.slice(sp).join(' ');
        var mw = Math.max(measureTrack(l1, '600', baseFs, -0.02), measureTrack(l2, '600', baseFs, -0.02));
        if (mw < bestMax) {
          bestMax = mw;
          bestSplit = sp;
        }
      }
      var lineA = tokens.slice(0, bestSplit).join(' ');
      var lineB = tokens.slice(bestSplit).join(' ');
      var fs2 = baseFs;
      var tr2 = -0.02;
      while (Math.max(measureTrack(lineA, '600', fs2, tr2), measureTrack(lineB, '600', fs2, tr2)) > maxW && tr2 > -0.055) {
        tr2 -= 0.01;
      }
      while (Math.max(measureTrack(lineA, '600', fs2, tr2), measureTrack(lineB, '600', fs2, tr2)) > maxW && fs2 > 14) {
        fs2 -= 1.5;
      }
      var lineGap = fs2 * 1.15;
      snapshotFont(ctx, '600', fs2);
      if (supportsTracking) ctx.letterSpacing = (tr2 * fs2).toFixed(2) + 'px';
      ctx.fillText(lineA, xAnchor, cy - lineGap / 2);
      ctx.fillText(lineB, xAnchor, cy + lineGap / 2);
      if (supportsTracking) ctx.letterSpacing = '0px';
    };

    var infoMaxW = 840 * s;
    var infoFsBase = 58.7 * cf * s;
    var infoLineH = 71 * cf * s;

    for (var i = 0; i < n; i++) {
      var m = matches[i];
      var cyCard = (y0 + i * (cardH + gap)) * s;
      var ch = cardH * s;
      var midY = cyCard + ch / 2;

      ctx.fillStyle = CARD;
      roundRect(ctx, cardX, cyCard, cardW, ch, cardR);
      ctx.fill();

      // White crest squares
      var crestY = cyCard + (ch - crestSize) / 2;
      var drawCrest = function (xBox, img) {
        ctx.fillStyle = '#ffffff';
        roundRect(ctx, xBox, crestY, crestSize, crestSize, crestR);
        ctx.fill();
        if (img) {
          var box = crestSize * 0.92;
          var ratio = Math.min(box / img.width, box / img.height);
          var dw = img.width * ratio;
          var dh = img.height * ratio;
          ctx.drawImage(img, xBox + (crestSize - dw) / 2, crestY + (crestSize - dh) / 2, dw, dh);
        }
      };
      drawCrest(homeCrestX, m.homeImg);
      drawCrest(awayCrestX, m.awayImg);

      // Build center info stack (date, time, shortened stadium, location)
      var infoLines = [];
      if (m.cancelledLabel) {
        infoLines.push(m.cancelledLabel);
      } else {
        var dateLine = m.dateLine != null ? m.dateLine : formatNextRoundDate(m.date, lang);
        var timeLine = m.timeLine != null ? m.timeLine : formatNextRoundTime(m.time, lang);
        var stadObj = (m.stadiumLine1 != null || m.stadiumLine2 != null)
          ? { line1: m.stadiumLine1 || '', line2: m.stadiumLine2 || '' }
          : formatNextRoundStadium(m.stadium, lang);
        if (dateLine) infoLines.push(dateLine);
        if (timeLine) infoLines.push(timeLine);
        if (stadObj.line1) infoLines.push(stadObj.line1);
        if (stadObj.line2) infoLines.push(stadObj.line2);
      }

      // Measure actual info width so club names get exact safe room without ever touching
      var actualInfoW = 0;
      if (infoLines.length > 0) {
        for (var li = 0; li < infoLines.length; li++) {
          var lw = measureTrack(infoLines[li], '400', infoFsBase, -0.01);
          if (lw > actualInfoW) actualInfoW = lw;
        }
        actualInfoW = Math.min(actualInfoW, infoMaxW);
      } else {
        actualInfoW = 140 * s;
      }

      var halfInfo = Math.max(actualInfoW / 2, 260 * s);
      var gutter = 58 * cf * s;
      var availTeamW = Math.max(440 * s, Math.min(565 * cf * s, (2000 * s - halfInfo - gutter) - homeNameX));

      // Draw home and away club names
      drawClubSide(m.homeName, homeNameX, midY, availTeamW, 'left');
      drawClubSide(m.awayName, awayNameX, midY, availTeamW, 'right');

      // Draw center info lines vertically centered
      if (infoLines.length === 0) {
        snapshotText(ctx, 'vs', 2000 * s, midY, 200 * s, 72 * cf * s, '600', withAlpha(TEXT, 0.45), 'center', 'middle', 0);
      } else {
        var totalInfoH = (infoLines.length - 1) * infoLineH;
        var startY = midY - totalInfoH / 2;
        for (var k = 0; k < infoLines.length; k++) {
          snapshotText(ctx, infoLines[k], 2000 * s, startY + k * infoLineH, infoMaxW, infoFsBase, '400', TEXT, 'center', 'middle', -0.01);
        }
      }
    }

    snapshotText(ctx, data.footer || '@zfudbalmk', 2000 * s, 4574.5 * s, 3000 * s, 84.4 * s, '600', ACCENT, 'center', 'middle', -0.02);
}
// >>> SCORERS_SNAPSHOT_RENDER_END

function loadRankingSnapshotLogo(url) {
    return new Promise((resolve) => {
      if (!url) return resolve(null);
      const fullResUrl = String(url).replace('/Logos/64/', '/Logos/');
      const tryLoad = (src, useCors, onFail) => {
        const img = new Image();
        if (useCors) img.crossOrigin = 'anonymous';
        img.onload = () => resolve(img);
        img.onerror = onFail;
        img.src = src;
      };
      const filename = fullResUrl.split('/').pop();
      let decoded = filename;
      try { decoded = decodeURIComponent(filename); } catch (e) {}
      const localFallback = `${getBasePath()}assets/logos/${encodeURIComponent(decoded)}`;
      const isHttpOrigin = window.location.protocol === 'http:' || window.location.protocol === 'https:';
      tryLoad(fullResUrl, true, () => {
        if (localFallback && localFallback !== fullResUrl) {
          tryLoad(localFallback, !isHttpOrigin, () => resolve(null));
        } else {
          resolve(null);
        }
      });
    });
}

async function deliverSnapshotCanvas(canvas, filename, titleText) {
    const blob = await new Promise((resolve) => canvas.toBlob(resolve, 'image/png'));
    const file = new File([blob], filename, { type: 'image/png' });
    if (navigator.canShare && navigator.canShare({ files: [file] })) {
      try {
        await navigator.share({ files: [file], title: titleText });
        return;
      } catch (err) {
        if (err && err.name === 'AbortError') return;
      }
    }
    const url = URL.createObjectURL(blob);
    const a = document.createElement('a');
    a.href = url; a.download = filename; a.click();
    setTimeout(() => URL.revokeObjectURL(url), 5000);
}

async function shareGoalkeepersSnapshot() {
    const dataEl = document.getElementById('goalkeepers-snapshot-data');
    if (!dataEl) return;
    const snap = JSON.parse(dataEl.textContent);
    const shareBtn = document.getElementById('goalkeepers-share-btn');
    if (shareBtn) {
      shareBtn.disabled = true;
      shareBtn.dataset.originalHtml = shareBtn.innerHTML;
      shareBtn.textContent = '\u23F3 ' + extractCurrentLangText((snap.translations && snap.translations.share_label) || '', currentLang);
    }
    try {
      await ensureRubikFont();
      const W = 1080, H = 1350;
      const canvas = document.createElement('canvas');
      canvas.width = W; canvas.height = H;
      const ctx = canvas.getContext('2d');
      const tr = snap.translations || {};
      const pickLang = (obj, fb) => {
        if (!obj) return fb || '';
        if (typeof obj === 'string') return extractCurrentLangText(obj, currentLang).trim() || (fb || '');
        return obj[currentLang] || obj.mk || obj.en || fb || '';
      };
      const rawRows = (snap.goalkeepers || []).slice(0, 5);
      const logos = await Promise.all(rawRows.map((r) => loadRankingSnapshotLogo(r.logo_path)));
      const titleText = pickLang(tr.title, 'GOALKEEPERS').toUpperCase();
      const compText = (extractCurrentLangText(snap.comp_name_base || '', currentLang) || '').trim()
        || extractCurrentLangText(snap.comp_name || '', currentLang);
      const roundText = extractCurrentLangText(snap.round_label || '', currentLang).trim();
      const seasonLbl = pickLang(tr.season, '').toLowerCase();
      const seasonText = snap.season_display ? (seasonLbl ? seasonLbl + ' ' : '') + snap.season_display : '';
      drawGoalkeepersSnapshot(ctx, W, H, {
        title: titleText,
        comp: compText,
        round: roundText,
        season: seasonText,
        colCs: pickLang(tr.col_cs, 'clean|sheets'),
        colGa: pickLang(tr.col_ga, 'goals /|90 min'),
        colMins: pickLang(tr.col_mins, 'minutes|played'),
        footnote: pickLang(tr.footnote, ''),
        footer: '@zfudbalmk',
        theme: snap.theme || null,
        goalkeepers: rawRows.map((r, idx) => ({
          pos: r.pos,
          name: extractCurrentLangText(r.name || '', currentLang),
          cs: r.cs,
          ga90: r.ga90,
          mins: r.mins,
          logoImg: logos[idx]
        }))
      });
      await deliverSnapshotCanvas(canvas, (snap.comp_id || 'goalkeepers') + '_golmanki_' + currentLang + '.png', titleText);
    } catch (e) {
      console.error('Error generating goalkeepers snapshot:', e);
    } finally {
      if (shareBtn && shareBtn.dataset.originalHtml) {
        shareBtn.innerHTML = shareBtn.dataset.originalHtml;
        shareBtn.disabled = false;
      }
    }
}

async function shareStandingsSnapshot() {
    const dataEl = document.getElementById('standings-snapshot-data');
    if (!dataEl) return;
    const snap = JSON.parse(dataEl.textContent);
    const shareBtn = document.getElementById('standings-share-btn');
    if (shareBtn) {
      shareBtn.disabled = true;
      shareBtn.dataset.originalHtml = shareBtn.innerHTML;
      shareBtn.textContent = '\u23F3 ' + extractCurrentLangText((snap.translations && snap.translations.share_label) || '', currentLang);
    }
    try {
      await ensureRubikFont();
      const W = 1080, H = 1350;
      const canvas = document.createElement('canvas');
      canvas.width = W; canvas.height = H;
      const ctx = canvas.getContext('2d');
      const tr = snap.translations || {};
      const pickLang = (obj, fb) => {
        if (!obj) return fb || '';
        if (typeof obj === 'string') return extractCurrentLangText(obj, currentLang).trim() || (fb || '');
        return obj[currentLang] || obj.mk || obj.en || fb || '';
      };
      const rawRows = snap.rows || [];
      const logos = await Promise.all(rawRows.map((r) => loadRankingSnapshotLogo(r.logo_path)));
      const titleText = pickLang(tr.title, 'TABLE').toUpperCase();
      const compText = (extractCurrentLangText(snap.comp_name_base || '', currentLang) || '').trim()
        || extractCurrentLangText(snap.comp_name || '', currentLang);
      const roundText = extractCurrentLangText(snap.round_label || '', currentLang).trim();
      const seasonLbl = pickLang(tr.season, '').toLowerCase();
      const seasonText = snap.season_display ? (seasonLbl ? seasonLbl + ' ' : '') + snap.season_display : '';
      const cols = [
        pickLang(tr.col_pts, 'PTS'),
        pickLang(tr.col_p, 'P'),
        pickLang(tr.col_w, 'W'),
        pickLang(tr.col_d, 'D'),
        pickLang(tr.col_l, 'L'),
        pickLang(tr.col_gd, 'GD')
      ];
      drawStandingsSnapshot(ctx, W, H, {
        title: titleText,
        comp: compText,
        round: roundText,
        season: seasonText,
        cols: cols,
        footer: '@zfudbalmk',
        theme: snap.theme || null,
        rows: rawRows.map((r, idx) => ({
          pos: r.pos,
          team: extractCurrentLangText(r.team || '', currentLang),
          deduction: r.deduction || 0,
          pts: r.pts,
          p: r.p,
          w: r.w,
          d: r.d,
          l: r.l,
          gd: r.gd,
          zone: r.zone || '',
          logoImg: logos[idx]
        }))
      });
      await deliverSnapshotCanvas(canvas, (snap.comp_id || 'standings') + '_tabela_' + currentLang + '.png', titleText);
    } catch (e) {
      console.error('Error generating standings snapshot:', e);
    } finally {
      if (shareBtn && shareBtn.dataset.originalHtml) {
        shareBtn.innerHTML = shareBtn.dataset.originalHtml;
        shareBtn.disabled = false;
      }
    }
}

async function shareScorersSnapshot() {
    const dataEl = document.getElementById('scorers-snapshot-data');
    if (!dataEl) return;
    const snap = JSON.parse(dataEl.textContent);
    const shareBtn = document.getElementById('scorers-share-btn');
    if (shareBtn) {
      shareBtn.disabled = true;
      shareBtn.dataset.originalHtml = shareBtn.innerHTML;
      shareBtn.textContent = '\u23F3 ' + extractCurrentLangText((snap.translations && snap.translations.share_label) || '', currentLang);
    }

    try {
      await ensureRubikFont();
      const W = 1080;
      const H = 1350;
      const canvas = document.createElement('canvas');
      canvas.width = W;
      canvas.height = H;
      const ctx = canvas.getContext('2d');

      const tr = snap.translations || {};
      const pickLang = (obj, fb) => {
        if (!obj) return fb || '';
        if (typeof obj === 'string') return extractCurrentLangText(obj, currentLang).trim() || (fb || '');
        return obj[currentLang] || obj.mk || obj.en || fb || '';
      };

      const loadLogo = (url) => new Promise((resolve) => {
        if (!url) return resolve(null);
        const fullResUrl = String(url).replace('/Logos/64/', '/Logos/');
        const tryLoad = (src, useCors, onFail) => {
          const img = new Image();
          if (useCors) img.crossOrigin = 'anonymous';
          img.onload = () => resolve(img);
          img.onerror = onFail;
          img.src = src;
        };
        const filename = fullResUrl.split('/').pop();
        let decoded = filename;
        try { decoded = decodeURIComponent(filename); } catch (e) {}
        const localFallback = `${getBasePath()}assets/logos/${encodeURIComponent(decoded)}`;
        const isHttpOrigin = window.location.protocol === 'http:' || window.location.protocol === 'https:';
        tryLoad(fullResUrl, true, () => {
          if (localFallback && localFallback !== fullResUrl) {
            tryLoad(localFallback, !isHttpOrigin, () => resolve(null));
          } else {
            resolve(null);
          }
        });
      });

      const rawRows = (snap.scorers || []).slice(0, 10);
      const logos = await Promise.all(rawRows.map((r) => loadLogo(r.logo_path)));
      const scorers = rawRows.map((r, idx) => ({
        pos: r.pos,
        name: extractCurrentLangText(r.name || '', currentLang),
        goals: r.goals,
        logoImg: logos[idx]
      }));

      const titleText = pickLang(tr.title, 'TOP SCORERS').toUpperCase();
      const compText = (extractCurrentLangText(snap.comp_name_base || '', currentLang) || '').trim()
        || extractCurrentLangText(snap.comp_name || '', currentLang);
      const roundText = extractCurrentLangText(snap.round_label || '', currentLang).trim();
      const seasonLbl = pickLang(tr.season, '').toLowerCase();
      const seasonText = snap.season_display ? (seasonLbl ? seasonLbl + ' ' : '') + snap.season_display : '';

      drawScorersSnapshot(ctx, W, H, {
        title: titleText,
        comp: compText,
        round: roundText,
        season: seasonText,
        goalSingular: pickLang(tr.goal_singular, 'goal'),
        goalPlural: pickLang(tr.goal_plural, 'goals'),
        footer: '@zfudbalmk',
        theme: snap.theme || null,
        scorers: scorers
      });

      const blob = await new Promise((resolve) => canvas.toBlob(resolve, 'image/png'));
      const filename = (snap.comp_id || 'scorers') + '_strelci_' + currentLang + '.png';
      const file = new File([blob], filename, { type: 'image/png' });
      if (navigator.canShare && navigator.canShare({ files: [file] })) {
        try {
          await navigator.share({ files: [file], title: titleText });
        } catch (err) {
          if (err && err.name !== 'AbortError') {
            const url = URL.createObjectURL(blob);
            const a = document.createElement('a');
            a.href = url; a.download = filename; a.click();
            setTimeout(() => URL.revokeObjectURL(url), 5000);
          }
        }
      } else {
        const url = URL.createObjectURL(blob);
        const a = document.createElement('a');
        a.href = url; a.download = filename; a.click();
        setTimeout(() => URL.revokeObjectURL(url), 5000);
      }
    } catch (e) {
      console.error('Error generating scorers snapshot:', e);
    } finally {
      if (shareBtn && shareBtn.dataset.originalHtml) {
        shareBtn.innerHTML = shareBtn.dataset.originalHtml;
        shareBtn.disabled = false;
      }
    }
}

async function shareMatchSnapshot() {
    const dataEl = document.getElementById('match-snapshot-data');
    if (!dataEl) return;
    const matchData = JSON.parse(dataEl.textContent);

    const shareBtn = document.getElementById('mp-share-btn');
    if (shareBtn) {
      shareBtn.disabled = true;
      shareBtn.dataset.originalHtml = shareBtn.innerHTML;
      shareBtn.textContent = '\u23F3 ' + extractCurrentLangText(matchData.translations.share_match || '', currentLang);
    }

    try {
      await ensureRubikFont();

      const W = 1080;
      const H = 1920;
      const canvas = document.createElement('canvas');
      canvas.width = W;
      canvas.height = H;
      const ctx = canvas.getContext('2d');

      const tr = matchData.translations || {};
      const pickLang = (obj) => (obj && (obj[currentLang] || obj.mk || obj.en)) || '';
      const resultTitle = pickLang(tr.result_title);
      const ogLabel = pickLang(tr.own_goal);
      const defaultNoteTitleByLang = { mk: '\u0417\u0430\u0431\u0435\u043b\u0435\u0448\u043a\u0430 \u043d\u0430 \u0441\u0443\u0434\u0438\u0458\u0430\u0442\u0430', sq: 'Sh\u00ebnimi i gjyqtarit', es: 'Notas del \u00e1rbitro', en: "Referee's notes" };
      const noteTitle = pickLang(tr.referee_note_title) || defaultNoteTitleByLang[currentLang] || defaultNoteTitleByLang.mk;
      const domNoteEl = document.querySelector('.mp-notes-text');
      const refereeNote = String(matchData.referee_note || (domNoteEl ? domNoteEl.textContent : '') || '').trim();

      const loadLogo = (url) => new Promise((resolve) => {
        if (!url) return resolve(null);
        const fullResUrl = String(url).replace('/Logos/64/', '/Logos/');
        const tryLoad = (src, useCors, onFail) => {
          const img = new Image();
          if (useCors) img.crossOrigin = 'anonymous';
          img.onload = () => resolve(img);
          img.onerror = onFail;
          img.src = src;
        };
        const filename = fullResUrl.split('/').pop();
        let decoded = filename;
        try { decoded = decodeURIComponent(filename); } catch (e) {}
        const localFallback = `${getBasePath()}assets/logos/${encodeURIComponent(decoded)}`;
        const isHttpOrigin = window.location.protocol === 'http:' || window.location.protocol === 'https:';
        tryLoad(fullResUrl, true, () => {
          if (localFallback && localFallback !== fullResUrl) {
            tryLoad(localFallback, !isHttpOrigin, () => resolve(null));
          } else {
            resolve(null);
          }
        });
      });

      const [homeLogo, awayLogo] = await Promise.all([
        loadLogo(matchData.local_logo_path),
        loadLogo(matchData.visitante_logo_path)
      ]);

      const dateLineParts = [];
      if (matchData.date) dateLineParts.push(formatMatchDate(matchData.date));
      if (matchData.time) dateLineParts.push(matchData.time);

      const view = {
        title: resultTitle ? resultTitle.toUpperCase() : '',
        comp: (extractCurrentLangText(matchData.comp_name_base || '', currentLang) || '').trim() || extractCurrentLangText(matchData.comp_name || '', currentLang),
        round: extractCurrentLangText(matchData.round_label || '', currentLang),
        homeName: extractCurrentLangText(matchData.homeTeam || '', currentLang),
        awayName: extractCurrentLangText(matchData.awayTeam || '', currentLang),
        homeScore: matchData.homeScore || '0',
        awayScore: matchData.awayScore || '0',
        homeScorers: buildScorerGroups(matchData.homeGoals, (h) => extractCurrentLangText(h, currentLang), ogLabel),
        awayScorers: buildScorerGroups(matchData.awayGoals, (h) => extractCurrentLangText(h, currentLang), ogLabel),
        dateLine: dateLineParts.join('  \u00b7  '),
        stadium: cleanSnapshotStadium(extractCurrentLangText(matchData.stadium || '', currentLang)),
        refereeNote: refereeNote,
        refereeNoteTitle: noteTitle,
        theme: matchData.theme || null
      };

      drawMatchSnapshot(ctx, W, H, view, { home: homeLogo, away: awayLogo });

      canvas.toBlob((blob) => {
        const url = URL.createObjectURL(blob);
        const a = document.createElement('a');
        a.href = url;
        const safeLocal = (matchData.local_slug || '').trim() || 'home';
        const safeVisit = (matchData.visitante_slug || '').trim() || 'away';
        a.download = safeLocal + '_vs_' + safeVisit + '.png';
        document.body.appendChild(a);
        a.click();
        document.body.removeChild(a);
        URL.revokeObjectURL(url);

        if (shareBtn) {
          shareBtn.disabled = false;
          shareBtn.innerHTML = shareBtn.dataset.originalHtml || '';
        }
      }, 'image/png');

    } catch(e) {
      console.error('Match snapshot generation failed:', e);
      if (shareBtn) {
        shareBtn.disabled = false;
        shareBtn.innerHTML = shareBtn.dataset.originalHtml || '';
      }
    }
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
      const hasLink = partido.id_partido && !isScheduled && (!isCancelled || isOfficial);
      const matchLink = hasLink ? `${getBasePath()}natprevari/${partido.id_partido}.html` : 'javascript:void(0)';
      const wrapperTag = hasLink ? 'a' : 'div';
      const hrefAttr = hasLink ? `href="${matchLink}"` : '';
      const isClickable = hasLink ? 'clickable' : '';
      const scoreText = (isCancelled && !isOfficial) ? t.match_cancelled : (partido.resultado ? partido.resultado : '-');
      const stadiumLabel = String(t.stadium || '').replace(/>\s+</g, '><').trim();
      const stadiumInfo = partido.lugar_lang ? `<div class="comp-hub-match-stadium">${stadiumLabel}: ${partido.lugar_lang}</div>` : '';
      const dateInfo = partido.fecha ? `<div class="comp-hub-match-date">${partido.fecha}</div>` : '';
      const h2hShortcut = (isScheduled && partido.local_slug && partido.visitante_slug)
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
    shareBtn.addEventListener('click', () => shareRoundSnapshot(hubData, currentRoundIndex));
  }

  async function shareRoundSnapshot(hubData, roundIndex) {
    const roundData = hubData.jornadas_data[roundIndex];
    if (!roundData || !roundData.partidos || roundData.partidos.length === 0) return;

    if (shareBtn) {
      shareBtn.disabled = true;
      shareBtn.dataset.originalHtml = shareBtn.innerHTML;
      shareBtn.textContent = '\u23F3 ' + extractCurrentLangText(hubData.translations.share_round || '', currentLang);
    }

    try {
      await ensureRubikFont();

      const W = 1080;
      const H = 1350;
      const canvas = document.createElement('canvas');
      canvas.width = W;
      canvas.height = H;
      const ctx = canvas.getContext('2d');

      const tr = hubData.translations || {};
      const resolveTr = (val, fallback) => {
        if (!val) return fallback || '';
        if (typeof val === 'string') return extractCurrentLangText(val, currentLang).trim() || (fallback || '');
        return val[currentLang] || val.mk || val.en || fallback || '';
      };
      const defaultResultsByLang = { mk: '\u0420\u0435\u0437\u0443\u043b\u0442\u0430\u0442\u0438', sq: 'Rezultatet', es: 'Resultados', en: 'Results' };
      const defaultNextByLang = { mk: '\u0421\u043b\u0435\u0434\u043d\u043e \u043a\u043e\u043b\u043e', sq: 'Raundi i ardhsh\u00ebm', es: 'Pr\u00f3xima jornada', en: 'Next round' };
      const defaultOgByLang = { mk: '(\u0410\u0413)', sq: '(AG)', es: '(AG)', en: '(OG)' };
      const ogLabel = resolveTr(tr.own_goal, defaultOgByLang[currentLang] || '(OG)');

      const loadLogo = (url) => new Promise((resolve) => {
        if (!url) return resolve(null);
        const fullResUrl = String(url).replace('/Logos/64/', '/Logos/');
        const tryLoad = (src, useCors, onFail) => {
          const img = new Image();
          if (useCors) img.crossOrigin = 'anonymous';
          img.onload = () => resolve(img);
          img.onerror = onFail;
          img.src = src;
        };
        const filename = fullResUrl.split('/').pop();
        let decoded = filename;
        try { decoded = decodeURIComponent(filename); } catch (e) {}
        const localFallback = `${getBasePath()}assets/logos/${encodeURIComponent(decoded)}`;
        const isHttpOrigin = window.location.protocol === 'http:' || window.location.protocol === 'https:';
        tryLoad(fullResUrl, true, () => {
          if (localFallback && localFallback !== fullResUrl) {
            tryLoad(localFallback, !isHttpOrigin, () => resolve(null));
          } else {
            resolve(null);
          }
        });
      });

      const allPartidos = roundData.partidos || [];
      const nonCancelled = allPartidos.filter((p) => !(!!p.es_cancelado && !p.es_resultado_oficial));
      const isUpcomingRound = nonCancelled.length > 0 && nonCancelled.every((p) => (
        !!p.es_programado || !/^\d+\s*[-:]\s*\d+/.test(String(p.resultado || '').trim())
      ));
      const partidos = isUpcomingRound ? allPartidos : allPartidos.slice(0, 10);
      const logos = await Promise.all(partidos.map((p) => Promise.all([
        loadLogo(p.local_logo_path),
        loadLogo(p.visitante_logo_path)
      ])));

      const seasonLabel = extractCurrentLangText(tr.season || '', currentLang).toLowerCase();
      const rawTemp = String(hubData.comp_temporada || '').trim();
      const seasonDisplay = rawTemp.replace(/^(\d{2})\/(\d{2})$/, '20$1-$2');
      const season = rawTemp ? (seasonLabel ? seasonLabel + ' ' : '') + (isUpcomingRound ? seasonDisplay : rawTemp) : '';
      const compText = (extractCurrentLangText(hubData.comp_name_base || '', currentLang) || '').trim()
        || extractCurrentLangText(hubData.comp_name || '', currentLang);
      const roundText = extractCurrentLangText(roundData.jornada_label || roundData.jornada_nombre || '', currentLang).trim();
      const slugBase = (hubData.comp_slug || 'competition') + '_' + String(roundData.jornada_id_raw || 'round');

      if (isUpcomingRound) {
        const nextMatches = partidos.map((p, i) => {
          const isCancelledNoResult = !!p.es_cancelado && !p.es_resultado_oficial;
          return {
            homeName: extractCurrentLangText(p.local_lang || '', currentLang),
            awayName: extractCurrentLangText(p.visitante_lang || '', currentLang),
            date: p.fecha || '',
            time: p.hora || '',
            stadium: extractCurrentLangText(p.lugar_lang || '', currentLang),
            cancelledLabel: isCancelledNoResult ? extractCurrentLangText(tr.match_cancelled || '', currentLang) : '',
            homeImg: logos[i][0],
            awayImg: logos[i][1]
          };
        });
        const nextTitle = resolveTr(tr.next_round_title, defaultNextByLang[currentLang] || 'Next round').toUpperCase();
        const chunks = snapshotChunkMatches(nextMatches, 6);
        for (let ci = 0; ci < chunks.length; ci++) {
          drawNextRoundSnapshot(ctx, W, H, {
            title: nextTitle,
            comp: compText,
            round: roundText,
            season: season,
            lang: currentLang,
            footer: '@zfudbalmk',
            theme: hubData.next_theme || null,
            part: chunks.length > 1 ? (ci + 1) + '/' + chunks.length : '',
            matches: chunks[ci]
          });
          const blob = await new Promise((resolve) => canvas.toBlob(resolve, 'image/png'));
          const url = URL.createObjectURL(blob);
          const a = document.createElement('a');
          a.href = url;
          a.download = slugBase + '_proxima' + (chunks.length > 1 ? '_' + (ci + 1) : '') + '.png';
          document.body.appendChild(a);
          a.click();
          document.body.removeChild(a);
          setTimeout(() => URL.revokeObjectURL(url), 2000);
        }
      } else {
        const matches = partidos.map((p, i) => {
          const toGroup = (list) => (list || []).map((g) => ({ player: g.nombre, minute: g.minuto, is_autogol: g.is_autogol }));
          const isCancelledNoResult = !!p.es_cancelado && !p.es_resultado_oficial;
          const isScheduledMatch = !!p.es_programado;
          const rawResultado = String(p.resultado || '').trim();
          const scoreText = isCancelledNoResult
            ? extractCurrentLangText(tr.match_cancelled || '', currentLang)
            : (isScheduledMatch ? (/\d/.test(rawResultado) ? rawResultado : '-') : rawResultado.replace(/\s*-\s*/g, ':'));
          return {
            homeName: extractCurrentLangText(p.local_lang || '', currentLang),
            awayName: extractCurrentLangText(p.visitante_lang || '', currentLang),
            scoreText: scoreText,
            homeScorers: (isCancelledNoResult || isScheduledMatch) ? [] : buildScorerGroups(toGroup(p.goles_local), (h) => extractCurrentLangText(h, currentLang), ogLabel),
            awayScorers: (isCancelledNoResult || isScheduledMatch) ? [] : buildScorerGroups(toGroup(p.goles_visitante), (h) => extractCurrentLangText(h, currentLang), ogLabel),
            homeImg: logos[i][0],
            awayImg: logos[i][1]
          };
        });

        const titleText = resolveTr(tr.results_title, defaultResultsByLang[currentLang] || 'Results').toUpperCase();
        const chunks = snapshotChunkMatches(matches, 6);

        for (let ci = 0; ci < chunks.length; ci++) {
          drawRoundSnapshot(ctx, W, H, {
            title: titleText,
            comp: compText,
            round: roundText,
            season: season,
            footer: '@zfudbalmk',
            theme: hubData.theme || null,
            part: chunks.length > 1 ? (ci + 1) + '/' + chunks.length : '',
            matches: chunks[ci]
          });
          const blob = await new Promise((resolve) => canvas.toBlob(resolve, 'image/png'));
          const url = URL.createObjectURL(blob);
          const a = document.createElement('a');
          a.href = url;
          a.download = slugBase + (chunks.length > 1 ? '_' + (ci + 1) : '') + '.png';
          document.body.appendChild(a);
          a.click();
          document.body.removeChild(a);
          setTimeout(() => URL.revokeObjectURL(url), 2000);
        }
      }

      if (shareBtn) {
        shareBtn.disabled = false;
        shareBtn.innerHTML = shareBtn.dataset.originalHtml || '';
      }

    } catch(e) {
      console.error('Snapshot generation failed:', e);
      if (shareBtn) {
        shareBtn.disabled = false;
        shareBtn.innerHTML = shareBtn.dataset.originalHtml || '';
      }
    }
  }

}

)"

build_ts_iso <- if (exists("BUILD_TIMESTAMP_ISO", inherits = TRUE)) get("BUILD_TIMESTAMP_ISO", inherits = TRUE) else format(Sys.time(), tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ")
build_ts_mk  <- if (exists("BUILD_TIMESTAMP_MK", inherits = TRUE)) get("BUILD_TIMESTAMP_MK", inherits = TRUE) else format(Sys.time(), tz = "Europe/Skopje", format = "%Y-%m-%d \u00b7 %H:%M %Z")
script_js <- sub("__SITE_LAST_UPDATED_ISO__", build_ts_iso, script_js, fixed = TRUE)
script_js <- sub("__SITE_LAST_UPDATED_SKOPJE__", build_ts_mk, script_js, fixed = TRUE)

script_js_out <- gsub("(?m)^[ \t]*//[^\n]*$", "", script_js, perl = TRUE)
script_js_out <- gsub("(?m)^[ \t]+", "", script_js_out, perl = TRUE)
script_js_out <- gsub("\n{2,}", "\n", script_js_out, perl = TRUE)

writeLines(script_js_out, file.path(RUTA_ASSETS_COMPARTIDOS, "script.js"), useBytes = TRUE)
message("style.css and script.js files saved to the assets folder.")

### 12.3. Save Favicon (if exists)
if (file.exists("favicon.png")) {
  file.copy("favicon.png", file.path(RUTA_SALIDA_RAIZ, "favicon.png"), overwrite = TRUE)
  message("favicon.png copied to the root of the web folder.")
}


# ============================================================================ #
# ==                INTERRUPTORES DE CONTROL DE GENERACI\u00d3N                  ==
# ============================================================================ #
# Cambia estos valores a TRUE o FALSE para controlar qu\u00e9 partes del sitio se
# regeneran. Esto es \u00fatil para hacer pruebas r\u00e1pidas en una secci\u00f3n.
# Para una construcci\u00f3n completa, todos deben estar en TRUE.

GENERAR_PAGINAS_ESTATICAS <- TRUE
GENERAR_PAGINAS_COMPETICION <- TRUE
GENERAR_PERFILES_PARTIDO <- TRUE # Perfiles individuales para cada partido
GENERAR_PERFILES_JUGADORA <- TRUE # Perfiles individuales para cada jugadora
GENERAR_PERFILES_EQUIPO <- TRUE # Perfiles individuales para cada equipo
GENERAR_PERFILES_ARBITRO <- TRUE # Perfiles individuales para cada \u00e1rbitro
GENERAR_PERFILES_ESTADIO <- TRUE # Perfiles individuales para cada estadio
GENERAR_PERFILES_STAFF <- TRUE # Perfiles individuales para cada miembro de staff

# ============================================================================ #
