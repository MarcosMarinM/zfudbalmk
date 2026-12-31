"""Competition disambiguation, naming, ordering, signatures, and club sanctions."""
from __future__ import annotations

import re
from collections import Counter, defaultdict
from typing import Any

from ..dictionaries import Dictionaries, aplicar_club_continuity_valor
from ..text.slug import generar_id_seguro
from ..text.translit import MAP_CYR_TO_LAT_DIACRITICS, cyr_to_lat_diacritics, icu_title_case

_RE_START_YEAR = re.compile(r"^\d{2,4}")
_RE_STRIP_SEASON_SLASH = re.compile(r"\s*(?:\d{4}/\d{4}|\d{2}/\d{2}|\d{4}/\d{2})\s*$")
_RE_STRIP_GROUP_PAREN = re.compile(r"\s*\([^)]*\)\s*$")
_RE_HAS_GROUP_PAREN = re.compile(r"\([^)]*\)\s*$")
_RE_EXTRACT_GROUP = re.compile(r"\(([^)]*)\)\s*$")
_RE_SHOUTING = re.compile(r"[\u0410-\u042f]{3,}")
_RE_CLEAN_WORD = re.compile(r"[^\u0410-\u042f\u0430-\u044fA-Za-z0-9]")

_SHOUTING_ACRONYMS = frozenset(
    {"\u041e\u0424\u041b", "\u0424\u0424\u041c", "\u041c\u0424\u041b", "\u041a\u0423\u041f", "\u0420\u041c", "\u041e\u0424\u0421"}
)
_SHOUTING_LOWER = frozenset(
    {
        "\u0437\u0430\u043f\u0430\u0434",
        "\u0458\u0443\u0433",
        "\u0441\u0435\u0432\u0435\u0440",
        "\u0438\u0441\u0442\u043e\u043a",
        "\u0458\u0443\u0433\u043e\u0437\u0430\u043f\u0430\u0434",
        "\u0458\u0443\u0433\u043e\u0438\u0441\u0442\u043e\u043a",
        "\u0437\u0430",
        "\u043d\u0430",
        "\u0438",
    }
)
_CYR_TO_LAT_TABLE = str.maketrans(MAP_CYR_TO_LAT_DIACRITICS)

_RE_SCORE_SUPER = re.compile(r"\u0441\u0443\u043f\u0435\u0440", re.IGNORECASE)
_RE_SCORE_KUP = re.compile(r"\u043a\u0443\u043f|kup", re.IGNORECASE)
_RE_SCORE_PRVA = re.compile(r"\u043f\u0440\u0432\u0430", re.IGNORECASE)
_RE_SCORE_VTORA = re.compile(r"\u0432\u0442\u043e\u0440\u0430", re.IGNORECASE)
_RE_SCORE_TRETA = re.compile(r"\u0442\u0440\u0435\u0442\u0430", re.IGNORECASE)
_RE_SCORE_MLAD = re.compile(r"\u043c\u043b\u0430\u0434\u0438\u043d\u0441\u043a", re.IGNORECASE)
_RE_SCORE_KADET = re.compile(r"\u043a\u0430\u0434\u0435\u0442\u0441\u043a", re.IGNORECASE)
_RE_SCORE_BARAZ = re.compile(r"\u0431\u0430\u0440\u0430\u0436", re.IGNORECASE)

_REPREZ = "\u0420\u0435\u043f\u0440\u0435\u0437\u0435\u043d\u0442\u0430\u0446\u0438\u0458\u0430"


def _extract_start_sort_year(temporada: str | None) -> tuple[int | None, int | None]:
    if not temporada:
        return None, None
    m = _RE_START_YEAR.search(str(temporada))
    if not m:
        return None, None
    s = m.group(0)
    sy = int(s)
    sort_y = (2000 + sy) if len(str(sy)) == 2 else sy
    return sy, sort_y


def _importancia_score(nombre_lower: str) -> float:
    if _RE_SCORE_SUPER.search(nombre_lower):
        return 1.0
    if _RE_SCORE_KUP.search(nombre_lower):
        return 2.0
    if _RE_SCORE_PRVA.search(nombre_lower):
        return 3.0
    if _RE_SCORE_VTORA.search(nombre_lower):
        return 4.0
    if _RE_SCORE_TRETA.search(nombre_lower):
        return 5.0
    if _RE_SCORE_MLAD.search(nombre_lower):
        return 6.0
    if _RE_SCORE_KADET.search(nombre_lower):
        return 7.0
    return 8.0


def _traducir_etiqueta_grupo(grp: str | None, lang: str) -> str | None:
    if grp is None or not grp.strip():
        return None
    g_low = grp.strip().lower()
    if g_low == "\u0437\u0430\u043f\u0430\u0434":
        return {"mk": "\u0437\u0430\u043f\u0430\u0434", "sq": "per\u00ebndim", "es": "oeste", "en": "West"}.get(lang, grp)
    if g_low == "\u0438\u0441\u0442\u043e\u043a":
        return {"mk": "\u0438\u0441\u0442\u043e\u043a", "sq": "lindje", "es": "este", "en": "East"}.get(lang, grp)
    if g_low == "\u0441\u0435\u0432\u0435\u0440":
        return {"mk": "\u0441\u0435\u0432\u0435\u0440", "sq": "veri", "es": "norte", "en": "North"}.get(lang, grp)
    if g_low == "\u0458\u0443\u0433":
        return {"mk": "\u0458\u0443\u0433", "sq": "jug", "es": "sur", "en": "South"}.get(lang, grp)
    if lang == "mk":
        return grp.strip()
    return g_low.translate(_CYR_TO_LAT_TABLE).upper()


def _fix_shouting_mk(name: str | None) -> str | None:
    if name is None or not _RE_SHOUTING.search(name):
        return name
    words = name.split()
    out: list[str] = []
    for w in words:
        w_clean = _RE_CLEAN_WORD.sub("", w).lower()
        if w_clean.upper() in _SHOUTING_ACRONYMS:
            out.append(w.upper())
        elif w_clean in _SHOUTING_LOWER:
            out.append(w.lower())
        else:
            out.append(icu_title_case(w.lower()))
    return " ".join(out)


def _clean_comp_dict_key(name: str | None) -> str | None:
    if name is None:
        return None
    s = _RE_STRIP_SEASON_SLASH.sub("", str(name))
    s = _RE_STRIP_GROUP_PAREN.sub("", s)
    return s.strip().lower()


def apply_competition_disambiguation_and_build_unique(
    partidos_df: list[dict[str, Any]],
    apariciones_df: list[dict[str, Any]],
    estadios_df: list[dict[str, Any]],
    dicts: Dictionaries,
) -> list[dict[str, Any]]:
    """Disambiguate competition names and build `competiciones_unicas_df`."""
    if not partidos_df:
        return []

    # 1. Apply competitions_disambiguation.txt to partidos_df
    rules = dicts.desambiguacion_competiciones
    if rules:
        by_orig_clean: dict[str, list[Any]] = defaultdict(list)
        for r in rules:
            by_orig_clean[r.original_clean].append(r)

        for p in partidos_df:
            comp_raw = p.get("competicion_nombre")
            if not comp_raw or not str(comp_raw).strip():
                continue
            temp = p.get("competicion_temporada")
            nombre_clean = _RE_STRIP_SEASON_SLASH.sub("", str(comp_raw)).strip().lower()
            possible = [
                r
                for r in by_orig_clean.get(nombre_clean, ())
                if r.season is None or r.season == temp
            ]
            if not possible:
                continue

            id_raw = p.get("id_partido")
            id_num: float | None = None
            if id_raw is not None:
                try:
                    id_num = float(str(id_raw))
                except ValueError:
                    id_num = None
            local_l = str(p.get("local") or "").strip().lower()
            visit_l = str(p.get("visitante") or "").strip().lower()

            found_group: str | None = None
            found_teams_norm: set[str] = set()

            # Priority 1: exact match ID range
            if id_num is not None:
                for r in possible:
                    if r.id_min is not None and r.id_max is not None and r.id_min <= id_num <= r.id_max:
                        found_group = r.group
                        break

            # Priority 2: team membership
            if found_group is None and (local_l or visit_l):
                for r in possible:
                    if not r.teams_list:
                        continue
                    t_norm = {t.strip().lower() for t in r.teams_list}
                    m_loc = bool(local_l) and local_l in t_norm
                    m_vis = bool(visit_l) and visit_l in t_norm
                    if m_loc or m_vis:
                        if found_group is None:
                            found_group = r.group
                            found_teams_norm = t_norm
                        elif m_loc and m_vis:
                            found_group = r.group
                            break
                        elif m_loc and local_l not in found_teams_norm:
                            found_group = r.group
                            found_teams_norm = t_norm

            if found_group is not None and not _RE_HAS_GROUP_PAREN.search(str(comp_raw)):
                p["competicion_nombre"] = f"{comp_raw} ({found_group})"

    # 2. Synchronize competicion_nombre & competicion_temporada back to apariciones_df and estadios_df
    comp_by_id = {
        p["id_partido"]: (p.get("competicion_nombre"), p.get("competicion_temporada"))
        for p in partidos_df
        if p.get("id_partido") is not None
    }
    for df in (apariciones_df, estadios_df):
        for row in df:
            mid = row.get("id_partido")
            if mid in comp_by_id:
                row["competicion_nombre"], row["competicion_temporada"] = comp_by_id[mid]

    # 3. Compute max_real_season_numeric
    sort_years = [
        _extract_start_sort_year(p.get("competicion_temporada"))[1]
        for p in partidos_df
        if p.get("competicion_nombre") != _REPREZ
    ]
    valid_sy = [y for y in sort_years if y is not None]
    max_real_season = max(valid_sy) if valid_sy else 2000

    # 4. Distinct competitions
    distinct_keys_seen: set[tuple[Any, ...]] = set()
    comps: list[dict[str, Any]] = []
    for p in partidos_df:
        if p.get("competicion_nombre") == _REPREZ:
            continue
        k = (
            p.get("competicion_nombre"),
            p.get("competicion_temporada"),
            p.get("temporada_display"),
            p.get("categoria"),
            p.get("division"),
            p.get("vid_natprevaruvanje"),
            p.get("min_age"),
            p.get("max_age"),
        )
        if k in distinct_keys_seen:
            continue
        distinct_keys_seen.add(k)
        cn = str(p.get("competicion_nombre") or "")
        nl = cn.lower()
        start_y, sort_y = _extract_start_sort_year(p.get("competicion_temporada"))
        imp = _importancia_score(nl)
        bmod = 0.5 if _RE_SCORE_BARAZ.search(nl) else 0.0
        comps.append(
            {
                "competicion_nombre": p.get("competicion_nombre"),
                "competicion_temporada": p.get("competicion_temporada"),
                "temporada_display": p.get("temporada_display"),
                "categoria": p.get("categoria"),
                "division": p.get("division"),
                "vid_natprevaruvanje": p.get("vid_natprevaruvanje"),
                "min_age": p.get("min_age"),
                "max_age": p.get("max_age"),
                "nombre_lower": nl,
                "start_year": start_y,
                "sort_year": sort_y,
                "importancia_score": imp,
                "baraz_modifier": bmod,
                "final_score": imp + bmod,
                "orden_primario": 1 if sort_y == max_real_season else 2,
            }
        )

    # 5. Translations from competitions.txt
    trans_wide: dict[str, dict[str, str | None]] = defaultdict(dict)
    for entry in dicts.mapa_nombres_competiciones_long:
        ck = _clean_comp_dict_key(entry.get("original_mk"))
        lg = entry.get("lang")
        val = entry.get("translated_name")
        if ck is not None and lg is not None and lg not in trans_wide[ck]:
            trans_wide[ck][lg] = val

    mapa_lat = dicts.mapa_nombres_latinos
    langs = dicts.idiomas_soportados
    other_langs = [lg for lg in langs if lg != "mk"]

    for c in comps:
        cn = str(c.get("competicion_nombre") or "")
        cn_clean = _clean_comp_dict_key(cn)
        vid_raw = c.get("vid_natprevaruvanje")
        vid_clean = str(vid_raw).strip().lower() if vid_raw is not None else None
        m_grp = _RE_EXTRACT_GROUP.search(cn)
        grp_raw = m_grp.group(1) if m_grp else None

        c["competicion_nombre_clean"] = cn_clean
        c["vid_clean"] = vid_clean

        t_base = trans_wide.get(cn_clean or "", {})
        t_vid = trans_wide.get(vid_clean or "", {})
        for lg in langs:
            c[f"base_name_{lg}"] = t_base.get(lg)
        for lg in langs:
            c[f"vid_name_{lg}"] = t_vid.get(lg)

        base_mk = c.get("base_name_mk")
        if base_mk is not None and grp_raw is not None and grp_raw != "":
            name_for_id = f"{base_mk} ({grp_raw})"
        else:
            name_for_id = base_mk if base_mk is not None else cn
        disp_season = c.get("temporada_display") or c.get("competicion_temporada")
        c["competicion_id"] = generar_id_seguro(f"{name_for_id} {disp_season}", mapa_lat)
        c[".display_season"] = disp_season

        # MK full name & vid
        grp_mk = _traducir_etiqueta_grupo(grp_raw, "mk")
        if cn == _REPREZ:
            full_mk = _REPREZ
        else:
            b_mk = base_mk if base_mk is not None else cn
            suffix = f" ({grp_mk})" if grp_mk else ""
            full_mk = f"{b_mk}{suffix} {disp_season}"
        c["nombre_completo_mk"] = _fix_shouting_mk(full_mk)
        c["vid_natprevaruvanje_mk"] = (
            (c.get("vid_name_mk") if c.get("vid_name_mk") is not None else vid_raw)
            if vid_raw is not None
            else None
        )

        # Other languages
        for lg in other_langs:
            b_lg = c.get(f"base_name_{lg}")
            if b_lg is not None:
                grp_lg = _traducir_etiqueta_grupo(grp_raw, lg)
                suffix = f" ({grp_lg})" if grp_lg else ""
                full_lg = f"{b_lg}{suffix} {disp_season}"
            else:
                full_lg = cyr_to_lat_diacritics(c["nombre_completo_mk"])
            c[f"nombre_completo_{lg}"] = full_lg
            v_lg = c.get(f"vid_name_{lg}")
            c[f"vid_natprevaruvanje_{lg}"] = (
                (v_lg if v_lg is not None else vid_raw) if vid_raw is not None else None
            )

    # 6. Sort: arrange(orden_primario, final_score, desc(competicion_temporada), nombre_completo_mk)
    # Use a descending string key for competicion_temporada (C-locale descending, None last)
    def _desc_str(s: str | None) -> tuple[int, list[int]]:
        if s is None:
            return (1, [])
        return (0, [-ord(ch) for ch in s] + [1])

    comps.sort(
        key=lambda c: (
            c["orden_primario"],
            c["final_score"],
            _desc_str(c.get("competicion_temporada")),
            c.get("nombre_completo_mk") or "",
        )
    )

    # 7. Nesting counts (`n_in_group`, `es_anidada`)
    vid_counts: Counter[tuple[str | None, str]] = Counter()
    for c in comps:
        v = c.get("vid_natprevaruvanje")
        if v is not None:
            vid_counts[(c.get("competicion_temporada"), v)] += 1

    for c in comps:
        v = c.get("vid_natprevaruvanje")
        if v is not None:
            n_g = vid_counts[(c.get("competicion_temporada"), v)]
            c["n_in_group"] = n_g
            c["es_anidada"] = n_g > 1
        else:
            c["n_in_group"] = None
            c["es_anidada"] = False

    # 8. Append synthetic National Team (`reprezentacija`) competition if any NT match is present
    if any(p.get("es_partido_seleccion") is True for p in partidos_df):
        textos = dicts.textos
        nt_entry: dict[str, Any] = {
            "competicion_nombre": _REPREZ,
            "competicion_temporada": "",
            "temporada_display": "",
            "categoria": None,
            "division": None,
            "vid_natprevaruvanje": None,
            "min_age": None,
            "max_age": None,
            "nombre_lower": _REPREZ.lower(),
            "start_year": None,
            "sort_year": None,
            "importancia_score": 0.0,
            "baraz_modifier": 0.0,
            "final_score": 0.0,
            "orden_primario": 0,
            "competicion_nombre_clean": _REPREZ.lower(),
            "vid_clean": None,
            "competicion_id": "reprezentacija",
            ".display_season": "",
            "n_in_group": None,
            "es_anidada": False,
        }
        for lg in langs:
            lbl = textos.get(lg, {}).get("competition_reprezentacija") or _REPREZ
            nt_entry[f"base_name_{lg}"] = lbl
            nt_entry[f"vid_name_{lg}"] = None
            nt_entry[f"nombre_completo_{lg}"] = lbl
            nt_entry[f"vid_natprevaruvanje_{lg}"] = None
        comps.append(nt_entry)

    return comps


def _fmt_r_scalar(val: Any, default: str = "") -> str:
    if val is None:
        return default
    if isinstance(val, bool):
        return "TRUE" if val else "FALSE"
    if isinstance(val, float) and val.is_integer():
        return str(int(val))
    return str(val)


def compute_partidos_firmas(
    partidos_df: list[dict[str, Any]],
    estadios_df: list[dict[str, Any]],
    apariciones_df: list[dict[str, Any]],
    goles_df: list[dict[str, Any]],
    tarjetas_df: list[dict[str, Any]],
    arbitros_df: list[dict[str, Any]],
) -> dict[str, str]:
    """Compute per-match content signatures (`partidos_firmas_actuales`)."""
    n_ap = Counter(r["id_partido"] for r in apariciones_df if r.get("id_partido") is not None)
    n_gol = Counter(r["id_partido"] for r in goles_df if r.get("id_partido") is not None)
    n_tar = Counter(r["id_partido"] for r in tarjetas_df if r.get("id_partido") is not None)
    n_arb = Counter(r["id_partido"] for r in arbitros_df if r.get("id_partido") is not None)

    est_by_id: dict[str, str | None] = {}
    for e in estadios_df:
        mid = e.get("id_partido")
        if mid is not None and mid not in est_by_id:
            est_by_id[mid] = e.get("estadio")

    firmas: dict[str, str] = {}
    for p in partidos_df:
        mid = p.get("id_partido")
        if mid is None or mid in firmas:
            continue
        est_eff = p.get("estadio") if p.get("estadio") is not None else est_by_id.get(mid)
        parts = [
            _fmt_r_scalar(p.get("es_programado"), "FALSE"),
            _fmt_r_scalar(p.get("es_cancelado"), "FALSE"),
            _fmt_r_scalar(p.get("es_resultado_oficial"), "FALSE"),
            _fmt_r_scalar(p.get("competicion_nombre"), ""),
            _fmt_r_scalar(p.get("competicion_temporada"), ""),
            _fmt_r_scalar(p.get("jornada"), ""),
            _fmt_r_scalar(p.get("fecha"), ""),
            _fmt_r_scalar(p.get("hora"), ""),
            _fmt_r_scalar(p.get("local"), ""),
            _fmt_r_scalar(p.get("visitante"), ""),
            _fmt_r_scalar(p.get("goles_local"), ""),
            _fmt_r_scalar(p.get("goles_visitante"), ""),
            _fmt_r_scalar(p.get("penales_local"), ""),
            _fmt_r_scalar(p.get("penales_visitante"), ""),
            _fmt_r_scalar(est_eff, ""),
            str(n_ap.get(mid, 0)),
            str(n_gol.get(mid, 0)),
            str(n_tar.get(mid, 0)),
            str(n_arb.get(mid, 0)),
        ]
        firmas[mid] = "|".join(parts)
    return firmas


def resolve_sanciones_clubes(
    competiciones_unicas_df: list[dict[str, Any]],
    dicts: Dictionaries,
) -> list[dict[str, Any]]:
    """Resolve club point deductions against active competitions."""
    if not dicts.sanciones_clubes:
        return []

    variant_to_canon: dict[str, list[str]] = defaultdict(list)
    for col in ("base_name_mk", "base_name_sq", "base_name_es", "base_name_en"):
        for c in competiciones_unicas_df:
            v = c.get(col)
            cn = c.get("competicion_nombre")
            if v is not None and cn is not None and cn not in variant_to_canon[v]:
                variant_to_canon[v].append(cn)

    out: list[dict[str, Any]] = []
    for s in dicts.sanciones_clubes:
        canons = variant_to_canon.get(s.competicion_nombre) or [s.competicion_nombre]
        for cn in canons:
            eq = aplicar_club_continuity_valor(
                s.equipo, s.competicion_temporada, dicts.club_continuity
            )
            out.append(
                {
                    "competicion_nombre": cn,
                    "competicion_temporada": s.competicion_temporada,
                    "equipo": eq,
                    "puntos_deducidos": s.puntos_deducidos,
                    "motivo": s.motivo,
                }
            )
    return out
