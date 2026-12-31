"""Dictionary and configuration file loaders for zfudbalmk."""
from __future__ import annotations

import csv
import re
import warnings
from datetime import date, datetime
from pathlib import Path
from typing import Any

import openpyxl

from ..text.names import normalize_for_join, str_squish
from .models import (
    CancelledMatchRule,
    ClassificationLegendEntry,
    ClassificationStyle,
    ClassificationStyleRule,
    ClubContinuityRule,
    CompCategoryEntry,
    CompetitionDisambRule,
    CountryCodeEntry,
    Dictionaries,
    OfficialResultEntry,
    PenaltyResultEntry,
    SanctionEntry,
)

_RE_COMP_HEADER = re.compile(r"^\[COMPETICION:\s*(.*?)\]$")
_RE_SEASON_LONG4 = re.compile(r"^\d{4}/\d{4}$")
_RE_SEASON_SHORT2 = re.compile(r"^\d{2}/\d{2}$")
_RE_STRIP_SEASON_1 = re.compile(r"\s+\d{4}-\d{4}\s*$")
_RE_STRIP_SEASON_2 = re.compile(r"\s+\d{4}/\d{4}\s*$")
_RE_STRIP_SEASON_3 = re.compile(r"\s+\d{4}/\d{2}\s*$")
_RE_STRIP_SEASON_4 = re.compile(r"\s+\d{2}/\d{2}\s*$")
_RE_EXTRACT_SHORT_SEASON = re.compile(r"(?<=\s)\d{2}/\d{2}\s*$")
_RE_COMP_LOOKUP_SEASON = re.compile(r"\s*(?:\d{4}/\d{4}|\d{2}/\d{2}|\d{4}/\d{2})\s*$")
_RE_TRAILING_PARENS = re.compile(r"\s*\([^)]*\)\s*$")
_RE_DISAMB_SEASON = re.compile(r"\s*(?:\d{4}-\d{4}|\d{2}/\d{2})\s*$")
_RE_ID_RANGE = re.compile(r"^(\d+)\s*[-,]\s*(\d+)$")


def _resolve_file(root: Path, filename: str) -> Path | None:
    p1 = root / filename
    if p1.exists():
        return p1
    p2 = root / "dictionaries" / filename
    if p2.exists():
        return p2
    return None


def _r_cell_na(val: str, *, blank_is_na: bool = False) -> str | None:
    if val == "NA":
        return None
    if blank_is_na and val == "":
        return None
    return val


def _read_r_csv(
    path: Path,
    *,
    header: bool = True,
    col_names: list[str] | None = None,
    blank_is_na: bool = False,
) -> tuple[list[str], list[dict[str, str | None]]]:
    """Read CSV matching R's read.csv(..., stringsAsFactors=FALSE, encoding='UTF-8', comment.char='')."""
    with path.open("r", encoding="utf-8", newline="") as fh:
        reader = csv.reader(fh)
        raw_rows = [r for r in reader if any(cell != "" for cell in r)]
    if not raw_rows:
        return (col_names or [], [])
    if header:
        cols = [c.strip("\ufeff") for c in raw_rows[0]]
        data_rows = raw_rows[1:]
    else:
        cols = col_names if col_names is not None else [f"V{i + 1}" for i in range(len(raw_rows[0]))]
        data_rows = raw_rows
    records: list[dict[str, str | None]] = []
    for row in data_rows:
        rec: dict[str, str | None] = {}
        for i, col in enumerate(cols):
            val = row[i] if i < len(row) else ""
            rec[col] = _r_cell_na(val, blank_is_na=blank_is_na)
        records.append(rec)
    return cols, records


def _parse_float(val: Any) -> float | None:
    if val is None or val == "" or val == "NA":
        return None
    try:
        return float(str(val).strip())
    except ValueError:
        return None


def _parse_int(val: Any) -> int | None:
    if val is None or val == "" or val == "NA":
        return None
    try:
        return int(str(val).strip())
    except ValueError:
        return None


def _parse_excel_date(val: Any) -> date | None:
    if val is None or val == "":
        return None
    if isinstance(val, datetime):
        return val.date()
    if isinstance(val, date):
        return val
    s = str(val).strip()
    if not s:
        return None
    try:
        return datetime.strptime(s[:10], "%Y-%m-%d").date()
    except ValueError:
        return None


def _season_to_start_year_comps(val: str | None) -> int | None:
    if val is None:
        return None
    s = val.strip()
    if _RE_SEASON_LONG4.match(s):
        return int(s[:4])
    if _RE_SEASON_SHORT2.match(s):
        return 2000 + int(s[:2])
    return None


def _strip_season_suffix_comps(name: str) -> str:
    s = _RE_STRIP_SEASON_1.sub("", name)
    s = _RE_STRIP_SEASON_2.sub("", s)
    s = _RE_STRIP_SEASON_3.sub("", s)
    s = _RE_STRIP_SEASON_4.sub("", s)
    return " ".join(s.split())


def load_translations(root: Path) -> tuple[list[str], dict[str, dict[str, str]]]:
    p = root / "translations.txt"
    if not p.exists():
        return ["mk"], {}
    cols, rows = _read_r_csv(p, header=True)
    if len(cols) < 2:
        return ["mk"], {}
    langs = cols[1:]
    textos: dict[str, dict[str, str]] = {lang: {} for lang in langs}
    for row in rows:
        k = row.get(cols[0])
        if k is None:
            continue
        for lang in langs:
            v = row.get(lang)
            textos[lang][k] = "" if v is None else v
    return langs, textos


def load_classification_styles(root: Path) -> dict[str, ClassificationStyle]:
    p = _resolve_file(root, "classification_styles.txt")
    if p is None:
        return {}
    result: dict[str, ClassificationStyle] = {}
    current: str | None = None
    for raw_line in p.read_text(encoding="utf-8").splitlines():
        line = raw_line.strip()
        if not line or line.startswith("#"):
            continue
        if line.startswith("[COMPETICION:"):
            m = _RE_COMP_HEADER.match(line)
            if m:
                current = m.group(1)
                result[current] = ClassificationStyle(reglas=[], leyenda=[])
        elif current is not None:
            parts = line.split(",", 2)
            if len(parts) == 3:
                puesto = _parse_int(parts[0])
                color = parts[1].strip()
                texto_key = parts[2].strip()
                if puesto is not None and len(color) > 1 and len(texto_key) > 0:
                    style = result[current]
                    style.reglas.append(ClassificationStyleRule(puesto=puesto, color=color, texto_key=texto_key))
                    if not any(leg.color == color and leg.texto_key == texto_key for leg in style.leyenda):
                        style.leyenda.append(ClassificationLegendEntry(color=color, texto_key=texto_key))
    return result


def load_comps_ffm(root: Path) -> list[CompCategoryEntry]:
    p = _resolve_file(root, "comps_ffm.xlsx")
    if p is None:
        return []
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        wb = openpyxl.load_workbook(p, read_only=True, data_only=True)
        ws = wb.active
        all_rows = list(ws.iter_rows(values_only=True))
        wb.close()
    if not all_rows:
        return []
    headers = [str(h) if h is not None else "" for h in all_rows[0]]
    n_cols = len(headers)
    if n_cols < 16:
        return []
    season_idx = headers.index("\u0421\u0435\u0437\u043e\u043d\u0430") if "\u0421\u0435\u0437\u043e\u043d\u0430" in headers else None

    raw_map: list[dict[str, Any]] = []
    for row in all_rows[1:]:
        kratko_val = row[2] if len(row) > 2 else None
        cat_val = row[15] if len(row) > 15 else None
        kratko = " ".join(str(kratko_val).split()) if kratko_val is not None else ""
        cat = " ".join(str(cat_val).split()) if cat_val is not None else ""
        if not kratko or not cat or cat == "NA":
            continue
        vid_val = row[9] if len(row) > 9 else None
        vid = (" ".join(str(vid_val).split()) or None) if vid_val is not None else None
        min_age = _parse_float(row[21]) if len(row) > 21 else None
        max_age = _parse_float(row[22]) if len(row) > 22 else None
        dob_from = _parse_excel_date(row[24]) if len(row) > 24 else None
        dob_to = _parse_excel_date(row[25]) if len(row) > 25 else None
        season_raw = str(row[season_idx]).strip() if (season_idx is not None and len(row) > season_idx and row[season_idx] is not None) else None
        season_start = _season_to_start_year_comps(season_raw)
        if dob_to is not None and season_start is not None and dob_to.year >= season_start:
            dob_to = None
        raw_map.append(
            {
                "kratko_ime": kratko,
                "categoria": cat,
                "vid": vid,
                "min_age": min_age,
                "max_age": max_age,
                "dob_from": dob_from,
                "dob_to": dob_to,
                "season_start": season_start,
            }
        )

    primary: list[CompCategoryEntry] = []
    long_year: list[CompCategoryEntry] = []
    secondary_pre: list[tuple[int, int, CompCategoryEntry]] = []

    for idx, r in enumerate(raw_map):
        entry = CompCategoryEntry(
            competicion_nombre=r["kratko_ime"],
            categoria=r["categoria"],
            vid_natprevaruvanje=r["vid"],
            min_age=r["min_age"],
            max_age=r["max_age"],
            dob_from=r["dob_from"],
            dob_to=r["dob_to"],
            season_start=r["season_start"],
        )
        primary.append(entry)

        m_short = _RE_EXTRACT_SHORT_SEASON.search(r["kratko_ime"])
        if m_short:
            ss = m_short.group(0).strip()
            ls = f"20{ss[:2]}/{ss[3:5]}"
            long_name = re.sub(re.escape(ss) + r"\s*$", ls, r["kratko_ime"])
            long_year.append(
                CompCategoryEntry(
                    competicion_nombre=long_name,
                    categoria=r["categoria"],
                    vid_natprevaruvanje=r["vid"],
                    min_age=r["min_age"],
                    max_age=r["max_age"],
                    dob_from=r["dob_from"],
                    dob_to=r["dob_to"],
                    season_start=r["season_start"],
                )
            )

        base_name = _strip_season_suffix_comps(r["kratko_ime"])
        if base_name != r["kratko_ime"]:
            ss_sort = -(r["season_start"] if r["season_start"] is not None else -10**9)
            secondary_pre.append(
                (
                    ss_sort,
                    idx,
                    CompCategoryEntry(
                        competicion_nombre=base_name,
                        categoria=r["categoria"],
                        vid_natprevaruvanje=r["vid"],
                        min_age=r["min_age"],
                        max_age=r["max_age"],
                        dob_from=r["dob_from"],
                        dob_to=r["dob_to"],
                        season_start=r["season_start"],
                    ),
                )
            )

    secondary_pre.sort(key=lambda t: (t[0], t[1]))
    secondary = [t[2] for t in secondary_pre]

    seen: set[str] = set()
    out: list[CompCategoryEntry] = []
    for item in (*primary, *long_year, *secondary):
        if item.competicion_nombre and item.competicion_nombre not in seen:
            seen.add(item.competicion_nombre)
            out.append(item)
    return out


def _load_translation_long(
    path: Path | None,
) -> tuple[list[dict[str, str | None]], list[dict[str, str | None]]]:
    if path is None:
        return [], []
    cols, rows = _read_r_csv(path, header=True)
    if not cols:
        return [], []
    key_col = cols[0]
    long_rows: list[dict[str, str | None]] = []
    for row in rows:
        orig = row.get(key_col)
        for col in cols[1:]:
            lang = re.sub(r"^(?:latin_|translation_)", "", col)
            long_rows.append(
                {
                    "original_mk": orig,
                    "lang": lang,
                    "translated_name": row.get(col),
                }
            )
    return long_rows, rows


def _comp_lookup_clean_key(name: str) -> str:
    s = _RE_COMP_LOOKUP_SEASON.sub("", name)
    s = _RE_TRAILING_PARENS.sub("", s)
    return s.strip().lower()


def mapear_nombre_competicion_original(
    name: str | None,
    lookup: dict[str, str],
) -> str | None:
    """Map a competition display name back to its canonical FFM competition name."""
    if name is None or not lookup:
        return name
    key = _comp_lookup_clean_key(str(name))
    mapped = lookup.get(key)
    return name if mapped is None else mapped


def load_rangos_ids(root: Path) -> list[tuple[int, int]]:
    p = root / "rangos_ids.txt"
    if not p.exists():
        return []
    ranges: list[tuple[int, int]] = []
    for raw_line in p.read_text(encoding="utf-8").splitlines():
        line = raw_line.strip()
        if not line or line.startswith("#"):
            continue
        parts = [x.strip() for x in line.split(",")]
        if len(parts) >= 2:
            a, b = _parse_int(parts[0]), _parse_int(parts[1])
            if a is not None and b is not None:
                ranges.append((a, b))
    return ranges


def load_dictionaries(root: Path) -> Dictionaries:
    """Load all dictionary and configuration files from the repository root."""
    idiomas_soportados, textos = load_translations(root)
    estilos_clasificacion = load_classification_styles(root)
    mapa_categorias_competiciones = load_comps_ffm(root)

    # 9.2 country_codes.txt
    mapeo_completo: list[CountryCodeEntry] = []
    p_nat = _resolve_file(root, "country_codes.txt")
    if p_nat is not None:
        _, rows = _read_r_csv(p_nat, header=True)
        for r in rows:
            en = (r.get("nombre_ingles") or "").strip()
            iso = (r.get("codigo_iso") or "").strip().lower()
            mapeo_completo.append(
                CountryCodeEntry(
                    nombre_ingles=en,
                    codigo_iso=iso,
                    nombre_macedonio=None,
                    clave_lower=en.lower(),
                )
            )

    # 9.3 conversions.txt
    mapa_conversiones: dict[str, str] = {}
    p_conv = _resolve_file(root, "conversions.txt")
    if p_conv is not None:
        _, rows = _read_r_csv(p_conv, header=True)
        for r in rows:
            orig = r.get("original")
            corr = r.get("corregido")
            key = normalize_for_join(orig) if orig is not None else None
            if key is not None and key not in mapa_conversiones and corr is not None:
                mapa_conversiones[key] = corr.strip()

    # 9.3.1 club_continuity.txt
    club_continuity: list[ClubContinuityRule] = []
    p_cc = _resolve_file(root, "club_continuity.txt")
    if p_cc is not None:
        cols, rows = _read_r_csv(p_cc, header=True)
        norm_cols = {c: c.strip().lower() for c in cols}
        if {"old_name", "new_name", "season_from"}.issubset(set(norm_cols.values())):
            for r in rows:
                nr = {norm_cols[k]: v for k, v in r.items()}
                old_n = (nr.get("old_name") or "").strip()
                new_n = (nr.get("new_name") or "").strip()
                sf = (nr.get("season_from") or "").strip()
                if old_n and new_n:
                    club_continuity.append(ClubContinuityRule(old_name=old_n, new_name=new_n, season_from=sf))

    # 9.3.bis person_links_exclude.txt
    person_links_exclude: list[tuple[str, str]] = []
    p_ple = _resolve_file(root, "person_links_exclude.txt")
    if p_ple is not None:
        seen_ple: set[tuple[str, str]] = set()
        for raw_line in p_ple.read_text(encoding="utf-8").splitlines():
            ln = raw_line.strip()
            if not ln or ln.startswith("#"):
                continue
            parts = [x.strip() for x in ln.split(",")]
            nm = re.sub(r'^"|"$', "", parts[0])
            pt = re.sub(r'^"|"$', "", parts[1]).lower() if len(parts) >= 2 and parts[1] else "all"
            if nm and nm.lower() not in ("nombre", "name", "nombre_mk"):
                pair = (nm, pt)
                if pair not in seen_ple:
                    seen_ple.add(pair)
                    person_links_exclude.append(pair)

    # 9.4 name_corrections.txt, entity_corrections.txt, competitions.txt
    mapa_nombres_jugadoras_long, name_corrections_wide = _load_translation_long(
        _resolve_file(root, "name_corrections.txt")
    )
    mapa_nombres_entidades_long, entity_corrections_wide = _load_translation_long(
        _resolve_file(root, "entity_corrections.txt")
    )
    mapa_nombres_competiciones_long, _ = _load_translation_long(
        _resolve_file(root, "competitions.txt")
    )

    # 9.5 mapa_correcciones_entidades (original_mk -> latin_sq)
    mapa_correcciones_entidades: dict[str, str] = {}
    for r in entity_corrections_wide:
        k = r.get("original_mk")
        v = r.get("latin_sq")
        if k is not None and v is not None:
            mapa_correcciones_entidades[k] = v

    # 9.6.2 competitions.txt -> mapa_competiciones_nombres + lookup
    # competitions.txt is the sole authoritative source for competition display names.
    mapa_competiciones_nombres: list[tuple[str, str]] = []
    mapa_competiciones_nombres_lookup: dict[str, str] = {}
    p_comp = root / "competitions.txt"
    if p_comp.exists():
        cols, rows = _read_r_csv(p_comp, header=True)
        if len(cols) >= 2:
            c0, c1 = cols[0], cols[1]
            seen_orig: set[str] = set()
            for r in rows:
                o = re.sub(r'^"|"$', "", (r.get(c0) or "")).strip()
                n = re.sub(r'^"|"$', "", (r.get(c1) or "")).strip()
                if o and o not in seen_orig:
                    seen_orig.add(o)
                    mapa_competiciones_nombres.append((o, n))
            for o, n in mapa_competiciones_nombres:
                ck = _comp_lookup_clean_key(o)
                if ck not in mapa_competiciones_nombres_lookup:
                    mapa_competiciones_nombres_lookup[ck] = n

    # competitions_disambiguation.txt (TSV with # comments)
    desambiguacion_competiciones: list[CompetitionDisambRule] = []
    p_disamb = root / "competitions_disambiguation.txt"
    if p_disamb.exists():
        raw_lines = [
            ln
            for ln in p_disamb.read_text(encoding="utf-8").splitlines()
            if ln.strip() and not ln.lstrip().startswith("#")
        ]
        if raw_lines:
            reader = csv.reader(raw_lines, delimiter="\t")
            tsv_rows = list(reader)
            hdr = [h.strip().lower() for h in tsv_rows[0]]
            hdr = [
                "original" if h == "original_name"
                else "group" if h == "grupo"
                else "teams" if h == "equipos"
                else h
                for h in hdr
            ]
            for row in tsv_rows[1:]:
                rec = {hdr[i]: (row[i].strip() if i < len(row) else "") for i in range(len(hdr))}
                orig = rec.get("original", "")
                if not orig or orig == "NA":
                    continue
                season = rec.get("season") or None
                if season == "NA":
                    season = None
                group = rec.get("group") or None
                if group == "NA":
                    group = None
                teams = rec.get("teams") or None
                if teams == "NA":
                    teams = None
                id_range = rec.get("id_range") or None
                if id_range == "NA":
                    id_range = None
                orig_clean = _RE_DISAMB_SEASON.sub("", orig).strip().lower()
                teams_list = [t.strip() for t in teams.split("|")] if teams else []
                id_min: float | None = None
                id_max: float | None = None
                if id_range:
                    mr = _RE_ID_RANGE.match(id_range)
                    if mr:
                        id_min = float(mr.group(1))
                        id_max = float(mr.group(2))
                desambiguacion_competiciones.append(
                    CompetitionDisambRule(
                        original=orig,
                        original_clean=orig_clean,
                        season=season,
                        group=group,
                        teams=teams,
                        teams_list=teams_list,
                        id_range=id_range,
                        id_min=id_min,
                        id_max=id_max,
                    )
                )

    # 9.6 competition_translations.txt (optional)
    mapa_traducciones_comp: dict[str, str] = {}
    p_tc = _resolve_file(root, "competition_translations.txt")
    if p_tc is not None:
        _, rows = _read_r_csv(p_tc, header=True)
        for r in rows:
            k = r.get("original_mk")
            v = r.get("translation_sq")
            if k is not None and v is not None:
                mapa_traducciones_comp[k] = v

    # 9.8 id_unification.txt (optional)
    p_iu = _resolve_file(root, "id_unification.txt")
    mapa_unificacion_id = _read_r_csv(p_iu, header=True)[1] if p_iu is not None else []

    # 9.9 country_translations.txt
    p_ct = _resolve_file(root, "country_translations.txt")
    mapa_traducciones_paises = _read_r_csv(p_ct, header=True)[1] if p_ct is not None else []

    # 9.10 abbreviations.txt
    p_abbr = _resolve_file(root, "abbreviations.txt")
    mapa_abreviaturas: list[dict[str, str | None]] = []
    mapa_abreviaturas_long: list[dict[str, str | None]] = []
    if p_abbr is not None:
        cols, mapa_abreviaturas = _read_r_csv(p_abbr, header=True)
        for r in mapa_abreviaturas:
            orig = r.get("original_mk")
            for c in cols:
                if c == "original_mk":
                    continue
                lang = c.removeprefix("abbr_")
                mapa_abreviaturas_long.append(
                    {"original_mk": orig, "lang": lang, "abbreviation": r.get(c)}
                )

    # 9.10.1 clubs_latin.txt
    mapa_clubs_latin: list[tuple[str, str]] = []
    p_cl = _resolve_file(root, "clubs_latin.txt")
    if p_cl is not None:
        _, rows = _read_r_csv(p_cl, header=False, col_names=["original", "normalized"])
        seen_cl: set[tuple[str, str]] = set()
        for r in rows:
            o = (r.get("original") or "").strip()
            n = (r.get("normalized") or "").strip()
            if o and (o, n) not in seen_cl:
                seen_cl.add((o, n))
                mapa_clubs_latin.append((o, n))

    # 9.11 player_role_overrides.txt (optional)
    p_pro = _resolve_file(root, "player_role_overrides.txt")
    mapa_roles_forzados = _read_r_csv(p_pro, header=True)[1] if p_pro is not None else []

    # 9.12 desambiguacion.txt (optional)
    p_dh = _resolve_file(root, "desambiguacion.txt")
    desambiguacion_homonimos = _read_r_csv(p_dh, header=True)[1] if p_dh is not None else []

    # 9.13 gradovi.txt
    mapa_ciudades_long: list[dict[str, str | None]] = []
    p_gr = _resolve_file(root, "gradovi.txt")
    if p_gr is not None:
        cols, rows = _read_r_csv(p_gr, header=True)
        for r in rows:
            mk = r.get("mk")
            for c in cols:
                if c == "mk":
                    continue
                mapa_ciudades_long.append({"mk": mk, "lang": c, "translated_city": r.get(c)})

    # 9.14 mapa_nombres_latinos (clubs_latin overridden by name_corrections en/sq)
    mapa_nombres_latinos: dict[str, str] = {}
    for orig, norm in mapa_clubs_latin:
        k = (str_squish(orig) or "").lower()
        if k and norm:
            mapa_nombres_latinos[k] = norm
    if name_corrections_wide:
        sample_keys = list(name_corrections_wide[0].keys())
        key_col = "mk" if "mk" in sample_keys else sample_keys[0]
        en_col = "en" if "en" in sample_keys else ("latin_en" if "latin_en" in sample_keys else None)
        sq_col = "sq" if "sq" in sample_keys else ("latin_sq" if "latin_sq" in sample_keys else None)
        for r in name_corrections_wide:
            kv = r.get(key_col)
            if kv is None or kv.strip() == "":
                continue
            lat_val: str | None = None
            if en_col is not None:
                ev = r.get(en_col)
                if ev is not None and ev.strip() != "":
                    lat_val = ev
            if lat_val is None and sq_col is not None:
                sv = r.get(sq_col)
                if sv is not None and sv.strip() != "":
                    lat_val = sv
            if lat_val is not None:
                k = (str_squish(kv) or "").lower()
                mapa_nombres_latinos[k] = lat_val

    # 9.15 igracki.xlsx
    jugadoras_bio_raw: list[dict[str, Any]] = []
    p_igr = root / "igracki.xlsx"
    if p_igr.exists():
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            wb = openpyxl.load_workbook(p_igr, read_only=True, data_only=True)
            ws = wb.active
            all_rows = list(ws.iter_rows(values_only=True))
            wb.close()
        if all_rows:
            hdr = [str(h) if h is not None else "" for h in all_rows[0]]
            for row in all_rows[1:]:
                jugadoras_bio_raw.append({hdr[i]: (row[i] if i < len(row) else None) for i in range(len(hdr))})

    # 9.16 referee_notes.txt (2-col legacy `id,"mk"` or 5-col `id,"mk","sq","es","en"`)
    referee_notes: dict[str, str] = {}
    referee_notes_i18n: dict[str, dict[str, str]] = {}
    p_rn = _resolve_file(root, "referee_notes.txt")
    if p_rn is not None:
        with p_rn.open("r", encoding="utf-8", newline="") as fh:
            for row in csv.reader(fh):
                if not row or not any(c.strip() for c in row):
                    continue
                mid = row[0].strip()
                mk = (row[1] if len(row) > 1 else "").strip()
                sq = (row[2] if len(row) > 2 else "").strip()
                es = (row[3] if len(row) > 3 else "").strip()
                en = (row[4] if len(row) > 4 else "").strip()
                if mid:
                    referee_notes[mid] = mk
                    referee_notes_i18n[mid] = {"mk": mk, "sq": sq, "es": es, "en": en}

    # 9.17 cancelled_competitions.txt
    cancelled_competition_ids: list[str] = []
    p_cc_ids = _resolve_file(root, "cancelled_competitions.txt")
    if p_cc_ids is not None:
        seen_cc: set[str] = set()
        for raw_line in p_cc_ids.read_text(encoding="utf-8").splitlines():
            ln = raw_line.strip()
            if ln and not ln.startswith("#") and ln not in seen_cc:
                seen_cc.add(ln)
                cancelled_competition_ids.append(ln)

    # 10.1 official_results.txt
    official_results: list[OfficialResultEntry] = []
    p_off = _resolve_file(root, "official_results.txt")
    if p_off is not None:
        _, rows = _read_r_csv(p_off, header=True)
        seen_off: set[str] = set()
        for r in rows:
            mid = (r.get("id_partido") or "").strip()
            gl = _parse_float(r.get("goles_local"))
            gv = _parse_float(r.get("goles_visitante"))
            if mid and gl is not None and gv is not None and mid not in seen_off:
                seen_off.add(mid)
                official_results.append(OfficialResultEntry(id_partido=mid, goles_local=gl, goles_visitante=gv))

    # 10.1 penalty_results.txt
    penalty_results: list[PenaltyResultEntry] = []
    p_pen = _resolve_file(root, "penalty_results.txt")
    if p_pen is not None:
        _, rows = _read_r_csv(p_pen, header=True)
        seen_pen: set[str] = set()
        for r in rows:
            mid = (r.get("id_partido") or "").strip()
            pl = _parse_int(r.get("penales_local"))
            pv = _parse_int(r.get("penales_visitante"))
            if mid and pl is not None and pv is not None and mid not in seen_pen:
                seen_pen.add(mid)
                penalty_results.append(
                    PenaltyResultEntry(
                        id_partido=mid,
                        goles_local=_parse_float(r.get("goles_local")),
                        goles_visitante=_parse_float(r.get("goles_visitante")),
                        penales_local=pl,
                        penales_visitante=pv,
                    )
                )

    # 10.1 cancelled_matches.txt (plain IDs + club,comp,round rules; conversions applied to rules)
    cancelled_matches_ids: list[str] = []
    cancelled_matches_rules: list[CancelledMatchRule] = []
    p_cm = _resolve_file(root, "cancelled_matches.txt")
    if p_cm is not None:
        for raw_line in p_cm.read_text(encoding="utf-8").splitlines():
            ln = raw_line.strip()
            if not ln or ln.startswith("#"):
                continue
            if "," in ln:
                parts = [x.strip() for x in ln.split(",")]
                if len(parts) >= 3:
                    club_raw = parts[0]
                    comp_raw = parts[1]
                    j_ini = _parse_int(parts[2])
                    if j_ini is not None:
                        club_conv = mapa_conversiones.get(normalize_for_join(club_raw) or "", club_raw)
                        comp_conv = mapa_conversiones.get(normalize_for_join(comp_raw) or "", comp_raw)
                        cancelled_matches_rules.append(
                            CancelledMatchRule(club=club_conv, competicion=comp_conv, jornada_inicio=j_ini)
                        )
            else:
                cancelled_matches_ids.append(ln)

    # 10.X sanctions.txt
    sanciones_clubes: list[SanctionEntry] = []
    p_sanc = root / "sanctions.txt"
    if p_sanc.exists():
        _, rows = _read_r_csv(p_sanc, header=True)
        for r in rows:
            pts = _parse_float(r.get("puntos_deducidos"))
            if pts is None:
                continue
            sanciones_clubes.append(
                SanctionEntry(
                    competicion_nombre=r.get("competicion_nombre") or "",
                    competicion_temporada=r.get("competicion_temporada") or "",
                    equipo=r.get("equipo") or "",
                    puntos_deducidos=pts,
                    motivo=r.get("motivo") or "",
                )
            )

    rangos_ids = load_rangos_ids(root)

    # 10.Y stadium_coords.txt
    stadium_coords: dict[str, tuple[float, float]] = {}
    p_sc = _resolve_file(root, "stadium_coords.txt")
    if p_sc is not None:
        _, rows = _read_r_csv(p_sc, header=True)
        for r in rows:
            est = (r.get("estadio_mk") or "").strip()
            lat = _parse_float(r.get("lat"))
            lng = _parse_float(r.get("lng"))
            if est and lat is not None and lng is not None and -90.0 <= lat <= 90.0 and -180.0 <= lng <= 180.0:
                stadium_coords[est] = (lat, lng)

    return Dictionaries(
        idiomas_soportados=idiomas_soportados,
        textos=textos,
        estilos_clasificacion=estilos_clasificacion,
        mapa_categorias_competiciones=mapa_categorias_competiciones,
        mapeo_completo=mapeo_completo,
        mapa_conversiones=mapa_conversiones,
        club_continuity=club_continuity,
        person_links_exclude=person_links_exclude,
        mapa_nombres_jugadoras_long=mapa_nombres_jugadoras_long,
        name_corrections_wide=name_corrections_wide,
        mapa_nombres_entidades_long=mapa_nombres_entidades_long,
        mapa_correcciones_entidades=mapa_correcciones_entidades,
        mapa_nombres_competiciones_long=mapa_nombres_competiciones_long,
        mapa_competiciones_nombres=mapa_competiciones_nombres,
        mapa_competiciones_nombres_lookup=mapa_competiciones_nombres_lookup,
        desambiguacion_competiciones=desambiguacion_competiciones,
        mapa_traducciones_comp=mapa_traducciones_comp,
        mapa_unificacion_id=mapa_unificacion_id,
        desambiguacion_homonimos=desambiguacion_homonimos,
        mapa_traducciones_paises=mapa_traducciones_paises,
        mapa_abreviaturas=mapa_abreviaturas,
        mapa_abreviaturas_long=mapa_abreviaturas_long,
        mapa_clubs_latin=mapa_clubs_latin,
        mapa_nombres_latinos=mapa_nombres_latinos,
        mapa_roles_forzados=mapa_roles_forzados,
        mapa_ciudades_long=mapa_ciudades_long,
        jugadoras_bio_raw=jugadoras_bio_raw,
        referee_notes=referee_notes,
        cancelled_competition_ids=cancelled_competition_ids,
        official_results=official_results,
        penalty_results=penalty_results,
        cancelled_matches_ids=cancelled_matches_ids,
        cancelled_matches_rules=cancelled_matches_rules,
        sanciones_clubes=sanciones_clubes,
        rangos_ids=rangos_ids,
        stadium_coords=stadium_coords,
        referee_notes_i18n=referee_notes_i18n,
    )
