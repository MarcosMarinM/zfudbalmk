"""Build events, referees, stadiums, staff, minutes played, and master entity tables."""
from __future__ import annotations

import re
from collections import defaultdict
from typing import Any

from ..dictionaries import (
    MAKEDONIJA_MK,
    Dictionaries,
    aplicar_club_continuity_valor,
    is_foreign_country_tagged,
    strip_country_code_paren,
)
from ..text.collation import uca_root_sort_key
from ..text.minutes import minuto_jugado_descanso
from ..text.names import normalize_for_join, reordenar_nombre_idempotente, str_squish
from ..text.slug import generar_id_seguro
from ..text.translit import cyr_to_lat_diacritics, is_latin, latin_to_cyrillic_pipeline

_RE_TRAILING_PAREN = re.compile(r"\s*\(.*\)$")
_RE_TRAILING_MKD_TAG = re.compile(r"\s+(?:mkd|mk)\s*$", re.IGNORECASE)
_RE_SUB_ENTRA = re.compile(r"Entra .*?\((\d+)\)")
_RE_SUB_SALE = re.compile(r"por .*?\((\d+)\)")

_RE_REF_MAIN = re.compile(r"\u0433\u043b\u0430\u0432\u0435\u043d\s+\u0441\u0443\u0434\u0438\u0458\u0430|main\s+referee|referee\s+main")
_RE_REF_A1 = re.compile(r"(?:^|\b)1\.?\s*\u043f\u043e\u043c\u043e\u0448\u0435\u043d|assistant\s*1|1st\s*assistant|first\s*assistant")
_RE_REF_A2 = re.compile(r"(?:^|\b)2\.?\s*\u043f\u043e\u043c\u043e\u0448\u0435\u043d|assistant\s*2|2nd\s*assistant|second\s*assistant")
_RE_REF_A4 = re.compile(r"\u0447\u0435\u0442\u0432\u0440\u0442|4\.?\s*\u0441\u0443\u0434\u0438\u0458\u0430|assistant\s*4|fourth\s*official")
_RE_REF_AVAR = re.compile(r"\u0430\u0432\u0430\u0440|avar|var\s*assistant|\u0432\u0430\u0440\s*2|var\s*2")
_RE_REF_VOP = re.compile(r"\u0432\u0430\u0440\s*\u043e\u043f\u0435\u0440\u0430\u0442\u043e\u0440|var\s*operator|\u0432\u0430\u0440\s*3|var\s*3|\u0432\u0430\u0440\s*4|var\s*4")
_RE_REF_VAR = re.compile(r"(?:^|\b)\u0432\u0430\u0440\s*\u0441\u0443\u0434\u0438\u0458\u0430|var\s*referee|\u0432\u0430\u0440\s*1|var\s*1")
_RE_REF_DEL = re.compile(r"\u0434\u0435\u043b\u0435\u0433\u0430\u0442|delegate")
_RE_REF_KONT = re.compile(r"\u043a\u043e\u043d\u0442\u0440\u043e\u043b\u043e\u0440|controller")
_RE_REF_SEC = re.compile(r"\u043a\u043e\u043c\u0435\u0441\u0430\u0440\s*\u0437\u0430\s*\u0431\u0435\u0437\u0431\u0435\u0434\u043d\u043e\u0441\u0442|security\s*commissioner")

_STAFF_ROLE_FIX: dict[str, str] = {
    "\u043a\u043e\u043d\u0434\u0438\u0446\u0438\u0441\u043a\u0438_\u0442\u0440\u0435\u043d\u0435\u0440": "fitness_coach",
    "\u0431\u0435\u0437\u0431\u0435\u0434\u043d\u043e\u0441\u043d\u043e_\u043b\u0438\u0446\u0435": "security_commissioner",
    "\u0442\u0440\u0435\u043d\u0435\u0440_\u043d\u0430_\u0433\u043e\u043b\u043c\u0430\u043d\u0438": "goalkeeping_coach",
}

_RE_MK_SURNAME = re.compile(
    r"(\u0441\u043a\u0438|\u0441\u043a\u0430|\u043e\u0441\u043a\u0438|\u043e\u0441\u043a\u0430"
    r"|\u0435\u0441\u043a\u0438|\u0435\u0441\u043a\u0430|\u0435\u0432\u0441\u043a\u0438|\u0435\u0432\u0441\u043a\u0430"
    r"|\u043e\u0432\u0441\u043a\u0438|\u043e\u0432\u0441\u043a\u0430|\u0438\u045c|\u0435\u0432\u0438\u045c|\u043e\u0432\u0438\u045c"
    r"|\u043e\u0432|\u043e\u0432\u0430|\u0435\u0432|\u0435\u0432\u0430)$",
    re.IGNORECASE,
)
_MK_SURNAME_EXCEPTIONS = frozenset({"\u0409\u0443\u0431\u043e\u0432", "\u0408\u0430\u043a\u043e\u0432"})
_RELIABLE_STAFF_ROLES = frozenset(
    {"head_coach", "assistant_coach", "goalkeeping_coach", "fitness_coach", "doctor", "physiotherapist"}
)
_ADMIN_STAFF_ROLES = frozenset({"administrator", "club_representative", "security_commissioner"})

_RE_STAFF_DR_GLUED = re.compile(
    r"(?<![А-Яа-яЃЅЈЉЊЌЏѓѕјљњќџ])(?:д-р\.?|др[.,])\s*",
    re.IGNORECASE,
)
_RE_STAFF_DR_WORD = re.compile(
    r"(?:^|\s)(?:д-р\.?|др\.?|д\s+р)(?=\s|$)",
    re.IGNORECASE,
)
_RE_STAFF_STRAY_Q = re.compile(r"^\?+|\s+\?")
_NON_PERSON_STAFF_KEYS = frozenset({"свр битола", "битола свр"})


def _clean_staff_raw_name(name: str) -> str:
    """Strip stray question marks and doctor prefixes/suffixes (Д-р / Др.) from raw staff names."""
    s = _RE_STAFF_STRAY_Q.sub(" ", name)
    s = _RE_STAFF_DR_GLUED.sub(" ", s)
    s = _RE_STAFF_DR_WORD.sub(" ", s)
    words = [
        w[0].upper() + w[1:] if (w and w[0].islower() and any(ch.isalpha() for ch in w)) else w
        for w in s.split()
    ]
    return " ".join(words)


def _mapear_clave_uloga(rol_raw: str | None) -> str | None:
    if rol_raw is None or str(rol_raw).strip() == "":
        return None
    rol_norm = " ".join(str(rol_raw).lower().split())
    if _RE_REF_MAIN.search(rol_norm):
        return "referee_main"
    if _RE_REF_A1.search(rol_norm):
        return "referee_asst1"
    if _RE_REF_A2.search(rol_norm):
        return "referee_asst2"
    if _RE_REF_A4.search(rol_norm):
        return "referee_asst4"
    if _RE_REF_AVAR.search(rol_norm):
        return "var_assistant"
    if _RE_REF_VOP.search(rol_norm):
        return "var_operator"
    if _RE_REF_VAR.search(rol_norm):
        return "var_referee"
    if _RE_REF_DEL.search(rol_norm):
        return "match_delegate"
    if _RE_REF_KONT.search(rol_norm):
        return "match_kontrolor"
    if _RE_REF_SEC.search(rol_norm):
        return "security_commissioner"
    return None


def build_raw_events(
    matches: list[dict[str, Any]],
    partidos_by_id: dict[str, dict[str, Any]],
    ids_excluidos_stats: set[str],
    dicts: Dictionaries,
) -> tuple[list[dict[str, Any]], list[dict[str, Any]], list[dict[str, Any]]]:
    """Build goles, tarjetas, penales tables (pre-ID resolution), applying exclusions, es_cancelado, and continuity."""
    continuity = dicts.club_continuity
    goles: list[dict[str, Any]] = []
    tarjetas: list[dict[str, Any]] = []
    penales: list[dict[str, Any]] = []

    for res in matches:
        pi = res.get("partido_info")
        if pi is None:
            continue
        mid = str(pi.get("id_partido"))
        if mid in ids_excluidos_stats:
            continue
        p_row = partidos_by_id.get(mid)
        es_canc = bool(p_row.get("es_cancelado")) if p_row is not None else False
        temp = p_row.get("competicion_temporada") if p_row is not None else None

        for g in res.get("goles") or ():
            ej = g.get("equipo_jugadora")
            ea = g.get("equipo_acreditado")
            if continuity:
                ej = aplicar_club_continuity_valor(ej, temp, continuity)
                ea = aplicar_club_continuity_valor(ea, temp, continuity)
            goles.append(
                {
                    "id_partido": mid,
                    "jugadora": g.get("jugadora"),
                    "equipo_jugadora": ej,
                    "equipo_acreditado": ea,
                    "minuto": g.get("minuto"),
                    "dorsal": g.get("dorsal"),
                    "tipo": g.get("tipo"),
                    "es_cancelado": es_canc,
                }
            )

        for t in res.get("tarjetas") or ():
            eq = t.get("equipo")
            if continuity:
                eq = aplicar_club_continuity_valor(eq, temp, continuity)
            tarjetas.append(
                {
                    "id_partido": mid,
                    "jugadora": t.get("jugadora"),
                    "equipo": eq,
                    "dorsal": t.get("dorsal"),
                    "minuto": t.get("minuto"),
                    "tipo": t.get("tipo"),
                    "motivo": t.get("motivo"),
                    "es_cancelado": es_canc,
                }
            )

        for p_ev in res.get("penales") or ():
            eq = p_ev.get("equipo")
            if continuity:
                eq = aplicar_club_continuity_valor(eq, temp, continuity)
            penales.append(
                {
                    "id_partido": mid,
                    "jugadora": p_ev.get("jugadora"),
                    "equipo": eq,
                    "dorsal": p_ev.get("dorsal"),
                    "minuto": p_ev.get("minuto"),
                    "tipo": p_ev.get("tipo"),
                    "es_cancelado": es_canc,
                }
            )

    return goles, tarjetas, penales


def build_arbitros_df(
    matches: list[dict[str, Any]],
    dicts: Dictionaries,
    partidos_by_id: dict[str, dict[str, Any]] | None = None,
) -> list[dict[str, Any]]:
    """Build referee delegation table from `oficiales_delegacion`."""
    mapa_lat = dicts.mapa_nombres_latinos
    conv = dicts.mapa_conversiones
    out: list[dict[str, Any]] = []

    # Pre-collect known domestic referee names so NT matches resolve both
    # "Firstname Surname Mkd" and "Surname Firstname" onto exact domestic profiles.
    dom_ref_names: set[str] = set()
    if partidos_by_id is not None:
        for res in matches:
            pi = res.get("partido_info")
            if pi is None or pi.get("es_programado") is True:
                continue
            mid = str(pi.get("id_partido"))
            p_row = partidos_by_id.get(mid)
            if p_row is not None and bool(p_row.get("es_partido_seleccion")):
                continue
            for row in res.get("oficiales_delegacion") or ():
                nm_raw = row.get("nombre")
                if nm_raw is None:
                    continue
                t = str(nm_raw)
                if is_latin(t):
                    t = latin_to_cyrillic_pipeline(t) or ""
                t = _RE_TRAILING_PAREN.sub("", t).strip()
                if not t:
                    continue
                c = t if row.get("_override_no_reorder") else (reordenar_nombre_idempotente(t) or "")
                if c.strip():
                    dom_ref_names.add(c.strip())

    for res in matches:
        pi = res.get("partido_info")
        if pi is None or pi.get("es_programado") is True:
            continue
        deleg = res.get("oficiales_delegacion")
        if not deleg:
            continue
        mid = str(pi.get("id_partido"))
        p_row = partidos_by_id.get(mid) if partidos_by_id is not None else None
        is_nt = bool(p_row.get("es_partido_seleccion")) if p_row is not None else False
        match_rows: list[dict[str, Any]] = []
        for row in deleg:
            rol_raw = row.get("rol")
            nm_raw = row.get("nombre")
            if nm_raw is None:
                continue
            nm_txt = str(nm_raw)
            if is_nt and is_foreign_country_tagged(nm_txt):
                # Foreign UEFA/FIFA match official: preserve clean Latin name without reversing
                nm_clean = str_squish(strip_country_code_paren(nm_txt)) or ""
            elif is_nt:
                nm_stripped = str_squish(_RE_TRAILING_MKD_TAG.sub("", strip_country_code_paren(nm_txt) or "")) or ""
                nm_stripped = _RE_TRAILING_PAREN.sub("", nm_stripped).strip()
                if not nm_stripped:
                    continue
                was_latin = is_latin(nm_stripped)
                nm_cyr = (latin_to_cyrillic_pipeline(nm_stripped) or "") if was_latin else nm_stripped
                if conv:
                    k_n = normalize_for_join(nm_cyr)
                    if k_n and k_n in conv:
                        nm_cyr = conv[k_n]
                nm_reord = reordenar_nombre_idempotente(nm_cyr) or nm_cyr
                if nm_cyr in dom_ref_names:
                    nm_clean = nm_cyr
                elif nm_reord in dom_ref_names:
                    nm_clean = nm_reord
                elif was_latin and not _RE_TRAILING_MKD_TAG.search(nm_txt) and "(macedonia)" not in nm_txt.lower() and "(mkd)" not in nm_txt.lower():
                    # Unmatched Latin referee in NT match -> preserve clean Latin foreign name
                    nm_clean = nm_stripped
                else:
                    # Check MK surname heuristic so "Firstname Surname" isn't reversed backwards
                    parts_c = nm_cyr.split()
                    if len(parts_c) == 2 and bool(_RE_MK_SURNAME.search(parts_c[1])) and not bool(_RE_MK_SURNAME.search(parts_c[0])):
                        nm_clean = nm_cyr
                    else:
                        nm_clean = nm_reord
            else:
                if is_latin(nm_txt):
                    nm_txt = latin_to_cyrillic_pipeline(nm_txt) or ""
                nm_txt = _RE_TRAILING_PAREN.sub("", nm_txt).strip()
                if not nm_txt:
                    continue
                if row.get("_override_no_reorder"):
                    nm_clean = nm_txt
                else:
                    nm_clean = reordenar_nombre_idempotente(nm_txt) or ""
            if not nm_clean.strip():
                continue

            rol_key = _mapear_clave_uloga(rol_raw)
            if not rol_key or not rol_key.strip():
                rol_key = f"referee_role_{generar_id_seguro(rol_raw or 'unknown', mapa_lat)}"

            match_rows.append(
                {
                    "id_partido": mid,
                    "ime": nm_clean,
                    "ciudad": None,
                    "uloga": rol_key,
                    "uloga_raw": rol_raw,
                }
            )

        # arrange(desc(!is.na(uloga_raw) & trimws(uloga_raw) != "")) %>% distinct(id_partido, ime, uloga)
        match_rows.sort(
            key=lambda r: 0 if (r["uloga_raw"] is not None and str(r["uloga_raw"]).strip() != "") else 1
        )
        seen: set[tuple[str, str, str]] = set()
        for r in match_rows:
            k = (r["id_partido"], r["ime"], r["uloga"])
            if k not in seen:
                seen.add(k)
                if r["ime"] != "Desconocido":
                    out.append(r)

    return out


def build_estadios_df(
    matches: list[dict[str, Any]],
    partidos_by_id: dict[str, dict[str, Any]],
    dicts: Dictionaries,
) -> list[dict[str, Any]]:
    """Build stadium appearances table from `partidos_df`."""
    continuity = dicts.club_continuity
    out: list[dict[str, Any]] = []
    for res in matches:
        pi = res.get("partido_info")
        if pi is None:
            continue
        mid = str(pi.get("id_partido"))
        est = res.get("estadio") if res.get("estadio") is not None else pi.get("estadio")
        if isinstance(est, str) and not any(ch.isalnum() for ch in est):
            est = None
        p = partidos_by_id.get(mid)
        loc = p.get("local") if p is not None else None
        vis = p.get("visitante") if p is not None else None
        temp = p.get("competicion_temporada") if p is not None else None
        if continuity:
            loc = aplicar_club_continuity_valor(loc, temp, continuity)
            vis = aplicar_club_continuity_valor(vis, temp, continuity)
        out.append(
            {
                "id_partido": mid,
                "estadio": est,
                "local": loc,
                "visitante": vis,
                "fecha": p.get("fecha") if p is not None else None,
                "categoria": p.get("categoria") if p is not None else None,
                "es_programado": p.get("es_programado") if p is not None else None,
                "competicion_nombre": p.get("competicion_nombre") if p is not None else None,
                "competicion_temporada": temp,
            }
        )
    return out


def build_staff_df(
    matches: list[dict[str, Any]],
    partidos_by_id: dict[str, dict[str, Any]],
    dicts: Dictionaries,
) -> list[dict[str, Any]]:
    """Build coaching/staff table with name desinversion and club continuity."""
    conv = dicts.mapa_conversiones
    continuity = dicts.club_continuity
    rows: list[dict[str, Any]] = []

    for res in matches:
        pi = res.get("partido_info")
        if pi is None or pi.get("es_programado") is True:
            continue
        mid = str(pi.get("id_partido"))
        loc = pi.get("local")
        vis = pi.get("visitante")

        sl = res.get("staff_local") or []
        sv = res.get("staff_visitante") or []

        if sl:
            for item in sl:
                rows.append(
                    {
                        "id_partido": mid,
                        "nombre": item.get("nombre"),
                        "rol": item.get("rol"),
                        "equipo": loc,
                        "_override_no_reorder": bool(item.get("_override_no_reorder")),
                    }
                )
        else:
            el = res.get("entrenador_local")
            if el is not None and el != "Desconocido":
                rows.append({"id_partido": mid, "nombre": el, "rol": "head_coach", "equipo": loc, "_override_no_reorder": False})

        if sv:
            for item in sv:
                rows.append(
                    {
                        "id_partido": mid,
                        "nombre": item.get("nombre"),
                        "rol": item.get("rol"),
                        "equipo": vis,
                        "_override_no_reorder": bool(item.get("_override_no_reorder")),
                    }
                )
        else:
            ev = res.get("entrenador_visitante")
            if ev is not None and ev != "Desconocido":
                rows.append({"id_partido": mid, "nombre": ev, "rol": "head_coach", "equipo": vis, "_override_no_reorder": False})

    out: list[dict[str, Any]] = []
    for r in rows:
        nm = r.get("nombre")
        if nm is None or not str(nm).strip():
            continue
        p = partidos_by_id.get(r["id_partido"])
        is_nt = bool(p.get("es_partido_seleccion")) if p is not None else False
        eq = r.get("equipo")
        is_foreign_nt_staff = is_nt and eq != MAKEDONIJA_MK

        nm_s = str(nm)
        if is_foreign_nt_staff:
            nm_s = str_squish(strip_country_code_paren(nm_s)) or ""
            if not nm_s:
                continue
        elif not r["_override_no_reorder"]:
            if is_nt:
                nm_s = strip_country_code_paren(nm_s)
            if is_latin(nm_s):
                nm_s = latin_to_cyrillic_pipeline(nm_s) or nm_s
            nm_s = _clean_staff_raw_name(nm_s)
            if not nm_s:
                continue
            k = normalize_for_join(nm_s)
            if k in _NON_PERSON_STAFF_KEYS:
                continue
            if conv and k is not None:
                if k in conv:
                    nm_s = conv[k]
                else:
                    k_parts = k.split()
                    if len(k_parts) == 2:
                        k_rev = f"{k_parts[1]} {k_parts[0]}"
                        if k_rev in conv:
                            nm_s = conv[k_rev]
            nm_s = reordenar_nombre_idempotente(nm_s) or nm_s
        rol = _STAFF_ROLE_FIX.get(r.get("rol") or "", r.get("rol"))

        es_canc = bool(p.get("es_cancelado")) if p is not None else False
        temp = p.get("competicion_temporada") if p is not None else None
        if continuity and not is_nt:
            eq = aplicar_club_continuity_valor(eq, temp, continuity)

        out.append(
            {
                "id_partido": r["id_partido"],
                "nombre": nm_s,
                "rol": rol,
                "equipo": eq,
                "es_cancelado": es_canc,
            }
        )
    return out


def compute_minutes_and_attach(
    matches: list[dict[str, Any]],
    apariciones_df_raw: list[dict[str, Any]],
    partidos_by_id: dict[str, dict[str, Any]],
    tarjetas_df: list[dict[str, Any]],
    dicts: Dictionaries,
) -> list[dict[str, Any]]:
    """Compute per-appearance minutes played, substitutions, and role overrides."""
    # Build minutos_df_raw indexed by (id_partido, raw_nombre, dorsal, tipo) -> list of minute dicts
    # Preserving many-to-many join semantics and non-squished raw `nombre`!
    min_index: dict[tuple[str, str | None, Any, str], list[dict[str, Any]]] = defaultdict(list)

    for res in matches:
        pi = res.get("partido_info")
        if pi is None:
            continue
        mid = str(pi.get("id_partido"))
        p_row = partidos_by_id.get(mid)
        dur = float(p_row["duracion_partido"]) if (p_row is not None and p_row.get("duracion_partido") is not None) else 90.0

        for lkey, ckey in (("alineacion_local", "cambios_local"), ("alineacion_visitante", "cambios_visitante")):
            alineacion = res.get(lkey) or []
            if not alineacion:
                continue
            cambios_raw = res.get(ckey) or []
            cambios_parsed: list[tuple[float, float, float]] = []
            for c in cambios_raw:
                min_c = c.get("minuto")
                txt_c = c.get("texto") or ""
                if min_c is None:
                    continue
                m_en = _RE_SUB_ENTRA.search(txt_c)
                m_sa = _RE_SUB_SALE.search(txt_c)
                if m_en and m_sa:
                    cambios_parsed.append((float(min_c), float(m_en.group(1)), float(m_sa.group(1))))

            for pl in alineacion:
                tipo = pl.get("tipo") if pl.get("tipo") is not None else "Desconocido"
                dorsal = pl.get("dorsal")
                dorsal_num = float(dorsal) if dorsal is not None else None
                min_entra: float | None = 0.0 if tipo == "Titular" else None
                min_sale: float = dur if tipo == "Titular" else 0.0
                fue_sust = False

                if dorsal_num is not None:
                    for min_c, d_en, d_sa in cambios_parsed:
                        if dorsal_num == d_sa:
                            min_sale = min_c
                            fue_sust = True
                        if dorsal_num == d_en:
                            min_entra = min_c

                if min_entra is not None and tipo == "Suplente" and min_sale == 0.0:
                    min_sale = dur

                if min_entra is None:
                    mins_played = 0.0
                else:
                    ms_adj = minuto_jugado_descanso(min_sale, dur)
                    me_adj = minuto_jugado_descanso(min_entra, dur)
                    assert ms_adj is not None and me_adj is not None
                    mins_played = max(0.0, min(dur, float(ms_adj) - float(me_adj)))

                min_index[(mid, pl.get("nombre"), dorsal, tipo)].append(
                    {
                        "min_entra": min_entra,
                        "min_sale": min_sale,
                        "minutos_jugados": mins_played,
                        "fue_sustituido": fue_sust,
                    }
                )

    # Left-join apariciones_df_raw (which has squished `nombre`) against minutos_df_raw (un-squished `nombre`)
    apariciones: list[dict[str, Any]] = []
    for ap in apariciones_df_raw:
        mid = ap["id_partido"]
        p_row = partidos_by_id.get(mid)
        comp_n = p_row.get("competicion_nombre") if p_row is not None else None
        comp_t = p_row.get("competicion_temporada") if p_row is not None else None
        es_canc = p_row.get("es_cancelado") if p_row is not None else None

        tipo_ap = ap.get("tipo") if ap.get("tipo") is not None else "Desconocido"
        key = (mid, ap.get("nombre"), ap.get("dorsal"), tipo_ap)
        min_matches = min_index.get(key)
        if not min_matches:
            min_matches = [{"min_entra": None, "min_sale": None, "minutos_jugados": None, "fue_sustituido": None}]

        for mm in min_matches:
            apariciones.append(
                {
                    "id": ap["id"],
                    "id_partido": mid,
                    "nombre": ap["nombre"],
                    "dorsal": ap.get("dorsal"),
                    "tipo": ap.get("tipo"),
                    "equipo": ap.get("equipo"),
                    "es_portera": bool(ap.get("es_portera")),
                    "es_capitana": bool(ap.get("es_capitana")),
                    "es_cancelado": es_canc,
                    "is_foreign_opponent": bool(ap.get("is_foreign_opponent")),
                    "nombre_latin": ap.get("nombre_latin"),
                    "intra_cluster": ap.get("intra_cluster"),
                    "min_entra": mm["min_entra"],
                    "min_sale": mm["min_sale"],
                    "minutos_jugados": mm["minutos_jugados"],
                    "fue_sustituido": mm["fue_sustituido"],
                    "competicion_nombre": comp_n,
                    "competicion_temporada": comp_t,
                }
            )

    # Optional player_role_overrides.txt
    if dicts.mapa_roles_forzados:
        forced_gk_ids = {
            r["id"]
            for r in dicts.mapa_roles_forzados
            if r.get("id") and r.get("force_role") == "goalkeeper"
        }
        if forced_gk_ids:
            for ap in apariciones:
                if ap["id"] in forced_gk_ids:
                    ap["es_portera"] = True

            # Max 1 starting GK per (id_partido, equipo)
            gk_count: dict[tuple[str, str | None], int] = defaultdict(int)
            gk_sale_map: dict[tuple[str, str | None], tuple[str, float | None]] = {}
            for ap in apariciones:
                if ap["tipo"] == "Titular" and ap["es_portera"]:
                    k = (ap["id_partido"], ap["equipo"])
                    gk_count[k] += 1
                    if gk_count[k] > 1:
                        ap["es_portera"] = False
                    else:
                        gk_sale_map[k] = (ap["id"], ap["min_sale"])

            red_min_by_match_player: dict[tuple[str, str], float] = {}
            for t in tarjetas_df:
                if t.get("tipo") == "Roja" and t.get("id") and t.get("minuto") is not None:
                    red_min_by_match_player[(t["id_partido"], str(t["id"]))] = float(t["minuto"])

            for ap in apariciones:
                if ap["tipo"] == "Suplente" and ap["es_portera"] and ap["id"] in forced_gk_ids:
                    k = (ap["id_partido"], ap["equipo"])
                    gk_info = gk_sale_map.get(k)
                    if gk_info is None:
                        continue
                    gk_id, gk_sale = gk_info
                    if gk_sale is None:
                        continue
                    me = ap["min_entra"]
                    reemplaza = me is not None and me == gk_sale
                    min_roja = red_min_by_match_player.get((ap["id_partido"], gk_id))
                    entra_roja = me is not None and min_roja is not None and min_roja <= me <= min_roja + 10.0
                    if not reemplaza and not entra_roja:
                        ap["es_portera"] = False

    return apariciones


def normalize_reversed_staff_names(
    staff_df: list[dict[str, Any]],
    apariciones_df: list[dict[str, Any]],
    arbitros_df: list[dict[str, Any]],
    dicts: Dictionaries,
    partidos_by_id: dict[str, dict[str, Any]] | None = None,
) -> tuple[list[dict[str, Any]], list[str]]:
    """Normalize reversed staff names (domestic & Macedonia NT only; never foreign NT staff)."""
    if not staff_df:
        return staff_df, []

    mapa_lat = dicts.mapa_nombres_latinos

    def _is_foreign_nt_row(r: dict[str, Any]) -> bool:
        if partidos_by_id is not None:
            p = partidos_by_id.get(str(r.get("id_partido") or ""))
            if p is not None and bool(p.get("es_partido_seleccion")) and r.get("equipo") != MAKEDONIJA_MK:
                return True
        return is_latin(str(r.get("nombre") or ""))

    def rev_two(s: str) -> str:
        p = s.strip().split()
        return f"{p[1]} {p[0]}" if len(p) == 2 else s

    def is_mk_surname(w: str) -> bool:
        return bool(_RE_MK_SURNAME.search(w)) and w not in _MK_SURNAME_EXCEPTIONS

    ref_fl_names: set[str] = set()
    for r in apariciones_df:
        if r.get("is_foreign_opponent"):
            continue
        nm = r.get("nombre")
        if nm and nm.strip():
            ref_fl_names.add(nm)
    for r in arbitros_df:
        nm = r.get("ime")
        if nm and nm.strip() and not is_latin(nm):
            ref_fl_names.add(nm)
    for r in dicts.mapa_nombres_jugadoras_long:
        nm = r.get("original_mk")
        if nm and nm.strip():
            ref_fl_names.add(nm)

    known_first: set[str] = set()
    known_last: set[str] = set()
    for nm in ref_fl_names:
        parts = nm.strip().split()
        if len(parts) == 2:
            known_first.add(parts[0])
            known_last.add(parts[1])

    counts: dict[str, list[int]] = {}
    for r in staff_df:
        if _is_foreign_nt_row(r):
            continue
        nm = r["nombre"]
        c = counts.get(nm)
        if c is None:
            c = [0, 0, 0]
            counts[nm] = c
        c[0] += 1
        rol = r.get("rol")
        if rol in _RELIABLE_STAFF_ROLES:
            c[1] += 1
        if rol in _ADMIN_STAFF_ROLES:
            c[2] += 1

    s_all_names = set(counts.keys())
    s_2w_names = [nm for nm in counts if len(nm.strip().split()) == 2]
    s_pair_set = {nm for nm in s_2w_names if rev_two(nm) in s_all_names and rev_two(nm) != nm}

    for nm, (_, n_rel, n_adm) in counts.items():
        if nm not in s_pair_set and n_rel >= 3 and n_adm == 0:
            parts = nm.strip().split()
            if len(parts) == 2:
                known_first.add(parts[0])
                known_last.add(parts[1])

    def score_fl(nm: str) -> int:
        p = nm.strip().split()
        if len(p) != 2:
            return 0
        w1, w2 = p[0], p[1]
        sc = 0
        if nm in ref_fl_names:
            sc += 100
        if is_mk_surname(w2):
            sc += 10
        if is_mk_surname(w1):
            sc -= 10
        if w1 in known_first:
            sc += 4
        if w2 in known_last:
            sc += 4
        if w1 in known_last and w1 not in known_first:
            sc -= 3
        if w2 in known_first and w2 not in known_last:
            sc -= 3
        return sc

    rename_map: dict[str, str] = {}

    # 1. Reversed pairs inside staff_df (base R `sort()` and `a < b` use ICU root collation)
    for a in sorted(s_pair_set, key=uca_root_sort_key):
        b = rev_two(a)
        if not (uca_root_sort_key(a) < uca_root_sort_key(b)):
            continue
        sc_a = score_fl(a)
        sc_b = score_fl(b)
        tot_a, rel_a, _ = counts[a]
        tot_b, rel_b, _ = counts[b]
        if sc_a > sc_b:
            chosen, dropped = a, b
        elif sc_b > sc_a:
            chosen, dropped = b, a
        elif rel_a > rel_b:
            chosen, dropped = a, b
        elif rel_b > rel_a:
            chosen, dropped = b, a
        elif tot_a >= tot_b:
            chosen, dropped = a, b
        else:
            chosen, dropped = b, a
        if dropped not in rename_map:
            rename_map[dropped] = chosen

    # 2 & 3. Singletons (iterated in C-locale order matching dplyr group_by(nombre) summarise)
    s_single_names = [nm for nm in sorted(counts.keys()) if len(nm.strip().split()) == 2 and nm not in s_pair_set]
    rem_singles: list[str] = []
    for nm in s_single_names:
        rev = rev_two(nm)
        if nm not in ref_fl_names and rev in ref_fl_names:
            if nm not in rename_map:
                rename_map[nm] = rev
        else:
            rem_singles.append(nm)

    for nm in rem_singles:
        w1, w2 = nm.strip().split()
        if is_mk_surname(w1) and not is_mk_surname(w2) and nm not in rename_map:
            rename_map[nm] = rev_two(nm)

    if not rename_map:
        return staff_df, []

    chosen_slugs = {generar_id_seguro(v, mapa_lat) for v in rename_map.values()}
    stale_slugs: list[str] = []
    seen_stale: set[str] = set()
    for k in rename_map:
        sl = generar_id_seguro(k, mapa_lat)
        if sl and sl not in chosen_slugs and sl not in seen_stale:
            seen_stale.add(sl)
            stale_slugs.append(sl)

    out: list[dict[str, Any]] = []
    seen_rows: set[tuple[str, str, str | None, str | None]] = set()
    for r in staff_df:
        nr = dict(r)
        nm = nr["nombre"]
        if nm in rename_map:
            nr["nombre"] = rename_map[nm]
        k = (nr["id_partido"], nr["nombre"], nr.get("rol"), nr.get("equipo"))
        if k not in seen_rows:
            seen_rows.add(k)
            out.append(nr)

    return out, stale_slugs


def build_entidades_maestro_df(
    partidos_df: list[dict[str, Any]],
    arbitros_df: list[dict[str, Any]],
    estadios_df: list[dict[str, Any]],
    staff_df: list[dict[str, Any]],
    dicts: Dictionaries,
) -> list[dict[str, Any]]:
    """Build multilingual master entity lookup table for clubs, referees, stadiums, and staff."""
    names_ordered: list[str] = []
    seen: set[str] = set()

    def _add(val: str | None) -> None:
        if val is not None and val not in seen:
            seen.add(val)
            names_ordered.append(val)

    # Order: local, visitante, continuity old/new, arbitros, estadios (non-NA), staff
    for p in partidos_df:
        _add(p.get("local"))
    for p in partidos_df:
        _add(p.get("visitante"))
    for rule in dicts.club_continuity:
        _add(rule.old_name)
    for rule in dicts.club_continuity:
        _add(rule.new_name)
    for a in arbitros_df:
        _add(a.get("ime"))
    for e in estadios_df:
        if e.get("estadio") is not None:
            _add(e.get("estadio"))
    for s in staff_df:
        _add(s.get("nombre"))

    # Translations map from entity_corrections + name_corrections + country_translations (first occurrence wins)
    trans_by_mk: dict[str, dict[str, str | None]] = defaultdict(dict)
    for entry in (*dicts.mapa_nombres_entidades_long, *dicts.mapa_nombres_jugadoras_long):
        mk = entry.get("original_mk")
        lang = entry.get("lang")
        val = entry.get("translated_name")
        if mk is not None and lang is not None and lang not in trans_by_mk[mk]:
            trans_by_mk[mk][lang] = val
    for c_entry in dicts.mapa_traducciones_paises:
        mk = c_entry.get("mk")
        if not mk:
            continue
        for lang in ("sq", "es", "en"):
            val = c_entry.get(lang)
            if val and lang not in trans_by_mk[mk]:
                trans_by_mk[mk][lang] = val

    # clubs_latin.txt fuzzy lookup (note: R left_join on clubs_latin; first occurrence if unique)
    clubs_latin_map: dict[str, str] = {}
    for orig, norm in dicts.mapa_clubs_latin:
        k = (str_squish(orig) or "").lower()
        if k and k not in clubs_latin_map:
            clubs_latin_map[k] = norm

    other_langs = [lg for lg in dicts.idiomas_soportados if lg != "mk"]
    out: list[dict[str, Any]] = []
    for orig in names_ordered:
        tmap = trans_by_mk.get(orig, {})
        fallback_lat = cyr_to_lat_diacritics(orig)
        row: dict[str, Any] = {"original_name": orig}
        for lg in other_langs:
            v = tmap.get(lg)
            row[f"translated_name_{lg}"] = v if v is not None else fallback_lat
        row["translated_name_mk"] = orig

        ck = (str_squish(orig) or "").lower()
        cl_norm = clubs_latin_map.get(ck)
        if cl_norm is not None:
            for lg in ("en", "sq", "es"):
                if f"translated_name_{lg}" in row:
                    row[f"translated_name_{lg}"] = cl_norm
        out.append(row)

    return out
