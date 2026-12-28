"""Club continuity resolution and historical name mapping matching R/08_functions.R."""
from __future__ import annotations

import re
from collections.abc import Sequence
from functools import lru_cache

from ..text.slug import generar_id_seguro
from .models import ClubContinuityRule

_RE_YEAR4 = re.compile(r"^(\d{4})[/-]")
_RE_YEAR2 = re.compile(r"^(\d{2})[/-]")


@lru_cache(maxsize=256)
def season_to_numeric_year(season: str | None) -> int | None:
    """Parse season start year numerically ('19/20' -> 2019, '2019/2020' -> 2019)."""
    if season is None:
        return None
    s = str(season).strip()
    m4 = _RE_YEAR4.match(s)
    if m4:
        return int(m4.group(1))
    m2 = _RE_YEAR2.match(s)
    if m2:
        return 2000 + int(m2.group(1))
    return None


def resolver_club_canonico(
    nombre: str | None,
    continuity: Sequence[ClubContinuityRule],
) -> str | None:
    """Resolve historical club name to its canonical (current) Macedonian identity."""
    if nombre is None:
        return None
    res = str(nombre)
    if not continuity:
        return res
    cmap = _canonical_map_cached(tuple(continuity))
    return cmap.get(res, res)


def obtener_aliases_club(
    canon_name_mk: str | None,
    continuity: Sequence[ClubContinuityRule],
) -> list[str]:
    """Return canonical name plus all historical aliases (matching R order)."""
    canon = resolver_club_canonico(canon_name_mk, continuity)
    if canon is None or canon.strip() == "":
        return []
    if not continuity:
        return [canon]
    aliases: list[str] = [canon]
    seen: set[str] = {canon}
    while True:
        prev_len = len(aliases)
        for rule in continuity:
            if rule.new_name in seen and rule.old_name and rule.old_name not in seen:
                aliases.append(rule.old_name)
                seen.add(rule.old_name)
        if len(aliases) == prev_len:
            break
    return aliases


def obtener_historial_nombres_club(
    canon_name_mk: str | None,
    continuity: Sequence[ClubContinuityRule],
) -> list[dict[str, str | None]]:
    """Return historical rename metadata ordered newest-first."""
    canon = resolver_club_canonico(canon_name_mk, continuity)
    if canon is None or canon.strip() == "" or not continuity:
        return []
    aliases = set(obtener_aliases_club(canon, continuity))
    candidates: list[tuple[int, int, dict[str, str | None]]] = []
    for idx, rule in enumerate(continuity):
        if rule.new_name in aliases and rule.old_name != canon:
            y = season_to_numeric_year(rule.season_from)
            until = f"{(y - 1) % 100:02d}/{y % 100:02d}" if y is not None else None
            candidates.append(
                (
                    -(y if y is not None else -10**9),
                    idx,
                    {
                        "old_name": rule.old_name,
                        "season_from": rule.season_from,
                        "until_season": until,
                    },
                )
            )
    candidates.sort(key=lambda t: (t[0], t[1]))
    seen_old: set[str] = set()
    result: list[dict[str, str | None]] = []
    for _, _, row in candidates:
        old = row["old_name"]
        assert old is not None
        if old not in seen_old:
            seen_old.add(old)
            result.append(row)
    return result


def generar_slug_club(
    nombre_equipo_mk: str | None,
    continuity: Sequence[ClubContinuityRule],
    mapa_nombres_latinos: dict[str, str] | None = None,
) -> str | None:
    """Generate canonical URL slug for a club (resolving historical aliases first)."""
    canon = resolver_club_canonico(nombre_equipo_mk, continuity)
    return generar_id_seguro(canon, mapa_nombres_latinos)


@lru_cache(maxsize=16)
def _ordered_rules_cached(
    continuity: tuple[ClubContinuityRule, ...],
) -> tuple[tuple[ClubContinuityRule, int | None], ...]:
    indexed = [(r, season_to_numeric_year(r.season_from), idx) for idx, r in enumerate(continuity)]
    indexed.sort(key=lambda t: (-(t[1] if t[1] is not None else -10**9), t[2]))
    return tuple((r, y) for r, y, _ in indexed)


@lru_cache(maxsize=16)
def _canonical_map_cached(continuity: tuple[ClubContinuityRule, ...]) -> dict[str, str]:
    old_to_new: dict[str, str] = {}
    all_old = {r.old_name for r in continuity}
    for name in all_old:
        res = name
        for _ in range(len(continuity)):
            changed = False
            for rule in continuity:
                if res == rule.old_name:
                    res = rule.new_name
                    changed = True
            if not changed:
                break
        old_to_new[name] = res
    return old_to_new


def _ordered_rules_newest_first(
    continuity: Sequence[ClubContinuityRule],
) -> tuple[tuple[ClubContinuityRule, int | None], ...]:
    return _ordered_rules_cached(tuple(continuity))


def aplicar_club_continuity_valor(
    club: str | None,
    season: str | None,
    continuity: Sequence[ClubContinuityRule],
    *,
    has_season: bool = True,
) -> str | None:
    """Apply club continuity rules to a single club name for a given season."""
    if club is None or not continuity:
        return club
    ordered = _ordered_rules_cached(tuple(continuity))
    val = club
    df_year = season_to_numeric_year(season) if has_season else None
    for rule, from_year in ordered:
        if val != rule.new_name:
            continue
        if has_season:
            if from_year is not None:
                before_cut = df_year is not None and df_year < from_year
            else:
                before_cut = season is not None and str(season) < rule.season_from
            if before_cut:
                val = rule.old_name
        else:
            val = rule.old_name
    return val


def aplicar_club_continuity_rows(
    rows: list[dict],
    columnas: Sequence[str],
    continuity: Sequence[ClubContinuityRule],
    temporada_col: str = "competicion_temporada",
) -> list[dict]:
    """Apply club continuity rules in-place-style (returning new dicts) across rows."""
    if not rows or not continuity:
        return rows
    ordered = _ordered_rules_newest_first(continuity)
    out: list[dict] = []
    for row in rows:
        has_season = temporada_col in row
        season_val = row.get(temporada_col) if has_season else None
        df_year = season_to_numeric_year(season_val) if has_season else None
        new_row = dict(row)
        for rule, from_year in ordered:
            if has_season:
                if from_year is not None:
                    before_cut = df_year is not None and df_year < from_year
                else:
                    before_cut = season_val is not None and str(season_val) < rule.season_from
            else:
                before_cut = True
            if not before_cut:
                continue
            for col in columnas:
                if col in new_row and new_row[col] == rule.new_name:
                    new_row[col] = rule.old_name
        out.append(new_row)
    return out
