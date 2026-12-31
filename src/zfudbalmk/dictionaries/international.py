"""Loaders and writers for international national team catalogues (`int_comps.xlsx`, `int_matches.txt`, `nt_player_links.txt`)."""
from __future__ import annotations

import csv
import warnings
from dataclasses import dataclass
from pathlib import Path

import openpyxl


@dataclass(frozen=True)
class IntCompEntry:
    comet_id: int
    name: str
    short_name: str
    org: str
    season: str | None
    status: str  # АКТИВЕН / НЕАКТИВЕН
    match_type: str  # Официјален натпревар / Пријателски натпревар
    categoria: str  # A / U-19 / U-17 / U-16 / U-15
    parent_id: int | None
    num_teams: int | None
    structure: str  # Комбинација / Предефинирано / Елиминација / ""
    duration_min: int | None

    @property
    def is_active(self) -> bool:
        return self.status.strip().upper() == "\u0410\u041a\u0422\u0418\u0412\u0415\u041d"

    @property
    def is_friendly(self) -> bool:
        low = f"{self.match_type} {self.name}".lower()
        return "\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438" in low or "friendly" in low or "internationals" in low


@dataclass(frozen=True)
class IntMatchEntry:
    id_partido: str
    categoria: str  # A / U-19 / U-17 / U-16 / U-15
    tipo: str  # official / friendly
    comp_comet_id: int | None
    comp_name: str | None


@dataclass(frozen=True)
class NtPlayerLinkRule:
    """Manual pin forcing a national team appearance (or player name + era) onto a specific player ID."""

    match_id: str | None  # specific match ID or "*"
    nombre: str  # canonical Cyrillic player name
    target_id: str  # target player slug/id
    categoria: str | None = None  # optional category restriction (A, U-19, U-17, ...)


def _to_int_or_none(v: object) -> int | None:
    if v is None or v == "":
        return None
    try:
        return int(float(str(v).strip()))
    except (TypeError, ValueError):
        return None


def load_int_comps(root: Path) -> dict[int, IntCompEntry]:
    """Load women's international competition catalogue from `int_comps.xlsx`."""
    p = root / "int_comps.xlsx"
    if not p.exists():
        return {}
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        wb = openpyxl.load_workbook(p, read_only=True, data_only=True)
        ws = wb.active
        rows = list(ws.iter_rows(values_only=True))
        wb.close()
    if not rows:
        return {}
    hdr = [str(h or "").strip() for h in rows[0]]
    idx = {h: i for i, h in enumerate(hdr)}

    def _get(row: tuple[object, ...], col: str) -> object:
        i = idx.get(col)
        if i is None or i >= len(row):
            return None
        return row[i]

    out: dict[int, IntCompEntry] = {}
    for r in rows[1:]:
        cid = _to_int_or_none(_get(r, "\u0418\u0414"))
        if cid is None:
            continue
        name = str(_get(r, "\u0418\u043c\u0435") or "").strip()
        short_name = str(_get(r, "\u041a\u0440\u0430\u0442\u043a\u043e \u0418\u043c\u0435") or name).strip()
        org = str(_get(r, "\u041e\u0440\u0433\u0430\u043d\u0438\u0437\u0430\u0446\u0438\u0458\u0430") or "").strip()
        season_raw = _get(r, "\u0421\u0435\u0437\u043e\u043d\u0430")
        season = str(season_raw).strip() if season_raw not in (None, "", 0, "0") else None
        status = str(_get(r, "\u0421\u0442\u0430\u0442\u0443\u0441") or "").strip()
        match_type = str(_get(r, "\u0412\u0438\u0434 \u043d\u0430 \u043d\u0430\u0442\u043f\u0440\u0435\u0432\u0430\u0440") or "").strip()
        cat = str(_get(r, "\u041a\u0430\u0442\u0435\u0433\u043e\u0440\u0438\u0458\u0430") or "A").strip()
        if "wu-17" in name.lower():
            cat = "U-17"
        parent_id = _to_int_or_none(_get(r, "\u0418\u0414 \u043d\u0430 \u043d\u0430\u0434 \u043d\u0430\u0442\u043f\u0440\u0435\u0432\u0430\u0440\u0443\u0432\u0430\u045a\u0435"))
        num_teams = _to_int_or_none(_get(r, "\u0411\u0440\u043e\u0458 \u043d\u0430 \u043a\u043b\u0443\u0431\u043e\u0432\u0438"))
        structure = str(_get(r, "\u0421\u043e\u0441\u0442\u0430\u0432") or "").strip()
        dur = _to_int_or_none(_get(r, "\u0412\u0440\u0435\u043c\u0435\u0442\u0440\u0430\u0435\u045a\u0435 \u043d\u0430 \u043d\u0430\u0442\u043f\u0440\u0435\u0432\u0430\u0440"))
        out[cid] = IntCompEntry(
            comet_id=cid,
            name=name,
            short_name=short_name,
            org=org,
            season=season,
            status=status,
            match_type=match_type,
            categoria=cat,
            parent_id=parent_id,
            num_teams=num_teams,
            structure=structure,
            duration_min=dur,
        )
    return out


def load_int_matches(
    root: Path,
    int_comps: dict[int, IntCompEntry] | None = None,
) -> dict[str, IntMatchEntry]:
    """Load Macedonia international match manifest from `int_matches.txt`.

    Line format (CSV, `#` comments allowed):
      id_partido,categoria,tipo[,comp_comet_id[,comp_name]]
    """
    p = root / "int_matches.txt"
    if not p.exists():
        return {}
    comps = int_comps or {}
    out: dict[str, IntMatchEntry] = {}
    for raw_line in p.read_text(encoding="utf-8").splitlines():
        ln = raw_line.strip()
        if not ln or ln.startswith("#"):
            continue
        parts = [x.strip() for x in next(csv.reader([ln]), [])]
        if not parts or not parts[0] or parts[0].lower() == "id_partido":
            continue
        mid = parts[0]
        if not mid.isdigit():
            continue
        cat = parts[1] if len(parts) >= 2 and parts[1] else "A"
        tipo = parts[2].lower() if len(parts) >= 3 and parts[2] else "official"
        if tipo not in ("official", "friendly"):
            tipo = "friendly" if "friend" in tipo or "пријат" in tipo else "official"
        comp_id = _to_int_or_none(parts[3]) if len(parts) >= 4 else None
        comp_name: str | None = parts[4].strip() if len(parts) >= 5 and parts[4].strip() else None
        if comp_name is None and comp_id is not None and comp_id in comps:
            comp_name = comps[comp_id].name
        if mid not in out:
            out[mid] = IntMatchEntry(
                id_partido=mid,
                categoria=cat,
                tipo=tipo,
                comp_comet_id=comp_id,
                comp_name=comp_name,
            )
    return out


def load_nt_player_links(root: Path) -> list[NtPlayerLinkRule]:
    """Load optional manual NT player ID disambiguation pins from `nt_player_links.txt`.

    Line format:
      match_id_or_star,nombre_mk,target_player_id[,categoria]
    """
    p = root / "nt_player_links.txt"
    if not p.exists():
        return []
    rules: list[NtPlayerLinkRule] = []
    for raw_line in p.read_text(encoding="utf-8").splitlines():
        ln = raw_line.strip()
        if not ln or ln.startswith("#"):
            continue
        parts = [x.strip() for x in ln.split(",")]
        if len(parts) < 3 or parts[0].lower() == "match_id":
            continue
        mid = None if parts[0] in ("*", "") else parts[0]
        nombre = parts[1].strip('"')
        target = parts[2].strip('"')
        cat = parts[3].strip('"') if len(parts) >= 4 and parts[3].strip() else None
        if nombre and target:
            rules.append(NtPlayerLinkRule(match_id=mid, nombre=nombre, target_id=target, categoria=cat))
    return rules
