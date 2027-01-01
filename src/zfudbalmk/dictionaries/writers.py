"""Format-preserving readers/writers for the editable dictionary .txt files.

Used both by CLI validation/tooling and the Phase 6 /admin/ panel so edits
produce minimal git diffs without reformatting comments, quoting, or trailing newlines.
"""
from __future__ import annotations

import csv
import re
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

from .models import (
    CancelledMatchRule,
    HealthIgnoredEntry,
    OfficialResultEntry,
    PenaltyResultEntry,
    RefereeNoteEntry,
    SanctionEntry,
)

_RE_RANGO_LINE = re.compile(r"^(\d+)\s*,\s*(\d+)$")
VALID_PERSON_LINK_PAIR_TYPES: frozenset[str] = frozenset(
    {"all", "player_staff", "player_referee", "referee_staff"}
)
VALID_HEALTH_IGNORE_KINDS: frozenset[str] = frozenset({"cards", "goals", "all", "shootout"})


def _count_trailing_newlines(text: str) -> int:
    n = 0
    while n < len(text) and text[len(text) - 1 - n] == "\n":
        n += 1
    return n


def _csv_quote_always(val: str) -> str:
    return '"' + val.replace('"', '""') + '"'


def _csv_quote_minimal(val: str) -> str:
    if any(ch in val for ch in (",", '"', "\n", "\r")):
        return _csv_quote_always(val)
    return val


def _fmt_num(val: float | None) -> str:
    if val is None:
        return ""
    if isinstance(val, float) and val.is_integer():
        return str(int(val))
    return str(val)


def _join_lines_with_trailing_nl(lines: list[str], trailing_newlines: int) -> str:
    body = "\n".join(lines)
    if trailing_newlines > 0:
        return body + ("\n" * trailing_newlines)
    return body


# ---------------------------------------------------------------------------
# 1. official_results.txt
# ---------------------------------------------------------------------------
@dataclass
class OfficialResultsFile:
    entries: list[OfficialResultEntry] = field(default_factory=list)
    trailing_newlines: int = 1

    @classmethod
    def read(cls, path: Path) -> OfficialResultsFile:
        raw = path.read_text(encoding="utf-8")
        tnl = _count_trailing_newlines(raw)
        entries: list[OfficialResultEntry] = []
        lines = raw.splitlines()
        if lines:
            reader = csv.reader(lines[1:])
            for row in reader:
                if not row or not any(c.strip() for c in row):
                    continue
                entries.append(
                    OfficialResultEntry(
                        id_partido=row[0].strip(),
                        goles_local=float(row[1].strip()),
                        goles_visitante=float(row[2].strip()),
                    )
                )
        return cls(entries=entries, trailing_newlines=tnl)

    def render(self) -> str:
        lines = ["id_partido,goles_local,goles_visitante"]
        for e in self.entries:
            lines.append(f"{e.id_partido},{_fmt_num(e.goles_local)},{_fmt_num(e.goles_visitante)}")
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 2. penalty_results.txt
# ---------------------------------------------------------------------------
@dataclass
class PenaltyResultsFile:
    entries: list[PenaltyResultEntry] = field(default_factory=list)
    trailing_newlines: int = 1

    @classmethod
    def read(cls, path: Path) -> PenaltyResultsFile:
        raw = path.read_text(encoding="utf-8")
        tnl = _count_trailing_newlines(raw)
        entries: list[PenaltyResultEntry] = []
        lines = raw.splitlines()
        if lines:
            reader = csv.reader(lines[1:])
            for row in reader:
                if not row or not any(c.strip() for c in row):
                    continue
                gl = float(row[1].strip()) if row[1].strip() else None
                gv = float(row[2].strip()) if row[2].strip() else None
                entries.append(
                    PenaltyResultEntry(
                        id_partido=row[0].strip(),
                        goles_local=gl,
                        goles_visitante=gv,
                        penales_local=int(row[3].strip()),
                        penales_visitante=int(row[4].strip()),
                    )
                )
        return cls(entries=entries, trailing_newlines=tnl)

    def render(self) -> str:
        lines = ["id_partido,goles_local,goles_visitante,penales_local,penales_visitante"]
        for e in self.entries:
            lines.append(
                f"{e.id_partido},{_fmt_num(e.goles_local)},{_fmt_num(e.goles_visitante)},"
                f"{e.penales_local},{e.penales_visitante}"
            )
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 3. referee_notes.txt
# ---------------------------------------------------------------------------
@dataclass
class RefereeNotesFile:
    entries: list[RefereeNoteEntry] = field(default_factory=list)
    trailing_newlines: int = 1

    @classmethod
    def read(cls, path: Path) -> RefereeNotesFile:
        raw = path.read_text(encoding="utf-8")
        tnl = _count_trailing_newlines(raw)
        entries: list[RefereeNoteEntry] = []
        reader = csv.reader(raw.splitlines())
        for row in reader:
            if not row or not any(c.strip() for c in row):
                continue
            entries.append(
                RefereeNoteEntry(
                    id_partido=row[0].strip(),
                    mk=row[1] if len(row) > 1 else "",
                    sq=row[2] if len(row) > 2 else "",
                    es=row[3] if len(row) > 3 else "",
                    en=row[4] if len(row) > 4 else "",
                )
            )
        return cls(entries=entries, trailing_newlines=tnl)

    def render(self) -> str:
        lines: list[str] = []
        for e in self.entries:
            if e.sq or e.es or e.en:
                lines.append(
                    f"{e.id_partido},{_csv_quote_always(e.mk)},{_csv_quote_always(e.sq)},"
                    f"{_csv_quote_always(e.es)},{_csv_quote_always(e.en)}"
                )
            else:
                lines.append(f"{e.id_partido},{_csv_quote_always(e.mk)}")
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 4. cancelled_matches.txt
# ---------------------------------------------------------------------------
@dataclass
class CancelledMatchesFile:
    """Preserves comments, blank lines, match IDs, and withdrawal rules in order."""

    items: list[str | CancelledMatchRule] = field(default_factory=list)
    trailing_newlines: int = 1

    @classmethod
    def read(cls, path: Path) -> CancelledMatchesFile:
        raw = path.read_text(encoding="utf-8")
        tnl = _count_trailing_newlines(raw)
        items: list[str | CancelledMatchRule] = []
        body = raw[: len(raw) - tnl] if tnl > 0 else raw
        for line in body.split("\n") if body else []:
            stripped = line.strip()
            if not stripped or stripped.startswith("#"):
                items.append(line)
            elif "," in stripped:
                parts = [p.strip() for p in stripped.split(",")]
                if len(parts) >= 3:
                    items.append(
                        CancelledMatchRule(
                            club=parts[0],
                            competicion=parts[1],
                            jornada_inicio=int(parts[2]),
                        )
                    )
                else:
                    items.append(line)
            else:
                items.append(stripped)
        return cls(items=items, trailing_newlines=tnl)

    def render(self) -> str:
        lines: list[str] = []
        for item in self.items:
            if isinstance(item, CancelledMatchRule):
                lines.append(f"{item.club},{item.competicion},{item.jornada_inicio}")
            else:
                lines.append(item)
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 5. cancelled_competitions.txt
# ---------------------------------------------------------------------------
@dataclass
class CancelledCompetitionsFile:
    lines: list[str] = field(default_factory=list)
    trailing_newlines: int = 1

    @classmethod
    def read(cls, path: Path) -> CancelledCompetitionsFile:
        raw = path.read_text(encoding="utf-8")
        tnl = _count_trailing_newlines(raw)
        body = raw[: len(raw) - tnl] if tnl > 0 else raw
        lines = body.split("\n") if body else []
        return cls(lines=lines, trailing_newlines=tnl)

    @property
    def competition_ids(self) -> list[str]:
        return [ln.strip() for ln in self.lines if ln.strip() and not ln.lstrip().startswith("#")]

    def render(self) -> str:
        return _join_lines_with_trailing_nl(self.lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 6. sanctions.txt
# ---------------------------------------------------------------------------
@dataclass
class SanctionsFile:
    entries: list[SanctionEntry] = field(default_factory=list)
    trailing_newlines: int = 0

    @classmethod
    def read(cls, path: Path) -> SanctionsFile:
        raw = path.read_text(encoding="utf-8")
        tnl = _count_trailing_newlines(raw)
        entries: list[SanctionEntry] = []
        lines = raw.splitlines()
        if lines:
            reader = csv.reader(lines[1:])
            for row in reader:
                if not row or not any(c.strip() for c in row):
                    continue
                entries.append(
                    SanctionEntry(
                        competicion_nombre=row[0],
                        competicion_temporada=row[1],
                        equipo=row[2],
                        puntos_deducidos=float(row[3]),
                        motivo=row[4] if len(row) > 4 else "",
                    )
                )
        return cls(entries=entries, trailing_newlines=tnl)

    def render(self) -> str:
        lines = ["competicion_nombre,competicion_temporada,equipo,puntos_deducidos,motivo"]
        for e in self.entries:
            lines.append(
                f"{_csv_quote_always(e.competicion_nombre)},"
                f"{_csv_quote_minimal(e.competicion_temporada)},"
                f"{_csv_quote_minimal(e.equipo)},"
                f"{_fmt_num(e.puntos_deducidos)},"
                f"{_csv_quote_always(e.motivo)}"
            )
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 7. conversions.txt
# ---------------------------------------------------------------------------
@dataclass
class ConversionsFile:
    entries: list[tuple[str, str]] = field(default_factory=list)
    trailing_newlines: int = 1

    @classmethod
    def read(cls, path: Path) -> ConversionsFile:
        raw = path.read_text(encoding="utf-8")
        tnl = _count_trailing_newlines(raw)
        entries: list[tuple[str, str]] = []
        lines = raw.splitlines()
        if lines:
            reader = csv.reader(lines[1:])
            for row in reader:
                if not row or not any(c.strip() for c in row):
                    continue
                orig = row[0]
                corr = row[1] if len(row) > 1 else ""
                entries.append((orig, corr))
        return cls(entries=entries, trailing_newlines=tnl)

    def render(self) -> str:
        lines = ["original,corregido"]
        for orig, corr in self.entries:
            lines.append(f"{_csv_quote_always(orig)},{_csv_quote_always(corr)}")
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 8. name_corrections.txt
# ---------------------------------------------------------------------------
@dataclass
class NameCorrectionsFile:
    entries: list[tuple[str, str, str, str]] = field(default_factory=list)
    trailing_newlines: int = 0

    @classmethod
    def read(cls, path: Path) -> NameCorrectionsFile:
        raw = path.read_text(encoding="utf-8")
        tnl = _count_trailing_newlines(raw)
        entries: list[tuple[str, str, str, str]] = []
        lines = raw.splitlines()
        if lines:
            reader = csv.reader(lines[1:])
            for row in reader:
                if not row or not any(c.strip() for c in row):
                    continue
                mk = row[0]
                sq = row[1] if len(row) > 1 else ""
                es = row[2] if len(row) > 2 else ""
                en = row[3] if len(row) > 3 else ""
                entries.append((mk, sq, es, en))
        return cls(entries=entries, trailing_newlines=tnl)

    def render(self) -> str:
        lines = ["original_mk,latin_sq,latin_es,latin_en"]
        for mk, sq, es, en in self.entries:
            lines.append(
                f"{_csv_quote_minimal(mk)},{_csv_quote_minimal(sq)},"
                f"{_csv_quote_minimal(es)},{_csv_quote_minimal(en)}"
            )
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 9. entity_corrections.txt
# ---------------------------------------------------------------------------
@dataclass
class EntityCorrectionsFile:
    entries: list[tuple[str, str, str, str]] = field(default_factory=list)
    trailing_newlines: int = 1

    @classmethod
    def read(cls, path: Path) -> EntityCorrectionsFile:
        raw = path.read_text(encoding="utf-8")
        tnl = _count_trailing_newlines(raw)
        entries: list[tuple[str, str, str, str]] = []
        lines = raw.splitlines()
        if lines:
            reader = csv.reader(lines[1:])
            for row in reader:
                if not row or not any(c.strip() for c in row):
                    continue
                mk = row[0]
                sq = row[1] if len(row) > 1 else ""
                es = row[2] if len(row) > 2 else ""
                en = row[3] if len(row) > 3 else ""
                entries.append((mk, sq, es, en))
        return cls(entries=entries, trailing_newlines=tnl)

    def render(self) -> str:
        lines = ["original_mk,latin_sq,latin_es,latin_en"]
        for mk, sq, es, en in self.entries:
            lines.append(
                f"{_csv_quote_always(mk)},{_csv_quote_always(sq)},"
                f"{_csv_quote_always(es)},{_csv_quote_always(en)}"
            )
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 10. rangos_ids.txt
# ---------------------------------------------------------------------------
@dataclass
class RangosIdsFile:
    """Preserves comments, blank lines, and integer range pairs in order."""

    items: list[str | tuple[int, int]] = field(default_factory=list)
    trailing_newlines: int = 1

    @classmethod
    def read(cls, path: Path) -> RangosIdsFile:
        raw = path.read_text(encoding="utf-8")
        tnl = _count_trailing_newlines(raw)
        body = raw[: len(raw) - tnl] if tnl > 0 else raw
        items: list[str | tuple[int, int]] = []
        for line in body.split("\n") if body else []:
            stripped = line.strip()
            if not stripped or stripped.startswith("#"):
                items.append(line)
                continue
            m = _RE_RANGO_LINE.match(stripped)
            if m:
                items.append((int(m.group(1)), int(m.group(2))))
            else:
                items.append(line)
        return cls(items=items, trailing_newlines=tnl)

    def ranges_with_comments(self) -> list[dict[str, int | str]]:
        out: list[dict[str, int | str]] = []
        last_comment = ""
        for item in self.items:
            if isinstance(item, tuple):
                out.append({"start": item[0], "end": item[1], "comment": last_comment})
            else:
                s = item.strip()
                if s.startswith("#"):
                    last_comment = s.lstrip("#").strip()
        return out

    def render(self) -> str:
        lines: list[str] = []
        for item in self.items:
            if isinstance(item, tuple):
                lines.append(f"{item[0]},{item[1]}")
            else:
                lines.append(item)
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 11. person_links_exclude.txt
# ---------------------------------------------------------------------------
@dataclass
class PersonLinksExcludeFile:
    """Preserves comments, blank lines, optional header, and (nombre_mk, pair_type) pairs."""

    items: list[str | tuple[str, str]] = field(default_factory=list)
    trailing_newlines: int = 1

    @classmethod
    def read(cls, path: Path) -> PersonLinksExcludeFile:
        raw = path.read_text(encoding="utf-8")
        tnl = _count_trailing_newlines(raw)
        body = raw[: len(raw) - tnl] if tnl > 0 else raw
        items: list[str | tuple[str, str]] = []
        for line in body.split("\n") if body else []:
            stripped = line.strip()
            if not stripped or stripped.startswith("#"):
                items.append(line)
                continue
            row = next(csv.reader([stripped]), [])
            if not row:
                items.append(line)
                continue
            nm = row[0].strip()
            pt = row[1].strip().lower() if len(row) >= 2 and row[1].strip() else "all"
            if nm.lower() in ("nombre", "name", "nombre_mk"):
                items.append(line)
            else:
                items.append((nm, pt))
        return cls(items=items, trailing_newlines=tnl)

    @property
    def entries(self) -> list[tuple[str, str]]:
        return [it for it in self.items if isinstance(it, tuple)]

    def render(self) -> str:
        lines: list[str] = []
        for item in self.items:
            if isinstance(item, tuple):
                lines.append(f"{_csv_quote_minimal(item[0])},{item[1]}")
            else:
                lines.append(item)
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 12. gradovi.txt
# ---------------------------------------------------------------------------
@dataclass
class GradoviFile:
    """Format-preserving reader/writer for gradovi.txt (mk,sq,es,en)."""

    entries: list[tuple[str, str, str, str]] = field(default_factory=list)
    trailing_newlines: int = 0

    @classmethod
    def read(cls, path: Path) -> GradoviFile:
        raw = path.read_text(encoding="utf-8-sig")
        tnl = _count_trailing_newlines(raw)
        lines = raw.splitlines()
        entries: list[tuple[str, str, str, str]] = []
        for line in lines[1:]:
            if not line.strip():
                continue
            row = next(csv.reader([line]), [])
            if not row or not row[0].strip():
                continue
            mk = row[0].strip()
            sq = row[1].strip() if len(row) > 1 and row[1].strip() else mk
            es = row[2].strip() if len(row) > 2 and row[2].strip() else mk
            en = row[3].strip() if len(row) > 3 and row[3].strip() else mk
            entries.append((mk, sq, es, en))
        return cls(entries=entries, trailing_newlines=tnl)

    def render(self) -> str:
        lines = ["mk,sq,es,en"]
        for mk, sq, es, en in self.entries:
            lines.append(
                f"{_csv_quote_minimal(mk)},{_csv_quote_minimal(sq)},"
                f"{_csv_quote_minimal(es)},{_csv_quote_minimal(en)}"
            )
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 13. club_continuity.txt
# ---------------------------------------------------------------------------
@dataclass
class ClubContinuityFile:
    """Format-preserving reader/writer for club_continuity.txt (old_name,new_name,season_from)."""

    entries: list[tuple[str, str, str]] = field(default_factory=list)
    trailing_newlines: int = 0

    @classmethod
    def read(cls, path: Path) -> ClubContinuityFile:
        raw = path.read_text(encoding="utf-8-sig")
        tnl = _count_trailing_newlines(raw)
        lines = raw.splitlines()
        entries: list[tuple[str, str, str]] = []
        for line in lines[1:]:
            if not line.strip() or line.strip().startswith("#"):
                continue
            row = next(csv.reader([line]), [])
            if len(row) >= 3 and row[0].strip() and row[1].strip():
                entries.append((row[0].strip(), row[1].strip(), row[2].strip()))
        return cls(entries=entries, trailing_newlines=tnl)

    def render(self) -> str:
        lines = ["old_name,new_name,season_from"]
        for old_nm, new_nm, s_from in self.entries:
            lines.append(
                f"{_csv_quote_always(old_nm)},{_csv_quote_always(new_nm)},{_csv_quote_always(s_from)}"
            )
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 14. classification_styles.txt
# ---------------------------------------------------------------------------
@dataclass
class ClassificationStylesFile:
    """Format-preserving reader/writer for classification_styles.txt INI-like blocks."""

    sections: list[tuple[str, list[tuple[int, str, str]]]] = field(default_factory=list)
    trailing_newlines: int = 0

    @classmethod
    def read(cls, path: Path) -> ClassificationStylesFile:
        raw = path.read_text(encoding="utf-8-sig")
        tnl = _count_trailing_newlines(raw)
        sections: list[tuple[str, list[tuple[int, str, str]]]] = []
        cur_key: str | None = None
        cur_rules: list[tuple[int, str, str]] = []
        for line in raw.splitlines():
            s = line.strip()
            if not s or s.startswith("#"):
                continue
            if s.startswith("[COMPETICION:") and s.endswith("]"):
                if cur_key is not None:
                    sections.append((cur_key, cur_rules))
                cur_key = s[len("[COMPETICION:") : -1].strip()
                cur_rules = []
            elif cur_key is not None:
                parts = [p.strip() for p in s.split(",")]
                if len(parts) >= 3 and parts[0].isdigit():
                    cur_rules.append((int(parts[0]), parts[1], parts[2]))
        if cur_key is not None:
            sections.append((cur_key, cur_rules))
        return cls(sections=sections, trailing_newlines=tnl)

    def flat_entries(self) -> list[dict[str, Any]]:
        out: list[dict[str, Any]] = []
        for comp_key, rules in self.sections:
            for pos, color, key in rules:
                out.append(
                    {"competicion": comp_key, "puesto": pos, "color": color, "texto_key": key}
                )
        return out

    def render(self) -> str:
        blocks: list[str] = []
        for comp_key, rules in self.sections:
            if not rules:
                continue
            blk = [f"[COMPETICION: {comp_key}]"]
            for pos, color, key in sorted(rules, key=lambda r: r[0]):
                blk.append(f"{pos},{color},{key}")
            blocks.append("\n".join(blk))
        body = "\n\n".join(blocks)
        return body + ("\n" * self.trailing_newlines if self.trailing_newlines > 0 else "")

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 15. stadium_coords.txt
# ---------------------------------------------------------------------------
@dataclass
class StadiumCoordsFile:
    """Format-preserving reader/writer for stadium_coords.txt (estadio_mk,lat,lng)."""

    entries: list[tuple[str, float, float]] = field(default_factory=list)
    trailing_newlines: int = 1

    @classmethod
    def read(cls, path: Path) -> StadiumCoordsFile:
        raw = path.read_text(encoding="utf-8-sig")
        tnl = _count_trailing_newlines(raw)
        lines = raw.splitlines()
        entries: list[tuple[str, float, float]] = []
        for line in lines[1:]:
            if not line.strip() or line.strip().startswith("#"):
                continue
            row = next(csv.reader([line]), [])
            if len(row) >= 3 and row[0].strip():
                try:
                    lat = float(row[1].strip())
                    lng = float(row[2].strip())
                except ValueError:
                    continue
                if -90.0 <= lat <= 90.0 and -180.0 <= lng <= 180.0:
                    entries.append((row[0].strip(), lat, lng))
        return cls(entries=entries, trailing_newlines=tnl)

    def render(self) -> str:
        lines = ["estadio_mk,lat,lng"]
        for est_mk, lat, lng in self.entries:
            lines.append(f"{_csv_quote_always(est_mk)},{lat:.6f},{lng:.6f}")
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")


# ---------------------------------------------------------------------------
# 16. health_ignored.txt
# ---------------------------------------------------------------------------
@dataclass
class HealthIgnoredFile:
    """Format-preserving reader/writer for health_ignored.txt (id_partido,kind,reason)."""

    entries: list[HealthIgnoredEntry] = field(default_factory=list)
    trailing_newlines: int = 1

    @classmethod
    def read(cls, path: Path) -> HealthIgnoredFile:
        raw = path.read_text(encoding="utf-8-sig")
        tnl = _count_trailing_newlines(raw)
        lines = raw.splitlines()
        entries: list[HealthIgnoredEntry] = []
        for line in lines[1:]:
            if not line.strip() or line.strip().startswith("#"):
                continue
            row = next(csv.reader([line]), [])
            if len(row) >= 2 and row[0].strip():
                mid = row[0].strip()
                kind = row[1].strip().lower()
                reason = row[2].strip() if len(row) > 2 else ""
                if kind in VALID_HEALTH_IGNORE_KINDS:
                    entries.append(HealthIgnoredEntry(id_partido=mid, kind=kind, reason=reason))
        return cls(entries=entries, trailing_newlines=tnl)

    def render(self) -> str:
        lines = ["id_partido,kind,reason"]
        for e in self.entries:
            lines.append(f"{e.id_partido},{e.kind},{_csv_quote_always(e.reason)}")
        return _join_lines_with_trailing_nl(lines, self.trailing_newlines)

    def write(self, path: Path) -> None:
        path.write_text(self.render(), encoding="utf-8", newline="")
