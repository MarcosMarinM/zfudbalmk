"""Format-preserving readers/writers for the 6 editable dictionary .txt files.

Used both by CLI validation/tooling and the Phase 6 /admin/ panel so edits
produce minimal git diffs without reformatting comments, quoting, or trailing newlines.
"""
from __future__ import annotations

import csv
from dataclasses import dataclass, field
from pathlib import Path

from .models import CancelledMatchRule, OfficialResultEntry, PenaltyResultEntry, SanctionEntry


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
    entries: list[tuple[str, str]] = field(default_factory=list)
    trailing_newlines: int = 1

    @classmethod
    def read(cls, path: Path) -> RefereeNotesFile:
        raw = path.read_text(encoding="utf-8")
        tnl = _count_trailing_newlines(raw)
        entries: list[tuple[str, str]] = []
        reader = csv.reader(raw.splitlines())
        for row in reader:
            if not row or not any(c.strip() for c in row):
                continue
            entries.append((row[0].strip(), row[1] if len(row) > 1 else ""))
        return cls(entries=entries, trailing_newlines=tnl)

    def render(self) -> str:
        lines = [f"{mid},{_csv_quote_always(note)}" for mid, note in self.entries]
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
        # Strip only the exact trailing newlines so internal blank lines survive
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
