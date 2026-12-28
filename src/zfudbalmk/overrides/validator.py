"""Cross-layer conflict and integrity validator for overrides and dictionaries."""
from __future__ import annotations

import json
from dataclasses import dataclass, field
from pathlib import Path
from typing import Literal

from ..db import Database
from ..dictionaries import Dictionaries, load_dictionaries
from .loader import OverridesBundle, load_overrides
from .models import ManualMatch, MatchOverride


@dataclass(frozen=True)
class ValidationIssue:
    severity: Literal["error", "warning"]
    code: str
    message: str
    source: str


@dataclass
class ValidationReport:
    errors: list[ValidationIssue] = field(default_factory=list)
    warnings: list[ValidationIssue] = field(default_factory=list)

    @property
    def ok(self) -> bool:
        return len(self.errors) == 0

    def to_dict(self) -> dict:
        return {
            "ok": self.ok,
            "error_count": len(self.errors),
            "warning_count": len(self.warnings),
            "errors": [e.__dict__ for e in self.errors],
            "warnings": [w.__dict__ for w in self.warnings],
        }


def _is_redundant_override(ov: MatchOverride, raw_row: dict) -> bool:
    """Return True if an override only touches match/score fields that already match SQLite."""
    if any(
        x is not None
        for x in (ov.goals, ov.cards, ov.lineups, ov.substitutions, ov.referees, ov.staff)
    ):
        return False
    checked = 0
    if ov.match is not None:
        for fname, val in ov.match.model_dump(exclude_none=True).items():
            checked += 1
            if raw_row.get(fname) != val:
                return False
    if ov.score is not None:
        for fname, val in ov.score.model_dump(exclude_none=True).items():
            checked += 1
            raw_v = raw_row.get(fname)
            if raw_v is None or float(raw_v) != float(val):
                return False
    return checked > 0


def validate_project(
    root: Path,
    *,
    db_path: Path | None = None,
    overrides_dir: Path | None = None,
    dictionaries: Dictionaries | None = None,
    overrides: OverridesBundle | None = None,
    known_competition_ids: set[str] | None = None,
    strict_legacy: bool = False,
) -> ValidationReport:
    """Validate overrides, dictionaries, and cross-layer conflict rules."""
    report = ValidationReport()
    dicts = dictionaries if dictionaries is not None else load_dictionaries(root)
    ov_dir = overrides_dir if overrides_dir is not None else (root / "overrides")
    bundle = overrides if overrides is not None else load_overrides(ov_dir)

    for err in bundle.load_errors:
        report.errors.append(
            ValidationIssue(
                severity="error",
                code="SCHEMA_INVALID",
                message=err.message,
                source=str(err.path),
            )
        )

    # Load existing match metadata from SQLite if available
    db_matches: dict[str, dict] = {}
    if db_path is not None and db_path.exists():
        with Database(db_path, read_only=True) as db:
            for row in db.conn.execute(
                """
                SELECT id_partido, fecha, hora, estadio, local, visitante, jornada,
                       competicion_nombre, competicion_temporada, goles_local, goles_visitante,
                       penales_local, penales_visitante, es_programado, es_cancelado, payload_hash
                FROM matches
                """
            ):
                mid = str(row["id_partido"])
                db_matches[mid] = dict(row)

    known_match_ids = set(db_matches.keys()) | set(bundle.manual_matches.keys())
    official_ids = {e.id_partido for e in dicts.official_results}

    # Rule 1: Match override cannot define score when ID is in official_results.txt
    for mid, ov in bundle.match_overrides.items():
        src = str(bundle.files.get(mid, f"overrides/matches/{mid}.json"))
        if ov.score is not None and mid in official_ids:
            report.errors.append(
                ValidationIssue(
                    severity="error",
                    code="CONFLICT_SCORE_OFFICIAL",
                    message=(
                        f"Match {mid} defines 'score' in override while also listed in official_results.txt; "
                        "keep a single source of truth."
                    ),
                    source=src,
                )
            )

        # Rule 2: Override target must exist in SQLite (or manual matches)
        if db_path is not None and db_path.exists() and mid not in db_matches:
            report.errors.append(
                ValidationIssue(
                    severity="error",
                    code="UNKNOWN_MATCH_ID",
                    message=f"Override targets match {mid}, which does not exist in SQLite.",
                    source=src,
                )
            )
        elif mid in db_matches:
            raw_row = db_matches[mid]
            # Rule 3: base_payload_hash drift warning
            if ov.base_payload_hash:
                cur_hash = raw_row.get("payload_hash") or ""
                expected = ov.base_payload_hash.removeprefix("sha256:")
                actual = cur_hash.removeprefix("sha256:")
                if actual and expected != actual:
                    report.warnings.append(
                        ValidationIssue(
                            severity="warning",
                            code="BASE_HASH_DRIFT",
                            message=(
                                f"Match {mid} raw payload hash changed (override base={expected[:12]}, "
                                f"current={actual[:12]}); review whether FFM updated the report."
                            ),
                            source=src,
                        )
                    )
            # Rule 4: Redundant override warning
            if _is_redundant_override(ov, raw_row):
                report.warnings.append(
                    ValidationIssue(
                        severity="warning",
                        code="OVERRIDE_REDUNDANT",
                        message=f"Match {mid} override matches current SQLite values and may be redundant.",
                        source=src,
                    )
                )

    # Rule 5: Manual match ID must not collide with SQLite match ID
    for mid in bundle.manual_matches:
        if mid in db_matches:
            report.errors.append(
                ValidationIssue(
                    severity="error",
                    code="MANUAL_MATCH_COLLISION",
                    message=f"Manual match {mid} collides with an existing match in SQLite.",
                    source=str(bundle.files.get(mid, f"overrides/manual_matches/{mid}.json")),
                )
            )

    # Rule 6: penalty_results.txt with goals overlapping official_results.txt -> warning
    for pe in dicts.penalty_results:
        if pe.id_partido in official_ids and (pe.goles_local is not None or pe.goles_visitante is not None):
            report.warnings.append(
                ValidationIssue(
                    severity="warning",
                    code="PENALTY_OVERLAPS_OFFICIAL",
                    message=(
                        f"Match {pe.id_partido} has goals in both official_results.txt and penalty_results.txt; "
                        "penalty_results takes precedence on goals while official_results keeps es_resultado_oficial."
                    ),
                    source="penalty_results.txt",
                )
            )

    # Rule 7: Referenced IDs in legacy .txt files (warning by default, error with strict_legacy=True)
    if db_path is not None and db_path.exists():
        legacy_sev: Literal["error", "warning"] = "error" if strict_legacy else "warning"
        for label, ids in (
            ("official_results.txt", [e.id_partido for e in dicts.official_results]),
            ("penalty_results.txt", [e.id_partido for e in dicts.penalty_results]),
            ("referee_notes.txt", list(dicts.referee_notes.keys())),
            ("cancelled_matches.txt", dicts.cancelled_matches_ids),
        ):
            for mid in ids:
                if mid not in known_match_ids:
                    issue = ValidationIssue(
                        severity=legacy_sev,
                        code="UNKNOWN_MATCH_ID",
                        message=f"Match {mid} referenced in {label} is not present in SQLite or manual_matches.",
                        source=label,
                    )
                    if legacy_sev == "error":
                        report.errors.append(issue)
                    else:
                        report.warnings.append(issue)

    # Rule 8: cancelled_competitions.txt competition IDs must exist when known_competition_ids is provided
    if known_competition_ids is not None:
        for cid in dicts.cancelled_competition_ids:
            if cid not in known_competition_ids:
                report.errors.append(
                    ValidationIssue(
                        severity="error",
                        code="UNKNOWN_COMPETITION_ID",
                        message=f"Cancelled competition {cid!r} does not match any competition in the build.",
                        source="cancelled_competitions.txt",
                    )
                )

    # Rule 9: overrides/schemas/*.schema.json must stay in sync with Pydantic models
    schemas_dir = ov_dir / "schemas"
    if schemas_dir.is_dir():
        for fname, model_cls in (
            ("match_override.schema.json", MatchOverride),
            ("manual_match.schema.json", ManualMatch),
        ):
            sp = schemas_dir / fname
            if sp.is_file():
                expected = model_cls.model_json_schema(by_alias=True)
                try:
                    actual = json.loads(sp.read_text(encoding="utf-8"))
                except (OSError, json.JSONDecodeError) as exc:
                    report.errors.append(
                        ValidationIssue(
                            severity="error",
                            code="SCHEMA_DRIFT",
                            message=f"Cannot parse {fname}: {exc}",
                            source=str(sp),
                        )
                    )
                else:
                    if actual != expected:
                        report.errors.append(
                            ValidationIssue(
                                severity="error",
                                code="SCHEMA_DRIFT",
                                message=(
                                    f"{fname} is out of sync with Pydantic model; "
                                    "regenerate with `zfudbalmk validate --export-schemas`."
                                ),
                                source=str(sp),
                            )
                        )

    return report
