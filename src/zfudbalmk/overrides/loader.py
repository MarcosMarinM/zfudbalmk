"""Loader and JSON Schema exporter for overrides/."""
from __future__ import annotations

import json
from dataclasses import dataclass, field
from pathlib import Path

from pydantic import ValidationError

from .models import ManualMatch, MatchOverride


@dataclass
class OverridesLoadError:
    path: Path
    message: str


@dataclass
class OverridesBundle:
    match_overrides: dict[str, MatchOverride] = field(default_factory=dict)
    manual_matches: dict[str, ManualMatch] = field(default_factory=dict)
    files: dict[str, Path] = field(default_factory=dict)
    load_errors: list[OverridesLoadError] = field(default_factory=list)


def load_overrides(overrides_dir: Path) -> OverridesBundle:
    """Load and schema-validate all JSON files under overrides/matches and overrides/manual_matches."""
    bundle = OverridesBundle()
    if not overrides_dir.exists():
        return bundle

    matches_dir = overrides_dir / "matches"
    if matches_dir.is_dir():
        for p in sorted(matches_dir.glob("*.json")):
            try:
                raw = json.loads(p.read_text(encoding="utf-8"))
                obj = MatchOverride.model_validate(raw)
            except (OSError, json.JSONDecodeError, ValidationError) as exc:
                bundle.load_errors.append(OverridesLoadError(path=p, message=str(exc)))
                continue
            mid = str(obj.id_partido)
            if p.stem != mid:
                bundle.load_errors.append(
                    OverridesLoadError(
                        path=p,
                        message=f"Filename stem {p.stem!r} does not match id_partido {mid!r}",
                    )
                )
                continue
            bundle.match_overrides[mid] = obj
            bundle.files[mid] = p

    manual_dir = overrides_dir / "manual_matches"
    if manual_dir.is_dir():
        for p in sorted(manual_dir.glob("*.json")):
            try:
                raw = json.loads(p.read_text(encoding="utf-8"))
                obj = ManualMatch.model_validate(raw)
            except (OSError, json.JSONDecodeError, ValidationError) as exc:
                bundle.load_errors.append(OverridesLoadError(path=p, message=str(exc)))
                continue
            mid = str(obj.id_partido)
            if p.stem != mid:
                bundle.load_errors.append(
                    OverridesLoadError(
                        path=p,
                        message=f"Filename stem {p.stem!r} does not match id_partido {mid!r}",
                    )
                )
                continue
            if mid in bundle.match_overrides:
                bundle.load_errors.append(
                    OverridesLoadError(
                        path=p,
                        message=f"Match {mid} exists in both overrides/matches and overrides/manual_matches",
                    )
                )
                continue
            bundle.manual_matches[mid] = obj
            bundle.files[mid] = p

    return bundle


def export_json_schemas(schemas_dir: Path) -> tuple[Path, Path]:
    """Export canonical JSON Schemas from Pydantic models into overrides/schemas/."""
    schemas_dir.mkdir(parents=True, exist_ok=True)
    p_override = schemas_dir / "match_override.schema.json"
    p_manual = schemas_dir / "manual_match.schema.json"

    p_override.write_text(
        json.dumps(MatchOverride.model_json_schema(by_alias=True), ensure_ascii=False, indent=2) + "\n",
        encoding="utf-8",
    )
    p_manual.write_text(
        json.dumps(ManualMatch.model_json_schema(by_alias=True), ensure_ascii=False, indent=2) + "\n",
        encoding="utf-8",
    )
    return p_override, p_manual
