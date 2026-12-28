"""Whitelist validation, intent-based mutation engine, and withdrawal placeholder preview."""

from __future__ import annotations

import dataclasses
import json
import re
from pathlib import Path
from typing import Any

from ..db import Database
from ..dictionaries import (
    CancelledCompetitionsFile,
    CancelledMatchesFile,
    OfficialResultsFile,
    PenaltyResultsFile,
    RefereeNotesFile,
    SanctionsFile,
    load_dictionaries,
)
from ..dictionaries.models import (
    CancelledMatchRule,
    OfficialResultEntry,
    PenaltyResultEntry,
    SanctionEntry,
)
from ..overrides import ManualMatch, MatchOverride, load_overrides
from ..pipeline.matches import build_partidos_df
from ..pipeline.normalize import normalize_raw_matches
from ..pipeline.overrides_apply import apply_overrides_to_matches
from ..text.names import normalize_for_join

EDITABLE_TXT_FILES: frozenset[str] = frozenset(
    {
        "official_results.txt",
        "penalty_results.txt",
        "referee_notes.txt",
        "cancelled_matches.txt",
        "cancelled_competitions.txt",
        "sanctions.txt",
    }
)

_RE_MATCH_OVERRIDE_PATH = re.compile(r"^overrides/matches/[1-9]\d*\.json$")
_RE_MANUAL_MATCH_PATH = re.compile(r"^overrides/manual_matches/9\d{8,}\.json$")


def is_allowed_admin_path(rel_path: str) -> bool:
    """Strictly whitelist paths editable by the local/hosted admin panel."""
    if not rel_path or "\x00" in rel_path or "\\" in rel_path:
        return False
    norm = rel_path.lstrip("/")
    if ".." in norm.split("/"):
        return False
    if norm in EDITABLE_TXT_FILES:
        return True
    return bool(_RE_MATCH_OVERRIDE_PATH.match(norm) or _RE_MANUAL_MATCH_PATH.match(norm))


def _write_text_preserve(path: Path, text: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8", newline="")


def apply_intent(root_dir: Path, intent: dict[str, Any]) -> dict[str, Any]:
    """Apply a structured admin intent directly to workspace files, preserving formatting."""
    kind = str(intent.get("kind") or "")
    root = root_dir.resolve()

    if kind == "official_result":
        p = root / "official_results.txt"
        doc = OfficialResultsFile.read(p) if p.exists() else OfficialResultsFile()
        mid = str(intent["id_partido"]).strip()
        op = str(intent.get("op") or "upsert")
        doc.entries = [e for e in doc.entries if e.id_partido != mid]
        if op == "upsert":
            doc.entries.append(
                OfficialResultEntry(
                    id_partido=mid,
                    goles_local=float(intent["goles_local"]),
                    goles_visitante=float(intent["goles_visitante"]),
                )
            )
        doc.write(p)
        return {"path": "official_results.txt", "op": op, "id_partido": mid}

    if kind == "referee_note":
        p = root / "referee_notes.txt"
        doc = RefereeNotesFile.read(p) if p.exists() else RefereeNotesFile()
        mid = str(intent["id_partido"]).strip()
        op = str(intent.get("op") or "upsert")
        doc.entries = [(m, t) for m, t in doc.entries if m != mid]
        if op == "upsert":
            note = str(intent.get("note") or "").strip()
            if not note:
                raise ValueError("Referee note cannot be empty on upsert")
            doc.entries.append((mid, note))
        doc.write(p)
        return {"path": "referee_notes.txt", "op": op, "id_partido": mid}

    if kind == "penalty_result":
        p = root / "penalty_results.txt"
        doc = PenaltyResultsFile.read(p) if p.exists() else PenaltyResultsFile()
        mid = str(intent["id_partido"]).strip()
        op = str(intent.get("op") or "upsert")
        doc.entries = [e for e in doc.entries if e.id_partido != mid]
        if op == "upsert":
            pl = int(intent["penales_local"])
            pv = int(intent["penales_visitante"])
            if pl == pv:
                raise ValueError("Penalty shootout scores cannot be equal")
            gl_raw = intent.get("goles_local")
            gv_raw = intent.get("goles_visitante")
            doc.entries.append(
                PenaltyResultEntry(
                    id_partido=mid,
                    goles_local=None if gl_raw in (None, "") else float(gl_raw),
                    goles_visitante=None if gv_raw in (None, "") else float(gv_raw),
                    penales_local=pl,
                    penales_visitante=pv,
                )
            )
        doc.write(p)
        return {"path": "penalty_results.txt", "op": op, "id_partido": mid}

    if kind == "sanction":
        p = root / "sanctions.txt"
        doc = SanctionsFile.read(p) if p.exists() else SanctionsFile()
        op = str(intent.get("op") or "upsert")
        cn = str(intent["competicion_nombre"]).strip()
        ct = str(intent["competicion_temporada"]).strip()
        eq = str(intent["equipo"]).strip()
        doc.entries = [
            e
            for e in doc.entries
            if not (e.competicion_nombre == cn and e.competicion_temporada == ct and e.equipo == eq)
        ]
        if op == "upsert":
            doc.entries.append(
                SanctionEntry(
                    competicion_nombre=cn,
                    competicion_temporada=ct,
                    equipo=eq,
                    puntos_deducidos=float(intent["puntos_deducidos"]),
                    motivo=str(intent.get("motivo") or ".").strip() or ".",
                )
            )
        doc.write(p)
        return {"path": "sanctions.txt", "op": op, "equipo": eq}

    if kind == "cancelled_match":
        p = root / "cancelled_matches.txt"
        doc = CancelledMatchesFile.read(p) if p.exists() else CancelledMatchesFile()
        op = str(intent.get("op") or "add_id")
        if op in ("add_id", "delete_id"):
            mid = str(intent["id_partido"]).strip()
            doc.items = [
                it for it in doc.items if not (isinstance(it, str) and it.strip() == mid)
            ]
            if op == "add_id":
                doc.items.append(mid)
            doc.write(p)
            return {"path": "cancelled_matches.txt", "op": op, "id_partido": mid}
        if op in ("add_rule", "delete_rule"):
            club = str(intent["club"]).strip()
            comp = str(intent["competicion"]).strip()
            j = int(intent["jornada_inicio"])
            doc.items = [
                it
                for it in doc.items
                if not (
                    isinstance(it, CancelledMatchRule)
                    and it.club == club
                    and it.competicion == comp
                    and it.jornada_inicio == j
                )
            ]
            if op == "add_rule":
                doc.items.append(CancelledMatchRule(club=club, competicion=comp, jornada_inicio=j))
            doc.write(p)
            return {"path": "cancelled_matches.txt", "op": op, "club": club, "competicion": comp}
        raise ValueError(f"Unsupported cancelled_match op: {op!r}")

    if kind == "cancelled_competition":
        p = root / "cancelled_competitions.txt"
        doc = CancelledCompetitionsFile.read(p) if p.exists() else CancelledCompetitionsFile()
        cid = str(intent["competicion_id"]).strip()
        op = str(intent.get("op") or "add")
        doc.lines = [ln for ln in doc.lines if ln.strip() != cid]
        if op == "add":
            doc.lines.append(cid)
        doc.write(p)
        return {"path": "cancelled_competitions.txt", "op": op, "competicion_id": cid}

    if kind == "match_override":
        mid = str(intent["id_partido"]).strip()
        rel = f"overrides/matches/{mid}.json"
        if not is_allowed_admin_path(rel):
            raise ValueError(f"Invalid match override path: {rel}")
        p = root / rel
        op = str(intent.get("op") or "upsert")
        if op == "delete":
            if p.exists():
                p.unlink()
            return {"path": rel, "op": "delete", "id_partido": mid}
        obj = MatchOverride.model_validate(intent["payload"])
        if str(obj.id_partido) != mid:
            raise ValueError("Payload id_partido does not match target match ID")
        _write_text_preserve(
            p, json.dumps(obj.model_dump(by_alias=True, exclude_none=True), ensure_ascii=False, indent=2) + "\n"
        )
        return {"path": rel, "op": "upsert", "id_partido": mid}

    if kind == "manual_match":
        mid = str(intent["id_partido"]).strip()
        rel = f"overrides/manual_matches/{mid}.json"
        if not is_allowed_admin_path(rel):
            raise ValueError(f"Invalid manual match path (ID must be >= 900000000): {rel}")
        p = root / rel
        op = str(intent.get("op") or "upsert")
        if op == "delete":
            if p.exists():
                p.unlink()
            return {"path": rel, "op": "delete", "id_partido": mid}
        obj = ManualMatch.model_validate(intent["payload"])
        if str(obj.id_partido) != mid:
            raise ValueError("Payload id_partido does not match target manual match ID")
        _write_text_preserve(
            p, json.dumps(obj.model_dump(by_alias=True, exclude_none=True), ensure_ascii=False, indent=2) + "\n"
        )
        return {"path": rel, "op": "upsert", "id_partido": mid}

    raise ValueError(f"Unknown intent kind: {kind!r}")


def preview_withdrawal_placeholders(
    root_dir: Path,
    db_path: Path,
    *,
    club: str,
    competicion: str,
    jornada_inicio: int,
) -> dict[str, Any]:
    """Simulate adding a withdrawal rule in memory and report affected matches + placeholders."""
    dicts = load_dictionaries(root_dir)
    ov = load_overrides(root_dir / "overrides")
    with Database(db_path, read_only=True) as db:
        raw_matches = list(db.iter_matches(order_by_cache_ord=True))

    norm = normalize_raw_matches(raw_matches, dicts)
    patched = apply_overrides_to_matches(norm, ov)

    before_df = build_partidos_df(patched, dicts)
    before_by_id = {str(p["id_partido"]): p for p in before_df if p.get("id_partido") is not None}

    # Add the candidate rule in memory using exact loaders.py conversion rules (without mutating disk)
    club_raw = club.strip()
    comp_raw = competicion.strip()
    club_conv = dicts.mapa_conversiones.get(normalize_for_join(club_raw) or "", club_raw)
    comp_conv = dicts.mapa_conversiones.get(normalize_for_join(comp_raw) or "", comp_raw)
    rule = CancelledMatchRule(club=club_conv, competicion=comp_conv, jornada_inicio=int(jornada_inicio))
    dicts_after = dataclasses.replace(
        dicts, cancelled_matches_rules=[*dicts.cancelled_matches_rules, rule]
    )
    after_df = build_partidos_df(patched, dicts_after)

    newly_cancelled: list[dict[str, Any]] = []
    generated_placeholders: list[dict[str, Any]] = []

    for p in after_df:
        mid = str(p.get("id_partido") or "")
        prev = before_by_id.get(mid)
        summary = {
            "id_partido": mid,
            "competicion": f"{p.get('competicion_nombre') or ''} {p.get('competicion_temporada') or ''}".strip(),
            "jornada": str(p.get("jornada") or ""),
            "local": p.get("local"),
            "visitante": p.get("visitante"),
            "es_cancelado": bool(p.get("es_cancelado")),
            "es_retirado": bool(p.get("es_retirado")),
        }
        if prev is None:
            generated_placeholders.append(summary)
        elif (not prev.get("es_cancelado") and p.get("es_cancelado")) or (
            not prev.get("es_retirado") and p.get("es_retirado")
        ):
            newly_cancelled.append(summary)

    return {
        "rule": {"club": rule.club, "competicion": rule.competicion, "jornada_inicio": rule.jornada_inicio},
        "newly_cancelled_count": len(newly_cancelled),
        "generated_placeholders_count": len(generated_placeholders),
        "newly_cancelled": newly_cancelled,
        "generated_placeholders": generated_placeholders,
    }
