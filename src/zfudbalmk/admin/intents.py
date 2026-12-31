"""Whitelist validation, intent-based mutation engine, and withdrawal placeholder preview."""

from __future__ import annotations

import dataclasses
import json
import re
from pathlib import Path
from typing import Any

from ..db import Database
from ..dictionaries import (
    VALID_HEALTH_IGNORE_KINDS,
    VALID_PERSON_LINK_PAIR_TYPES,
    CancelledCompetitionsFile,
    CancelledMatchesFile,
    ClassificationStylesFile,
    ClubContinuityFile,
    ConversionsFile,
    EntityCorrectionsFile,
    GradoviFile,
    HealthIgnoredFile,
    NameCorrectionsFile,
    OfficialResultsFile,
    PenaltyResultsFile,
    PersonLinksExcludeFile,
    RangosIdsFile,
    RefereeNotesFile,
    SanctionsFile,
    StadiumCoordsFile,
    load_dictionaries,
)
from ..dictionaries.models import (
    CancelledMatchRule,
    HealthIgnoredEntry,
    OfficialResultEntry,
    PenaltyResultEntry,
    RefereeNoteEntry,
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
        "conversions.txt",
        "name_corrections.txt",
        "entity_corrections.txt",
        "rangos_ids.txt",
        "person_links_exclude.txt",
        "gradovi.txt",
        "club_continuity.txt",
        "classification_styles.txt",
        "stadium_coords.txt",
        "health_ignored.txt",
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
        doc.entries = [e for e in doc.entries if e.id_partido != mid]
        if op == "upsert":
            note = str(intent.get("note") or "").strip()
            if not note:
                raise ValueError("Referee note cannot be empty on upsert")
            doc.entries.append(
                RefereeNoteEntry(
                    id_partido=mid,
                    mk=note,
                    sq=str(intent.get("note_sq") or "").strip(),
                    es=str(intent.get("note_es") or "").strip(),
                    en=str(intent.get("note_en") or "").strip(),
                )
            )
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

    if kind == "conversion":
        p = root / "conversions.txt"
        doc = ConversionsFile.read(p) if p.exists() else ConversionsFile()
        orig = str(intent["original"]).strip()
        if not orig:
            raise ValueError("Conversion original cannot be empty")
        op = str(intent.get("op") or "upsert")
        if op == "delete":
            doc.entries = [(o, c) for o, c in doc.entries if o != orig]
        elif op == "upsert":
            corr = str(intent["corregido"]).strip()
            if not corr:
                raise ValueError("Conversion corregido cannot be empty")
            updated = False
            new_entries: list[tuple[str, str]] = []
            for o, c in doc.entries:
                if o == orig:
                    if not updated:
                        new_entries.append((orig, corr))
                        updated = True
                else:
                    new_entries.append((o, c))
            if not updated:
                new_entries.append((orig, corr))
            doc.entries = new_entries
        else:
            raise ValueError(f"Unsupported conversion op: {op!r}")
        doc.write(p)
        return {"path": "conversions.txt", "op": op, "original": orig}

    if kind in ("name_correction", "entity_correction"):
        is_entity = kind == "entity_correction"
        fname = "entity_corrections.txt" if is_entity else "name_corrections.txt"
        cls = EntityCorrectionsFile if is_entity else NameCorrectionsFile
        p = root / fname
        doc = cls.read(p) if p.exists() else cls()
        mk = str(intent["original_mk"]).strip()
        if not mk:
            raise ValueError("original_mk cannot be empty")
        op = str(intent.get("op") or "upsert")
        if op == "delete":
            doc.entries = [row for row in doc.entries if row[0] != mk]
        elif op == "upsert":
            sq = str(intent["latin_sq"]).strip()
            es = str(intent["latin_es"]).strip()
            en = str(intent["latin_en"]).strip()
            if not sq or not es or not en:
                raise ValueError("latin_sq, latin_es and latin_en are required")
            updated = False
            new_rows: list[tuple[str, str, str, str]] = []
            for row in doc.entries:
                if row[0] == mk:
                    if not updated:
                        new_rows.append((mk, sq, es, en))
                        updated = True
                else:
                    new_rows.append(row)
            if not updated:
                new_rows.append((mk, sq, es, en))
            doc.entries = new_rows
        else:
            raise ValueError(f"Unsupported {kind} op: {op!r}")
        doc.write(p)
        return {"path": fname, "op": op, "original_mk": mk}

    if kind == "id_range":
        p = root / "rangos_ids.txt"
        doc = RangosIdsFile.read(p) if p.exists() else RangosIdsFile()
        op = str(intent.get("op") or "add_range")
        start = int(intent["start"])
        end = int(intent["end"])
        if start <= 0 or end <= 0 or start > end:
            raise ValueError("Invalid ID range (must satisfy 0 < start <= end)")
        if op == "delete_range":
            doc.items = [it for it in doc.items if not (isinstance(it, tuple) and it == (start, end))]
        elif op == "add_range":
            comment = str(intent.get("comment") or "").strip()
            if not any(isinstance(it, tuple) and it == (start, end) for it in doc.items):
                if comment:
                    doc.items.append(f"# {comment.lstrip('#').strip()}")
                doc.items.append((start, end))
        else:
            raise ValueError(f"Unsupported id_range op: {op!r}")
        doc.write(p)
        return {"path": "rangos_ids.txt", "op": op, "start": start, "end": end}

    if kind == "person_link_exclude":
        p = root / "person_links_exclude.txt"
        doc = PersonLinksExcludeFile.read(p) if p.exists() else PersonLinksExcludeFile(items=["nombre_mk,pair_type"])
        nm = str(intent["nombre_mk"]).strip()
        pt = str(intent.get("pair_type") or "all").strip().lower()
        if not nm:
            raise ValueError("nombre_mk cannot be empty")
        if pt not in VALID_PERSON_LINK_PAIR_TYPES:
            raise ValueError(f"Invalid pair_type: {pt!r}")
        op = str(intent.get("op") or "upsert")
        doc.items = [it for it in doc.items if not (isinstance(it, tuple) and it == (nm, pt))]
        if op == "upsert":
            if not doc.items:
                doc.items.append("nombre_mk,pair_type")
            doc.items.append((nm, pt))
        elif op != "delete":
            raise ValueError(f"Unsupported person_link_exclude op: {op!r}")
        doc.write(p)
        return {"path": "person_links_exclude.txt", "op": op, "nombre_mk": nm, "pair_type": pt}

    if kind == "gradovi":
        p = root / "gradovi.txt"
        doc = GradoviFile.read(p) if p.exists() else GradoviFile()
        mk = str(intent["mk"]).strip()
        if not mk:
            raise ValueError("mk city name cannot be empty")
        op = str(intent.get("op") or "upsert")
        if op == "delete":
            doc.entries = [r for r in doc.entries if r[0] != mk]
        elif op == "upsert":
            sq = str(intent["sq"]).strip()
            es = str(intent["es"]).strip()
            en = str(intent["en"]).strip()
            if not sq or not es or not en:
                raise ValueError("sq, es and en city names are required")
            updated = False
            new_rows: list[tuple[str, str, str, str]] = []
            for r in doc.entries:
                if r[0] == mk:
                    if not updated:
                        new_rows.append((mk, sq, es, en))
                        updated = True
                else:
                    new_rows.append(r)
            if not updated:
                new_rows.append((mk, sq, es, en))
            doc.entries = new_rows
        else:
            raise ValueError(f"Unsupported gradovi op: {op!r}")
        doc.write(p)
        return {"path": "gradovi.txt", "op": op, "mk": mk}

    if kind == "club_continuity":
        p = root / "club_continuity.txt"
        doc = ClubContinuityFile.read(p) if p.exists() else ClubContinuityFile()
        old_nm = str(intent["old_name"]).strip()
        if not old_nm:
            raise ValueError("old_name cannot be empty")
        op = str(intent.get("op") or "upsert")
        if op == "delete":
            doc.entries = [r for r in doc.entries if r[0] != old_nm]
        elif op == "upsert":
            new_nm = str(intent["new_name"]).strip()
            s_from = str(intent["season_from"]).strip()
            if not new_nm or not s_from:
                raise ValueError("new_name and season_from are required")
            updated = False
            new_rows_c: list[tuple[str, str, str]] = []
            for r in doc.entries:
                if r[0] == old_nm:
                    if not updated:
                        new_rows_c.append((old_nm, new_nm, s_from))
                        updated = True
                else:
                    new_rows_c.append(r)
            if not updated:
                new_rows_c.append((old_nm, new_nm, s_from))
            doc.entries = new_rows_c
        else:
            raise ValueError(f"Unsupported club_continuity op: {op!r}")
        doc.write(p)
        return {"path": "club_continuity.txt", "op": op, "old_name": old_nm}

    if kind == "classification_style":
        p = root / "classification_styles.txt"
        doc = ClassificationStylesFile.read(p) if p.exists() else ClassificationStylesFile()
        comp_key = str(intent["competicion"]).strip()
        pos = int(intent["puesto"])
        if not comp_key or pos < 1:
            raise ValueError("competicion and positive puesto are required")
        op = str(intent.get("op") or "upsert")
        found_sec = False
        new_secs: list[tuple[str, list[tuple[int, str, str]]]] = []
        for sk, rules in doc.sections:
            if sk == comp_key:
                found_sec = True
                filtered = [r for r in rules if r[0] != pos]
                if op == "upsert":
                    color = str(intent["color"]).strip()
                    tkey = str(intent["texto_key"]).strip()
                    if not color or not tkey:
                        raise ValueError("color and texto_key are required")
                    filtered.append((pos, color, tkey))
                if filtered:
                    new_secs.append((sk, sorted(filtered, key=lambda r: r[0])))
            else:
                new_secs.append((sk, rules))
        if not found_sec and op == "upsert":
            color = str(intent["color"]).strip()
            tkey = str(intent["texto_key"]).strip()
            if not color or not tkey:
                raise ValueError("color and texto_key are required")
            new_secs.append((comp_key, [(pos, color, tkey)]))
        doc.sections = new_secs
        doc.write(p)
        return {"path": "classification_styles.txt", "op": op, "competicion": comp_key, "puesto": pos}

    if kind == "stadium_coord":
        p = root / "stadium_coords.txt"
        doc = StadiumCoordsFile.read(p) if p.exists() else StadiumCoordsFile()
        est_mk = str(intent["estadio_mk"]).strip()
        if not est_mk:
            raise ValueError("estadio_mk cannot be empty")
        op = str(intent.get("op") or "upsert")
        if op == "delete":
            doc.entries = [r for r in doc.entries if r[0] != est_mk]
        elif op == "upsert":
            lat = float(intent["lat"])
            lng = float(intent["lng"])
            if not (-90.0 <= lat <= 90.0 and -180.0 <= lng <= 180.0):
                raise ValueError("Coordinates out of range (lat in [-90, 90], lng in [-180, 180])")
            updated = False
            new_rows_sc: list[tuple[str, float, float]] = []
            for r in doc.entries:
                if r[0] == est_mk:
                    if not updated:
                        new_rows_sc.append((est_mk, lat, lng))
                        updated = True
                else:
                    new_rows_sc.append(r)
            if not updated:
                new_rows_sc.append((est_mk, lat, lng))
            doc.entries = new_rows_sc
        else:
            raise ValueError(f"Unsupported stadium_coord op: {op!r}")
        doc.write(p)
        return {"path": "stadium_coords.txt", "op": op, "estadio_mk": est_mk}

    if kind == "health_ignored":
        p = root / "health_ignored.txt"
        doc = HealthIgnoredFile.read(p) if p.exists() else HealthIgnoredFile()
        mid = str(intent["id_partido"]).strip()
        if not mid:
            raise ValueError("id_partido cannot be empty")
        ign_kind = str(intent.get("ignore_kind") or intent.get("anomaly_kind") or "cards").strip().lower()
        if ign_kind not in VALID_HEALTH_IGNORE_KINDS:
            raise ValueError(f"Invalid health_ignored kind: {ign_kind!r}")
        op = str(intent.get("op") or "upsert")
        doc.entries = [e for e in doc.entries if not (e.id_partido == mid and e.kind == ign_kind)]
        if op == "upsert":
            reason = str(intent.get("reason") or "").strip() or "Pos-partido"
            doc.entries.append(HealthIgnoredEntry(id_partido=mid, kind=ign_kind, reason=reason))
        elif op != "delete":
            raise ValueError(f"Unsupported health_ignored op: {op!r}")
        doc.write(p)
        return {"path": "health_ignored.txt", "op": op, "id_partido": mid, "kind": ign_kind}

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
