"""5-level event ID resolution cascade for goals, cards, and penalties."""
from __future__ import annotations

from collections import defaultdict
from typing import Any

from ..dictionaries import Dictionaries
from ..text.names import reordenar_nombre_idempotente, str_squish
from ..text.slug import generar_id_seguro


def _norm_dorsal(val: Any) -> float | None:
    if val is None or val == "":
        return None
    try:
        return float(val)
    except (TypeError, ValueError):
        return None


class EventIdResolver:
    """Precomputed 4-table lookup + slug fallback for resolving player IDs on events."""

    def __init__(self, apariciones: list[dict[str, Any]], dicts: Dictionaries) -> None:
        self._mapa_lat = dicts.mapa_nombres_latinos
        # Name alias lookup from conversions.txt (supports both raw "Surname First" and reordered "First Surname")
        self._conv_name: dict[str, str] = {}
        for src_raw, dst_raw in (dicts.mapa_conversiones or {}).items():
            s_raw = str_squish(src_raw).lower()
            d_raw = str_squish(dst_raw)
            if not s_raw or not d_raw:
                continue
            d_reord = str_squish(reordenar_nombre_idempotente(d_raw))
            s_reord = str_squish(reordenar_nombre_idempotente(s_raw)).lower()
            if s_raw != d_reord.lower():
                self._conv_name.setdefault(s_raw, d_reord)
            if s_reord and s_reord != d_reord.lower():
                self._conv_name.setdefault(s_reord, d_reord)

        # 1. id_mapping: (nombre_key, equipo_key) -> canonical_id (only if unique)
        by_nm_eq: dict[tuple[str, str], set[str]] = defaultdict(set)
        # 2. id_mapping_dorsal: (id_partido, equipo_key, dorsal) -> distinct IDs in appearance order
        by_p_eq_dorsal: dict[tuple[str, str, float], list[str]] = defaultdict(list)
        # 3. id_mapping_partido_nombre: (id_partido, nombre_key) -> unique ID
        by_p_nm: dict[tuple[str, str], set[str]] = defaultdict(set)
        # 4. id_mapping_partido_dorsal: (id_partido, dorsal) -> unique ID
        by_p_dorsal: dict[tuple[str, float], set[str]] = defaultdict(set)

        for ap in apariciones:
            pid = str(ap["id"])
            mid = ap.get("id_partido")
            nm_key = str_squish(str(ap["nombre"])) if ap.get("nombre") is not None else ""
            eq_key = str_squish(str(ap["equipo"])) if ap.get("equipo") is not None else ""
            dorsal = _norm_dorsal(ap.get("dorsal"))

            if nm_key and eq_key:
                by_nm_eq[(nm_key, eq_key)].add(pid)
            if mid is not None and eq_key and dorsal is not None:
                lst = by_p_eq_dorsal[(mid, eq_key, dorsal)]
                if pid not in lst:
                    lst.append(pid)
            if mid is not None and nm_key:
                by_p_nm[(mid, nm_key)].add(pid)
            if mid is not None and dorsal is not None:
                by_p_dorsal[(mid, dorsal)].add(pid)

        self.id_mapping: dict[tuple[str, str], str] = {
            k: next(iter(v)) for k, v in by_nm_eq.items() if len(v) == 1
        }
        self.id_mapping_dorsal: dict[tuple[str, str, float], list[str]] = dict(by_p_eq_dorsal)
        self.id_mapping_partido_nombre: dict[tuple[str, str], str] = {
            k: next(iter(v)) for k, v in by_p_nm.items() if len(v) == 1
        }
        self.id_mapping_partido_dorsal: dict[tuple[str, float], str] = {
            k: next(iter(v)) for k, v in by_p_dorsal.items() if len(v) == 1
        }

    def resolve_events(
        self,
        events: list[dict[str, Any]],
        *,
        team_col: str,
    ) -> list[dict[str, Any]]:
        """Resolve `id` on goals/cards/penalties with a strict 1:1 row mapping.

        Never duplicates an event row even if two players share a shirt number in
        a malformed match sheet; when the dorsal lookup is ambiguous, prefers
        match-name (`c3`) or slug match (`c5`) before falling back to the first ID.
        """
        out: list[dict[str, Any]] = []
        for ev in events:
            jug = ev.get("jugadora")
            eq_val = ev.get(team_col)
            mid = ev.get("id_partido")
            dorsal = _norm_dorsal(ev.get("dorsal"))

            nm_key = str_squish(str(jug)) if jug is not None else ""
            eq_key = str_squish(str(eq_val)) if eq_val is not None else ""
            if (
                nm_key
                and nm_key.lower() in self._conv_name
                and (nm_key, eq_key) not in self.id_mapping
                and (mid, nm_key) not in self.id_mapping_partido_nombre
            ):
                nm_key = self._conv_name[nm_key.lower()]
                jug = nm_key

            c1 = self.id_mapping.get((nm_key, eq_key)) if (nm_key and eq_key) else None
            c2_list = (
                self.id_mapping_dorsal.get((mid, eq_key, dorsal))
                if (mid is not None and eq_key and dorsal is not None)
                else None
            )
            c3 = self.id_mapping_partido_nombre.get((mid, nm_key)) if (mid is not None and nm_key) else None
            c4 = self.id_mapping_partido_dorsal.get((mid, dorsal)) if (mid is not None and dorsal is not None) else None
            c5 = generar_id_seguro(jug, self._mapa_lat) if jug is not None else None

            if c1:
                resolved_id: str | None = c1
            elif c2_list and len(c2_list) == 1:
                resolved_id = c2_list[0]
            elif c2_list and len(c2_list) > 1:
                # Ambiguous dorsal within same (match, team): disambiguate by c3 or slug match
                if c3:
                    resolved_id = c3
                elif c5:
                    slug_match = next(
                        (cid for cid in c2_list if cid == c5 or cid.startswith(f"{c5}_")),
                        None,
                    )
                    resolved_id = slug_match or c2_list[0]
                else:
                    resolved_id = c2_list[0]
            else:
                resolved_id = c3 or c4 or c5

            rec = dict(ev)
            rec.pop("id_jugadora", None)
            rec["id"] = resolved_id
            out.append(rec)
        return out


def resolve_event_ids(
    events: list[dict[str, Any]],
    apariciones: list[dict[str, Any]],
    *,
    team_col: str,
    dicts: Dictionaries,
) -> list[dict[str, Any]]:
    resolver = EventIdResolver(apariciones, dicts)
    return resolver.resolve_events(events, team_col=team_col)
