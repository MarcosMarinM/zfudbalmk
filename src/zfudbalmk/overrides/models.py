"""Pydantic v2 models for declarative match overrides and manual matches."""
from __future__ import annotations

import re
from typing import Literal

from pydantic import BaseModel, ConfigDict, Field, model_validator

from ..text.minutes import (
    AFTER_MATCH_MINUTE,
    BEFORE_MATCH_MINUTE,
    HALF_TIME_MINUTE,
    PENALTY_SHOOTOUT_MINUTE,
)

Side = Literal["L", "V"]
GoalType = Literal["Normal", "Penal", "Autogol"]
CardType = Literal["Amarilla", "Roja", "Doble Amarilla"]
LineupRole = Literal["Titular", "Suplente"]
PenaltyOutcome = Literal["Gol", "Fallado"]

_RE_MINUTE_TEXT = re.compile(r"^(\d{1,3})(?:\+(\d{1,2}))?$")


def parse_override_minute(value: str | int | None, *, allow_after_match: bool = False) -> int | None:
    """Convert override minute ('90+2', 34, or 'BM'/'DB'/'DPS'/'AM' for cards) into integer encoding."""
    if value is None:
        return None
    if isinstance(value, int) and not isinstance(value, bool):
        return value
    s = str(value).strip().rstrip("'")
    if not s:
        return None
    if allow_after_match:
        up = s.upper()
        if up == "BM":
            return BEFORE_MATCH_MINUTE
        if up in ("DB", "HT"):
            return HALF_TIME_MINUTE
        if up in ("DPS", "PSO"):
            return PENALTY_SHOOTOUT_MINUTE
        if up == "AM":
            return AFTER_MATCH_MINUTE
    m = _RE_MINUTE_TEXT.match(s)
    if not m:
        hint = "'34', '90+2', 'BM', 'DB', 'DPS', or 'AM'" if allow_after_match else "'34' or '90+2'"
        raise ValueError(f"Invalid minute format: {value!r} (expected e.g. {hint})")
    base, added = m.group(1), m.group(2)
    if added is not None:
        return int(f"{base}{added}")
    return int(base)


class _StrictModel(BaseModel):
    model_config = ConfigDict(extra="forbid", populate_by_name=True)


class MatchFieldsPatch(_StrictModel):
    fecha: str | None = Field(None, pattern=r"^\d{2}\.\d{2}\.\d{4}$")
    hora: str | None = Field(None, pattern=r"^\d{1,2}:\d{2}(?::\d{2})?$")
    estadio: str | None = None
    local: str | None = None
    visitante: str | None = None
    jornada: str | None = None
    competicion_nombre: str | None = None
    competicion_temporada: str | None = None
    es_programado: bool | None = None
    es_cancelado: bool | None = None


class ScorePatch(_StrictModel):
    goles_local: int | None = Field(None, ge=0)
    goles_visitante: int | None = Field(None, ge=0)
    penales_local: int | None = Field(None, ge=0)
    penales_visitante: int | None = Field(None, ge=0)


class GoalItem(_StrictModel):
    side: Side
    jugadora: str = Field(min_length=1)
    minuto: str | int | None = None
    dorsal: int | None = Field(None, ge=0)
    tipo: GoalType = "Normal"
    equipo_jugadora: str | None = None
    equipo_acreditado: str | None = None

    @model_validator(mode="after")
    def _check_minute(self) -> GoalItem:
        if self.minuto is not None:
            parse_override_minute(self.minuto)
        return self


class GoalKey(_StrictModel):
    side: Side
    dorsal: int | None = None
    minuto: str | int | None = None
    jugadora: str | None = None

    @model_validator(mode="after")
    def _check_minute(self) -> GoalKey:
        if self.minuto is not None:
            parse_override_minute(self.minuto)
        return self


class GoalUpdate(_StrictModel):
    side: Side
    dorsal: int | None = None
    minuto: str | int | None = None
    jugadora: str | None = None
    new_jugadora: str | None = None
    new_minuto: str | int | None = None
    new_dorsal: int | None = Field(None, ge=0)
    new_tipo: GoalType | None = None

    @model_validator(mode="after")
    def _check_minutes(self) -> GoalUpdate:
        if self.minuto is not None:
            parse_override_minute(self.minuto)
        if self.new_minuto is not None:
            parse_override_minute(self.new_minuto)
        return self


class GoalsOverride(_StrictModel):
    mode: Literal["replace", "patch"]
    items: list[GoalItem] | None = None
    add: list[GoalItem] = Field(default_factory=list)
    remove: list[GoalKey] = Field(default_factory=list)
    update: list[GoalUpdate] = Field(default_factory=list)

    @model_validator(mode="after")
    def _check_mode(self) -> GoalsOverride:
        if self.mode == "replace" and self.items is None:
            raise ValueError("mode='replace' requires 'items'")
        if self.mode == "patch" and self.items is not None:
            raise ValueError("mode='patch' does not accept 'items'; use add/remove/update")
        return self


class CardItem(_StrictModel):
    side: Side
    jugadora: str = Field(min_length=1)
    minuto: str | int | None = None
    dorsal: int | None = Field(None, ge=0)
    tipo: CardType
    equipo: str | None = None

    @model_validator(mode="after")
    def _check_minute(self) -> CardItem:
        if self.minuto is not None:
            parse_override_minute(self.minuto, allow_after_match=True)
        return self


class CardKey(_StrictModel):
    side: Side
    dorsal: int | None = None
    minuto: str | int | None = None
    jugadora: str | None = None
    tipo: CardType | None = None

    @model_validator(mode="after")
    def _check_minute(self) -> CardKey:
        if self.minuto is not None:
            parse_override_minute(self.minuto, allow_after_match=True)
        return self


class CardUpdate(_StrictModel):
    side: Side
    dorsal: int | None = None
    minuto: str | int | None = None
    jugadora: str | None = None
    new_jugadora: str | None = None
    new_minuto: str | int | None = None
    new_dorsal: int | None = Field(None, ge=0)
    new_tipo: CardType | None = None

    @model_validator(mode="after")
    def _check_minutes(self) -> CardUpdate:
        if self.minuto is not None:
            parse_override_minute(self.minuto, allow_after_match=True)
        if self.new_minuto is not None:
            parse_override_minute(self.new_minuto, allow_after_match=True)
        return self


class CardsOverride(_StrictModel):
    mode: Literal["replace", "patch"]
    items: list[CardItem] | None = None
    add: list[CardItem] = Field(default_factory=list)
    remove: list[CardKey] = Field(default_factory=list)
    update: list[CardUpdate] = Field(default_factory=list)

    @model_validator(mode="after")
    def _check_mode(self) -> CardsOverride:
        if self.mode == "replace" and self.items is None:
            raise ValueError("mode='replace' requires 'items'")
        if self.mode == "patch" and self.items is not None:
            raise ValueError("mode='patch' does not accept 'items'; use add/remove/update")
        return self


class LineupItem(_StrictModel):
    side: Side
    nombre: str = Field(min_length=1)
    dorsal: int | None = Field(None, ge=0)
    rol: LineupRole = "Titular"
    es_portera: bool = False
    es_capitana: bool = False
    id: str | None = None


class LineupKey(_StrictModel):
    side: Side
    dorsal: int | None = None
    nombre: str | None = None


class LineupUpdate(_StrictModel):
    side: Side
    dorsal: int | None = None
    nombre: str | None = None
    new_nombre: str | None = None
    new_dorsal: int | None = Field(None, ge=0)
    rol: LineupRole | None = None
    es_portera: bool | None = None
    es_capitana: bool | None = None


class LineupsOverride(_StrictModel):
    mode: Literal["replace", "patch"]
    items: list[LineupItem] | None = None
    add: list[LineupItem] = Field(default_factory=list)
    remove: list[LineupKey] = Field(default_factory=list)
    update: list[LineupUpdate] = Field(default_factory=list)

    @model_validator(mode="after")
    def _check_mode(self) -> LineupsOverride:
        if self.mode == "replace" and self.items is None:
            raise ValueError("mode='replace' requires 'items'")
        if self.mode == "patch" and self.items is not None:
            raise ValueError("mode='patch' does not accept 'items'; use add/remove/update")
        return self


class SubstitutionItem(_StrictModel):
    side: Side
    minuto: str | int | None = None
    sale_dorsal: int | None = Field(None, ge=0)
    sale_nombre: str | None = None
    entra_dorsal: int | None = Field(None, ge=0)
    entra_nombre: str | None = None

    @model_validator(mode="after")
    def _check_minute(self) -> SubstitutionItem:
        if self.minuto is not None:
            parse_override_minute(self.minuto)
        return self


class SubstitutionKey(_StrictModel):
    side: Side
    minuto: str | int | None = None
    sale_dorsal: int | None = None
    entra_dorsal: int | None = None

    @model_validator(mode="after")
    def _check_minute(self) -> SubstitutionKey:
        if self.minuto is not None:
            parse_override_minute(self.minuto)
        return self


class SubstitutionsOverride(_StrictModel):
    mode: Literal["replace", "patch"]
    items: list[SubstitutionItem] | None = None
    add: list[SubstitutionItem] = Field(default_factory=list)
    remove: list[SubstitutionKey] = Field(default_factory=list)

    @model_validator(mode="after")
    def _check_mode(self) -> SubstitutionsOverride:
        if self.mode == "replace" and self.items is None:
            raise ValueError("mode='replace' requires 'items'")
        if self.mode == "patch" and self.items is not None:
            raise ValueError("mode='patch' does not accept 'items'; use add/remove")
        return self


class DelegationItem(_StrictModel):
    rol: str = Field(min_length=1)
    nombre: str = Field(min_length=1)
    ciudad: str | None = None


class RefereesPatch(_StrictModel):
    arbitro_principal_nombre: str | None = None
    arbitro_asist_1_nombre: str | None = None
    arbitro_asist_2_nombre: str | None = None
    arbitro_asist_4_nombre: str | None = None
    delegado_nombre: str | None = None
    kontrolor: str | None = None
    var_1_nombre: str | None = None
    var_2_nombre: str | None = None
    var_3_nombre: str | None = None
    oficiales_delegacion: list[DelegationItem] | None = None


class StaffItem(_StrictModel):
    side: Side
    rol: str = Field(min_length=1)
    nombre: str = Field(min_length=1)


class StaffKey(_StrictModel):
    side: Side
    rol: str | None = None
    nombre: str | None = None


class StaffOverride(_StrictModel):
    mode: Literal["replace", "patch"]
    items: list[StaffItem] | None = None
    add: list[StaffItem] = Field(default_factory=list)
    remove: list[StaffKey] = Field(default_factory=list)

    @model_validator(mode="after")
    def _check_mode(self) -> StaffOverride:
        if self.mode == "replace" and self.items is None:
            raise ValueError("mode='replace' requires 'items'")
        if self.mode == "patch" and self.items is not None:
            raise ValueError("mode='patch' does not accept 'items'; use add/remove")
        return self


class PenaltyShootoutItem(_StrictModel):
    side: Side
    jugadora: str = Field(min_length=1)
    dorsal: int | None = Field(None, ge=0)
    resultado: PenaltyOutcome = "Gol"
    equipo: str | None = None


class PenaltyShootoutOverride(_StrictModel):
    mode: Literal["replace"] = "replace"
    items: list[PenaltyShootoutItem] = Field(default_factory=list)


class MatchOverride(_StrictModel):
    """Declarative patch for an existing match report in overrides/matches/<id>.json."""

    schema_version: Literal[1] = Field(1, alias="schema")
    id_partido: int = Field(ge=1)
    reason: str = Field(min_length=1)
    source: str | None = None
    base_payload_hash: str | None = None
    updated_at: str | None = None
    match: MatchFieldsPatch | None = None
    score: ScorePatch | None = None
    goals: GoalsOverride | None = None
    cards: CardsOverride | None = None
    lineups: LineupsOverride | None = None
    substitutions: SubstitutionsOverride | None = None
    referees: RefereesPatch | None = None
    staff: StaffOverride | None = None
    penalties: PenaltyShootoutOverride | None = None


class ManualMatch(_StrictModel):
    """Manually authored match report in overrides/manual_matches/<id>.json (ID >= 900000000)."""

    schema_version: Literal[1] = Field(1, alias="schema")
    id_partido: int = Field(ge=900_000_000)
    reason: str = Field(min_length=1)
    source: str | None = None
    updated_at: str | None = None
    competicion_nombre: str = Field(min_length=1)
    competicion_temporada: str = Field(min_length=1)
    jornada: str = Field(min_length=1)
    fecha: str | None = Field(None, pattern=r"^\d{2}\.\d{2}\.\d{4}$")
    hora: str | None = Field(None, pattern=r"^\d{1,2}:\d{2}(?::\d{2})?$")
    estadio: str | None = None
    local: str = Field(min_length=1)
    visitante: str = Field(min_length=1)
    goles_local: int | None = Field(None, ge=0)
    goles_visitante: int | None = Field(None, ge=0)
    penales_local: int | None = Field(None, ge=0)
    penales_visitante: int | None = Field(None, ge=0)
    es_programado: bool = False
    es_cancelado: bool = False
    goals: list[GoalItem] = Field(default_factory=list)
    cards: list[CardItem] = Field(default_factory=list)
    lineups: list[LineupItem] = Field(default_factory=list)
    substitutions: list[SubstitutionItem] = Field(default_factory=list)
    referees: RefereesPatch | None = None
    staff: list[StaffItem] = Field(default_factory=list)
    penalties: list[PenaltyShootoutItem] = Field(default_factory=list)
