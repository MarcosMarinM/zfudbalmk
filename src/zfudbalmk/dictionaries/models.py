"""Typed dataclasses for all external dictionaries and configuration files."""
from __future__ import annotations

from dataclasses import dataclass, field
from datetime import date
from typing import TYPE_CHECKING, Any

if TYPE_CHECKING:
    from .international import IntCompEntry, IntMatchEntry, NtPlayerLinkRule


@dataclass(frozen=True)
class ClassificationStyleRule:
    puesto: int
    color: str
    texto_key: str


@dataclass(frozen=True)
class ClassificationLegendEntry:
    color: str
    texto_key: str


@dataclass(frozen=True)
class ClassificationStyle:
    reglas: list[ClassificationStyleRule] = field(default_factory=list)
    leyenda: list[ClassificationLegendEntry] = field(default_factory=list)


@dataclass(frozen=True)
class CompCategoryEntry:
    competicion_nombre: str
    categoria: str
    vid_natprevaruvanje: str | None
    min_age: float | None
    max_age: float | None
    dob_from: date | None
    dob_to: date | None
    season_start: int | None


@dataclass(frozen=True)
class ClubContinuityRule:
    old_name: str
    new_name: str
    season_from: str


@dataclass(frozen=True)
class CompetitionDisambRule:
    original: str
    original_clean: str
    season: str | None
    group: str | None
    teams: str | None
    teams_list: list[str]
    id_range: str | None
    id_min: float | None
    id_max: float | None


@dataclass(frozen=True)
class CountryCodeEntry:
    nombre_ingles: str
    codigo_iso: str
    nombre_macedonio: str | None
    clave_lower: str


@dataclass(frozen=True)
class OfficialResultEntry:
    id_partido: str
    goles_local: float
    goles_visitante: float


@dataclass(frozen=True)
class PenaltyResultEntry:
    id_partido: str
    goles_local: float | None
    goles_visitante: float | None
    penales_local: int
    penales_visitante: int


@dataclass(frozen=True)
class CancelledMatchRule:
    club: str
    competicion: str
    jornada_inicio: int


@dataclass(frozen=True)
class SanctionEntry:
    competicion_nombre: str
    competicion_temporada: str
    equipo: str
    puntos_deducidos: float
    motivo: str


@dataclass(frozen=True)
class Dictionaries:
    """Complete bundle of loaded configuration dictionaries from the repository root."""

    idiomas_soportados: list[str]
    textos: dict[str, dict[str, str]]
    estilos_clasificacion: dict[str, ClassificationStyle]
    mapa_categorias_competiciones: list[CompCategoryEntry]
    mapeo_completo: list[CountryCodeEntry]
    # conversions.txt: original_lower -> corregido (first entry wins)
    mapa_conversiones: dict[str, str]
    club_continuity: list[ClubContinuityRule]
    person_links_exclude: list[tuple[str, str]]
    # name_corrections.txt: list of {original_mk, lang, translated_name} (long) + wide rows
    mapa_nombres_jugadoras_long: list[dict[str, str | None]]
    name_corrections_wide: list[dict[str, str | None]]
    # entity_corrections.txt: long + sq map
    mapa_nombres_entidades_long: list[dict[str, str | None]]
    mapa_correcciones_entidades: dict[str, str]
    # competitions.txt: long + original_clean -> normalized lookup
    mapa_nombres_competiciones_long: list[dict[str, str | None]]
    mapa_competiciones_nombres: list[tuple[str, str]]
    mapa_competiciones_nombres_lookup: dict[str, str]
    desambiguacion_competiciones: list[CompetitionDisambRule]
    mapa_traducciones_comp: dict[str, str]
    mapa_unificacion_id: list[dict[str, str | None]]
    desambiguacion_homonimos: list[dict[str, str | None]]
    mapa_traducciones_paises: list[dict[str, str | None]]
    mapa_abreviaturas: list[dict[str, str | None]]
    mapa_abreviaturas_long: list[dict[str, str | None]]
    mapa_clubs_latin: list[tuple[str, str]]
    mapa_nombres_latinos: dict[str, str]
    mapa_roles_forzados: list[dict[str, str | None]]
    mapa_ciudades_long: list[dict[str, str | None]]
    jugadoras_bio_raw: list[dict[str, Any]]
    referee_notes: dict[str, str]
    cancelled_competition_ids: list[str]
    official_results: list[OfficialResultEntry]
    penalty_results: list[PenaltyResultEntry]
    cancelled_matches_ids: list[str]
    cancelled_matches_rules: list[CancelledMatchRule]
    sanciones_clubes: list[SanctionEntry]
    rangos_ids: list[tuple[int, int]]
    int_comps: dict[int, IntCompEntry] = field(default_factory=dict)
    int_matches: dict[str, IntMatchEntry] = field(default_factory=dict)
    nt_player_links: list[NtPlayerLinkRule] = field(default_factory=list)
