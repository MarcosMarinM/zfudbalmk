"""Precomputed O(1) lookup indices and shared site generation context."""
from __future__ import annotations

from collections import defaultdict
from dataclasses import dataclass, field
from datetime import date, datetime
from typing import Any

from ..clock import Clock
from ..dictionaries import es_competicion_copa, resolver_club_canonico
from ..pipeline.models import PipelineResult
from ..stats.models import StatsResult
from ..text.names import normalize_for_join, str_squish
from ..text.slug import generar_id_seguro

CDN_LOGOS_URL = "https://cdn.jsdelivr.net/gh/MarcosMarinM/zfudbalmk@main/Logos/"

CARPETAS: dict[str, str] = {
    "assets": "assets",
    "competiciones": "natprevaruvanja",
    "partidos": "natprevari",
    "jugadoras": "igracki",
    "timovi": "timovi",
    "arbitros": "sudii",
    "estadios": "stadioni",
    "staff": "staff",
    "logos": "logos",
}

ARCHIVOS: dict[str, str] = {
    "partidos": "raspored",
    "clasificacion": "tabela",
    "goleadoras": "strelci",
    "sanciones": "disciplinska",
    "archive": "arhiva",
    "records": "rekordi",
    "about": "za-proektot",
    "players": "fudbalerki",
    "teams": "klubovi",
}


@dataclass
class SiteContext:
    """Read-only shared state & precomputed indexes inherited by fork workers."""

    pipe: PipelineResult
    stats: StatsResult
    clock: Clock
    logos_existentes_slugs: set[str]
    logos_64_existentes: set[str]
    use_logo_thumbnails: bool = True

    # Precomputed indices (populated in __post_init__)
    temporada_actual: str = field(init=False)
    entity_by_mk: dict[str, dict[str, Any]] = field(init=False)
    entity_by_norm: dict[str, dict[str, Any]] = field(init=False)
    player_by_id: dict[str, dict[str, Any]] = field(init=False)
    comp_by_id: dict[str, dict[str, Any]] = field(init=False)
    comp_by_name_season: dict[tuple[str, str], dict[str, Any]] = field(init=False)
    partidos_by_id: dict[str, dict[str, Any]] = field(init=False)
    partidos_by_comp: dict[tuple[str, str], list[dict[str, Any]]] = field(init=False)
    matches_by_comp_key: dict[tuple[str, str], list[dict[str, Any]]] = field(init=False)
    standings_by_comp_id: dict[str, list[dict[str, Any]]] = field(init=False)
    forma_by_comp_id: dict[str, list[dict[str, Any]]] = field(init=False)
    scorers_by_comp_id: dict[str, list[dict[str, Any]]] = field(init=False)
    sanciones_by_comp_id: dict[str, list[dict[str, Any]]] = field(init=False)
    porteras_by_comp_id: dict[str, list[dict[str, Any]]] = field(init=False)
    career_apps_mins_by_comp_player: dict[tuple[str, str, str], tuple[int, int]] = field(init=False)
    goles_by_match_id: dict[str, list[dict[str, Any]]] = field(init=False)
    estadio_by_match_id: dict[str, str] = field(init=False)
    aparicion_team_by_match_player: dict[tuple[str, str], str] = field(init=False)
    entidad_by_tname_lower: dict[str, str] = field(init=False)
    abbr_by_mk_lang: dict[str, dict[str, str]] = field(init=False)
    ciudades_by_mk_lang: dict[str, dict[str, str]] = field(init=False)
    arbitros_by_name: dict[str, list[dict[str, Any]]] = field(init=False)
    stats_arb_by_name: dict[str, list[dict[str, Any]]] = field(init=False)
    estadios_by_name: dict[str, list[dict[str, Any]]] = field(init=False)
    staff_by_name: dict[str, list[dict[str, Any]]] = field(init=False)
    stats_staff_by_name: dict[str, list[dict[str, Any]]] = field(init=False)
    tarjetas_by_match_id: dict[str, list[dict[str, Any]]] = field(init=False)
    arbitros_by_match_id: dict[str, list[dict[str, Any]]] = field(init=False)
    staff_by_match_id: dict[str, list[dict[str, Any]]] = field(init=False)
    apariciones_by_match_id: dict[str, list[dict[str, Any]]] = field(init=False)
    penales_by_match_id: dict[str, list[dict[str, Any]]] = field(init=False)
    apariciones_by_player_id: dict[str, list[dict[str, Any]]] = field(init=False)
    career_by_player_id: dict[str, list[dict[str, Any]]] = field(init=False)
    nt_career_by_player_id: dict[str, list[dict[str, Any]]] = field(init=False)
    gk_stats_by_player_id: dict[str, list[dict[str, Any]]] = field(init=False)
    goles_by_player_id: dict[str, list[dict[str, Any]]] = field(init=False)
    goles_by_match_player: dict[tuple[str, str], list[dict[str, Any]]] = field(init=False)
    tarjetas_by_match_player: dict[tuple[str, str], list[dict[str, Any]]] = field(init=False)
    raw_match_by_id: dict[str, dict[str, Any]] = field(init=False)
    iso_by_mk: dict[str, str] = field(init=False)

    # Generated page target sets (for Decision D2 zero-404 guards)
    generated_match_ids: set[str] = field(init=False)
    generated_stadium_slugs: set[str] = field(init=False)
    generated_comp_subpages: dict[str, set[str]] = field(init=False)

    # Cross-role person link maps (player <-> staff <-> referee)
    player_unique_id_by_name: dict[str, str] = field(init=False)
    staff_slug_by_name: dict[str, str] = field(init=False)
    referee_slug_by_name: dict[str, str] = field(init=False)
    person_link_exclusions: set[tuple[str, str]] = field(init=False)

    # Goal team fallback by (competicion_id, id) -> (TeamNames_fallback, LastTeam_fallback)
    goal_team_fallback: dict[tuple[str, str], tuple[str, str]] = field(init=False)

    # Navbar & footer HTML cache keyed by (path_to_root, current_page_id)
    nav_cache: dict[tuple[str, str], str] = field(default_factory=dict, init=False)
    footer_cache: dict[str, str] = field(default_factory=dict, init=False)

    def __post_init__(self) -> None:
        dicts = self.pipe.dictionaries
        mapa_lat = dicts.mapa_nombres_latinos
        self.temporada_actual = self.clock.current_season()

        self.entity_by_mk = {}
        self.entity_by_norm = {}
        for ent in self.pipe.entidades_maestro_df:
            orig = ent.get("original_name")
            if orig is None:
                continue
            if orig not in self.entity_by_mk:
                self.entity_by_mk[orig] = ent
            nk = normalize_for_join(orig)
            if nk and nk not in self.entity_by_norm:
                self.entity_by_norm[nk] = ent

        self.player_by_id = {}
        for pl in self.stats.jugadoras_stats_df:
            pid = str(pl["id"])
            # Last-wins matches list_players_to_generate (e.g. goalkeeper row for mila_pavlovska)
            self.player_by_id[pid] = pl

        self.comp_by_id = {}
        self.comp_by_name_season = {}
        for c in self.pipe.competiciones_unicas_df:
            cid = str(c["competicion_id"])
            if cid not in self.comp_by_id:
                self.comp_by_id[cid] = c
            k = (str(c["competicion_nombre"]), str(c["competicion_temporada"]))
            if k not in self.comp_by_name_season:
                self.comp_by_name_season[k] = c

        self.partidos_by_id = {}
        self.partidos_by_comp = defaultdict(list)
        for p in self.pipe.partidos_df:
            mid = p.get("id_partido")
            if mid is not None and str(mid) not in self.partidos_by_id:
                self.partidos_by_id[str(mid)] = p
            k = (str(p.get("competicion_nombre") or ""), str(p.get("competicion_temporada") or ""))
            self.partidos_by_comp[k].append(p)
        self.matches_by_comp_key = self.partidos_by_comp

        self.standings_by_comp_id = defaultdict(list)
        for st_row in self.stats.stats_clasificacion_por_comp_df:
            self.standings_by_comp_id[str(st_row["competicion_id"])].append(st_row)

        self.forma_by_comp_id = defaultdict(list)
        for f_row in self.stats.stats_forma_por_comp_df:
            self.forma_by_comp_id[str(f_row["competicion_id"])].append(f_row)

        self.scorers_by_comp_id = defaultdict(list)
        for sc_row in self.stats.stats_goleadoras_por_comp_df:
            self.scorers_by_comp_id[str(sc_row["competicion_id"])].append(sc_row)

        self.sanciones_by_comp_id = defaultdict(list)
        for sn_row in self.stats.stats_sanciones_por_comp_df:
            self.sanciones_by_comp_id[str(sn_row["competicion_id"])].append(sn_row)

        self.porteras_by_comp_id = defaultdict(list)
        for gk_row in self.stats.stats_porteras_por_comp_df:
            self.porteras_by_comp_id[str(gk_row["competicion_id"])].append(gk_row)

        self.career_apps_mins_by_comp_player = {}
        tmp_am: dict[tuple[str, str, str], list[int]] = defaultdict(lambda: [0, 0])
        for cr in self.stats.career_summary_jugadoras_df:
            pid = cr.get("id")
            if pid is None:
                continue
            k_am = (
                str(cr.get("competicion_nombre") or ""),
                str(cr.get("competicion_temporada") or ""),
                str(pid),
            )
            tmp_am[k_am][0] += int(cr.get("Played") or 0)
            tmp_am[k_am][1] += int(cr.get("Minutes") or 0)
        for k_am, pair in tmp_am.items():
            self.career_apps_mins_by_comp_player[k_am] = (pair[0], pair[1])

        self.goles_by_match_id = defaultdict(list)
        for g in self.pipe.goles_df_unificado:
            mid = g.get("id_partido")
            if mid is not None:
                self.goles_by_match_id[str(mid)].append(g)

        self.estadio_by_match_id = {}
        for er in self.pipe.estadios_df:
            mid = er.get("id_partido")
            est = er.get("estadio")
            if mid is None or est is None:
                continue
            est_s = str(est).strip()
            if not est_s or est_s.upper() == "NA":
                continue
            mid_s = str(mid)
            if mid_s not in self.estadio_by_match_id:
                self.estadio_by_match_id[mid_s] = str(est)

        self.aparicion_team_by_match_player = {}
        for ap in self.pipe.apariciones_df:
            mid = ap.get("id_partido")
            pid = ap.get("id")
            eq = ap.get("equipo")
            if mid is not None and pid is not None and eq is not None:
                k_ap = (str(mid), str(pid))
                if k_ap not in self.aparicion_team_by_match_player:
                    self.aparicion_team_by_match_player[k_ap] = str(eq)

        self.entidad_by_tname_lower = {}
        for ent in self.pipe.entidades_maestro_df:
            orig = ent.get("original_name")
            if not orig:
                continue
            for lg in dicts.idiomas_soportados:
                tn = ent.get(f"translated_name_{lg}")
                if tn is not None and str(tn).strip():
                    k_tn = str_squish(str(tn)).lower()
                    if k_tn not in self.entidad_by_tname_lower:
                        self.entidad_by_tname_lower[k_tn] = str(orig)

        self.abbr_by_mk_lang = defaultdict(dict)
        for ab_row in dicts.mapa_abreviaturas_long:
            omk = ab_row.get("original_mk")
            lg_raw = ab_row.get("lang")
            ab_val = ab_row.get("abbreviation")
            if omk and lg_raw and ab_val:
                lg = str(lg_raw).removeprefix("abbr_")
                if lg not in self.abbr_by_mk_lang[str(omk)]:
                    self.abbr_by_mk_lang[str(omk)][lg] = str(ab_val)

        self.ciudades_by_mk_lang = defaultdict(dict)
        for c_row in dicts.mapa_ciudades_long:
            cmk = c_row.get("mk")
            clg = c_row.get("lang")
            cval = c_row.get("translated_city")
            if cmk and clg and cval and str(clg) not in self.ciudades_by_mk_lang[str(cmk)]:
                self.ciudades_by_mk_lang[str(cmk)][str(clg)] = str(cval)

        self.arbitros_by_name = defaultdict(list)
        for a in self.pipe.arbitros_df:
            if a.get("ime"):
                self.arbitros_by_name[str(a["ime"])].append(a)

        self.stats_arb_by_name = defaultdict(list)
        for sa in self.stats.stats_arbitros_por_temporada_df:
            if sa.get("ime"):
                self.stats_arb_by_name[str(sa["ime"])].append(sa)

        self.estadios_by_name = defaultdict(list)
        for e in self.pipe.estadios_df:
            if e.get("estadio") and not bool(e.get("es_programado")):
                self.estadios_by_name[str(e["estadio"])].append(e)

        self.staff_by_name = defaultdict(list)
        for st in self.pipe.staff_df:
            if st.get("nombre"):
                self.staff_by_name[str(st["nombre"])].append(st)

        self.stats_staff_by_name = defaultdict(list)
        for sst in self.stats.stats_staff_por_temporada_df:
            if sst.get("nombre"):
                self.stats_staff_by_name[str(sst["nombre"])].append(sst)

        self.tarjetas_by_match_id = defaultdict(list)
        for tj in self.pipe.tarjetas_df_unificado:
            mid = tj.get("id_partido")
            if mid is not None:
                self.tarjetas_by_match_id[str(mid)].append(tj)

        self.arbitros_by_match_id = defaultdict(list)
        for a in self.pipe.arbitros_df:
            mid = a.get("id_partido")
            if mid is not None:
                self.arbitros_by_match_id[str(mid)].append(a)

        self.staff_by_match_id = defaultdict(list)
        for st in self.pipe.staff_df:
            mid = st.get("id_partido")
            if mid is not None:
                self.staff_by_match_id[str(mid)].append(st)

        self.apariciones_by_match_id = defaultdict(list)
        for ap in self.pipe.apariciones_df:
            mid = ap.get("id_partido")
            if mid is not None:
                self.apariciones_by_match_id[str(mid)].append(ap)

        self.penales_by_match_id = defaultdict(list)
        for pen in self.pipe.penales_df_unificado:
            mid = pen.get("id_partido")
            if mid is not None:
                self.penales_by_match_id[str(mid)].append(pen)

        self.apariciones_by_player_id = defaultdict(list)
        for ap in self.pipe.apariciones_df:
            pid = ap.get("id")
            if pid is not None:
                self.apariciones_by_player_id[str(pid)].append(ap)

        self.career_by_player_id = defaultdict(list)
        for cr in self.stats.career_summary_jugadoras_df:
            pid = cr.get("id")
            if pid is not None:
                self.career_by_player_id[str(pid)].append(cr)

        self.nt_career_by_player_id = defaultdict(list)
        for ntr in self.stats.national_team_career_by_category_df:
            pid = ntr.get("id")
            if pid is not None:
                self.nt_career_by_player_id[str(pid)].append(ntr)

        self.gk_stats_by_player_id = defaultdict(list)
        for gkr in self.stats.stats_porteras_por_comp_df:
            pid = gkr.get("id")
            if pid is not None:
                self.gk_stats_by_player_id[str(pid)].append(gkr)

        self.goles_by_player_id = defaultdict(list)
        self.goles_by_match_player = defaultdict(list)
        for g in self.pipe.goles_df_unificado:
            pid = g.get("id")
            mid = g.get("id_partido")
            if pid is not None:
                pid_s = str(pid)
                self.goles_by_player_id[pid_s].append(g)
                if mid is not None:
                    self.goles_by_match_player[(str(mid), pid_s)].append(g)

        self.tarjetas_by_match_player = defaultdict(list)
        for tj in self.pipe.tarjetas_df_unificado:
            pid = tj.get("id")
            mid = tj.get("id_partido")
            if pid is not None and mid is not None:
                self.tarjetas_by_match_player[(str(mid), str(pid))].append(tj)

        self.raw_match_by_id = {}
        for rec in self.pipe.resultados_exitosos:
            pi = rec.get("partido_info")
            if pi and pi.get("id_partido") is not None:
                mid = str(pi["id_partido"])
                if mid not in self.raw_match_by_id:
                    self.raw_match_by_id[mid] = rec

        self.iso_by_mk = {"\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430": "mk"}
        for c_row in dicts.mapa_traducciones_paises:
            c_mk = c_row.get("mk")
            c_key = c_row.get("key")
            if c_mk and c_key and str(c_mk) not in self.iso_by_mk:
                self.iso_by_mk[str(c_mk)] = str(c_key).lower()
        for e in dicts.mapeo_completo:
            if e.nombre_macedonio and e.codigo_iso and e.nombre_macedonio not in self.iso_by_mk:
                self.iso_by_mk[e.nombre_macedonio] = e.codigo_iso.lower()

        # Generated match IDs: played/official matches + current-season scheduled match previews
        self.generated_match_ids = {
            str(p["id_partido"])
            for p in self.pipe.partidos_df
            if p.get("id_partido") is not None
            and (
                (
                    not (p.get("es_cancelado") is True and p.get("es_resultado_oficial") is not True)
                    and p.get("es_programado") is not True
                )
                or (
                    p.get("es_programado") is True
                    and str(p.get("competicion_temporada") or "") == self.temporada_actual
                    and p.get("es_cancelado") is not True
                    and not bool(p.get("es_partido_seleccion"))
                )
            )
        }

        skip_stads = set(self.stats.stadium_ids_to_skip)
        self.generated_stadium_slugs = {
            generar_id_seguro(str(e["estadio"]), mapa_lat) or ""
            for e in self.pipe.estadios_df
            if e.get("estadio") is not None
            and e.get("es_programado") is not True
            and (generar_id_seguro(str(e["estadio"]), mapa_lat) or "") not in skip_stads
        }
        self.generated_stadium_slugs.discard("")

        # Generated competition subpages (cups do NOT get tabla, disciplinska, or golmanki)
        standings_cids = {str(r["competicion_id"]) for r in self.stats.stats_clasificacion_por_comp_df}
        scorers_cids = {str(r["competicion_id"]) for r in self.stats.stats_goleadoras_por_comp_df}
        sanc_cids = {str(r["competicion_id"]) for r in self.stats.stats_sanciones_por_comp_df}
        gk_cids = {str(r["competicion_id"]) for r in self.stats.stats_porteras_por_comp_df}

        self.generated_comp_subpages = {}
        for c in self.pipe.competiciones_unicas_df:
            cid = str(c["competicion_id"])
            cn = str(c["competicion_nombre"])
            is_cup = es_competicion_copa(cn)
            subs: set[str] = {"raspored"}
            if not is_cup and cid in standings_cids:
                subs.add("tabela")
            if cid in scorers_cids:
                subs.add("strelci")
            if not is_cup and cid in sanc_cids:
                subs.add("disciplinska")
            if not is_cup and cid in gk_cids:
                subs.add("golmanki")
            self.generated_comp_subpages[cid] = subs

        # Cross-role links (player <-> staff <-> referee)
        non_sched_match_ids = {
            str(p["id_partido"])
            for p in self.pipe.partidos_df
            if p.get("id_partido") is not None and not bool(p.get("es_programado"))
        }

        ids_by_player_name: dict[str, set[str]] = defaultdict(set)
        skip_players = set(self.stats.player_ids_to_skip)
        for pl in self.stats.jugadoras_stats_df:
            pid = str(pl["id"])
            if pid in skip_players:
                continue
            nm = pl.get("PlayerName_mk")
            if nm and str(nm).strip():
                ids_by_player_name[str(nm)].add(pid)
        self.player_unique_id_by_name = {
            nm: next(iter(pids)) for nm, pids in ids_by_player_name.items() if len(pids) == 1
        }

        skip_staff_slugs = {
            generar_id_seguro(nm, mapa_lat) or "" for nm in self.stats.staff_names_to_skip
        }
        staff_matches_by_name: dict[str, set[str]] = defaultdict(set)
        for s in self.pipe.staff_df:
            nm = s.get("nombre")
            mid = s.get("id_partido")
            if nm and str(nm).strip() and mid is not None and str(mid) in non_sched_match_ids:
                staff_matches_by_name[str(nm)].add(str(mid))
        self.staff_slug_by_name = {}
        for nm, mids in staff_matches_by_name.items():
            if not mids:
                continue
            sl = generar_id_seguro(nm, mapa_lat)
            if sl and sl not in skip_staff_slugs:
                self.staff_slug_by_name[nm] = sl

        skip_refs = set(self.stats.referee_ids_to_skip)
        ref_matches_by_name: dict[str, set[str]] = defaultdict(set)
        for a in self.pipe.arbitros_df:
            nm = a.get("ime")
            mid = a.get("id_partido")
            if nm and str(nm).strip() and mid is not None and str(mid) in non_sched_match_ids:
                ref_matches_by_name[str(nm)].add(str(mid))
        self.referee_slug_by_name = {}
        for nm, mids in ref_matches_by_name.items():
            if not mids:
                continue
            sl = generar_id_seguro(nm, mapa_lat)
            if sl and sl not in skip_refs:
                self.referee_slug_by_name[nm] = sl

        # Resolve homonym player <-> staff/referee link when DOBs uniquely identify who was >= 16
        # at the earliest staff/referee match date (e.g. Teodora Dimitrovska 1997 vs 2007).
        def _parse_role_date(val: Any) -> date | None:
            if not val:
                return None
            s = str(val).strip()
            if len(s) == 10 and s[2] == "." and s[5] == ".":
                try:
                    return date(int(s[6:10]), int(s[3:5]), int(s[0:2]))
                except ValueError:
                    return None
            return None

        def _parse_player_dob(val: Any) -> date | None:
            if isinstance(val, datetime):
                return val.date()
            if isinstance(val, date):
                return val
            if isinstance(val, str) and len(val) >= 10:
                try:
                    return date(int(val[0:4]), int(val[5:7]), int(val[8:10]))
                except ValueError:
                    return None
            return None

        def _add_years_safe(d: date, years: int) -> date:
            try:
                return date(d.year + years, d.month, d.day)
            except ValueError:
                return date(d.year + years, d.month, 28)

        for nm, pids in ids_by_player_name.items():
            if len(pids) <= 1 or nm in self.player_unique_id_by_name:
                continue
            role_mids: set[str] = set()
            if nm in self.staff_slug_by_name:
                role_mids |= staff_matches_by_name.get(nm, set())
            if nm in self.referee_slug_by_name:
                role_mids |= ref_matches_by_name.get(nm, set())
            if not role_mids:
                continue
            role_dates = [
                dt
                for mid in role_mids
                if (p := self.partidos_by_id.get(mid)) is not None
                and (dt := _parse_role_date(p.get("fecha"))) is not None
            ]
            if not role_dates:
                continue
            earliest_role = min(role_dates)
            dobs_map = {
                pid: _parse_player_dob(self.player_by_id.get(pid, {}).get("fecha_nacimiento"))
                for pid in pids
            }
            if not all(dobs_map.values()):
                continue
            eligible_pids = [
                pid for pid, dob in dobs_map.items() if dob is not None and earliest_role >= _add_years_safe(dob, 16)
            ]
            if len(eligible_pids) == 1:
                self.player_unique_id_by_name[nm] = eligible_pids[0]

        self.person_link_exclusions = {
            (str(nm).strip(), pt.lower()) for nm, pt in dicts.person_links_exclude
        }

        # Goal team fallback by (competicion_id, id)
        conv = dicts.mapa_conversiones
        fallback_teams: dict[tuple[str, str], list[str]] = defaultdict(list)
        for g in self.pipe.goles_df_unificado:
            gid = str_squish(str(g["id"])) if g.get("id") is not None else ""
            if not gid or gid.lower() == "na":
                continue
            p = self.partidos_by_id.get(str(g["id_partido"]))
            if p is None:
                continue
            c = self.comp_by_name_season.get((str(p.get("competicion_nombre") or ""), str(p.get("competicion_temporada") or "")))
            if c is None:
                continue
            cid = str(c["competicion_id"])
            cand_raw = g.get("equipo_jugadora") or g.get("equipo_acreditado") or g.get("equipo")
            cand = str_squish(str(cand_raw)) if cand_raw is not None else ""
            if not cand or cand.lower() == "na":
                continue
            if conv:
                nk = normalize_for_join(cand)
                if nk and nk in conv:
                    cand = str_squish(conv[nk]) or ""
            if cand and cand.lower() != "na":
                fallback_teams[(cid, gid)].append(cand)

        self.goal_team_fallback = {}
        for k, vals in fallback_teams.items():
            uniq = list(dict.fromkeys(vals))
            self.goal_team_fallback[k] = (" / ".join(uniq), vals[-1])

    def is_cross_role_excluded(self, name_mk: str, pair_type: str) -> bool:
        if not self.person_link_exclusions:
            return False
        nm = str(name_mk).strip()
        return (nm, "all") in self.person_link_exclusions or (nm, pair_type.lower()) in self.person_link_exclusions

    def club_slug(self, club_mk: str | None) -> str:
        canon = resolver_club_canonico(club_mk, self.pipe.dictionaries.club_continuity)
        return generar_id_seguro(canon, self.pipe.dictionaries.mapa_nombres_latinos) or ""
