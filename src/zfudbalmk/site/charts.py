"""Lightweight, theme-native SVG visualizations and competition goal-timing bars.

All charts strictly use the site's existing CSS custom properties and typography
so they adapt seamlessly to light mode, dark mode, and print stylesheets.
"""

from __future__ import annotations

import math
from collections import defaultdict
from typing import TYPE_CHECKING, Any

from ..dictionaries import normalizar_categoria_competicion
from .escape import escape_html_attr, escape_html_text
from .helpers import entity_name_spans, fmt_int, get_logo_tag, t_html

if TYPE_CHECKING:
    from .context import SiteContext

# Refined editorial palette calibrated for contrast on both light (#ffffff) and dark (#161b22) surfaces.
_BUMP_PALETTE: tuple[str, ...] = (
    "#c2281b",  # Macedonian crimson (site brand)
    "#2563eb",  # Royal blue
    "#15803d",  # Pitch green
    "#d97706",  # Warm amber
    "#7c3aed",  # Violet
    "#0d9488",  # Teal
    "#db2777",  # Berry rose
    "#4f46e5",  # Indigo
    "#65a30d",  # Olive green
    "#ea580c",  # Burnt orange
    "#0284c7",  # Cerulean
    "#9333ea",  # Plum
    "#475569",  # Slate
    "#b45309",  # Ochre
    "#059669",  # Emerald
    "#e11d48",  # Carmine
)


def _decode_base_minute(raw_min: Any) -> int | None:
    """Decode numeric or FFM-encoded stoppage minute (451 -> 45, 902 -> 90)."""
    if raw_min is None:
        return None
    try:
        n = int(float(raw_min))
    except (TypeError, ValueError):
        return None
    if n < 0:
        return None
    if n >= 400 and n < 1300:
        return n // 10
    if n > 130:
        return None
    return n


def _minute_buckets_for_duration(duration: int) -> list[tuple[str, int, int]]:
    """Return 6 balanced minute buckets matching team form goal-timing display."""
    if duration <= 60:
        return [
            ("0–10", 0, 10),
            ("11–20", 11, 20),
            ("21–30+", 21, 30),
            ("31–40", 31, 40),
            ("41–50", 41, 50),
            ("51–60+", 51, 130),
        ]
    if duration <= 80:
        return [
            ("0–15", 0, 15),
            ("16–30", 16, 30),
            ("31–40+", 31, 40),
            ("41–55", 41, 55),
            ("56–70", 56, 70),
            ("71–80+", 71, 130),
        ]
    return [
        ("0–15", 0, 15),
        ("16–30", 16, 30),
        ("31–45+", 31, 45),
        ("46–60", 46, 60),
        ("61–75", 61, 75),
        ("76–90+", 76, 130),
    ]


def render_competition_goal_timing(
    ctx: SiteContext,
    comp_info: dict[str, Any],
) -> str:
    """Render competition-wide goals-by-minute bar block reusing `.goal-timing-block` styles."""
    cname = str(comp_info.get("competicion_nombre") or "")
    ctemp = str(comp_info.get("competicion_temporada") or "")
    matches = ctx.matches_by_comp_key.get((cname, ctemp), [])
    played_ids: set[str] = set()
    dur_val: int | None = None
    for m in matches:
        if bool(m.get("es_programado")):
            continue
        if bool(m.get("es_cancelado")) and not bool(m.get("es_resultado_oficial")):
            continue
        if bool(m.get("es_resultado_oficial")):
            continue
        pid = m.get("id_partido")
        if pid is not None:
            played_ids.add(str(pid))
            if dur_val is None and m.get("duracion_partido"):
                try:
                    d_i = int(float(m["duracion_partido"]))
                    if d_i > 0:
                        dur_val = d_i
                except (TypeError, ValueError):
                    pass

    if not played_ids:
        return ""

    if dur_val is None:
        cat_norm = normalizar_categoria_competicion(comp_info.get("categoria"), cname)
        if cat_norm in {"\u041a\u0430\u0434\u0435\u0442\u0438", "\u041a\u0430\u0434\u0435\u0442\u0441\u043a\u0430"}:
            dur_val = 60
        elif cat_norm in {
            "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438",
            "\u041c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430",
        }:
            dur_val = 80
        else:
            dur_val = 90

    buckets_spec = _minute_buckets_for_duration(dur_val)
    counts = [0] * len(buckets_spec)
    total_goals = 0
    for mid in played_ids:
        for g in ctx.goles_by_match_id.get(mid, ()):
            bm = _decode_base_minute(g.get("minuto"))
            if bm is None:
                continue
            total_goals += 1
            placed = False
            for idx, (_lbl, lo, hi) in enumerate(buckets_spec):
                if lo <= bm <= hi:
                    counts[idx] += 1
                    placed = True
                    break
            if not placed:
                counts[-1] += 1

    if total_goals < 5:
        return ""

    max_c = max(1, max(counts))
    bucket_html: list[str] = []
    for (lbl, _lo, _hi), cnt in zip(buckets_spec, counts, strict=True):
        pct = round((cnt / max_c) * 100)
        share_pct = round((cnt / total_goals) * 100)
        bucket_html.append(
            '<div class="goal-timing-bucket">'
            f'<div class="goal-timing-bucket-label">{escape_html_text(lbl)}</div>'
            '<div class="goal-timing-bar-row">'
            f'<div class="goal-timing-track"><div class="goal-timing-fill--for" style="width:{pct}%"></div></div>'
            f'<span class="goal-timing-num">{cnt}</span>'
            "</div>"
            f'<div class="goal-timing-share">{share_pct}%</div>'
            "</div>"
        )

    return (
        '<div class="chart-card comp-goal-timing-card">'
        '<div class="goal-timing-block comp-goal-timing-inner">'
        '<div class="goal-timing-header">'
        f'<span class="goal-timing-title">{t_html(ctx, "form_goal_timing")}</span>'
        f'<span class="goal-timing-legend"><span>{total_goals} {t_html(ctx, "stats_goals")}</span></span>'
        "</div>"
        f'<div class="goal-timing-grid">{"".join(bucket_html)}</div>'
        "</div></div>"
    )


def render_standings_bump_chart(
    ctx: SiteContext,
    comp_info: dict[str, Any],
    comp_id: str,
) -> str:
    """Render an interactive round-by-round league standings bump chart (SVG)."""
    final_rows = sorted(
        ctx.standings_by_comp_id.get(comp_id, []),
        key=lambda r: (int(r["Pos"]), -float(r["Pts"]), -float(r["GD"]), -float(r["GF"]), str(r["team"])),
    )
    if len(final_rows) < 3:
        return ""

    cname = str(comp_info.get("competicion_nombre") or "")
    ctemp = str(comp_info.get("competicion_temporada") or "")
    matches = ctx.matches_by_comp_key.get((cname, ctemp), [])

    teams_ordered = [str(r["team"]) for r in final_rows]
    teams_set = set(teams_ordered)
    final_pos_by_team = {str(r["team"]): int(r["Pos"]) for r in final_rows}
    deduction_by_team: dict[str, int] = {}
    for r in final_rows:
        ded = r.get("puntos_deducidos")
        deduction_by_team[str(r["team"])] = int(abs(float(ded))) if ded is not None else 0

    matches_by_round: dict[int, list[dict[str, Any]]] = defaultdict(list)
    for m in matches:
        if bool(m.get("es_programado")):
            continue
        if bool(m.get("es_cancelado")) and not bool(m.get("es_resultado_oficial")):
            continue
        gl = m.get("goles_local")
        gv = m.get("goles_visitante")
        if gl is None or gv is None:
            continue
        loc = str(m.get("local") or "")
        vis = str(m.get("visitante") or "")
        if loc not in teams_set or vis not in teams_set:
            continue
        j_raw = m.get("jornada")
        try:
            j_num = int(float(j_raw))
        except (TypeError, ValueError):
            continue
        if j_num < 1:
            continue
        matches_by_round[j_num].append(m)

    rounds = sorted(matches_by_round.keys())
    if len(rounds) < 3:
        return ""

    # Compute cumulative standings after each played round
    cum_pts: dict[str, int] = {t: 0 for t in teams_ordered}
    cum_gf: dict[str, int] = {t: 0 for t in teams_ordered}
    cum_ga: dict[str, int] = {t: 0 for t in teams_ordered}
    cum_p: dict[str, int] = {t: 0 for t in teams_ordered}

    # positions[team] = list of (round_num, rank_1based, pts)
    series: dict[str, list[tuple[int, int, int]]] = {t: [] for t in teams_ordered}
    last_round = rounds[-1]

    for rnd in rounds:
        for m in matches_by_round[rnd]:
            loc = str(m["local"])
            vis = str(m["visitante"])
            gl_i = int(float(m["goles_local"]))
            gv_i = int(float(m["goles_visitante"]))
            cum_p[loc] += 1
            cum_p[vis] += 1
            cum_gf[loc] += gl_i
            cum_ga[loc] += gv_i
            cum_gf[vis] += gv_i
            cum_ga[vis] += gl_i
            if gl_i > gv_i:
                cum_pts[loc] += 3
            elif gv_i > gl_i:
                cum_pts[vis] += 3
            else:
                cum_pts[loc] += 1
                cum_pts[vis] += 1

        if rnd == last_round:
            # Align final round strictly with official standings table (respecting H2H & sanctions)
            for t in teams_ordered:
                pts_eff = cum_pts[t] - deduction_by_team.get(t, 0)
                series[t].append((rnd, final_pos_by_team[t], pts_eff))
        else:
            ranked = sorted(
                teams_ordered,
                key=lambda t: (
                    0 if cum_p[t] > 0 else 1,
                    -cum_pts[t],
                    -(cum_gf[t] - cum_ga[t]),
                    -cum_gf[t],
                    final_pos_by_team[t],
                ),
            )
            for pos_i, t in enumerate(ranked, start=1):
                series[t].append((rnd, pos_i, cum_pts[t]))

    n_teams = len(teams_ordered)
    n_rounds = len(rounds)

    pad_l = 44
    pad_r = 46
    pad_t = 22
    pad_b = 34
    row_h = 28 if n_teams <= 12 else 24
    col_w = max(30, min(58, int(740 / max(1, n_rounds - 1))))
    inner_w = col_w * max(1, n_rounds - 1)
    inner_h = row_h * max(1, n_teams - 1)
    svg_w = pad_l + inner_w + pad_r
    svg_h = pad_t + inner_h + pad_b

    def _x(idx: int) -> float:
        return pad_l + idx * col_w

    def _y(rank: int) -> float:
        return pad_t + (rank - 1) * row_h

    # Gridlines & rank labels (left + right)
    grid_parts: list[str] = []
    for pos_i in range(1, n_teams + 1):
        yy = _y(pos_i)
        grid_parts.append(
            f'<line class="chart-grid-line" x1="{pad_l}" y1="{yy:.1f}" x2="{pad_l + inner_w}" y2="{yy:.1f}"/>'
            f'<text class="chart-axis-label" x="{pad_l - 10}" y="{yy + 4:.1f}" text-anchor="end">{pos_i}</text>'
            f'<text class="chart-axis-label" x="{pad_l + inner_w + 10}" y="{yy + 4:.1f}" text-anchor="start">{pos_i}</text>'
        )

    # Round labels on X axis (thin out cleanly when > 20 rounds)
    label_step = 1 if n_rounds <= 18 else 2
    for idx, rnd in enumerate(rounds):
        if idx == 0 or idx == n_rounds - 1 or idx % label_step == 0:
            xx = _x(idx)
            grid_parts.append(
                f'<text class="chart-axis-label" x="{xx:.1f}" y="{svg_h - 10}" text-anchor="middle">{rnd}</text>'
            )

    # Smooth cubic Bezier paths per team
    lines_parts: list[str] = []
    legend_parts: list[str] = []
    for t_idx, t_mk in enumerate(teams_ordered):
        color = _BUMP_PALETTE[t_idx % len(_BUMP_PALETTE)]
        slug = ctx.club_slug(t_mk)
        pts_list = series[t_mk]

        coords = [(_x(i), _y(rank), rnd, rank, pts) for i, (rnd, rank, pts) in enumerate(pts_list)]
        d_cmds = [f"M {coords[0][0]:.1f} {coords[0][1]:.1f}"]
        for i in range(1, len(coords)):
            x0, y0 = coords[i - 1][0], coords[i - 1][1]
            x1, y1 = coords[i][0], coords[i][1]
            cx = (x0 + x1) / 2.0
            d_cmds.append(f"C {cx:.1f} {y0:.1f}, {cx:.1f} {y1:.1f}, {x1:.1f} {y1:.1f}")
        path_d = " ".join(d_cmds)

        dots = "".join(
            f'<circle class="bump-dot" cx="{x:.1f}" cy="{y:.1f}" r="3.4" fill="{color}">'
            f'<title>{escape_html_text(t_mk)} · #{rank} ({pts} pts) · #{rnd}</title></circle>'
            for x, y, rnd, rank, pts in coords
        )
        # Emphasize start & end nodes slightly
        end_x, end_y, _, end_rank, end_pts = coords[-1]
        end_dot = (
            f'<circle class="bump-end-dot" cx="{end_x:.1f}" cy="{end_y:.1f}" r="5.2" fill="{color}">'
            f'<title>{escape_html_text(t_mk)} · #{end_rank} ({end_pts} pts)</title></circle>'
        )

        lines_parts.append(
            f'<g class="bump-series" data-bump-team="{escape_html_attr(slug)}" style="--series-color:{color}">'
            f'<path class="bump-hit-path" d="{path_d}" fill="none" stroke="transparent" stroke-width="14"/>'
            f'<path class="bump-line" d="{path_d}" fill="none" stroke="{color}" stroke-width="2.4" stroke-linecap="round" stroke-linejoin="round"/>'
            f"{dots}{end_dot}</g>"
        )

        legend_parts.append(
            f'<button type="button" class="bump-legend-chip" data-bump-team="{escape_html_attr(slug)}"'
            f' style="--series-color:{color}">'
            f'<span class="bump-legend-swatch" style="background:{color}"></span>'
            f'<span class="bump-legend-pos">{final_pos_by_team[t_mk]}</span>'
            f'{get_logo_tag(ctx, t_mk, css_class="mini-logo", size="sm", width=16, height=16)}'
            f'<span class="bump-legend-name">{entity_name_spans(ctx, t_mk)}</span>'
            "</button>"
        )

    svg_html = (
        f'<svg class="bump-chart-svg" viewBox="0 0 {svg_w} {svg_h}" '
        f'width="{svg_w}" height="{svg_h}" role="img" aria-label="Standings progression">'
        f'<g class="chart-grid">{"".join(grid_parts)}</g>'
        f'<g class="bump-lines">{"".join(lines_parts)}</g>'
        "</svg>"
    )

    return (
        f'<div class="chart-card bump-chart-card" data-bump-chart="{escape_html_attr(comp_id)}">'
        '<div class="chart-card-header">'
        f'<h3 class="chart-card-title">{t_html(ctx, "bump_chart_title")}</h3>'
        f'<span class="bump-chart-hint">{t_html(ctx, "bump_chart_hint")}</span>'
        "</div>"
        f'<div class="chart-scroll-wrap">{svg_html}</div>'
        f'<div class="bump-legend" role="group">{"".join(legend_parts)}</div>'
        "</div>"
    )


def render_club_trajectory_chart(
    ctx: SiteContext,
    rows_cat: list[dict[str, Any]],
    *,
    is_senior: bool,
) -> str:
    """Render a compact historical league-finish SVG trajectory chart for a club category."""
    # Keep only rows that have a league finish (`Pos`) and sort chronologically ascending
    lg_rows = [
        r for r in rows_cat if bool(r.get("competicion_id")) and r.get("Pos") is not None
    ]
    if len(lg_rows) < 2:
        return ""
    lg_rows.sort(key=lambda r: (int(r.get("start_year") or 0), str(r.get("competicion_temporada") or "")))

    # Determine tier (tier 1 vs tier 2 for senior leagues so Prva vs Vtora is crystal clear)
    def _is_second_tier(r: dict[str, Any]) -> bool:
        if not is_senior:
            return False
        nm = str(r.get("competicion_nombre") or r.get("nombre_completo_mk") or "").lower()
        return "\u0432\u0442\u043e\u0440\u0430" in nm or "vtora" in nm

    has_tier2 = any(_is_second_tier(r) for r in lg_rows)
    has_tier1 = any(not _is_second_tier(r) for r in lg_rows)
    split_tiers = is_senior and has_tier1 and has_tier2

    max_pos_t1 = max((int(r["Pos"]) for r in lg_rows if not _is_second_tier(r)), default=10)
    max_pos_t2 = max((int(r["Pos"]) for r in lg_rows if _is_second_tier(r)), default=8)

    if split_tiers:
        # Stack tier 1 (ranks 1..tier1_cap) above tier 2 with a subtle divider
        tier1_cap = max(max_pos_t1, 8)
        total_slots = tier1_cap + max(max_pos_t2, 6) + 1
    else:
        tier1_cap = max(max((int(r["Pos"]) for r in lg_rows), default=8), 4)
        total_slots = tier1_cap

    n = len(lg_rows)
    pad_l = 38
    pad_r = 26
    pad_t = 24
    pad_b = 34
    step_x = max(48, min(78, int(680 / max(1, n - 1))))
    inner_w = step_x * max(1, n - 1)
    inner_h = 136 if not split_tiers else 168
    svg_w = pad_l + inner_w + pad_r
    svg_h = pad_t + inner_h + pad_b

    def _slot_y(pos_i: int, is_t2: bool) -> float:
        slot = (tier1_cap + 1 + pos_i) if (split_tiers and is_t2) else pos_i
        if total_slots <= 1:
            return pad_t + inner_h / 2
        return pad_t + ((slot - 1) / (total_slots - 1)) * inner_h

    grid_parts: list[str] = []
    # Top (#1) and bottom reference lines
    y_top = _slot_y(1, False)
    y_bot = pad_t + inner_h
    grid_parts.append(
        f'<line class="chart-grid-line" x1="{pad_l}" y1="{y_top:.1f}" x2="{pad_l + inner_w}" y2="{y_top:.1f}"/>'
        f'<text class="chart-axis-label" x="{pad_l - 8}" y="{y_top + 4:.1f}" text-anchor="end">1</text>'
    )
    if split_tiers:
        y_div = pad_t + ((tier1_cap + 0.5 - 1) / (total_slots - 1)) * inner_h
        y_t2_1 = _slot_y(1, True)
        grid_parts.append(
            f'<line class="chart-tier-divider" x1="{pad_l}" y1="{y_div:.1f}" x2="{pad_l + inner_w}" y2="{y_div:.1f}"/>'
            f'<text class="chart-axis-label chart-tier-tag" x="{pad_l - 8}" y="{y_top + 18:.1f}" text-anchor="end">I</text>'
            f'<text class="chart-axis-label chart-tier-tag" x="{pad_l - 8}" y="{y_t2_1 + 4:.1f}" text-anchor="end">II</text>'
        )
    else:
        mid_pos = max(2, math.ceil(total_slots / 2))
        y_mid = _slot_y(mid_pos, False)
        grid_parts.append(
            f'<line class="chart-grid-line" x1="{pad_l}" y1="{y_mid:.1f}" x2="{pad_l + inner_w}" y2="{y_mid:.1f}"/>'
            f'<text class="chart-axis-label" x="{pad_l - 8}" y="{y_mid + 4:.1f}" text-anchor="end">{mid_pos}</text>'
            f'<line class="chart-grid-line" x1="{pad_l}" y1="{y_bot:.1f}" x2="{pad_l + inner_w}" y2="{y_bot:.1f}"/>'
            f'<text class="chart-axis-label" x="{pad_l - 8}" y="{y_bot + 4:.1f}" text-anchor="end">{total_slots}</text>'
        )

    pts: list[tuple[float, float, dict[str, Any], bool]] = []
    for i, r in enumerate(lg_rows):
        x = pad_l + i * step_x
        is_t2 = _is_second_tier(r)
        y = _slot_y(int(r["Pos"]), is_t2)
        pts.append((x, y, r, is_t2))

    # Draw connecting line segments (solid in tier 1, subtle dashed when tier 2 or crossing tiers)
    seg_parts: list[str] = []
    for i in range(1, len(pts)):
        x0, y0, _, t2_0 = pts[i - 1]
        x1, y1, _, t2_1 = pts[i]
        cls = "traj-seg traj-seg--tier2" if (t2_0 or t2_1) else "traj-seg"
        seg_parts.append(f'<line class="{cls}" x1="{x0:.1f}" y1="{y0:.1f}" x2="{x1:.1f}" y2="{y1:.1f}"/>')

    node_parts: list[str] = []
    for x, y, r, is_t2 in pts:
        season = str(r.get("competicion_temporada") or "")
        pos_i = int(r["Pos"])
        pts_i = fmt_int(r.get("Pts"))
        is_champ = bool(r.get("is_champion"))
        comp_txt = str(r.get("competicion_nombre") or "")
        node_cls = "traj-node traj-node--champ" if is_champ else ("traj-node traj-node--tier2" if is_t2 else "traj-node")
        lbl_y = y - 10 if y > pad_t + 16 else y + 17
        node_parts.append(
            f'<g class="{node_cls}">'
            f'<title>{escape_html_text(season)} · {escape_html_text(comp_txt)} · #{pos_i} ({pts_i} pts)</title>'
            f'<circle cx="{x:.1f}" cy="{y:.1f}" r="{5.5 if is_champ else 4.5}"/>'
            f'<text class="traj-pos-label" x="{x:.1f}" y="{lbl_y:.1f}" text-anchor="middle">#{pos_i}</text>'
            "</g>"
            f'<text class="chart-axis-label" x="{x:.1f}" y="{svg_h - 10}" text-anchor="middle">{escape_html_text(season)}</text>'
        )

    svg_html = (
        f'<svg class="traj-chart-svg" viewBox="0 0 {svg_w} {svg_h}" '
        f'width="{svg_w}" height="{svg_h}" role="img" aria-label="Historical league finishes">'
        f'<g class="chart-grid">{"".join(grid_parts)}</g>'
        f'<g class="traj-segments">{"".join(seg_parts)}</g>'
        f'<g class="traj-nodes">{"".join(node_parts)}</g>'
        "</svg>"
    )

    return (
        '<div class="chart-card club-traj-card">'
        '<div class="chart-card-header">'
        f'<span class="chart-card-title">{t_html(ctx, "club_trajectory_title")}</span>'
        "</div>"
        f'<div class="chart-scroll-wrap">{svg_html}</div>'
        "</div>"
    )


def render_player_career_chart(
    ctx: SiteContext,
    player_career_rows: list[dict[str, Any]],
    gk_stats_by_season: dict[str, int],
    *,
    use_gk_metrics: bool,
) -> str:
    """Render compact grouped vertical SVG bars per season for a player (apps + goals/CS)."""
    by_season: dict[str, list[int]] = {}
    for r in player_career_rows:
        ct = str(r.get("competicion_temporada") or "").strip()
        if not ct:
            continue
        acc = by_season.setdefault(ct, [0, 0])
        acc[0] += int(r.get("Played") or 0)
        acc[1] += int(r.get("Goals") or 0)

    if len(by_season) < 2:
        return ""

    def _season_key(s: str) -> tuple[int, str]:
        try:
            return (int(s[:2]), s)
        except ValueError:
            return (0, s)

    seasons = sorted(by_season.keys(), key=_season_key)
    data = [
        (
            s,
            by_season[s][0],
            gk_stats_by_season.get(s, 0) if use_gk_metrics else by_season[s][1],
        )
        for s in seasons
    ]
    max_val = max(1, max(max(a, b) for _, a, b in data))

    n = len(data)
    pad_l = 16
    pad_r = 16
    pad_t = 24
    pad_b = 32
    group_w = max(56, min(86, int(680 / max(1, n))))
    inner_w = group_w * n
    inner_h = 112
    svg_w = pad_l + inner_w + pad_r
    svg_h = pad_t + inner_h + pad_b

    bar_w = 16
    bar_gap = 4
    base_y = pad_t + inner_h

    bars_parts: list[str] = [
        f'<line class="chart-grid-line" x1="{pad_l}" y1="{base_y}" x2="{pad_l + inner_w}" y2="{base_y}"/>'
    ]

    sec_cls = "pbar-secondary pbar-secondary--gk" if use_gk_metrics else "pbar-secondary"
    for i, (season, apps_v, sec_v) in enumerate(data):
        cx = pad_l + i * group_w + group_w / 2.0
        x1 = cx - bar_w - bar_gap / 2.0
        x2 = cx + bar_gap / 2.0
        h1 = max(2.0, (apps_v / max_val) * inner_h) if apps_v > 0 else 0.0
        h2 = max(2.0, (sec_v / max_val) * inner_h) if sec_v > 0 else 0.0
        y1 = base_y - h1
        y2 = base_y - h2

        bars_parts.append('<g class="pbar-group">')
        if h1 > 0:
            bars_parts.append(
                f'<rect class="pbar-apps" x="{x1:.1f}" y="{y1:.1f}" width="{bar_w}" height="{h1:.1f}" rx="3">'
                f'<title>{escape_html_text(season)}: {apps_v}</title></rect>'
                f'<text class="pbar-val" x="{x1 + bar_w / 2:.1f}" y="{y1 - 5:.1f}" text-anchor="middle">{apps_v}</text>'
            )
        if h2 > 0:
            bars_parts.append(
                f'<rect class="{sec_cls}" x="{x2:.1f}" y="{y2:.1f}" width="{bar_w}" height="{h2:.1f}" rx="3">'
                f'<title>{escape_html_text(season)}: {sec_v}</title></rect>'
                f'<text class="pbar-val pbar-val--sec" x="{x2 + bar_w / 2:.1f}" y="{y2 - 5:.1f}" text-anchor="middle">{sec_v}</text>'
            )
        bars_parts.append(
            f'<text class="chart-axis-label" x="{cx:.1f}" y="{svg_h - 10}" text-anchor="middle">{escape_html_text(season)}</text>'
            "</g>"
        )

    sec_label = t_html(ctx, "gk_cs") if use_gk_metrics else t_html(ctx, "player_goals")
    sec_dot_cls = "chart-legend-dot chart-legend-dot--gk" if use_gk_metrics else "chart-legend-dot chart-legend-dot--accent"

    svg_html = (
        f'<svg class="player-career-svg" viewBox="0 0 {svg_w} {svg_h}" '
        f'width="{svg_w}" height="{svg_h}" role="img" aria-label="Performance by season">'
        f'{"".join(bars_parts)}</svg>'
    )

    return (
        '<div class="chart-card player-career-chart-card">'
        '<div class="chart-card-header">'
        f'<span class="chart-card-title">{t_html(ctx, "player_career_chart_title")}</span>'
        '<span class="chart-legend-inline">'
        f'<span><span class="chart-legend-dot chart-legend-dot--apps"></span>{t_html(ctx, "player_apps")}</span>'
        f'<span><span class="{sec_dot_cls}"></span>{sec_label}</span>'
        "</span>"
        "</div>"
        f'<div class="chart-scroll-wrap">{svg_html}</div>'
        "</div>"
    )
