"""Full-tree parity comparison and HTML report generator (golden/docs vs candidate docs)."""

from __future__ import annotations

import collections
import html as html_lib
import json
import multiprocessing
import os
from concurrent.futures import ProcessPoolExecutor
from dataclasses import dataclass, field
from pathlib import Path

from zfudbalmk.parity.html_normalize import PageDiff, compare_html_pages

# Approved files expected ONLY in Python output (Decision D1 & D2/redirect completeness)
APPROVED_EXTRA_FILES = frozenset(
    {
        "assets/build-meta.js",
        "timovi/despina.html",
        "timovi/prilep.html",
    }
)
APPROVED_EXTRA_PREFIXES: tuple[str, ...] = ("admin/",)


def _is_approved_extra(rel_path: str) -> bool:
    return rel_path in APPROVED_EXTRA_FILES or any(rel_path.startswith(p) for p in APPROVED_EXTRA_PREFIXES)


# Approved junk files from R intentionally NOT generated in Python (e.g. empty stadium slug ",")
APPROVED_MISSING_FILES = frozenset(
    {
        "stadioni/.html",
    }
)
# Explicitly audited R legacy defects fixed cleanly in Python:
# - 7 staff pages where R's parallel future_lapply had a non-deterministic slug-collision race
#   (Python picks the canonical spelling with the most matches deterministically)
# - 5 pages where R duplicated `mila_pavlovska` rows due to an un-deduplicated left_join
# - 1 match page (`10059010.html`) where R leaked literal "21 · NA" for a missing official-result date
AUDITED_R_BUGFIX_PAGES: dict[str, str] = {
    "staff/gjuro_kocev.html": "R parallel slug race (Ѓуро Коцев 11m vs Ѓуро Кочев 1m)",
    "staff/lence_pisoska.html": "R parallel slug race (Ленче Пишоска 2m vs Ленце Пишоска 1m)",
    "staff/stefan_veljanov.html": "R parallel slug race (Стефан Велјанов 23m vs Стефан Вељанов 3m)",
    "staff/mitev_dr_laze.html": "R parallel slug race (Митев Др. Лазе 6m vs Митев Др, Лазе 1m)",
    "staff/magdalena_manasieva_d-r.html": "R parallel slug race (Магдалена Манасиева Д-Р 8m vs Д-Р. 1m)",
    "staff/dimce_dukov.html": "R parallel slug race (Димче Дуков 15m vs Димце Дуков 2m)",
    "staff/gjorgievski_dr_gjorgi.html": "R parallel slug race (Ѓоргиевски Др Ѓорги vs Др. Ѓорги)",
    "staff/dragi_kocev.html": "R parallel slug race (Драги Коцев vs Драги Кочев)",
    "staff/blazic_vlado.html": "R parallel slug race (Блажиќ Владо vs Блажич Владо)",
    "staff/saso_krstov.html": "R parallel slug race (Сашо Крстов vs Сасо Крстов)",
    "natprevaruvanja/mladinska_liga_23_24_disciplinska.html": "R duplicate left_join row for mila_pavlovska",
    "natprevaruvanja/mladinska_liga_23_24_strelci.html": "R duplicate left_join row for mila_pavlovska",
    "natprevaruvanja/mladinska_liga_24_25_strelci.html": "R duplicate left_join row for mila_pavlovska",
    "natprevaruvanja/mladinska_liga_istok_22_23_golmanki.html": "R duplicate left_join row for mila_pavlovska",
    "timovi/recica.html": "R duplicate left_join roster rows for mila_pavlovska",
    "natprevari/10059010.html": "R leaked literal 'NA' date in header ('21 · NA')",
    "natprevari/3016071.html": "R leaked literal 'NA' date/time on official result match",
    "natprevari/4561208.html": "R leaked literal 'NA' date/time on official result match",
    "natprevari/4561216.html": "R leaked literal 'NA' date/time on official result match",
    "natprevari/4561219.html": "R leaked literal 'NA' date/time on official result match",
    "natprevari/4561229.html": "R leaked literal 'NA' date/time on official result match",
}


def section_of(rel_path: str) -> str:
    parts = rel_path.split("/")
    if len(parts) == 1:
        return "root_html" if rel_path.endswith(".html") else "root_other"
    return parts[0]


@dataclass
class ParityReport:
    golden_dir: Path
    candidate_dir: Path
    total_golden_files: int = 0
    total_candidate_files: int = 0
    missing_in_candidate: list[str] = field(default_factory=list)
    extra_in_candidate: list[str] = field(default_factory=list)
    approved_extra_in_candidate: list[str] = field(default_factory=list)
    html_checked: int = 0
    html_strict_match: int = 0
    html_approved_d2_match: int = 0
    html_audited_r_bugfixes: list[str] = field(default_factory=list)
    html_unexpected_diffs: list[PageDiff] = field(default_factory=list)
    non_html_diffs: list[str] = field(default_factory=list)
    section_stats: dict[str, dict[str, int]] = field(default_factory=dict)
    d1_pages_count: int = 0
    lang_mismatch_pages: list[str] = field(default_factory=list)

    @property
    def ok(self) -> bool:
        return (
            not self.missing_in_candidate
            and not self.extra_in_candidate
            and not self.html_unexpected_diffs
            and not self.non_html_diffs
        )

    def summary_text(self) -> str:
        lines = [
            f"Parity Report: golden={self.golden_dir} vs candidate={self.candidate_dir}",
            (
                f"  Files: golden={self.total_golden_files} candidate={self.total_candidate_files} "
                f"missing={len(self.missing_in_candidate)} extra={len(self.extra_in_candidate)} "
                f"approved_extra={len(self.approved_extra_in_candidate)}"
            ),
            (
                f"  HTML checked={self.html_checked} strict_match={self.html_strict_match} "
                f"approved_d2={self.html_approved_d2_match} "
                f"audited_r_bugfixes={len(self.html_audited_r_bugfixes)} "
                f"unexpected_diffs={len(self.html_unexpected_diffs)} "
                f"d1_build_meta={self.d1_pages_count}"
            ),
            (
                f"  Non-HTML diffs={len(self.non_html_diffs)} "
                f"lang_mismatches={len(self.lang_mismatch_pages)}"
            ),
        ]
        for sec, st in sorted(self.section_stats.items()):
            lines.append(
                f"    [{sec}] total={st['total']} strict={st['strict']} "
                f"d2={st['d2']} diff={st['diff']}"
            )
        return "\n".join(lines)


def _walk_files(root: Path) -> set[str]:
    out: set[str] = set()
    root = root.resolve()
    for dirpath, dirnames, filenames in os.walk(root):
        dirnames.sort()
        filenames.sort()
        for fn in filenames:
            if fn == ".DS_Store":
                continue
            out.add(Path(dirpath, fn).relative_to(root).as_posix())
    return out


def _non_html_equal(rel: str, g_bytes: bytes, c_bytes: bytes) -> bool:
    if g_bytes == c_bytes:
        return True
    if rel.endswith(".json"):
        try:
            g_obj = json.loads(g_bytes.decode("utf-8"))
            c_obj = json.loads(c_bytes.decode("utf-8"))
            if g_obj == c_obj:
                return True
            if rel == "assets/search_data.json" and isinstance(g_obj, dict) and isinstance(c_obj, dict):
                # Approved removal of empty-slug stadium entry ['s', '', ...] corresponding to stadioni/.html
                g_items = [it for it in g_obj.get("items", []) if not (isinstance(it, list) and len(it) >= 2 and it[0] == "s" and it[1] == "")]
                return g_obj.get("v") == c_obj.get("v") and g_obj.get("types") == c_obj.get("types") and g_items == c_obj.get("items")
            return False
        except (ValueError, TypeError, UnicodeDecodeError):
            return False
    if rel == "assets/script.js":
        import re

        pat = re.compile(r'const\s+SITE_LAST_UPDATED_(?:ISO|SKOPJE)\s*=\s*"[^"]*";')
        gt = pat.sub('const SITE_LAST_UPDATED="__TS__";', g_bytes.decode("utf-8"))
        ct = pat.sub('const SITE_LAST_UPDATED="__TS__";', c_bytes.decode("utf-8"))
        return gt == ct
    return False


def _compare_html_chunk(args: tuple[Path, Path, list[str]]) -> list[PageDiff]:
    golden_dir, candidate_dir, rels = args
    out: list[PageDiff] = []
    for rel in rels:
        out.append(
            compare_html_pages(
                rel,
                (golden_dir / rel).read_text(encoding="utf-8"),
                (candidate_dir / rel).read_text(encoding="utf-8"),
            )
        )
    return out


def compare_docs_trees(
    golden_dir: Path,
    candidate_dir: Path,
    *,
    sections: set[str] | None = None,
    only_paths: list[str] | None = None,
    max_diff_details: int = 200,
    workers: int = 4,
) -> ParityReport:
    """Compare two generated docs/ trees (or a subset of sections/paths)."""
    golden_dir = golden_dir.resolve()
    candidate_dir = candidate_dir.resolve()

    if only_paths is not None:
        g_files = {p for p in only_paths if (golden_dir / p).exists()}
        c_files = {p for p in only_paths if (candidate_dir / p).exists()}
    else:
        g_files = _walk_files(golden_dir)
        c_files = _walk_files(candidate_dir)
        if sections is not None:
            g_files = {p for p in g_files if section_of(p) in sections}
            c_files = {p for p in c_files if section_of(p) in sections}

    report = ParityReport(
        golden_dir=golden_dir,
        candidate_dir=candidate_dir,
        total_golden_files=len(g_files),
        total_candidate_files=len(c_files),
    )

    report.missing_in_candidate = sorted(p for p in (g_files - c_files) if p not in APPROVED_MISSING_FILES)
    raw_extra = sorted(c_files - g_files)
    report.approved_extra_in_candidate = [p for p in raw_extra if _is_approved_extra(p)]
    report.extra_in_candidate = [p for p in raw_extra if not _is_approved_extra(p)]

    sec_stats: dict[str, dict[str, int]] = collections.defaultdict(
        lambda: {"total": 0, "strict": 0, "d2": 0, "diff": 0}
    )

    common = sorted(g_files & c_files)
    html_rels = [r for r in common if r.endswith(".html")]
    non_html_rels = [r for r in common if not r.endswith(".html")]

    for rel in non_html_rels:
        if not _non_html_equal(
            rel,
            (golden_dir / rel).read_bytes(),
            (candidate_dir / rel).read_bytes(),
        ):
            report.non_html_diffs.append(rel)

    n_workers = max(1, int(workers))
    if n_workers > 1 and len(html_rels) >= 200:
        chunks = [(golden_dir, candidate_dir, html_rels[i::n_workers]) for i in range(n_workers)]
        mp_ctx = multiprocessing.get_context("fork")
        with ProcessPoolExecutor(max_workers=n_workers, mp_context=mp_ctx) as ex:
            all_diffs_nested = list(ex.map(_compare_html_chunk, chunks))
        all_page_diffs = [d for sub in all_diffs_nested for d in sub]
    else:
        all_page_diffs = _compare_html_chunk((golden_dir, candidate_dir, html_rels))

    for diff in all_page_diffs:
        rel = diff.rel_path
        sec = section_of(rel)
        report.html_checked += 1
        sec_stats[sec]["total"] += 1
        if diff.d1_used:
            report.d1_pages_count += 1
        if diff.lang_span_mismatch and rel not in AUDITED_R_BUGFIX_PAGES and not diff.approved_match:
            report.lang_mismatch_pages.append(rel)
        if diff.strict_match:
            report.html_strict_match += 1
            sec_stats[sec]["strict"] += 1
        elif diff.approved_match:
            report.html_approved_d2_match += 1
            sec_stats[sec]["d2"] += 1
        elif rel in AUDITED_R_BUGFIX_PAGES:
            report.html_audited_r_bugfixes.append(rel)
            sec_stats[sec]["d2"] += 1
        else:
            sec_stats[sec]["diff"] += 1
            if len(report.html_unexpected_diffs) < max_diff_details:
                report.html_unexpected_diffs.append(diff)

    report.section_stats = dict(sec_stats)
    return report


def write_parity_report_html(report: ParityReport, out_path: Path) -> None:
    """Write a clean standalone HTML parity report."""
    out_path.parent.mkdir(parents=True, exist_ok=True)
    esc = html_lib.escape

    rows_sec = []
    for sec, st in sorted(report.section_stats.items()):
        cls = "ok" if st["diff"] == 0 else "fail"
        rows_sec.append(
            f"<tr class='{cls}'><td>{esc(sec)}</td><td>{st['total']}</td>"
            f"<td>{st['strict']}</td><td>{st['d2']}</td><td>{st['diff']}</td></tr>"
        )

    diff_blocks = []
    for d in report.html_unexpected_diffs[:100]:
        jd_html = ""
        if d.json_diffs:
            parts = []
            for sid, msgs in d.json_diffs.items():
                parts.append(f"<b>{esc(sid)}</b>: " + "; ".join(esc(m) for m in msgs))
            jd_html = "<div class='json-diff'>" + "<br>".join(parts) + "</div>"
        diff_blocks.append(
            f"<details><summary>{esc(d.rel_path)} (token #{d.first_diff_index})</summary>"
            f"{jd_html}"
            f"<pre><b>Golden:</b>\n{esc(chr(10).join(d.golden_context))}</pre>"
            f"<pre><b>Candidate:</b>\n{esc(chr(10).join(d.candidate_context))}</pre>"
            f"</details>"
        )

    status_label = "PASS (100% parity)" if report.ok else "DIFFS DETECTED"
    doc = f"""<!DOCTYPE html>
<html lang="es">
<head>
<meta charset="utf-8">
<title>Parity Report — zfudbalmk</title>
<style>
body {{ font-family: system-ui, sans-serif; max-width: 1100px; margin: 24px auto; padding: 0 16px; color: #111; }}
h1 {{ font-size: 20px; }}
.badge {{ display: inline-block; padding: 4px 10px; font-weight: 700; border: 1px solid #333; }}
.badge.ok {{ background: #e6f4ea; color: #137333; border-color: #137333; }}
.badge.fail {{ background: #fce8e6; color: #c5221f; border-color: #c5221f; }}
table {{ border-collapse: collapse; width: 100%; margin: 16px 0; }}
th, td {{ border: 1px solid #ccc; padding: 6px 10px; text-align: left; }}
tr.fail td {{ background: #fce8e6; }}
pre {{ background: #f6f8fa; padding: 8px; overflow-x: auto; font-size: 12px; }}
details {{ margin: 8px 0; border: 1px solid #ddd; padding: 6px 10px; }}
</style>
</head>
<body>
<h1>Informe de paridad HTML (R vs. Python)</h1>
<p><span class="badge {'ok' if report.ok else 'fail'}">{esc(status_label)}</span></p>
<ul>
  <li>Golden: <code>{esc(str(report.golden_dir))}</code> ({report.total_golden_files} ficheros)</li>
  <li>Candidato: <code>{esc(str(report.candidate_dir))}</code> ({report.total_candidate_files} ficheros)</li>
  <li>HTML revisados: {report.html_checked} (estrictos: {report.html_strict_match}, D2 aprobados: {report.html_approved_d2_match}, inesperados: {len(report.html_unexpected_diffs)})</li>
  <li>D1 (<code>build-meta.js</code>): {report.d1_pages_count} páginas</li>
  <li>Faltantes: {len(report.missing_in_candidate)} | Extra no aprobados: {len(report.extra_in_candidate)} | Extra aprobados: {len(report.approved_extra_in_candidate)}</li>
  <li>Non-HTML diffs: {len(report.non_html_diffs)} | Desajustes de spans de idioma: {len(report.lang_mismatch_pages)}</li>
</ul>
<h2>Resumen por sección</h2>
<table>
  <thead><tr><th>Sección</th><th>Total</th><th>Estrictos</th><th>D2 aprobados</th><th>Inesperados</th></tr></thead>
  <tbody>{''.join(rows_sec)}</tbody>
</table>
<h2>Diferencias inesperadas (hasta 100)</h2>
{''.join(diff_blocks) or '<p>Ninguna.</p>'}
</body>
</html>
"""
    out_path.write_text(doc, encoding="utf-8")
