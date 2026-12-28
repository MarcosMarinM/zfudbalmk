"""DOM normalization, semantic diffing, and HTML parity reporting (R vs Python)."""

from zfudbalmk.parity.html_normalize import (
    DOMNormalizer,
    PageDiff,
    compare_html_pages,
    diff_json_values,
    normalize_html,
)
from zfudbalmk.parity.report import (
    ParityReport,
    compare_docs_trees,
    write_parity_report_html,
)

__all__ = [
    "DOMNormalizer",
    "PageDiff",
    "ParityReport",
    "compare_docs_trees",
    "compare_html_pages",
    "diff_json_values",
    "normalize_html",
    "write_parity_report_html",
]
