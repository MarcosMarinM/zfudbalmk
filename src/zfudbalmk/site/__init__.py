"""Static site generation package (Jinja2 + extracted assets + parallel fork builder)."""

from zfudbalmk.site.builder import BuildOptions, BuildReport, build_site
from zfudbalmk.site.context import ARCHIVOS, CARPETAS, SiteContext
from zfudbalmk.site.fingerprint import (
    SiteFingerprint,
    compute_site_fingerprint,
    inject_cdn_cmp_base_url,
    inject_cdn_search_url,
)
from zfudbalmk.site.linkcheck import LinkCheckReport, check_site_links

__all__ = [
    "ARCHIVOS",
    "CARPETAS",
    "BuildOptions",
    "BuildReport",
    "LinkCheckReport",
    "SiteContext",
    "SiteFingerprint",
    "build_site",
    "check_site_links",
    "compute_site_fingerprint",
    "inject_cdn_cmp_base_url",
    "inject_cdn_search_url",
]
