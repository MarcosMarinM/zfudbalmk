"""Parser and fetcher for ffm.mk delegiranje AJAX officials."""
from __future__ import annotations

import json
import re
from typing import Any

import lxml.etree
import lxml.html

from ..http import FFMHttpClient

_RE_SS_TOKEN = re.compile(r"ss:\s*['\"]([^'\"\s]+)['\"]")


def extract_ss_token(html_text: str | None) -> str | None:
    if not html_text:
        return None
    m = _RE_SS_TOKEN.search(html_text)
    return m.group(1) if m else None


def parse_delegiranje_ajax_json(raw_json: str | None) -> list[dict[str, str]] | None:
    """Parse response body of admin-ajax.php?action=igalcom_get_officials."""
    if not raw_json:
        return None
    try:
        data = json.loads(raw_json)
    except (ValueError, TypeError):
        return None
    if not isinstance(data, dict) or data.get("success") is not True:
        return None
    html_data = data.get("data")
    if not isinstance(html_data, str) or html_data == "":
        return None
    try:
        doc = lxml.html.fromstring(html_data)
    except (ValueError, lxml.etree.LxmlError):
        return None
    nodos = doc.cssselect(".ffm-deleg__official")
    if not nodos:
        return None
    rows: list[dict[str, str]] = []
    for n in nodos:
        rol_els = n.cssselect(".ffm-deleg__official-role")
        nom_els = n.cssselect(".ffm-deleg__official-name")
        rol_raw = rol_els[0].text_content().strip() if rol_els else ""
        nombre = nom_els[0].text_content().strip() if nom_els else ""
        rol = re.sub(r":$", "", rol_raw).strip()
        rows.append({"rol": rol, "nombre": nombre})
    return rows


def obtener_ss_token(client: FFMHttpClient, match_id: int | str) -> str | None:
    html_text = client.fetch_delegiranje_page(match_id)
    return extract_ss_token(html_text)


def get_delegiranje_data(
    client: FFMHttpClient,
    match_id: int | str,
    ss_token: str | None = None,
    *,
    priorizar_scheduled: bool = False,
    solo_scheduled: bool = False,
) -> list[dict[str, Any]] | None:
    """Exact port of scrape.R::get_delegiranje_data (L154-225).

    Returns:
      - None only when no ss_token could be obtained.
      - [] (empty list) if queried successfully with no rows.
      - list of {rol, nombre} dicts otherwise.
    """
    token = ss_token
    if not token:
        token = obtener_ss_token(client, match_id)
    if not token:
        return None

    if solo_scheduled:
        estados = ("SCHEDULED",)
    elif priorizar_scheduled:
        estados = ("SCHEDULED", "PLAYED", "FINISHED")
    else:
        estados = ("FINISHED", "PLAYED", "SCHEDULED")

    for st in estados:
        raw = client.post_delegiranje_ajax(match_id, st, token)
        parsed = parse_delegiranje_ajax_json(raw)
        if parsed:
            return parsed
    return []
