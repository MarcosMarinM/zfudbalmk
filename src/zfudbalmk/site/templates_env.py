"""Jinja2 template environment factory for zfudbalmk site generation."""
from __future__ import annotations

from functools import lru_cache
from pathlib import Path

from jinja2 import Environment, FileSystemLoader

from .escape import escape_html_attr, escape_html_text

TEMPLATES_DIR = Path(__file__).resolve().parents[3] / "templates"


@lru_cache(maxsize=2)
def get_jinja_env(templates_dir: Path = TEMPLATES_DIR) -> Environment:
    env = Environment(
        loader=FileSystemLoader(str(templates_dir)),
        autoescape=False,
        trim_blocks=True,
        lstrip_blocks=True,
    )
    env.filters["htext"] = escape_html_text
    env.filters["hattr"] = escape_html_attr
    return env
