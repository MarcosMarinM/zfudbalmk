#!/usr/bin/env python3
"""Convenience script to migrate actas_cache.rds + tracking.rds into SQLite."""
from __future__ import annotations

import sys

from zfudbalmk.cli import main

if __name__ == "__main__":
    raise SystemExit(main(["migrate", *sys.argv[1:]]))
