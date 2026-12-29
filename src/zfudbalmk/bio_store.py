"""Private approved player bio store (Firestore REST reader + local JSON loader + under-16 guard).

Approved player bios (DOB, birthplace, primary & secondary positions) live in the
strictly private Cloud Firestore collection ``player_bio_approved`` (NEVER committed
to the public Git repository). During CI builds, GitHub Actions fetches the
collection via the existing ``FIREBASE_SERVICE_ACCOUNT`` into a temporary 0600 file
and passes ``--private-bio`` to ``zfudbalmk build`` / ``zfudbalmk build-admin``.

At render time, ``is_under_16(dob, today)`` enforces that date of birth, age, and
birthplace are NEVER emitted into public HTML or JSON for players younger than 16
on the build date (in Europe/Skopje).
"""

from __future__ import annotations

import datetime as dt
import json
import os
from pathlib import Path
from typing import Any

import httpx
from pydantic import BaseModel, ConfigDict, Field, field_validator, model_validator

VALID_POSITION_CODES: tuple[str, ...] = (
    "GK",
    "DL",
    "DC",
    "DR",
    "DM",
    "WBL",
    "WBR",
    "ML",
    "MC",
    "MR",
    "AML",
    "AMC",
    "AMR",
    "SC",
)
VALID_POSITION_SET: frozenset[str] = frozenset(VALID_POSITION_CODES)

DEFAULT_FIREBASE_PROJECT = "zfudbalmk-mmm"
APPROVED_COLLECTION = "player_bio_approved"


def parse_iso_date_strict(val: str | dt.date | None) -> dt.date | None:
    """Parse ``YYYY-MM-DD`` strictly, validating real calendar dates including leap-year Feb 29."""
    if val is None:
        return None
    if isinstance(val, dt.datetime):
        return val.date()
    if isinstance(val, dt.date):
        return val
    s = str(val).strip()
    if not s:
        return None
    if len(s) != 10 or s[4] != "-" or s[7] != "-":
        raise ValueError(f"Expected YYYY-MM-DD date, got {s!r}")
    try:
        year = int(s[0:4])
        month = int(s[5:7])
        day = int(s[8:10])
        return dt.date(year, month, day)
    except ValueError as exc:
        raise ValueError(f"Invalid calendar date {s!r}: {exc}") from exc


def exact_age(dob: dt.date | None, today: dt.date) -> int | None:
    """Exact calendar age in completed years on ``today`` (handles Feb 29 accurately)."""
    if dob is None:
        return None
    return today.year - dob.year - ((today.month, today.day) < (dob.month, dob.day))


def is_under_16(dob: dt.date | None, today: dt.date) -> bool:
    """Return True iff the player is strictly under 16 years old on ``today``."""
    age = exact_age(dob, today)
    return age is not None and age < 16


class ApprovedPlayerBio(BaseModel):
    """Validated private approved bio override for a single player ID."""

    model_config = ConfigDict(extra="ignore")

    player_id: str = Field(min_length=1, max_length=120, pattern=r"^[a-z0-9_]+$")
    birth_date: str | None = Field(default=None)
    birth_place: str | None = Field(default=None, max_length=120)
    primary_position: str | None = Field(default=None)
    secondary_positions: list[str] = Field(default_factory=list)
    updated_at: str | None = Field(default=None)

    @field_validator("birth_date", mode="before")
    @classmethod
    def _val_birth_date(cls, v: Any) -> str | None:
        if v is None:
            return None
        s = str(v).strip()
        if not s:
            return None
        parsed = parse_iso_date_strict(s)
        assert parsed is not None
        if parsed.year < 1940 or parsed.year > 2035:
            raise ValueError(f"Birth year out of range: {parsed.year}")
        return parsed.isoformat()

    @field_validator("birth_place", mode="before")
    @classmethod
    def _val_birth_place(cls, v: Any) -> str | None:
        if v is None:
            return None
        s = " ".join(str(v).split()).strip()
        return s or None

    @field_validator("primary_position", mode="before")
    @classmethod
    def _val_primary_position(cls, v: Any) -> str | None:
        if v is None:
            return None
        s = str(v).strip().upper()
        if not s:
            return None
        if s not in VALID_POSITION_SET:
            raise ValueError(f"Unknown position code: {s!r}")
        return s

    @field_validator("secondary_positions", mode="before")
    @classmethod
    def _val_secondary_positions(cls, v: Any) -> list[str]:
        if v is None:
            return []
        if not isinstance(v, list):
            raise TypeError("secondary_positions must be a list")
        out: list[str] = []
        seen: set[str] = set()
        for item in v:
            code = str(item or "").strip().upper()
            if not code:
                continue
            if code not in VALID_POSITION_SET:
                raise ValueError(f"Unknown secondary position code: {code!r}")
            if code not in seen:
                seen.add(code)
                out.append(code)
        return out

    @model_validator(mode="after")
    def _dedup_primary_from_secondary(self) -> ApprovedPlayerBio:
        if self.primary_position:
            self.secondary_positions = [
                p for p in self.secondary_positions if p != self.primary_position
            ]
        return self

    def dob_date(self) -> dt.date | None:
        return parse_iso_date_strict(self.birth_date) if self.birth_date else None


def _decode_firestore_value(val: dict[str, Any]) -> Any:
    if "stringValue" in val:
        return val["stringValue"]
    if "integerValue" in val:
        return int(val["integerValue"])
    if "doubleValue" in val:
        return float(val["doubleValue"])
    if "booleanValue" in val:
        return bool(val["booleanValue"])
    if "timestampValue" in val:
        return val["timestampValue"]
    if "nullValue" in val:
        return None
    if "arrayValue" in val:
        return [_decode_firestore_value(v) for v in val["arrayValue"].get("values", [])]
    if "mapValue" in val:
        return {
            k: _decode_firestore_value(v)
            for k, v in val["mapValue"].get("fields", {}).items()
        }
    return None


def parse_firestore_approved_doc(doc: dict[str, Any]) -> ApprovedPlayerBio | None:
    """Decode one Firestore REST document from ``player_bio_approved``."""
    name = str(doc.get("name") or "")
    doc_id = name.rsplit("/", 1)[-1] if "/" in name else ""
    fields = doc.get("fields") or {}
    decoded = {k: _decode_firestore_value(v) for k, v in fields.items()}
    pid = str(decoded.get("player_id") or doc_id).strip()
    if not pid:
        return None
    decoded["player_id"] = pid
    return ApprovedPlayerBio.model_validate(decoded)


def load_private_bio_file(path: Path | None) -> dict[str, ApprovedPlayerBio]:
    """Load private approved player bios from a local JSON file (returns {} if absent)."""
    if path is None or not path.is_file():
        return {}
    raw = json.loads(path.read_text(encoding="utf-8"))
    out: dict[str, ApprovedPlayerBio] = {}
    if isinstance(raw, dict):
        items = raw.get("players") if isinstance(raw.get("players"), dict) else raw
        for pid, entry in items.items():
            if not isinstance(entry, dict):
                continue
            rec = dict(entry)
            rec.setdefault("player_id", pid)
            bio = ApprovedPlayerBio.model_validate(rec)
            out[bio.player_id] = bio
    elif isinstance(raw, list):
        for entry in raw:
            if not isinstance(entry, dict):
                continue
            bio = ApprovedPlayerBio.model_validate(entry)
            out[bio.player_id] = bio
    return out


def save_private_bio_file(bios: dict[str, ApprovedPlayerBio], out_path: Path) -> None:
    """Persist fetched private bios to a 0600 temp file (never inside git)."""
    out_path.parent.mkdir(parents=True, exist_ok=True)
    payload = {
        pid: bios[pid].model_dump(exclude_none=True)
        for pid in sorted(bios.keys())
    }
    tmp = out_path.with_suffix(out_path.suffix + ".tmp")
    tmp.write_text(
        json.dumps(payload, ensure_ascii=False, separators=(",", ":"), sort_keys=True) + "\n",
        encoding="utf-8",
    )
    os.chmod(tmp, 0o600)
    tmp.replace(out_path)


def _get_service_account_token(credentials_path: Path) -> str:
    from google.auth.transport.requests import Request
    from google.oauth2 import service_account

    creds = service_account.Credentials.from_service_account_file(
        str(credentials_path),
        scopes=["https://www.googleapis.com/auth/datastore"],
    )
    creds.refresh(Request())
    if not creds.token:
        raise RuntimeError("Failed to obtain OAuth2 access token for Firestore")
    return str(creds.token)


def fetch_private_bio_from_firestore(
    *,
    project_id: str = DEFAULT_FIREBASE_PROJECT,
    credentials_path: Path | None = None,
    out_path: Path | None = None,
    timeout_s: float = 20.0,
) -> dict[str, ApprovedPlayerBio]:
    """Fetch all documents from private Firestore collection ``player_bio_approved``."""
    cred_p = credentials_path
    if cred_p is None:
        env_p = os.environ.get("GOOGLE_APPLICATION_CREDENTIALS", "").strip()
        if env_p:
            cred_p = Path(env_p)
    if cred_p is None or not cred_p.is_file():
        raise FileNotFoundError(
            "GOOGLE_APPLICATION_CREDENTIALS file not found; cannot fetch private Firestore bios."
        )

    token = _get_service_account_token(cred_p)
    base_url = (
        f"https://firestore.googleapis.com/v1/projects/{project_id}"
        f"/databases/(default)/documents/{APPROVED_COLLECTION}"
    )
    headers = {"Authorization": f"Bearer {token}", "Accept": "application/json"}

    bios: dict[str, ApprovedPlayerBio] = {}
    page_token: str | None = None
    with httpx.Client(timeout=timeout_s) as client:
        while True:
            params: dict[str, Any] = {"pageSize": 300}
            if page_token:
                params["pageToken"] = page_token
            resp = client.get(base_url, headers=headers, params=params)
            if resp.status_code == 404:
                break
            resp.raise_for_status()
            body = resp.json()
            for doc in body.get("documents") or ():
                parsed = parse_firestore_approved_doc(doc)
                if parsed is not None:
                    bios[parsed.player_id] = parsed
            page_token = body.get("nextPageToken")
            if not page_token:
                break

    if out_path is not None:
        save_private_bio_file(bios, out_path)
    return bios
