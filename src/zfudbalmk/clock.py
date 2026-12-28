"""Injectable clock anchored to Europe/Skopje timezone."""
from __future__ import annotations

from dataclasses import dataclass
from datetime import date, datetime
from zoneinfo import ZoneInfo

SKOPJE_TZ = ZoneInfo("Europe/Skopje")
UTC_TZ = ZoneInfo("UTC")


def obtener_temporada_actual(ref_date: date) -> str:
    """Return football season string (e.g. '26/27') for `ref_date`.

    Matches R/08_functions.R::obtener_temporada_actual: a season starts in August.
    """
    start_year = ref_date.year if ref_date.month >= 8 else ref_date.year - 1
    return f"{start_year % 100:02d}/{(start_year + 1) % 100:02d}"


@dataclass(frozen=True)
class Clock:
    """Deterministic or system wall-clock in Europe/Skopje."""

    now_skopje: datetime

    @classmethod
    def system(cls) -> Clock:
        return cls(now_skopje=datetime.now(SKOPJE_TZ))

    @classmethod
    def live(cls) -> Clock:
        return cls.system()

    @classmethod
    def fixed(cls, value: str | datetime | date) -> Clock:
        if isinstance(value, datetime):
            dt = value.astimezone(SKOPJE_TZ) if value.tzinfo is not None else value.replace(tzinfo=SKOPJE_TZ)
            return cls(now_skopje=dt)
        if isinstance(value, date):
            return cls(now_skopje=datetime(value.year, value.month, value.day, 12, 0, 0, tzinfo=SKOPJE_TZ))
        s = value.strip()
        if len(s) == 10 and s[4] == "-" and s[7] == "-":
            d = date.fromisoformat(s)
            return cls(now_skopje=datetime(d.year, d.month, d.day, 12, 0, 0, tzinfo=SKOPJE_TZ))
        dt = datetime.fromisoformat(s)
        if dt.tzinfo is None:
            dt = dt.replace(tzinfo=SKOPJE_TZ)
        else:
            dt = dt.astimezone(SKOPJE_TZ)
        return cls(now_skopje=dt)

    @property
    def today(self) -> date:
        return self.now_skopje.date()

    def current_season(self) -> str:
        return obtener_temporada_actual(self.today)

    def build_timestamp_iso(self) -> str:
        return self.now_skopje.astimezone(UTC_TZ).strftime("%Y-%m-%dT%H:%M:%SZ")

    def build_timestamp_mk(self) -> str:
        return self.now_skopje.strftime("%Y-%m-%d · %H:%M %Z")
