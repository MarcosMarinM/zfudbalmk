"""Respectful sequential HTTP client for ffm.mk with strict rate limiting and retries."""
from __future__ import annotations

import random
import time
from collections.abc import Callable
from dataclasses import dataclass, field
from typing import Self

import httpx

from ..db.raw_pages import RawPagesStore

USER_AGENT = (
    "Mozilla/5.0 (Windows NT 10.0; Win64; x64) "
    "AppleWebKit/537.36 (KHTML, like Gecko) "
    "Chrome/91.0.4472.124 Safari/537.36"
)

NAJAVA_URL_TMPL = "https://ffm.mk/najava/{match_id}/"
IZVESTAJ_URL_TMPL = "https://ffm.mk/izvestaj/{match_id}/"
DELEGIRANJE_URL_TMPL = "https://www.ffm.mk/delegiranje/{match_id}/"
AJAX_URL = "https://www.ffm.mk/wp-admin/admin-ajax.php"


@dataclass
class RequestLogEntry:
    monotonic_ts: float
    method: str
    url: str
    status: int | None
    kind: str
    match_id: int | None


@dataclass
class FFMHttpClient:
    min_delay: float = 0.35
    max_delay: float = 0.75
    max_retries: int = 2
    retry_backoff_base: float = 0.75
    raw_pages: RawPagesStore | None = None
    sleep_fn: Callable[[float], None] = time.sleep
    monotonic_fn: Callable[[], float] = time.monotonic
    rng: random.Random = field(default_factory=random.Random)
    transport: httpx.BaseTransport | None = None

    _client: httpx.Client = field(init=False, repr=False)
    _last_request_ts: float | None = field(default=None, init=False, repr=False)
    request_log: list[RequestLogEntry] = field(default_factory=list, init=False)

    def __post_init__(self) -> None:
        self._client = httpx.Client(
            headers={"User-Agent": USER_AGENT},
            follow_redirects=True,
            transport=self.transport,
        )

    def close(self) -> None:
        self._client.close()

    def __enter__(self) -> Self:
        return self

    def __exit__(self, *exc: object) -> None:
        self.close()

    def _pace(self, *, enforce: bool = True) -> None:
        if not enforce:
            return
        now = self.monotonic_fn()
        target_delay = self.rng.uniform(self.min_delay, self.max_delay)
        if self._last_request_ts is None:
            return
        elapsed = now - self._last_request_ts
        remaining = target_delay - elapsed
        if remaining > 0:
            self.sleep_fn(remaining)

    def _request(
        self,
        method: str,
        url: str,
        *,
        timeout: float,
        kind: str,
        match_id: int | None = None,
        data: dict[str, str] | None = None,
        headers: dict[str, str] | None = None,
        pace: bool = True,
    ) -> httpx.Response | None:
        last_exc: Exception | None = None
        for attempt in range(self.max_retries + 1):
            self._pace(enforce=pace)
            ts = self.monotonic_fn()
            self._last_request_ts = ts
            try:
                resp = self._client.request(
                    method,
                    url,
                    data=data,
                    headers=headers,
                    timeout=timeout,
                )
                self.request_log.append(
                    RequestLogEntry(
                        monotonic_ts=ts,
                        method=method,
                        url=url,
                        status=resp.status_code,
                        kind=kind,
                        match_id=match_id,
                    )
                )
                if resp.status_code >= 500 and attempt < self.max_retries:
                    self.sleep_fn(self.retry_backoff_base * (2**attempt))
                    continue
                if self.raw_pages is not None and match_id is not None and kind in ("najava", "izvestaj", "delegiranje"):
                    self.raw_pages.record(match_id, kind, resp.content, http_status=resp.status_code)
                return resp
            except httpx.TransportError as exc:
                last_exc = exc
                self.request_log.append(
                    RequestLogEntry(
                        monotonic_ts=ts,
                        method=method,
                        url=url,
                        status=None,
                        kind=kind,
                        match_id=match_id,
                    )
                )
                if attempt < self.max_retries:
                    self.sleep_fn(self.retry_backoff_base * (2**attempt))
                    continue
                return None
        _ = last_exc
        return None

    def fetch_najava(self, match_id: int | str) -> str | None:
        mid = int(match_id)
        resp = self._request("GET", NAJAVA_URL_TMPL.format(match_id=mid), timeout=20.0, kind="najava", match_id=mid)
        if resp is None or resp.status_code != 200:
            return None
        return resp.text

    def fetch_izvestaj(self, match_id: int | str) -> str | None:
        mid = int(match_id)
        resp = self._request("GET", IZVESTAJ_URL_TMPL.format(match_id=mid), timeout=20.0, kind="izvestaj", match_id=mid)
        if resp is None or resp.status_code != 200:
            return None
        return resp.text

    def fetch_delegiranje_page(self, match_id: int | str) -> str | None:
        mid = int(match_id)
        resp = self._request("GET", DELEGIRANJE_URL_TMPL.format(match_id=mid), timeout=10.0, kind="delegiranje_token", match_id=mid)
        if resp is None or resp.status_code != 200:
            return None
        return resp.text

    def post_delegiranje_ajax(self, match_id: int | str, status: str, ss_token: str) -> str | None:
        mid = int(match_id)
        resp = self._request(
            "POST",
            AJAX_URL,
            timeout=15.0,
            kind="delegiranje",
            match_id=mid,
            data={
                "action": "igalcom_get_officials",
                "match_id": str(mid),
                "status": status,
                "ss": ss_token,
            },
            headers={"X-Requested-With": "XMLHttpRequest"},
            pace=True,
        )
        if resp is None or resp.status_code != 200:
            return None
        return resp.text

    def min_inter_request_interval(self) -> float | None:
        if len(self.request_log) < 2:
            return None
        return min(
            self.request_log[i].monotonic_ts - self.request_log[i - 1].monotonic_ts
            for i in range(1, len(self.request_log))
        )
