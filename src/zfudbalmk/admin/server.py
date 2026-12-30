"""Local zero-cost admin server (`python -m zfudbalmk admin`).

Security controls (§6.5):
- Binds strictly to 127.0.0.1.
- Requires a random session token (`?token=...` or `X-Admin-Token` header) on all `/api/*` routes.
- Enforces `Host` and `Origin` allow-list (blocks CSRF and DNS rebinding).
- Restricts file reads/writes strictly to `is_allowed_admin_path` (6 `.txt` files + `overrides/`).
- Runs Pydantic schema + domain validation via `validate_project` before builds.
"""

from __future__ import annotations

import http.client
import http.server
import io
import json
import mimetypes
import secrets
import subprocess
import urllib.parse
from pathlib import Path
from typing import Any

from ..clock import Clock
from ..overrides import validate_project
from .intents import is_allowed_admin_path, preview_withdrawal_placeholders

_CSP_HEADER = (
    "default-src 'self'; "
    "connect-src 'self' https://api.github.com; "
    "img-src 'self' data: https://cdn.jsdelivr.net; "
    "script-src 'self'; "
    "style-src 'self'; "
    "frame-ancestors 'none'; "
    "base-uri 'none'; "
    "form-action 'none'"
)


def _current_git_branch(repo_root: Path) -> str:
    try:
        out = subprocess.check_output(
            ["git", "rev-parse", "--abbrev-ref", "HEAD"],
            cwd=str(repo_root),
            stderr=subprocess.DEVNULL,
            text=True,
        ).strip()
        return out or "main"
    except (OSError, subprocess.SubprocessError):
        return "main"


class AdminLocalServer(http.server.ThreadingHTTPServer):
    allow_reuse_address = True

    def __init__(
        self,
        server_address: tuple[str, int],
        *,
        repo_root: Path,
        db_path: Path,
        docs_dir: Path,
        session_token: str,
        bind_and_activate: bool = True,
    ) -> None:
        self.repo_root = repo_root.resolve()
        self.db_path = db_path.resolve()
        self.docs_dir = docs_dir.resolve()
        self.session_token = session_token
        self.git_branch = _current_git_branch(self.repo_root)
        super().__init__(server_address, _AdminRequestHandler, bind_and_activate=bind_and_activate)

    @property
    def allowed_hosts(self) -> set[str]:
        port = self.server_address[1]
        return {f"127.0.0.1:{port}", f"localhost:{port}", "127.0.0.1", "localhost"}

    @property
    def allowed_origins(self) -> set[str]:
        port = self.server_address[1]
        return {f"http://127.0.0.1:{port}", f"http://localhost:{port}"}


class _AdminRequestHandler(http.server.BaseHTTPRequestHandler):
    server: AdminLocalServer

    def log_message(self, format: str, *args: Any) -> None:
        return

    def _check_host_and_origin(self) -> bool:
        host = (self.headers.get("Host") or "").strip().lower()
        if host not in self.server.allowed_hosts:
            self._send_json(403, {"error": f"Forbidden Host header: {host!r}"})
            return False
        origin = (self.headers.get("Origin") or "").strip().lower()
        if origin and origin not in self.server.allowed_origins:
            self._send_json(403, {"error": f"Forbidden Origin header: {origin!r}"})
            return False
        return True

    def _check_api_token(self, query: dict[str, list[str]]) -> bool:
        hdr = (self.headers.get("X-Admin-Token") or "").strip()
        qtok = (query.get("token") or [""])[0].strip()
        provided = hdr or qtok
        if not provided or not secrets.compare_digest(provided, self.server.session_token):
            self._send_json(401, {"error": "Missing or invalid X-Admin-Token"})
            return False
        return True

    def _send_security_headers(self, *, is_admin: bool = True) -> None:
        if is_admin:
            self.send_header("Content-Security-Policy", _CSP_HEADER)
            self.send_header("X-Robots-Tag", "noindex, nofollow")
            self.send_header("Cache-Control", "no-store")
            self.send_header("Referrer-Policy", "no-referrer")

    def _send_json(self, status: int, payload: Any) -> None:
        raw = (json.dumps(payload, ensure_ascii=False, indent=2) + "\n").encode("utf-8")
        self.send_response(status)
        self.send_header("Content-Type", "application/json; charset=utf-8")
        self.send_header("Content-Length", str(len(raw)))
        self._send_security_headers(is_admin=True)
        self.end_headers()
        self.wfile.write(raw)

    def _send_file(self, path: Path, *, is_admin: bool) -> None:
        if not path.is_file():
            self.send_error(404, "Not found")
            return
        data = path.read_bytes()
        ctype, _ = mimetypes.guess_type(str(path))
        if path.suffix == ".js":
            ctype = "application/javascript; charset=utf-8"
        elif path.suffix == ".css":
            ctype = "text/css; charset=utf-8"
        elif path.suffix == ".html":
            ctype = "text/html; charset=utf-8"
        elif path.suffix == ".json":
            ctype = "application/json; charset=utf-8"
        else:
            ctype = ctype or "application/octet-stream"
        self.send_response(200)
        self.send_header("Content-Type", ctype)
        self.send_header("Content-Length", str(len(data)))
        self._send_security_headers(is_admin=is_admin)
        self.end_headers()
        self.wfile.write(data)

    def _read_body(self) -> bytes:
        length = int(self.headers.get("Content-Length") or "0")
        if length < 0 or length > 10 * 1024 * 1024:
            raise ValueError("Request body too large")
        return self.rfile.read(length) if length else b""

    def _resolve_static(self, base: Path, rel: str) -> Path | None:
        clean = rel.lstrip("/") or "index.html"
        if clean.endswith("/"):
            clean += "index.html"
        target = (base / clean).resolve()
        try:
            target.relative_to(base.resolve())
        except ValueError:
            return None
        return target

    def do_GET(self) -> None:
        if not self._check_host_and_origin():
            return
        parsed = urllib.parse.urlsplit(self.path)
        path = parsed.path
        query = urllib.parse.parse_qs(parsed.query)

        if path == "/":
            self.send_response(302)
            self.send_header("Location", "/admin/")
            self.end_headers()
            return

        # API routes
        if path == "/api/mode":
            if not self._check_api_token(query):
                return
            self._send_json(
                200,
                {
                    "mode": "local",
                    "repo": "MarcosMarinM/zfudbalmk",
                    "branch": self.server.git_branch,
                    "db_exists": self.server.db_path.exists(),
                    "preview_url": "/preview/index.html",
                },
            )
            return

        if path.startswith("/api/files/"):
            if not self._check_api_token(query):
                return
            rel = urllib.parse.unquote(path.removeprefix("/api/files/"))
            if not is_allowed_admin_path(rel):
                self._send_json(403, {"error": f"Path not allowed: {rel!r}"})
                return
            target = (self.server.repo_root / rel).resolve()
            try:
                target.relative_to(self.server.repo_root)
            except ValueError:
                self._send_json(403, {"error": "Path escapes workspace"})
                return
            if not target.exists():
                self._send_json(404, {"error": "File does not exist", "path": rel})
                return
            self._send_json(200, {"path": rel, "content": target.read_text(encoding="utf-8")})
            return

        # Admin static SPA + data + schemas
        if path == "/admin":
            self.send_response(302)
            loc = "/admin/" + (f"?{parsed.query}" if parsed.query else "")
            self.send_header("Location", loc)
            self.end_headers()
            return

        if path.startswith("/admin/"):
            rel = path.removeprefix("/admin/") or "index.html"
            # Serve data/ and schemas/ from docs/admin/ if built, static SPA directly from repo/admin/
            if rel.startswith("data/"):
                target = self._resolve_static(self.server.docs_dir / "admin", rel)
            elif rel.startswith("schemas/"):
                schema_rel = rel.removeprefix("schemas/")
                target = self._resolve_static(self.server.repo_root / "overrides" / "schemas", schema_rel)
                if target is None or not target.is_file():
                    target = self._resolve_static(self.server.docs_dir / "admin", rel)
            else:
                target = self._resolve_static(self.server.repo_root / "admin", rel)
                if target is None or not target.is_file():
                    target = self._resolve_static(self.server.docs_dir / "admin", rel)
            if target is None:
                self.send_error(403, "Forbidden")
                return
            self._send_file(target, is_admin=True)
            return

        # Local preview of built site (plus root-relative /assets/logos/ served by preview pages)
        if path.startswith("/preview/"):
            rel = path.removeprefix("/preview/") or "index.html"
            target = self._resolve_static(self.server.docs_dir, rel)
            if target is None:
                self.send_error(403, "Forbidden")
                return
            self._send_file(target, is_admin=False)
            return

        if path.startswith("/assets/logos/"):
            rel = path.lstrip("/")
            target = self._resolve_static(self.server.docs_dir, rel)
            if target is None:
                self.send_error(403, "Forbidden")
                return
            self._send_file(target, is_admin=False)
            return

        self.send_error(404, "Not found")

    def do_PUT(self) -> None:
        if not self._check_host_and_origin():
            return
        parsed = urllib.parse.urlsplit(self.path)
        query = urllib.parse.parse_qs(parsed.query)
        if not self._check_api_token(query):
            return

        if not parsed.path.startswith("/api/files/"):
            self._send_json(404, {"error": "Unknown PUT endpoint"})
            return

        rel = urllib.parse.unquote(parsed.path.removeprefix("/api/files/"))
        if not is_allowed_admin_path(rel):
            self._send_json(403, {"error": f"Path not allowed: {rel!r}"})
            return

        try:
            body = json.loads(self._read_body().decode("utf-8"))
            content = body["content"]
            if not isinstance(content, str):
                raise TypeError("content must be a string")
        except (ValueError, KeyError, TypeError) as exc:
            self._send_json(400, {"error": f"Invalid request payload: {exc}"})
            return

        target = (self.server.repo_root / rel).resolve()
        try:
            target.relative_to(self.server.repo_root)
        except ValueError:
            self._send_json(403, {"error": "Path escapes workspace"})
            return

        target.parent.mkdir(parents=True, exist_ok=True)
        prev_exists = target.exists()
        prev_bytes = target.read_bytes() if prev_exists else None
        target.write_text(content, encoding="utf-8", newline="")

        # Validate immediately; roll back file if validation fails on JSON overrides
        report = validate_project(self.server.repo_root, db_path=self.server.db_path)
        if not report.ok:
            if prev_exists and prev_bytes is not None:
                target.write_bytes(prev_bytes)
            elif target.exists():
                target.unlink()
            self._send_json(422, {"error": "Validation failed; change reverted", "validation": report.to_dict()})
            return

        self._send_json(200, {"ok": True, "path": rel, "validation": report.to_dict()})

    def do_DELETE(self) -> None:
        if not self._check_host_and_origin():
            return
        parsed = urllib.parse.urlsplit(self.path)
        query = urllib.parse.parse_qs(parsed.query)
        if not self._check_api_token(query):
            return

        if not parsed.path.startswith("/api/files/"):
            self._send_json(404, {"error": "Unknown DELETE endpoint"})
            return

        rel = urllib.parse.unquote(parsed.path.removeprefix("/api/files/"))
        if not is_allowed_admin_path(rel) or not rel.startswith("overrides/"):
            self._send_json(403, {"error": f"Only overrides/*.json files can be deleted: {rel!r}"})
            return

        target = (self.server.repo_root / rel).resolve()
        if target.exists():
            target.unlink()
        report = validate_project(self.server.repo_root, db_path=self.server.db_path)
        self._send_json(200, {"ok": True, "path": rel, "deleted": True, "validation": report.to_dict()})

    def do_POST(self) -> None:
        if not self._check_host_and_origin():
            return
        parsed = urllib.parse.urlsplit(self.path)
        query = urllib.parse.parse_qs(parsed.query)
        if not self._check_api_token(query):
            return

        if parsed.path == "/api/validate":
            report = validate_project(self.server.repo_root, db_path=self.server.db_path)
            self._send_json(200 if report.ok else 422, report.to_dict())
            return

        if parsed.path == "/api/preview-withdrawal":
            try:
                body = json.loads(self._read_body().decode("utf-8"))
                res = preview_withdrawal_placeholders(
                    self.server.repo_root,
                    self.server.db_path,
                    club=str(body["club"]),
                    competicion=str(body["competicion"]),
                    jornada_inicio=int(body["jornada_inicio"]),
                )
            except (ValueError, KeyError, TypeError) as exc:
                self._send_json(400, {"error": str(exc)})
                return
            self._send_json(200, res)
            return

        if parsed.path == "/api/build":
            from ..site.builder import BuildOptions, build_site

            report = validate_project(self.server.repo_root, db_path=self.server.db_path)
            if not report.ok:
                self._send_json(422, {"error": "Validation failed", "validation": report.to_dict()})
                return
            build_rep = build_site(
                BuildOptions(
                    repo_root=self.server.repo_root,
                    db_path=self.server.db_path,
                    out_dir=self.server.docs_dir,
                    clock=Clock.system(),
                    workers=4,
                    minify=True,
                    clean=True,
                    run_linkcheck=True,
                    include_admin=True,
                )
            )
            self._send_json(
                200,
                {
                    "ok": build_rep.linkcheck is None or build_rep.linkcheck.ok,
                    "preview_url": "/preview/index.html",
                    "build": build_rep.to_dict(),
                },
            )
            return

        self._send_json(404, {"error": "Unknown POST endpoint"})


def create_admin_server(
    *,
    repo_root: Path,
    db_path: Path,
    docs_dir: Path,
    port: int = 8765,
    session_token: str | None = None,
    bind_and_activate: bool = True,
) -> AdminLocalServer:
    """Create a local admin server anchored strictly to 127.0.0.1."""
    tok = session_token or secrets.token_urlsafe(32)
    return AdminLocalServer(
        ("127.0.0.1", port),
        repo_root=repo_root,
        db_path=db_path,
        docs_dir=docs_dir,
        session_token=tok,
        bind_and_activate=bind_and_activate,
    )


def dispatch_in_memory_http(
    server: AdminLocalServer,
    method: str,
    path: str,
    *,
    headers: dict[str, str] | None = None,
    body: bytes = b"",
) -> tuple[int, dict[str, str], bytes]:
    """Execute one HTTP/1.1 request through _AdminRequestHandler without TCP sockets."""

    class _FakeSocket:
        def __init__(self, raw_req: bytes) -> None:
            self._r = io.BytesIO(raw_req)
            self._w = io.BytesIO()

        def makefile(self, mode: str, *_args: Any, **_kwargs: Any) -> io.BytesIO:
            return self._r if "r" in mode else self._w

        def sendall(self, data: bytes) -> None:
            self._w.write(data)

        def close(self) -> None:
            return

    hdrs = dict(headers or {})
    if not any(k.lower() == "host" for k in hdrs):
        hdrs["Host"] = f"127.0.0.1:{server.server_address[1]}"
    if body and not any(k.lower() == "content-length" for k in hdrs):
        hdrs["Content-Length"] = str(len(body))

    head = f"{method.upper()} {path} HTTP/1.1\r\n" + "".join(f"{k}: {v}\r\n" for k, v in hdrs.items()) + "\r\n"
    sock = _FakeSocket(head.encode("utf-8") + body)
    _AdminRequestHandler(sock, ("127.0.0.1", 0), server)

    raw_resp = sock._w.getvalue()

    class _RespSock:
        def __init__(self, data: bytes) -> None:
            self._buf = io.BytesIO(data)

        def makefile(self, *_args: Any, **_kwargs: Any) -> io.BytesIO:
            return self._buf

    resp = http.client.HTTPResponse(_RespSock(raw_resp))  # type: ignore[arg-type]
    resp.begin()
    resp_body = resp.read()
    resp_hdrs = {k.lower(): v for k, v in resp.getheaders()}
    return resp.status, resp_hdrs, resp_body


def run_admin_server(
    *,
    repo_root: Path,
    db_path: Path,
    docs_dir: Path,
    port: int = 8765,
) -> None:
    srv = create_admin_server(repo_root=repo_root, db_path=db_path, docs_dir=docs_dir, port=port)
    actual_port = srv.server_address[1]
    url = f"http://127.0.0.1:{actual_port}/admin/?token={srv.session_token}"
    print(f"zfudbalmk local admin running at:\n  {url}\n(Ctrl+C to stop)")
    try:
        srv.serve_forever()
    except KeyboardInterrupt:
        print("\nStopped.")
    finally:
        srv.server_close()
