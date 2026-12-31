"""Read-only API for the GitHub Pages site. Gunicorn target backend.wsgi:create_app()."""
import re
from http import HTTPStatus

from backend.server import SnapshotCache, response

ORIGINS = frozenset(("https://hall-ledger.com", "https://www.hall-ledger.com"))
TABLE_PATH = re.compile(r"/api/tables/(?:active-|milestone-|retired-)?players/[a-z0-9]+")
READ_METHODS = ("GET", "HEAD")


def _read(path, collection, cache):
    if path == "/healthz":
        try:
            version, snapshot = cache.read(collection)
            pages = snapshot["pages"] if snapshot else None
            if version and isinstance(pages, dict) and pages:
                return 200, "application/json", b'{"status":"ready"}'
        except Exception:
            # Keep driver diagnostics and connection details out of HTTP responses.
            pass
        return 503, "application/json", b'{"status":"unavailable"}'

    return response(path, collection, cache=cache)


def create_app():
    """Create one read client and one verified snapshot cache per worker."""
    from backend.connection import open_client

    try:
        client = open_client(writer=False)
        collection = client["hall_ledger"]["table_snapshots_v1"]
    except Exception:
        raise RuntimeError("Hall Ledger read client unavailable") from None
    cache = SnapshotCache()

    def application(environ, start_response):
        method = environ["REQUEST_METHOD"]
        path = environ.get("PATH_INFO", "")
        origin = environ.get("HTTP_ORIGIN")
        headers = [("Cache-Control", "no-store"), ("Vary", "Origin")]
        if path != "/healthz" and not TABLE_PATH.fullmatch(path):
            status, mime, body = 404, "text/plain", b"Not found"
        elif origin is not None and origin not in ORIGINS:
            status, mime, body = 403, "text/plain", b"Origin not allowed"
        elif "HTTP_AUTHORIZATION" in environ:
            status, mime, body = 403, "text/plain", b"Anonymous requests only"
        elif method == "OPTIONS" and origin and "HTTP_ACCESS_CONTROL_REQUEST_METHOD" in environ:
            # Only anonymous simple reads. Preflight never reaches MongoDB.
            if (environ["HTTP_ACCESS_CONTROL_REQUEST_METHOD"] in READ_METHODS
                    and not environ.get("HTTP_ACCESS_CONTROL_REQUEST_HEADERS")):
                headers.extend([("Access-Control-Allow-Origin", origin),
                                ("Access-Control-Allow-Methods", "GET, HEAD")])
                start_response("204 No Content", headers)
                return []
            status, mime, body = 403, "text/plain", b"Preflight not allowed"
        elif method not in READ_METHODS:
            status, mime, body = 405, "text/plain", b"Method not allowed"
            headers.append(("Allow", "GET, HEAD"))
        else:
            if origin:
                headers.append(("Access-Control-Allow-Origin", origin))
            try:
                status, mime, body = _read(path, collection, cache)
            except Exception:
                status, mime, body = 500, "text/plain", b"Internal server error"
        headers.extend([("Content-Type", mime), ("Content-Length", str(len(body)))])
        start_response(f"{status} {HTTPStatus(status).phrase}", headers)
        return [] if method == "HEAD" else [body]

    return application
