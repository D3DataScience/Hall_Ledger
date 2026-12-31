"""Loopback-only static site and read-only table endpoint."""
import json
import mimetypes
import re
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from threading import Lock
from urllib.parse import unquote, urlsplit

from backend.ledger import current
from backend.tables import ROOT


class SnapshotCache:
    """One verified snapshot per server. Check the live pointer on every read."""

    def __init__(self):
        self._lock = Lock()
        self._previous = None

    def read(self, collection):
        # Only one thread should fetch and verify a newly published version.
        with self._lock:
            self._previous = current(collection, previous=self._previous)
            return self._previous


def response(path, collection, *, cache=None):
    path = unquote(urlsplit(path).path)
    match = re.fullmatch(r"/api/tables/((?:active-|milestone-|retired-)?players/[a-z0-9]+)", path)
    if match:
        page = match[1]
        try:
            version, snapshot = (cache or SnapshotCache()).read(collection)
            if snapshot is None:
                return 503, "text/plain", b"Snapshot unavailable"
            if page in snapshot["pages"]:
                data = dict(page=page, version=version, tables=snapshot["pages"][page])
                return 200, "application/json", json.dumps(data, allow_nan=False).encode()
        except Exception:
            return 503, "text/plain", b"Snapshot unavailable"
    if path == "/":
        path = "/index.html"
    if re.fullmatch(r"/(index\.html|styles\.css|(?:active-|milestone-|retired-)?players/[\w-]+\.html|js/[\w-]+\.js|images/[\w ./()-]+\.(?:png|jpe?g|webp|gif|svg|avif|ico))", path, re.I):
        file = (ROOT / path[1:]).resolve()
        if file.is_relative_to(ROOT) and file.is_file():
            return 200, mimetypes.guess_type(file)[0] or "application/octet-stream", file.read_bytes()
    return 404, "text/plain", b"Not found"


class Handler(BaseHTTPRequestHandler):
    def do_GET(self):
        status, mime, payload = response(self.path, self.server.collection, cache=self.server.cache)
        self.send_response(status)
        self.send_header("Content-Type", mime)
        self.send_header("Content-Length", str(len(payload)))
        self.send_header("Cache-Control", "no-store")
        self.end_headers()
        self.wfile.write(payload)


def serve(collection):
    with ThreadingHTTPServer(("127.0.0.1", 8080), Handler) as server:
        server.collection = collection
        server.cache = SnapshotCache()
        server.serve_forever()
