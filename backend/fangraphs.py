"""Read complete FanGraphs leader pages without writing to a database."""

import json
import re
import time
from urllib.error import HTTPError
from urllib.parse import urlencode
from urllib.request import HTTPRedirectHandler, Request, build_opener

LEADERS_URL = "https://www.fangraphs.com/api/leaders/major-league/data"
PAGE_SIZE = 1000
MAX_PAGES = 8
MAX_BYTES = 32 * 1024 * 1024
MAX_PLAYERS = 40
_next_request = 0.0


class _NoRedirect(HTTPRedirectHandler):
    def redirect_request(self, *args):
        return None  # Let urllib raise on redirects as on 429 and other HTTP errors.


def urlopen(request, timeout):
    return build_opener(_NoRedirect).open(request, timeout=timeout)


def _read_page(request):
    # The updater runs sequentially. Space starts even between separate role queries.
    global _next_request
    delay = _next_request - time.monotonic()
    if delay > 0:
        time.sleep(delay)
    _next_request = time.monotonic() + 1
    try:
        with urlopen(request, timeout=30) as response:
            if getattr(response, "status", 200) != 200:
                raise ValueError("FanGraphs did not return a complete response")
            data = response.read(MAX_BYTES + 1)
    except HTTPError as exc:
        exc.close()
        raise
    if len(data) > MAX_BYTES:
        raise ValueError("Oversized FanGraphs response")
    return json.loads(data)


def fetch_season(season: int, stats: str, *, start=None, players=(), individual=False) -> list[dict]:
    """Fetch a complete season, or filtered annual rows / aggregate over a range."""
    if stats not in ("bat", "pit"):
        raise ValueError("stats must be 'bat' or 'pit'")
    if not isinstance(season, int) or not 1871 <= season <= 9999:
        raise ValueError("season must be a valid year")
    start = season if start is None else start
    if type(start) is not int or not 1871 <= start <= season:
        raise ValueError("Invalid start year")
    requested = set(players)
    if (len(requested) != len(players) or len(requested) > MAX_PLAYERS
            or any(not re.fullmatch("[1-9][0-9]*", key) for key in requested)):
        raise ValueError("Invalid player filter")
    limit = PAGE_SIZE * MAX_PAGES
    if requested:
        limit = min(limit, len(requested) * (season - start + 1 if individual else 1))
    rows, seen = [], set()
    expected = None
    for page in range(1, MAX_PAGES + 1):
        params = {
            "pos": "all",
            "stats": stats,
            "lg": "all",
            "season": season,
            "season1": start,
            "qual": 0,
            "ind": int(individual),
            "pageitems": PAGE_SIZE,
            "pagenum": page,
        }
        if players:
            params["players"] = ",".join(players)
        url = f"{LEADERS_URL}?{urlencode(params)}"
        request = Request(
            url, headers={"User-Agent": "HallLedger/1.0", "Accept": "application/json"}
        )
        payload = _read_page(request)
        if not isinstance(payload, dict):
            raise ValueError("Unexpected FanGraphs response")
        batch = payload.get("data")
        total = payload.get("totalCount")
        if (not isinstance(batch, list) or not 1 <= len(batch) <= PAGE_SIZE
                or type(total) is not int or not 1 <= total <= limit):
            raise ValueError("Invalid leader rows or total count")
        if expected is None:
            expected = total
        elif total != expected:
            raise ValueError("FanGraphs total changed during pagination")
        for row in batch:
            if not isinstance(row, dict) or not row.get("playerid"):
                raise ValueError("A leader row is missing its player ID")
            key = str(row["playerid"])
            year = row.get("Season") if individual else None
            if requested and key not in requested:
                raise ValueError("FanGraphs returned an unrequested player")
            if individual and (type(year) is not int or not start <= year <= season):
                raise ValueError("Unexpected year in FanGraphs response")
            if (key, year) in seen:
                raise ValueError("Duplicate player or repeated FanGraphs page")
            seen.add((key, year))
        rows.extend(batch)
        if len(rows) > expected:
            raise ValueError("FanGraphs returned more rows than expected")
        if len(rows) == expected:
            if requested and {key for key, _ in seen} != requested:
                raise ValueError("Missing requested player")
            return rows
    raise ValueError("FanGraphs pagination limit exceeded")
