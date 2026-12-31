"""Exercise the real importer and API against disposable, in-memory documents."""
import json
from types import SimpleNamespace

from backend.fangraphs import fetch_season
from backend.ledger import HEAD, current, original_pages, update
from backend.tables import HUDSON
from backend.server import SnapshotCache, response


class MemoryCollection:
    """Only the MongoDB calls used by the importer. Never opens a client."""

    def __init__(self):
        self.docs = {}
        try:
            from bson import BSON
        except ImportError:
            self.codec = "JSON"
            self.encode = lambda doc: json.dumps(doc, allow_nan=False).encode()
            self.decode = json.loads
        else:
            self.codec = "BSON"
            self.encode = BSON.encode
            self.decode = lambda data: BSON(data).decode()

    def find_one(self, query):
        data = self.docs.get(query["_id"])
        return self.decode(data) if data else None

    def insert_one(self, doc):
        if doc["_id"] in self.docs:
            raise ValueError("Duplicate key")
        encoded = self.encode(doc)
        if len(encoded) > 16 * 1024 * 1024:
            raise ValueError("Document exceeds MongoDB size limit")
        self.docs[doc["_id"]] = encoded

    def update_one(self, query, change, upsert=False):
        if upsert:
            if query["_id"] not in self.docs:
                self.insert_one(change["$setOnInsert"])
        elif query["_id"] == HEAD and self.find_one(query) == query:
            self.docs[HEAD] = self.encode({**query, **change["$set"]})
        else:
            return SimpleNamespace(matched_count=0)
        return SimpleNamespace(matched_count=1)


def simulate(base, reviews, year, labels=None, *, fetch=fetch_season):
    db = MemoryCollection()
    initial = original_pages(base) if HUDSON in base else base
    seed = update(db, initial)
    feeds = {}

    def replay(end, kind, *, start, players, individual):
        key = end, kind, start, tuple(players), individual
        if key not in feeds:
            feeds[key] = fetch(end, kind, start=start, players=players, individual=individual)
        return feeds[key]

    version = update(db, base, reviews, year, labels, fetch=replay)
    before = db.docs.copy()
    if update(db, base, reviews, year, labels, fetch=replay) != version or db.docs != before:
        raise ValueError("Repeated refresh changed the staged documents")
    _, snapshot = current(db)
    cache = SnapshotCache()
    count = tables = added = latest = 0
    for page, original in base.items():
        status, _, body = response("/api/tables/" + page, db, cache=cache)
        data = json.loads(body) if status == 200 else {}
        if (data.get("version") != version or data.get("page") != page
                or data.get("tables") != snapshot["pages"][page]):
            raise ValueError(f"API round trip failed: {page}")
        key = page.split("/")[1]
        if key not in reviews:
            if data["tables"] != original:
                raise ValueError(f"Unreviewed profile changed: {page}")
            continue
        count += 1
        for old, new in zip(original, data["tables"], strict=True):
            tables += 1
            new_years = {r[0] for r in new["rows"]} - {r[0] for r in old["rows"]}
            added += len(new_years)
            last = new["rows"][-1]
            latest += last[0] == str(year)
            print(page, new["layout"], "added", sorted(new_years),
                  "latest", last[0], last[1], "G", last[new["headers"].index("G")])
    print(f"{len(reviews)} players, {count} pages, {tables} tables, {added} added rows, "
          f"{latest} tables through {year}")
    untouched = sum(snapshot["pages"][k] == v for k, v in initial.items())
    print(f"{len(base)} API profiles checked, {untouched} prior profiles untouched, "
          f"{len(base)-len(initial)} new profile(s), idempotent replay")
    print(f"In memory only: {db.codec}, {len(db.docs[version])} bytes, {seed} -> {version}")
    return db
