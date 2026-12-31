"""Local commands and atomic MongoDB snapshot publication."""
import argparse
import os
import re
import time
from datetime import date
from email.utils import parsedate_to_datetime
from pathlib import Path
from urllib.error import HTTPError

from backend.connection import open_client
from backend.refresh import coverage, read_reviews, refresh
from backend.tables import HUDSON, baseline, digest, history, original_pages, validate

HEAD = "hall-ledger:tables:v1"
SCHEDULE = "hall-ledger:scheduled-refresh:v1"
ORIGINAL_SEED = "tables:16b8ff6f409bcba3bb5b4d33223233d663b72d0aa4516d71e395e136c3650464"


def current(collection, *, previous=None):
    pointer = collection.find_one({"_id": HEAD})
    if pointer is None:
        return None, None
    version = pointer["version"]
    if previous and previous[0] and previous[0] == version:
        return previous
    return version, read_version(collection, version)


def read_version(collection, version):
    if not isinstance(version, str) or not re.fullmatch("tables:[0-9a-f]{64}", version):
        raise ValueError("Invalid snapshot version")
    record = collection.find_one({"_id": version})
    if not record or version != "tables:" + digest(record["snapshot"]):
        raise ValueError("Missing or corrupt published snapshot")
    return record["snapshot"]


def switch(collection, expected, version):
    result = collection.update_one({"_id": HEAD, "version": expected},
                                   {"$set": {"version": version}})
    if result.matched_count != 1:
        raise RuntimeError("Concurrent publication. Retry from latest version.")


def rollback(collection, base, expected, target):
    """Select an explicitly named, verified previous snapshot without deleting any data."""
    version, _ = current(collection)
    if not version or version != expected or version == target:
        raise ValueError("Current snapshot changed or target is already active")
    prior = read_version(collection, target)
    validate(prior["pages"], original_pages(base) if target == ORIGINAL_SEED else base)
    switch(collection, version, target)
    return target


def publish(collection, previous, snapshot, prior):
    validate(snapshot["pages"], prior)
    version = "tables:" + digest(snapshot)
    if version == previous:
        return version
    # One immutable BSON document for all tables. Oversize writes fail before activation.
    record = {"_id": version, "snapshot": snapshot}
    collection.update_one({"_id": version}, {"$setOnInsert": record}, upsert=True)
    if collection.find_one({"_id": version}) != record:
        raise ValueError("Staged snapshot verification failed")
    if previous is None:
        collection.insert_one({"_id": HEAD, "version": version})
    else:
        switch(collection, previous, version)
    return version


def update(collection, base, reviews=None, year=None, labels=None, *, expected=None, **options):
    version, snapshot = current(collection)
    if expected is not None and version != expected:
        raise ValueError("Snapshot differs from the expected version")
    if snapshot is None:
        if reviews is not None:
            raise ValueError("Refresh requires an existing seed")
        snapshot = {"pages": base, "ids": {}}
    if version == ORIGINAL_SEED and HUDSON in base:
        if snapshot["pages"] != original_pages(base):
            raise ValueError("Unrecognized seed. Review before migration.")
        if reviews is None:
            return version
        # Stage Hudson and the verified correction journal only on this exact seed.
        snapshot = {**snapshot, "pages": base}
    validate(snapshot["pages"], base)
    prior = snapshot["pages"]
    if reviews is not None:
        ids = {key: r["fangraphs_id"] for key, r in reviews.items()}
        if not snapshot["ids"].items() <= ids.items():
            raise ValueError("Review list lost or reassigned a previously approved ID")
        pages = refresh(prior, reviews, year, coverage(reviews, labels), **options)
        snapshot = {"pages": pages, "ids": ids}
    return publish(collection, version, snapshot, prior)


def scheduled_update(collection, *args, **kwargs):
    """Reserve a source request window across process restarts and missed timers."""
    now = int(time.time())
    state = collection.find_one({"_id": SCHEDULE})
    if state is not None and state["next_allowed"] > now:
        return "Skipped during source cooldown"
    # Claim before making any external request. A crashed process cannot retry in a loop.
    claim = {"started": now, "next_allowed": now + 5 * 3600, "result": "running"}
    if state is None:
        collection.insert_one({"_id": SCHEDULE, **claim})
    elif collection.update_one({"_id": SCHEDULE, "next_allowed": state["next_allowed"]},
                               {"$set": claim}).matched_count != 1:
        return "Skipped concurrent refresh"

    def finish(**fields):
        result = collection.update_one({"_id": SCHEDULE, "started": now}, {"$set": fields})
        if result.matched_count != 1:
            raise RuntimeError("Refresh window changed. Check published version.")

    try:
        version = update(collection, *args, **kwargs)
    except HTTPError as exc:
        delay = {403: 7 * 86400, 429: 86400}.get(exc.code, 5 * 3600)
        retry = (exc.headers or {}).get("Retry-After", "")
        if retry:
            try:
                seconds = int(retry) if retry.isdigit() else int(parsedate_to_datetime(retry).timestamp()) - now
                delay = max(delay, seconds)
            except (ValueError, TypeError, OverflowError):
                pass
        finish(result=f"HTTP {exc.code}", next_allowed=int(time.time()) + delay)
        raise
    except Exception as exc:
        finish(result=type(exc).__name__)
        raise
    finish(result="success", last_success=int(time.time()), last_version=version)
    return version


def main(argv=None):
    parser = argparse.ArgumentParser()
    parser.add_argument("action", choices=["audit", "preview", "dry-run", "seed", "refresh", "serve",
                                           "status", "rollback"])
    parser.add_argument("--expect")
    parser.add_argument("--target")
    parser.add_argument("--scheduled", action="store_true", help="Use the scheduler's review file paths")
    parser.add_argument("--approved-sha256", help="Explicitly approve one exact verified CSV for refresh")
    parser.add_argument("--reviews", type=Path)
    parser.add_argument("--labels", type=Path)
    parser.add_argument("--year", type=int, default=date.today().year)
    args = parser.parse_args(argv)
    if args.scheduled:
        if args.action not in ("audit", "preview", "dry-run", "refresh") or args.reviews or args.labels:
            parser.error("Scheduled runs take their review paths from the environment")
        if args.action != "audit":
            for name, attr in (("HALL_REVIEWS", "reviews"), ("HALL_TEAM_LABELS", "labels")):
                value = os.environ.get(name, "")
                if not value and attr == "labels":
                    continue
                path = Path(value)
                if not path.is_absolute() or not path.is_file():
                    parser.error(f"{name} must be an absolute path to an existing file")
                setattr(args, attr, path)
            if args.action == "refresh" and not args.approved_sha256:
                args.approved_sha256 = os.environ.get("HALL_APPROVED_REVIEWS_SHA256")
    if args.approved_sha256 is not None and args.action != "refresh":
        parser.error("--approved-sha256 applies only to refresh")
    # The live site reads its published version from MongoDB. Only the importer
    # and offline checks need to parse historical tables and roster CSVs.
    if args.action == "rollback" and not (args.expect and args.target):
        parser.error("Rollback requires --expect CURRENT and --target PREVIOUS")
    if args.action not in ("serve", "status"):
        base = baseline()
    if args.action == "audit":
        teams = history()
        print(len(base), "pages,", sum(map(len, base.values())), "tables")
        for page, tables in base.items():
            player = page.split("/")[1]
            for t in tables:
                kind = "bat" if t["layout"] == "bat" else "pit"
                csv_years = {y for p, k, y in teams if (p, k) == (player, kind)}
                years = {row[0] for row in t["rows"]}
                if years != csv_years:
                    print(page, kind, "CSV only", sorted(csv_years-years), "page only", sorted(years-csv_years))
        return
    reviews = None
    if args.action in ("refresh", "preview", "dry-run"):
        if not args.reviews or args.year > date.today().year:
            parser.error("Supply --reviews and a year no later than the current year")
        reviews = read_reviews(args.reviews, allow_verified=args.action != "refresh",
                               approved_sha256=args.approved_sha256)
        print(len(reviews), "reviewed identities")
    if args.action == "dry-run":
        from backend.dry_run import simulate
        simulate(base, reviews, args.year, args.labels)
        return
    if args.action == "preview":
        pages = refresh(base, reviews, args.year, coverage(reviews, args.labels))
        for page, tables in pages.items():
            if tables != base[page]:
                print(page, [(len(t["rows"]), t["rows"][-1], t["totals"]) for t in tables])
        return
    try:
        with open_client(writer=args.action not in ("serve", "status")) as client:
            collection = client["hall_ledger"]["table_snapshots_v1"]
            if args.action == "serve":
                from backend.server import serve
                serve(collection)
            elif args.action == "status":
                version, _ = current(collection)
                if not version:
                    raise ValueError("No active version")
                print(version)
            elif args.action == "rollback":
                print(rollback(collection, base, args.expect, args.target))
            else:
                run = scheduled_update if args.scheduled else update
                print(run(collection, base, reviews, args.year, args.labels, expected=args.expect))
    except HTTPError as exc:
        raise SystemExit(f"{args.action} stopped (HTTP {exc.code}). Check source access before retrying.") from None
    except Exception as exc:
        # Do not send connection details to a service journal.
        raise SystemExit(f"{args.action} failed ({type(exc).__name__}). Check status and dry-run before retrying.") from None


if __name__ == "__main__":
    main()
