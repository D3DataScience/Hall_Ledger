"""Refresh explicitly reviewed identities as one all-or-nothing batch."""
import csv
import hashlib
import io
import math
import re
import unicodedata
from copy import deepcopy
from datetime import date
from decimal import Decimal
from functools import cache
from urllib.request import Request

from backend.fangraphs import MAX_PLAYERS, _read_page, fetch_season
from backend.roster_audit import load_roster, name_key
from backend.stats import outs, pitching_totals, project_row
from backend.tables import LAYOUTS, history, validate

PRECISION = {"AVG": 3, "OBP": 3, "SLG": 3, "OPS": 3, "ERA": 2, "WHIP": 2, "WAR": 1}


def verify_evidence(row, player):
    """Check the corroborating columns on the dry-run crosswalk."""
    def folded(value):
        return name_key(unicodedata.normalize("NFD", value))

    if (not re.fullmatch("[1-9][0-9]*", row["mlbam_id"])
            or row["source_group"] != player["source_group"]
            or str(date.fromisoformat(row["mlb_debut"]).year) != row["debut"]
            or date.fromisoformat(row["birth_date"]) >= date.fromisoformat(row["mlb_debut"])
            or any(folded(row[field]) != folded(player["name"])
                   for field in ("register_name", "mlb_name", "feed_name"))
            or not re.fullmatch("[0-9]{4}", row["checked_year"])):
        raise ValueError(f"Conflicting identity evidence: {row['player_id']}")


def approvals(records, roster, *, allow_verified=False):
    pool = {r["playerID"]: r for r in roster}
    result = {}
    used = set()
    mlb_ids = set()
    for row in records:
        key, fg = row["player_id"], row["fangraphs_id"]
        player = pool.get(key)
        accepted = row["status"] == "approved" or (allow_verified and row["status"] == "verified")
        if (not player or key in result or fg in used or not re.fullmatch("[1-9][0-9]*", fg)
                or not accepted or row["name"] != player["name"]
                or row["debut"] != player["debut_year"] or player["debut"] == "NA"
                or not name_key(row["feed_name"]) or not row["evidence"].strip()
                or (name_key(row["feed_name"]) != name_key(row["name"])
                    and row.get("alias_review") != "confirmed")
                or player["fangraphs_playerid"] not in ("", fg)):
            raise ValueError(f"Unreviewed or conflicting identity: {key}")
        if row["status"] == "verified" or "mlbam_id" in row:
            verify_evidence(row, player)
            if row["mlbam_id"] in mlb_ids:
                raise ValueError(f"MLB ID collision: {key}")
            mlb_ids.add(row["mlbam_id"])
        result[key] = row
        used.add(fg)
    if not result:
        raise ValueError("No reviewed identities")
    return result


def read_reviews(path, *, allow_verified=False, approved_sha256=None):
    content = path.read_bytes()
    if approved_sha256 is not None:
        if hashlib.sha256(content).hexdigest() != approved_sha256:
            raise ValueError("Review file changed or missing explicit approval")
        allow_verified = True
    with io.StringIO(content.decode("utf-8-sig"), newline="") as handle:
        reader = csv.DictReader(handle)
        fields = reader.fieldnames or []
        required = {"player_id", "name", "debut", "fangraphs_id", "feed_name", "status", "evidence"}
        if not required.issubset(fields) or len(fields) != len(set(fields)):
            raise ValueError("Expected a review CSV with unique columns, not a candidate report")
        return approvals(reader, load_roster(), allow_verified=allow_verified)


def coverage(reviews, labels=None):
    teams = history()
    seen = set()
    if labels:
        with labels.open(encoding="utf-8-sig", newline="") as handle:
            for row in csv.DictReader(handle):
                player, kind, year = row["player_id"], row["kind"], row["year"]
                key = player, kind, year
                if (player not in reviews or kind not in ("bat", "pit") or key in seen
                        or " Tms" in teams.get(key, "")
                        or not re.fullmatch(r"[0-9]{4}", year)
                        or not re.fullmatch(r"[2-9] Tms", row["team"])
                        or not row["evidence"].strip()):
                    raise ValueError(f"Invalid or conflicting team label: {key}")
                seen.add(key)
                teams[key] = row["team"]
    return teams


def display(field, value, legacy=False):
    if type(value) not in (int, float) or not math.isfinite(value) or (value < 0 and field != "WAR"):
        raise ValueError(f"Missing or invalid {field}: {value}")
    if field == "IP":
        outs(value)
        return f"{value:.1f}" if legacy else f"{value:g}"
    if field in PRECISION:
        text = f"{value:.{PRECISION[field]}f}"
        if text == "-0.0":
            return "0.0"
        return text.lstrip("0") if PRECISION[field] == 3 else text
    if value != int(value):
        raise ValueError(f"Fractional count: {field}")
    return str(int(value))


def check_precision(field, actual, expected):
    # Half a displayed unit also covers feeds just either side of a rounding tie.
    if abs(actual - expected) > 0.5 * 10 ** -PRECISION[field]:
        raise ValueError(f"Inconsistent {field}")


def check_rates(stats):
    def verify(field, expected):
        check_precision(field, stats[field], expected)

    if "AVG" in stats:
        if stats["AB"]:
            verify("AVG", stats["H"] / stats["AB"])
        verify("OPS", stats["OBP"] + stats["SLG"])
    elif outs(stats["IP"]):
        if "ER" in stats:
            verify("ERA", 27 * stats["ER"] / outs(stats["IP"]))
        else:
            verify("WHIP", 3 * (stats["H"] + stats["BB"]) / outs(stats["IP"]))


def _checked(raw, review, kind, end, columns):
    data = project_row(raw, raw.get("Season"), kind, fields=columns)
    if (data["fangraphs_id"] != review["fangraphs_id"]
            or data["name"] != review["feed_name"]
            or ("mlbam_id" in review and str(raw.get("xMLBAMID")) != review["mlbam_id"])
            or type(data["season"]) is not int
            or not int(review["debut"]) <= data["season"] <= end):
        raise ValueError(f"Feed identity or season mismatch: {review['player_id']}")
    return data


def fetch_mlb_splits(mlbam_id, group, year):
    url = (f"https://statsapi.mlb.com/api/v1/people/{mlbam_id}/stats"
           f"?stats=season&group={group}&season={year}")
    return _read_page(Request(url, headers={"User-Agent": "HallLedger/1.0", "Accept": "application/json"}))


def _trade_label(review, kind, year, games, fetch_splits):
    """Accept only complete, independently reconciled MLB regular-season splits."""
    group = "hitting" if kind == "bat" else "pitching"
    payload = fetch_splits(review["mlbam_id"], group, year)
    error = f"Conflicting MLB team splits: {review['player_id']} {kind} {year}"
    clubs = {}
    aggregate = None
    try:
        block, = payload["stats"]
        if block["type"]["displayName"] != "season" or block["group"]["displayName"] != group:
            raise ValueError(error)
        for split in block["splits"]:
            count = split["stat"]["gamesPlayed"]
            if (split["season"] != year or split["gameType"] != "R" or split["sport"]["id"] != 1
                    or split["player"]["id"] != int(review["mlbam_id"])
                    or split["player"]["fullName"] != review["mlb_name"]
                    or type(count) is not int or count <= 0):
                raise ValueError(error)
            if "team" not in split:
                if aggregate is not None or count != games or type(split["numTeams"]) is not int:
                    raise ValueError(error)
                aggregate = split["numTeams"]
            else:
                club = split["team"]["id"]
                if type(club) is not int or club <= 0 or club in clubs:
                    raise ValueError(error)
                clubs[club] = count
    except (KeyError, TypeError, ValueError):
        raise ValueError(error) from None
    if aggregate != len(clubs) or not 2 <= len(clubs) <= 9 or sum(clubs.values()) != games:
        raise ValueError(error)
    return f"{aggregate} Tms"


def _seasons(table, review, annual, end, teams, fetch_splits):
    layout = table["layout"]
    legacy = layout == "legacy"
    kind = "bat" if layout == "bat" else "pit"
    key = review["player_id"]
    fields = LAYOUTS[layout][2:]
    prior = {r[0]: r for r in table["rows"]}
    expected = {year for player, role, year in teams if (player, role) == (key, kind)}
    expected.update(prior)

    rows = {}
    for raw in annual:
        data = _checked(raw, review, kind, end, fields)
        year = str(data["season"])
        team = data["team"]
        previous = prior.get(year)
        values = data["stats"]
        stats = [display(f, values[f], legacy) for f in fields]
        check_rates(values)
        prior_games = int(previous[2 + fields.index("G")]) if previous else 0
        if values["G"] <= 0 or values["G"] < prior_games:
            raise ValueError(f"Games regressed: {key} {year}")
        label = teams.get((key, kind, year))
        prior_multi = previous and " Tms" in previous[1]
        if (team == "- - -" and label is None and review.get("mlbam_id") and review.get("mlb_name")
                and data["season"] > int(review["checked_year"])
                and (not prior_multi or values["G"] > prior_games)):
            label = _trade_label(review, kind, year, values["G"], fetch_splits)
            if prior_multi and int(label[0]) < int(previous[1][0]):
                raise ValueError(f"Team count regressed: {key} {year}")
        elif prior_multi:
            if label and label != previous[1]:
                raise ValueError(f"Team conflict: {key} {year}")
            label = previous[1]
        if team == "- - -" and label and " Tms" in label:
            team = label
        if (year in rows or not re.fullmatch(r"[A-Z0-9]{2,4}|[2-9] Tms", team)
                or team in ("NA", "TOT") or (label and " Tms" in label and team != label)):
            raise ValueError(f"Duplicate season or unresolved team: {key} {year}")
        rows[year] = [year, team, *stats]
    if not rows or not expected <= rows.keys():
        raise ValueError(f"Missing seasons: {key} {expected - rows.keys()}")
    if "checked_year" in review:
        # The independent check records a minimum. Games may accrue after review.
        year = review["checked_year"]
        games = review[kind + "_games"]
        if (not games or year not in rows or int(games) <= 0
                or int(rows[year][2 + fields.index("G")]) < int(games)):
            raise ValueError(f"Check MLB game coverage: {key} {kind} {year}")
    return [rows[y] for y in sorted(rows)]


def replacement(table, review, annual, career, end, teams):
    rows = _seasons(table, review, annual, end, teams, fetch_mlb_splits)
    return _with_totals(table, review, annual, career, end, rows)


def _with_totals(table, review, annual, career, end, rows):
    key, layout = review["player_id"], table["layout"]
    kind = "bat" if layout == "bat" else "pit"
    legacy = layout == "legacy"
    total_fields = LAYOUTS[layout][2 if legacy else 3:]
    totals = _checked(career, review, kind, end, total_fields)["stats"]
    if career["Season"] != int(rows[0][0]):
        raise ValueError(f"Career start mismatch: {key}")
    formatted = [display(f, totals[f], legacy) for f in total_fields]
    check_rates(totals)
    if layout == "pit":
        # Hot and historical results use identical out-based career arithmetic.
        computed = pitching_totals(annual)
        for field in ("ERA", "WHIP"):
            check_precision(field, totals[field], float(computed[field]))
            formatted[total_fields.index(field)] = computed[field]
    for f in total_fields:
        if f in PRECISION and f != "WAR":
            continue  # Feed aggregate supplies rates with their true denominators.
        convert = outs if f == "IP" else Decimal
        summed = sum(convert(str(r[f])) for r in annual)
        if f == "WAR":
            check_precision(f, totals[f], float(summed))
        elif summed != convert(str(totals[f])):
            raise ValueError(f"Career {f} mismatch: {key}")
    return {**table, "rows": rows, "totals": formatted}


def refresh(pages, reviews, end, teams, fetch=fetch_season, *, fetch_splits=fetch_mlb_splits):
    if not reviews or not reviews.keys() <= {page.split("/")[1] for page in pages if pages[page]}:
        raise ValueError("No matching table for reviewed identity")
    result = deepcopy(pages)
    splits = cache(fetch_splits)  # Only for this run, including duplicate profile layouts.
    debuts = {}
    for kind in ("bat", "pit"):
        jobs = []
        for page, tables in result.items():
            key = page.split("/")[1]
            for index, table in enumerate(tables):
                if key in reviews and (kind == "bat") == (table["layout"] == "bat"):
                    jobs.append((page, index, key))
        ids = sorted({reviews[key]["fangraphs_id"] for _, _, key in jobs})
        for i in range(0, len(ids), MAX_PLAYERS):
            batch = ids[i:i + MAX_PLAYERS]
            start = min(int(r["debut"]) for r in reviews.values() if r["fangraphs_id"] in batch)
            annual = {fg: [] for fg in batch}
            totals = {}
            for row in fetch(end, kind, start=start, players=batch, individual=True):
                fg = str(row["playerid"])
                if fg not in annual:
                    raise ValueError("Unexpected player in annual response")
                annual[fg].append(row)
            # Validate all roles in this batch before asking for another page of data.
            prepared = {}
            for page, index, key in jobs:
                review = reviews[key]
                fg = review["fangraphs_id"]
                if fg in annual:
                    prepared[page, index, key] = _seasons(
                        pages[page][index], review, annual[fg], end, teams, splits)
            for row in fetch(end, kind, start=start, players=batch, individual=False):
                fg = str(row["playerid"])
                if fg in totals or fg not in batch:
                    raise ValueError("Unexpected or duplicate career")
                totals[fg] = row
            if totals.keys() != annual.keys():
                raise ValueError("Incomplete career response")
            for (page, index, key), rows in prepared.items():
                review = reviews[key]
                fg = review["fangraphs_id"]
                result[page][index] = _with_totals(
                    pages[page][index], review, annual[fg], totals[fg], end, rows)
                first = rows[0][0]
                debuts[key] = min(first, debuts.get(key, first))
    for key, review in reviews.items():
        if "mlbam_id" in review and debuts[key] != review["debut"]:
            raise ValueError(f"FanGraphs debut does not match MLB: {key}")
    validate(result, pages)
    return result
