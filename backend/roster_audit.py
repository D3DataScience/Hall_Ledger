"""Read-only audit of roster IDs against the Chadwick Register.
Source: https://github.com/chadwickbureau/register
Data license: Open Data Commons Attribution License 1.0.
Candidates are not written to MongoDB or accepted automatically.
"""

import csv
import io
from collections import Counter, defaultdict
from pathlib import Path
from urllib.request import urlopen

COMMIT = "836c6e8ad3904d175a6efa858eccc54a59bb8b53"
URL = "https://raw.githubusercontent.com/chadwickbureau/register/{}/data/people-{}.csv"
ROSTER = Path(__file__).resolve().parent.parent / "data" / "fangraphs_player_pool.csv"


def load_roster(path=ROSTER):
    with path.open(encoding="utf-8-sig", newline="") as handle:
        rows = list(csv.DictReader(handle))
    ids = [row["playerID"].strip() for row in rows]
    if not rows or any(not key for key in ids) or len(ids) != len(set(ids)):
        raise ValueError("Roster IDs must be present and unique")
    return rows


def load_register(keys):
    groups = defaultdict(list)
    required = {
        "key_bbref",
        "key_fangraphs",
        "mlb_played_first",
        "name_first",
        "name_last",
    }
    for shard in "0123456789abcdef":
        with urlopen(URL.format(COMMIT, shard), timeout=30) as response:
            reader = csv.DictReader(
                io.TextIOWrapper(response, encoding="utf-8-sig", newline="")
            )
            if not required.issubset(reader.fieldnames or []):
                raise ValueError("Register schema changed")
            for row in reader:
                key = row["key_bbref"].strip()
                if key in keys:
                    groups[key].append(row)
    return groups


def name_key(value):
    return "".join(char for char in value.casefold() if char.isalnum())


def audit(roster, groups):
    counts = Counter(
        row["key_fangraphs"].strip()
        for matches in groups.values()
        for row in matches
        if row["key_fangraphs"].strip()
    )
    report = []
    for player in roster:
        key = player["playerID"].strip()
        matches = groups.get(key, [])
        source = matches[0] if len(matches) == 1 else {}
        fg = source.get("key_fangraphs", "").strip()
        debut = source.get("mlb_played_first", "").strip()
        surname = source.get("name_last", "").strip()
        register_name = (source.get("name_first", "") + " " + surname).strip()
        if not matches:
            status = "missing register record"
        elif len(matches) != 1:
            status = "duplicate register record"
        elif not fg.isascii() or not fg.isdecimal() or fg.startswith("0"):
            status = "missing or invalid FanGraphs ID"
        elif counts[fg] != 1:
            status = "FanGraphs ID collision"
        elif not debut or debut != player["debut_year"].strip():
            status = "debut mismatch or missing"
        elif not name_key(surname) or name_key(surname) not in name_key(player["name"]):
            status = "name mismatch"
        else:
            status = "candidate"
        report.append(
            {
                "player_id": key,
                "name": player["name"],
                "fangraphs_id": fg,
                "register_name": register_name,
                "roster_debut": player["debut_year"],
                "register_debut": debut,
                "status": status,
            }
        )
    return report


def compare_feed(report, rows):
    by_id = defaultdict(set)
    for row in rows:
        by_id[str(row["playerid"]).strip()].add(name_key(row["PlayerName"]))
    comparison = []
    for entry in report:
        names = by_id.get(entry["fangraphs_id"], set())
        if entry["status"] != "candidate":
            feed_status = "not reviewed"
        elif not names:
            feed_status = "not in feed"
        elif len(names) != 1:
            feed_status = "ambiguous feed names"
        elif name_key(entry["name"]) in names:
            feed_status = "name matches feed"
        else:
            feed_status = "feed name mismatch"
        comparison.append({**entry, "feed_status": feed_status})
    return comparison


if __name__ == "__main__":
    roster = load_roster()
    groups = load_register({p["playerID"].strip() for p in roster})
    results = audit(roster, groups)
    print("Register commit:", COMMIT)
    print("Status counts:", dict(Counter(r["status"] for r in results)))
    for result in results:
        if result["status"] != "candidate" or result["player_id"] == "judgeaa01":
            print(result)
