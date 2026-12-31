"""Read the site's actual table layouts, including legacy pages and footers."""
import csv
import hashlib
import json
import re
from copy import deepcopy
from pathlib import Path

from backend.roster_audit import load_roster
from backend.stats import BAT_FIELDS, PIT_FIELDS, outs, pitching_totals

ROOT = Path(__file__).resolve().parents[1]
ORIGINAL_DIGEST = "b89b5452f124ac83a95ef99d3d591f4d058063a72139cd84ec896072df6fe09d"
HUDSON = "retired-players/hudsoti01"
HUDSON_DIGEST = "6ab53a7f26721fc9bf4daa02d969ab0a14ba4e5caa8a073b00f06094e2ec4539"
RELEASE_DIGEST = "7611f1a926d48dee48a87de6b96579fe53aa2ddd8bbc12ed76e1d79fbed0c15c"
LAYOUTS = {
    "bat": ["Year", "Team", *BAT_FIELDS],
    "pit": ["Year", "Team", *PIT_FIELDS],
    "legacy": "Year Team G GS W L ERA SV IP ER WHIP".split(),
}
LABELS = {"AVG": "BA", "WAR": "fWAR"}


def digest(data):
    return hashlib.sha256(json.dumps(data, sort_keys=True, allow_nan=False).encode()).hexdigest()


def baseline():
    pages = {}
    for path in sorted(ROOT.glob("*players/*.html")):
        html = path.read_text(encoding="utf-8")
        tables = []
        for block in re.findall(r'<table [^>]*season-stats-table.*?</table>', html, re.S):
            headers = re.findall(r"<th [^>]*>(.*?)</th>", block)
            layout = next(k for k, cols in LAYOUTS.items()
                          if headers == [LABELS.get(c, c) for c in cols])
            body, footer = block.split("</tbody>")
            rows = [[None if v in ("", "NA") else v for v in re.findall(r"<td>(.*?)</td>", tr)]
                    for tr in re.findall(r"<tr>(.*?)</tr>", body.split("<tbody>")[1])]
            totals = re.findall(r"<td>(.*?)</td>", footer)
            if layout == "legacy":
                if totals[:2] != ["Career", "-"]:
                    raise ValueError(path)
                totals = totals[2:]
                # The old importer only read bare <tr> tags. Count each grouped
                # total once. Its individual team lines stay in the original HTML.
                for tr in re.findall(r'<tr [^>]*data-group-role="total"[^>]*>(.*?)</tr>', body):
                    total = re.findall(r"<td>(.*?)</td>", tr)
                    if total[1] != "TOT" or body.count(f'<td>{total[0]}</td>') != 3:
                        raise ValueError(f"Unexpected split season on {path}")
                    total[1] = "2 Tms"
                    rows.append(total)
                rows.sort()
            elif "<strong>Totals</strong>" not in footer:
                raise ValueError(path)
            tables.append(dict(layout=layout, headers=headers, rows=rows, totals=[None if v == "NA" else v for v in totals]))
        if tables:
            pages[path.parent.name + "/" + path.stem] = tables
    if {p["playerID"] for p in load_roster()} - {p.split("/")[1] for p in pages}:
        raise ValueError("Roster page missing")
    validate(pages, pages)
    if digest(pages) != RELEASE_DIGEST or digest(pages.get(HUDSON)) != HUDSON_DIGEST:
        raise ValueError("Static tables changed. Review coverage before changing the baseline digest.")
    for page, tables in pages.items():
        for table in tables:
            if table["layout"] == "pit":
                fields = table["headers"]
                totals = dict(zip(fields[3:], table["totals"], strict=True))
                check = pitching_totals(dict(zip(fields, row, strict=True)) for row in table["rows"])
                if (outs(totals["IP"]) != outs(check["IP"])
                        or any(check[k] != totals[k] for k in ("ERA", "WHIP"))):
                    raise ValueError(f"Pitching totals disagree with the displayed seasons: {page}")
    return pages


def original_pages(base):
    """Reverse the reviewed cell changes to prove the exact original seed."""
    if digest(base) != RELEASE_DIGEST:
        raise ValueError("Unexpected historical migration input")
    pages = deepcopy({k: v for k, v in base.items() if k != HUDSON})
    for tables in pages.values():
        for table in tables:
            if table["layout"] == "legacy":
                table["rows"] = [r for r in table["rows"] if r[1] != "2 Tms"]
    with (ROOT / "backend/migrations/pitching_corrections.csv").open(encoding="utf-8-sig", newline="") as stream:
        for edit in csv.DictReader(stream):
            table, = (t for t in pages[edit["page"]] if t["layout"] == "pit")
            i = table["headers"].index(edit["field"])
            if edit["season"] == "career":
                cells = table["totals"]
                i -= 3
            else:
                cells, = (r for r in table["rows"] if r[0] == edit["season"])
            if i < 0 or cells[i] != edit["after"]:
                raise ValueError(f"Conflicting pitching correction for {edit['page']}")
            cells[i] = edit["before"]
    if digest(pages) != ORIGINAL_DIGEST:
        raise ValueError("Corrections do not reproduce the original snapshot")
    return pages


def validate(pages, prior):
    if not pages or pages.keys() != prior.keys():
        raise ValueError("Page coverage changed")
    for page, tables in pages.items():
        for table, old in zip(tables, prior[page], strict=True):
            layout = old["layout"]
            width = len(LAYOUTS[layout])
            offset = 2 if layout == "legacy" else 3
            if (table["headers"] != old["headers"] or table["layout"] != layout
                    or len(table["totals"]) != width - offset):
                raise ValueError(f"Layout changed: {page}")
            rows = table["rows"]
            years = [r[0] for r in rows]
            if not rows or years != sorted(set(years)) or not {r[0] for r in old["rows"]} <= set(years):
                raise ValueError(f"Missing or duplicate season: {page}")
            for row in rows:
                if (len(row) != width or not re.fullmatch(r"\d{4}", row[0])
                        or not re.fullmatch(r"[A-Z0-9]{2,4}|[2-9] Tms", row[1])):
                    raise ValueError(f"Invalid season: {page} {row}")
            for value in table["totals"] + [v for row in rows for v in row[2:]]:
                if value is not None and not re.fullmatch(r"-?\d*\.?\d+", value):
                    raise ValueError(f"Invalid stat: {page} {value}")


def history():
    """Only matched seasons contribute coverage. Preserve multi-team labels."""
    teams = {}
    path = ROOT / "backend/updater/season_coverage.csv"
    with path.open(encoding="utf-8-sig", newline="") as handle:
        reader = csv.reader(handle, strict=True)
        if next(reader, None) != ["playerID", "kind", "season", "team"]:
            raise ValueError("Invalid season coverage header")
        for player, kind, year, team in reader:
            key = player, kind, year
            if (key in teams or not re.fullmatch(r"[a-z0-9]+", player)
                    or kind not in ("bat", "pit") or not re.fullmatch(r"[0-9]{4}", year)
                    or not re.fullmatch(r"[A-Z0-9]{2,4}|[2-9] Tms", team)):
                raise ValueError(f"Invalid or duplicate season coverage: {key}")
            teams[key] = team
    if not teams:
        raise ValueError("Empty season coverage")
    return teams

