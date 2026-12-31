"""Select the fields Hall Ledger displays from FanGraphs season rows."""

from html.parser import HTMLParser
from decimal import Decimal, ROUND_HALF_UP

BAT_FIELDS = (
    "Age",
    "G",
    "PA",
    "AB",
    "H",
    "HR",
    "RBI",
    "R",
    "SB",
    "AVG",
    "OBP",
    "SLG",
    "OPS",
    "WAR",
)
PIT_FIELDS = (
    "Age",
    "G",
    "GS",
    "W",
    "L",
    "SV",
    "IP",
    "H",
    "BB",
    "SO",
    "ERA",
    "WHIP",
    "WAR",
)


def outs(ip):
    """An innings suffix is the number of outs, never a decimal fraction."""
    tenths = Decimal(str(ip)) * 10
    if not tenths.is_finite() or tenths < 0 or tenths != int(tenths) or tenths % 10 > 2:
        raise ValueError(f"Invalid baseball IP: {ip}")
    return int(tenths) // 10 * 3 + int(tenths) % 10


def pitching_totals(seasons):
    """Reconstruct only unambiguous counting totals. Never average rate stats."""
    total = earned = runners = 0
    for row in seasons:
        count = outs(row["IP"])
        if count == 0:
            raise ValueError("Innings required to verify ERA")
        # A displayed two-place rate determines ER only when exactly one
        # nonnegative integer fits its rounding interval, including ties.
        era = Decimal(str(row["ERA"]))
        tolerance = Decimal("0.005")
        er = round(era * count / 27)
        if er < 0 or abs(era - Decimal(27 * er) / count) > tolerance or any(
                abs(era - Decimal(27 * other) / count) <= tolerance
                for other in (er - 1, er + 1) if other >= 0):
            raise ValueError("Season ERA does not determine unique earned runs")
        h, bb = (Decimal(str(row[key])) for key in ("H", "BB"))
        if any(x < 0 or int(x) != x for x in (h, bb)):
            raise ValueError("Invalid pitching counts")
        if abs(Decimal(str(row["WHIP"])) - 3 * (h + bb) / count) > tolerance:
            raise ValueError("Season WHIP conflicts with hits, walks and innings")
        total += count
        earned += er
        runners += int(h + bb)
    if not total:
        raise ValueError("No pitching seasons")

    def rate(numerator):
        return str((Decimal(numerator) / total).quantize(Decimal(".01"), rounding=ROUND_HALF_UP))

    return {"IP": f"{total // 3}.{total % 3}", "ERA": rate(27 * earned), "WHIP": rate(3 * runners)}


class _TextOnly(HTMLParser):
    def __init__(self):
        super().__init__(convert_charrefs=True)
        self.parts = []

    def handle_data(self, data):
        self.parts.append(data)


def project_row(row: dict, season: int, stats: str, *, fields=None) -> dict:
    """Keep displayed stats and identifiers, leaving missing values as None."""
    if stats not in ("bat", "pit"):
        raise ValueError("stats must be 'bat' or 'pit'")
    if not isinstance(row, dict):
        raise ValueError("Expected a FanGraphs row")
    if fields is None:
        fields = BAT_FIELDS if stats == "bat" else PIT_FIELDS
    required = ("playerid", "PlayerName", "Team") + tuple(fields)
    missing = [key for key in required if key not in row]
    if missing:
        raise ValueError(f"Missing FanGraphs fields: {', '.join(missing)}")
    if (
        not row["playerid"]
        or not isinstance(row["PlayerName"], str)
        or not isinstance(row["Team"], str)
    ):
        raise ValueError("Invalid player identity or team")
    if not row["PlayerName"].strip():
        raise ValueError("Empty player name")
    parser = _TextOnly()
    parser.feed(row["Team"])
    parser.close()
    team = "".join(parser.parts).strip()
    return {
        "fangraphs_id": str(row["playerid"]),
        "name": row["PlayerName"].strip(),
        "season": season,
        "kind": stats,
        "team": team,
        "stats": {key: row[key] for key in fields},
    }
