"""Offline cross-checks for the release. Requires only the Python standard library."""
import csv
import gzip
import hashlib
import re
from collections import Counter, defaultdict
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
DATA = ROOT / "data"


def read(name):
    """Keep strings intact, including exact printed precision and missing labels."""
    path = DATA / name
    opener = gzip.open if path.suffix == ".gz" else open
    with opener(path, "rt", encoding="utf-8-sig", newline="") as stream:
        yield from csv.DictReader(stream)


def require(test, message):
    if not test:
        raise ValueError(message)


def consensus(votes, targets, key, fields, expected):
    """Rebuild the majority for each single-choice label. A three-way split is blank."""
    groups = defaultdict(list)
    for row in read(votes):
        groups[row[key]].append(row)
    checks = [row for name in targets for row in read(name)]
    require(len(checks) == len(groups) == expected, votes)
    for row in checks:
        triple = groups[row[key]]
        require(len(triple) == len({v["coder"] for v in triple}) == 3, row[key])
        for field in fields:
            value, n = Counter(v[field] for v in triple).most_common(1)[0]
            require(row[field] == (value if n >= 2 else ""), (row[key], field))


def fingerprint(path):
    # Match the ordered numeric cells against the accepted LaTeX source.
    # Exclude captions and notes. Ignore whitespace and LaTeX accent encoding.
    cells = []
    for line in path.read_text(encoding="utf-8-sig").splitlines():
        if "&" in line:
            cells.append([re.findall(r"-?\d+(?:\.\d+)?", cell)
                          for cell in line.split("&")])
    return hashlib.sha256(repr(cells).encode("ascii")).hexdigest()


def main():
    consensus("affiliation_votes.csv", ["decisions.csv"], "slot_id", ["decision"], 454)
    consensus("validation_votes.csv", ["fm_val_consensus.csv", "fm_val2_consensus.csv"],
              "rec_id", ["method_primary", "jel_primary", "econ_status"], 600)
    # Unlike an article count, each row here belongs to one sampled country.
    totals = Counter()
    for row in read("portfolio.csv.gz"):
        totals[row["source"]] += 1
        if row["in_scope"] == "TRUE" and float(row["w"]) > 0 and row["econ_status"] == "core":
            totals["ZA" if row["cc"] == "ZA" else "other"] += 1
    require(totals == Counter(sol=139291, pilot_consensus=200, ZA=7264, other=65596), totals)
    batches = list(read("citing_counts.csv"))
    # Field counts deduplicate citing works within each batch. This is a
    # different measure from the cited-paper incidence used in Table 5.
    def total(column):
        return sum(float(r["ew"]) * int(r[column]) for r in batches)
    require(round(100 * total("econ") / total("classified"), 1) == 52.4, "Field share")
    tables = list(read("tables.csv"))
    require(len(tables) == len({t["file"] for t in tables}) == 48, "Table index")
    for row in tables:
        path = ROOT / "build" / "tables" / row["file"]
        require(fingerprint(path) == row["numeric_sha256"], row["number"])
    print("Verified 48 table bodies, 454 affiliation decisions, 600 validation records, "
          "139,491 portfolio records and the citing-field share.")


if __name__ == "__main__":
    main()
