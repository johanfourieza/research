"""Build the combined .bib for the /kris citation audit.

Concatenates the paper bibliography (paper/references.bib) with one @misc entry per
unique citation string emitted inside the 46 LLM review flags that were rated in the
blind panel (data/analysis/evidence_all.csv, rated == TRUE). The title field carries the
full raw citation string so the auditors see exactly what the model emitted.

Run from submission/:  python code/build_kris_bib.py
"""
import csv
import re
from pathlib import Path

root = Path(__file__).resolve().parents[1]
rows = list(csv.DictReader(open(root / "data/analysis/evidence_all.csv", encoding="utf-8")))
rated = [r for r in rows if r["rated"] == "TRUE"]
uniq = {}
for r in rated:
    uniq.setdefault(r["citation"].strip(), []).append(r["flag_key"])


def esc(s):
    return s.replace("{", "(").replace("}", ")").replace("\\", "/")


entries = []
for i, (c, keys) in enumerate(uniq.items(), 1):
    m = re.match(r"^(.*?)\s*\((\d{4}[a-z]?)\)", c)
    au = m.group(1).strip(" ,.") if m else ""
    yr = m.group(2) if m else ""
    doi = re.search(r"10\.\d{4,9}/[^\s,;)]+", c)
    e = f"@misc{{flagcite{i:03d},\n  author = {{{esc(au)}}},\n  year = {{{yr}}},\n  title = {{{esc(c)}}},\n"
    if doi:
        e += f"  doi = {{{doi.group(0).rstrip('.')}}},\n"
    e += ("  note = {Citation attached to LLM review flag(s) " + "; ".join(keys)
          + ". The title field holds the full citation string as emitted by the model.}\n}\n")
    entries.append(e)

bib = open(root / "paper/references.bib", encoding="utf-8").read()
out = root / "data/analysis/kris_all.bib"
out.write_text(bib.rstrip() + "\n\n% ---- Citations emitted inside the 46 rated LLM review flags (raw strings) ----\n\n"
               + "\n".join(entries), encoding="utf-8")
print("paper entries:", bib.count("\n@") + (1 if bib.startswith("@") else 0), "| flag citations:", len(entries), "->", out)
