"""Build the /kris adversarial-challenge prompts for every contested reference (Phase 4 prep).

Run from submission/:  python code/build_kris_challenge.py
Writes data/analysis/kris/challenge/prompts/<ref_id>_claude.md and <ref_id>_codex.xml
"""
import json
import os
from pathlib import Path

root = Path(__file__).resolve().parents[1]
home = Path(os.environ.get("USERPROFILE") or os.environ["HOME"])
skill = home / ".claude" / "skills" / "kris"
kris = root / "data" / "analysis" / "kris"
input_bib = root / "data" / "analysis" / "kris_all.bib"

rec = json.load(open(kris / "reconciliation.json", encoding="utf-8"))
refs_raw = json.load(open(kris / "refs.json", encoding="utf-8"))
refs = {r["ref_id"]: r for r in refs_raw} if isinstance(refs_raw, list) else refs_raw
tpl_c = (skill / "templates" / "challenge_prompt_claude.md").read_text(encoding="utf-8")
tpl_x = (skill / "templates" / "challenge_prompt_codex.xml").read_text(encoding="utf-8")
(kris / "challenge" / "prompts").mkdir(parents=True, exist_ok=True)


def display(ref):
    keys = ("bib_key", "entry_type", "title", "author", "authors", "year", "journal", "booktitle", "publisher", "doi", "note")
    return "\n".join(f"{k}: {ref.get(k)}" for k in keys if ref.get(k))


def block(v):
    if not v:
        return "(no evidence recorded)"
    lines = [f"- verdict: {v.get('verdict')} (confidence {v.get('confidence')})"]
    if v.get("notes"):
        lines.append(f"- notes: {v.get('notes')}")
    for e in v.get("evidence") or []:
        lines.append(f"- **{e.get('step')}** | {e.get('url')} | {e.get('result')} | {e.get('metric') or e.get('quote') or ''}")
    return "\n".join(lines)


rows = {x["ref_id"]: x for x in rec["rows"]}
for rid in rec["contested_ids"]:
    x = rows[rid]
    ref = refs.get(rid, {})
    c, d = x.get("claude_initial") or {}, x.get("codex_initial") or {}
    subs = {
        "{{REF_ID}}": rid, "{{BIB_KEY}}": x["bib_key"],
        "{{CLAUDE_VERDICT}}": str(c.get("verdict")), "{{CLAUDE_CONFIDENCE}}": str(c.get("confidence")),
        "{{CODEX_VERDICT}}": str(d.get("verdict")), "{{CODEX_CONFIDENCE}}": str(d.get("confidence")),
        "{{REF_DISPLAY}}": display(ref) or f"title: {x.get('title')}",
        "{{CLAUDE_EVIDENCE_BLOCK}}": block(c), "{{CODEX_EVIDENCE_BLOCK}}": block(d),
        "{{KRIS_DIR}}": str(kris), "{{INPUT_BIB}}": str(input_bib),
    }
    pc, px = tpl_c, tpl_x
    for k, v in subs.items():
        pc = pc.replace(k, v)
        px = px.replace(k, v)
    (kris / "challenge" / "prompts" / f"{rid}_claude.md").write_text(pc, encoding="utf-8")
    (kris / "challenge" / "prompts" / f"{rid}_codex.xml").write_text(px, encoding="utf-8")
    print("built", rid, x["bib_key"], c.get("verdict"), "vs", d.get("verdict"))
