"""Substitute the /kris agent prompt templates for every assigned batch (Phase 2 prep).

Run from submission/:  python code/build_kris_prompts.py
Writes data/analysis/kris/claude/prompts/agent_NN.md and data/analysis/kris/codex/prompts/agent_NN.xml
"""
import json
import os
from pathlib import Path

root = Path(__file__).resolve().parents[1]
home = Path(os.environ.get("USERPROFILE") or os.environ["HOME"])
skill = home / ".claude" / "skills" / "kris"
kris = root / "data" / "analysis" / "kris"
input_bib = root / "data" / "analysis" / "kris_all.bib"

a = json.load(open(kris / "assignment.json", encoding="utf-8"))
k = a["k"]
tpl_c = (skill / "templates" / "claude_subagent_prompt.md").read_text(encoding="utf-8")
tpl_x = (skill / "templates" / "codex_prompt.xml").read_text(encoding="utf-8")

def sub(t, n, ids):
    return (t.replace("{{AGENT_N_PADDED}}", f"{n:02d}").replace("{{AGENT_N}}", str(n)).replace("{{K}}", str(k))
             .replace("{{REF_IDS_CSV}}", ",".join(ids)).replace("{{SKILL_DIR}}", str(skill))
             .replace("{{KRIS_DIR}}", str(kris)).replace("{{INPUT_BIB}}", str(input_bib)))

(kris / "claude" / "prompts").mkdir(parents=True, exist_ok=True)
(kris / "codex" / "prompts").mkdir(parents=True, exist_ok=True)
for side, tpl, ext in (("claude", tpl_c, "md"), ("codex", tpl_x, "xml")):
    for batch in a[side]:
        n = batch["agent_n"]
        out = kris / side / "prompts" / f"agent_{n:02d}.{ext}"
        out.write_text(sub(tpl, n, batch["ref_ids"]), encoding="utf-8")
        print(side, n, len(batch["ref_ids"]), "->", out)
