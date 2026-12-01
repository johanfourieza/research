#!/usr/bin/env python3
"""Second-provider (monoculture) robustness check: specialist stage only.

Re-runs the SPECIALIST stage of the v2 panel review with an OpenAI model via the
Codex CLI (`codex exec`) for the same panels that the Opus 4.8 scoping stage
selected. Scoping and aggregation are NOT re-run, so the check isolates the
specialist stage.

Prompt assembly replicates `run_expanded_reviews.mjs::specialistRequests` exactly:
  * template = the body of instrument/specialist_prompt.md BELOW the first
    Markdown separator line (`---`), so the documentation header is not sent;
  * placeholders {{SUBFIELD_NAME}}, {{SUBFIELD_VIEWPOINT}}, {{POLICY_ID}},
    {{POLICY_TITLE}}, {{POLICY_TEXT}} are replaced sequentially in that order;
  * the subfield name and viewpoint come from the palette table in
    instrument/subfields.md (columns 2 and 4), falling back to the palette id and
    the scoping reason if the id is not in the table;
  * the policy text is the full wiki Markdown file for the policy, verbatim;
  * the specialist JSON schema is appended verbatim between
    "--- BEGIN REQUIRED JSON SCHEMA ---" and "--- END REQUIRED JSON SCHEMA ---".

Model output is saved verbatim. JSON is parsed with the same procedure as the Node
runner (strip a code fence; try JSON; else slice first "{" to last "}"). Nothing is
completed, edited or paraphrased. Standard library only.
"""

import csv
import datetime as dt
import json
import os
import re
import shutil
import subprocess
import sys
import threading
from concurrent.futures import ThreadPoolExecutor, as_completed
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SUBMISSION = ROOT / "submission"
INSTRUMENT = SUBMISSION / "instrument"
MANIFEST = SUBMISSION / "data" / "raw" / "policies" / "source_manifest.csv"
WIKI_DIR = SUBMISSION / "data" / "raw" / "policies" / "policy_wiki" / "papers"
EXPANDED_DIR = SUBMISSION / "data" / "reviews" / "expanded"
OUT_DIR = SUBMISSION / "data" / "reviews" / "second_provider"
LOG_FILE = OUT_DIR / "run_log.csv"

POLICIES = ["capital_flow_2026", "pie_2026", "renal_dialysis_2026"]
MODEL = "gpt-5.6-sol"            # ~/.codex/config.toml default; passed explicitly with -m
REASONING_EFFORT = "high"        # ~/.codex/config.toml default; passed explicitly with -c
MAX_WORKERS = 3
CALL_TIMEOUT_S = 3600
CODEX_HOME = Path(os.environ.get("CODEX_HOME", Path.home() / ".codex"))
# On Windows the npm shim is codex.cmd; shutil.which resolves PATHEXT so subprocess can find it.
CODEX_BIN = shutil.which("codex") or "codex"

LOG_FIELDS = ["policy_id", "subfield", "start_utc", "end_utc", "seconds", "model_requested",
              "model_in_session_log", "reasoning_effort", "exit_code", "thread_id", "input_tokens",
              "cached_input_tokens", "output_tokens", "reasoning_output_tokens", "parse_status",
              "n_flags", "identity_ok", "note"]
LOG_LOCK = threading.Lock()


def now_utc():
    return dt.datetime.now(dt.timezone.utc).replace(microsecond=0).isoformat()


def read_text(path):
    return Path(path).read_text(encoding="utf-8")


def manifest_titles():
    with open(MANIFEST, encoding="utf-8", newline="") as fh:
        return {row["policy_id"]: row["title"] for row in csv.DictReader(fh)}


def wiki_by_policy():
    out = {}
    for name in sorted(os.listdir(WIKI_DIR)):
        if not name.endswith(".md"):
            continue
        text = read_text(WIKI_DIR / name)
        m = re.search(r'^citekey:\s*["\']?([^"\'\r\n]+)["\']?\s*$', text, re.M)
        if m:
            out[m.group(1)] = text
    return out


def palette():
    fields = {}
    for line in read_text(INSTRUMENT / "subfields.md").split("\n"):
        line = line.rstrip("\r")
        if not line.startswith("|") or re.match(r"^\|\s*(id|---)", line):
            continue
        cells = [c.strip() for c in line.split("|")[1:-1]]
        if len(cells) >= 4:
            fields[cells[0]] = {"id": cells[0], "name": cells[1], "viewpoint": cells[3]}
    return fields


def runtime_template(name):
    text = read_text(INSTRUMENT / name)
    m = re.search(r"\r?\n---\r?\n", text)
    if not m:
        raise RuntimeError(f"{name}: missing documentation/prompt separator")
    return text[m.end():]


def replace_all(template, values):
    out = template
    for key, value in values.items():          # insertion order, as in the Node runner
        out = out.replace("{{" + key + "}}", value)
    return out


def build_prompt(template, schema, field, policy_id, title, policy_text):
    prompt = replace_all(template, {
        "SUBFIELD_NAME": field["name"],
        "SUBFIELD_VIEWPOINT": field["viewpoint"],
        "POLICY_ID": policy_id,
        "POLICY_TITLE": title,
        "POLICY_TEXT": policy_text,
    })
    prompt += f"\n\n--- BEGIN REQUIRED JSON SCHEMA ---\n{schema}\n--- END REQUIRED JSON SCHEMA ---"
    return prompt


def parse_model_json(text):
    value = text.strip()
    value = re.sub(r"^```(?:json)?\s*", "", value, flags=re.I)
    value = re.sub(r"\s*```$", "", value)
    try:
        return json.loads(value)
    except json.JSONDecodeError:
        pass
    start, end = value.find("{"), value.rfind("}")
    if start >= 0 and end > start:
        return json.loads(value[start:end + 1])
    raise ValueError("Model response did not contain a parseable JSON object.")


def codex_command(prompt_dir, out_file):
    return [
        CODEX_BIN, "exec",
        "--skip-git-repo-check",
        "-s", "read-only",
        "-m", MODEL,
        "-c", f'model_reasoning_effort="{REASONING_EFFORT}"',
        "-C", str(prompt_dir),
        "--color", "never",
        "--json",
        "-o", str(out_file),
        "-",
    ]


def session_model(thread_id):
    """Look up the model recorded in the Codex rollout file for this thread (audit trail)."""
    if not thread_id:
        return ""
    try:
        for path in (CODEX_HOME / "sessions").rglob(f"*{thread_id}*.jsonl"):
            models = set(re.findall(r'"model":"([^"]+)"', read_text(path)))
            return "|".join(sorted(models))
    except OSError:
        pass
    return ""


def append_log(row):
    with LOG_LOCK:
        new = not LOG_FILE.exists()
        with open(LOG_FILE, "a", encoding="utf-8", newline="") as fh:
            writer = csv.DictWriter(fh, fieldnames=LOG_FIELDS)
            if new:
                writer.writeheader()
            writer.writerow({k: row.get(k, "") for k in LOG_FIELDS})


def run_one(policy_id, subfield, prompt):
    pdir = OUT_DIR / policy_id
    prompt_dir = pdir / "prompts"
    prompt_dir.mkdir(parents=True, exist_ok=True)
    prompt_file = prompt_dir / f"{subfield}.md"
    raw_file = pdir / f"{subfield}.raw.txt"
    events_file = pdir / f"{subfield}.events.jsonl"
    stderr_file = pdir / f"{subfield}.stderr.txt"
    json_file = pdir / f"{subfield}.json"
    prompt_file.write_text(prompt, encoding="utf-8")

    row = {"policy_id": policy_id, "subfield": subfield, "model_requested": MODEL,
           "reasoning_effort": REASONING_EFFORT, "start_utc": now_utc()}
    t0 = dt.datetime.now()
    cmd = codex_command(prompt_dir, raw_file)
    try:
        with open(prompt_file, "rb") as fin, open(events_file, "wb") as fout, open(stderr_file, "wb") as ferr:
            proc = subprocess.run(cmd, stdin=fin, stdout=fout, stderr=ferr, timeout=CALL_TIMEOUT_S)
        row["exit_code"] = proc.returncode
    except subprocess.TimeoutExpired:
        row["exit_code"] = "timeout"
        row["note"] = f"timed out after {CALL_TIMEOUT_S}s"
    except FileNotFoundError as err:
        row["exit_code"] = "not_found"
        row["note"] = str(err)
    row["end_utc"] = now_utc()
    row["seconds"] = round((dt.datetime.now() - t0).total_seconds(), 1)

    # Usage and thread id from the JSONL event stream.
    try:
        for line in read_text(events_file).splitlines():
            if not line.strip():
                continue
            ev = json.loads(line)
            if ev.get("type") == "thread.started":
                row["thread_id"] = ev.get("thread_id", "")
            if ev.get("type") == "turn.completed":
                u = ev.get("usage", {})
                for k in ("input_tokens", "cached_input_tokens", "output_tokens", "reasoning_output_tokens"):
                    row[k] = u.get(k, "")
            if ev.get("type") == "error":
                row["note"] = (row.get("note", "") + " " + json.dumps(ev)).strip()
    except (OSError, json.JSONDecodeError):
        pass
    row["model_in_session_log"] = session_model(row.get("thread_id"))

    # Parse the verbatim last message; never edit it.
    if not raw_file.exists() or raw_file.stat().st_size == 0:
        row["parse_status"] = "no_output"
        row["n_flags"] = ""
        row["identity_ok"] = ""
    else:
        raw = read_text(raw_file)
        try:
            parsed = parse_model_json(raw)
            if not isinstance(parsed, dict) or not isinstance(parsed.get("flags"), list):
                raise ValueError("parsed object has no flags array")
            json_file.write_text(json.dumps(parsed, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")
            row["parse_status"] = "parsed"
            row["n_flags"] = len(parsed["flags"])
            row["identity_ok"] = (parsed.get("policy_id") == policy_id and parsed.get("subfield") == subfield)
        except (ValueError, json.JSONDecodeError) as err:
            row["parse_status"] = "parse_failed"
            row["n_flags"] = ""
            row["identity_ok"] = ""
            row["note"] = (row.get("note", "") + f" parse error: {err}").strip()
    append_log(row)
    return row


def main():
    only = set(sys.argv[1:])  # optional: restrict to given policy ids
    OUT_DIR.mkdir(parents=True, exist_ok=True)
    titles = manifest_titles()
    wiki = wiki_by_policy()
    fields = palette()
    template = runtime_template("specialist_prompt.md")
    schema = read_text(INSTRUMENT / "specialist_schema.json")

    # Record the exact command shape once.
    (OUT_DIR / "codex_command.txt").write_text(
        " ".join(codex_command(Path("<policy_dir>/prompts"), Path("<policy_dir>/<subfield>.raw.txt")))
        + "  < <policy_dir>/prompts/<subfield>.md  > <policy_dir>/<subfield>.events.jsonl\n",
        encoding="utf-8")

    jobs = []
    for policy_id in POLICIES:
        if only and policy_id not in only:
            continue
        review = json.loads(read_text(EXPANDED_DIR / f"{policy_id}_review.json"))
        policy_text = wiki[policy_id]
        for selected in review["panel"]:
            sid = selected["subfield"]
            field = fields.get(sid) or {"name": sid, "viewpoint": selected.get("reason", "")}
            json_file = OUT_DIR / policy_id / f"{sid}.json"
            if json_file.exists():
                print(f"skip {policy_id}/{sid}: already parsed", flush=True)
                continue
            jobs.append((policy_id, sid, build_prompt(template, schema, field, policy_id, titles[policy_id], policy_text)))

    print(f"{len(jobs)} specialist calls to run with {MODEL} (effort={REASONING_EFFORT}), {MAX_WORKERS} in parallel", flush=True)
    with ThreadPoolExecutor(max_workers=MAX_WORKERS) as pool:
        futures = {pool.submit(run_one, *job): job[:2] for job in jobs}
        for fut in as_completed(futures):
            pid, sid = futures[fut]
            try:
                r = fut.result()
                print(f"done {pid}/{sid}: exit={r.get('exit_code')} {r.get('parse_status')} flags={r.get('n_flags')} "
                      f"{r.get('seconds')}s model={r.get('model_in_session_log')}", flush=True)
            except Exception as err:  # keep the batch going
                print(f"FAILED {pid}/{sid}: {err}", flush=True)
                append_log({"policy_id": pid, "subfield": sid, "end_utc": now_utc(), "exit_code": "exception",
                            "parse_status": "exception", "note": str(err), "model_requested": MODEL})


if __name__ == "__main__":
    main()
