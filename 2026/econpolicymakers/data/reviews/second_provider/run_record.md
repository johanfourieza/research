# Second-provider (monoculture) robustness run — specialist stage only

**Date:** 2026-09-02
**Purpose:** Re-run the specialist stage of the v2 panel review with a model from a different provider (OpenAI, via the Codex CLI) on three policies, holding the panel fixed at the subfields the Opus 4.8 scoping stage selected. Scoping and aggregation were not re-run, so the check isolates the specialist stage: identical prompts, identical panels, different model.

## Configuration

| Field | Value |
|---|---|
| Model id | `gpt-5.6-sol` (confirmed in every Codex session rollout under `~/.codex/sessions/2026/09/02/`; `model_provider = "openai"`) |
| Reasoning effort | `high` (passed explicitly; also the `~/.codex/config.toml` default) |
| CLI | OpenAI Codex CLI 0.152.0, `codex exec`, non-interactive, prompt on stdin |
| Sandbox / approvals | `-s read-only`; no approval prompts arise in `exec` mode; `--skip-git-repo-check` because the project is not a git repository; `-C <policy_dir>/prompts` so the working root holds only the prompt file. No AGENTS.md exists in the working root, its parents, or `~/.codex`, so the only text added to the prompt is the Codex CLI's own base instructions (an agent system prompt), which the Opus Batch API run did not have. Codex's file-reading tools were available under the read-only sandbox but the prompt requires none; the policy text is embedded in the prompt. |
| Tools / retrieval | None used by the prompt. No web access. |
| Sampling settings | Not settable via the CLI; provider defaults. |
| Max output tokens | Not capped (no `max_tokens` control in `codex exec`); every envelope closed, unlike the Opus run where 78/128 hit the 3,500-token cap. |
| Structured output | Not used (`--output-schema` omitted) so the prompt conditions match the Opus run, which supplied the schema inside the prompt text. |
| Runner | `submission/code/run_codex_second_provider.py` (Python stdlib). Prompt assembly byte-identical to `run_expanded_reviews.mjs::specialistRequests`, verified for all 24 prompts by extracting the Node runner's functions and comparing. |
| Parallelism | 3 calls at a time. Wall time 2026-09-02 02:26–02:41 UTC; summed call time 2,652.6 s (mean 110.5 s). |
| Tokens | input 704,665 (of which 253,184 cached), output 121,629 (of which 64,685 reasoning). Cost: covered by the Codex subscription; no per-token invoice. |

## Exact command (per call)

```
codex exec --skip-git-repo-check -s read-only -m gpt-5.6-sol -c model_reasoning_effort="high" -C <policy_dir>\prompts --color never --json -o <policy_dir>\<subfield>.raw.txt -  < <policy_dir>/prompts/<subfield>.md  > <policy_dir>/<subfield>.events.jsonl  2> <policy_dir>/<subfield>.stderr.txt
```

`-o` writes the model's final message verbatim to `<subfield>.raw.txt`; `--json` writes the event stream (thread id, token usage) to `<subfield>.events.jsonl`.

## Results

| Policy | Panel (from Opus scoping) | Calls | Exit 0 | Parsed JSON | Flags (GPT) | Flags (Opus specialists, same panel) |
|---|---|---|---|---|---|---|
| capital_flow_2026 | openmacro, finance, monetary, regulation, digital, lawecon, polecon, trade | 8 | 8 | 8 | 48 | 26 |
| pie_2026 | housing, fiscalfed, lawecon, crime, inequality, land, urban, finance | 8 | 8 | 8 | 37 | 29 |
| renal_dialysis_2026 | health, regulation, inequality, io, labour, marketdesign, development, fiscalfed | 8 | 8 | 8 | 37 | 30 |
| **Total** | | **24** | **24** | **24** | **122** | **85** |

Per-subfield flag counts are in `run_log.csv`. Opus counts are from `data/reviews/expanded_raw/<policy>/specialists/*.json` (raw specialist flags before aggregation; the Opus run capped output at 3,500 tokens and salvaged closed flags, so its counts are a lower bound on what that model would have returned uncapped).

Schema check on the 122 GPT flags: all nine required keys present, all `method` values in the enum, evidence rule respected (theoretical flags carry no citations; all others carry at least one). Evidence strength: theoretical 54, suggestive 52, moderate 16, strong 0. Citations returned: 106. **These citations have not yet been verified; run `/kris` on them before any is reported in the paper.**

## Failures and deviations

- First launch (02:24 UTC) failed on all 24 calls before any model request: `subprocess` could not resolve the npm `codex` shim on Windows (`WinError 2`). Fixed by resolving `codex.CMD` with `shutil.which`; the failed log was discarded and the run restarted. No model call was made in the failed attempt.
- 12 of 24 outputs returned a descriptive `subfield` label instead of the palette id (e.g. `financial_banking` for `finance`, `politicaleconomy` for `polecon`, `welfare` for `inequality`). The files are saved verbatim and the mismatch is recorded in `run_log.csv` (`identity_ok = False`); nothing was normalised. The Opus run showed the same behaviour and normalised at ingestion. The file name carries the requested palette id.
- All `policy_id` values matched. No parse failures, timeouts or non-zero exits.

## Files

- `data/reviews/second_provider/<policy_id>/prompts/<subfield>.md`: exact prompt sent
- `data/reviews/second_provider/<policy_id>/<subfield>.raw.txt`: verbatim final message
- `data/reviews/second_provider/<policy_id>/<subfield>.json`: parsed envelope (unedited)
- `data/reviews/second_provider/<policy_id>/<subfield>.events.jsonl`: Codex event stream (thread id, usage)
- `data/reviews/second_provider/<policy_id>/<subfield>.stderr.txt`: CLI stderr (empty for all calls)
- `data/reviews/second_provider/run_log.csv`: one row per call
- `data/reviews/second_provider/codex_command.txt`: command shape
- `data/reviews/second_provider_console.log`: runner console output

## Note on design

The panel for each policy was taken from `data/reviews/expanded/<policy_id>_review.json` (identical to `expanded_raw/<policy_id>/scoping.json`), i.e. from the Opus 4.8 scoping stage. Holding the panel fixed means differences between the two providers' outputs are attributable to the specialist stage alone and not to different panel selections. No aggregation was run on these outputs.
