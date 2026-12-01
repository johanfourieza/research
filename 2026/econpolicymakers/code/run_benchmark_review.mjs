#!/usr/bin/env node
"use strict";

import fs from "node:fs";
import path from "node:path";
import process from "node:process";

const ROOT = path.resolve(path.dirname(new URL(import.meta.url).pathname.replace(/^\/(?:([A-Za-z]:))/u, "$1")), "..", "..");
const SUBMISSION = path.join(ROOT, "submission");
const MODEL = "claude-opus-4-8";
const API = "https://api.anthropic.com/v1";
const API_VERSION = "2023-06-01";
const BUDGET_USD = 5;
const BATCH_INPUT_PER_MTOK = 2.5;
const BATCH_OUTPUT_PER_MTOK = 12.5;
const KEY_FILE = path.join(ROOT, "anthropic_key.txt");
const MANIFEST = path.join(SUBMISSION, "data", "raw", "policies", "source_manifest.csv");
const WIKI_DIR = path.join(SUBMISSION, "data", "raw", "policies", "policy_wiki", "papers");
const INSTRUMENT = path.join(SUBMISSION, "instrument");
const RUN_DIR = path.join(SUBMISSION, "data", "reviews", "expanded_run_benchmark");
const RAW_DIR = path.join(SUBMISSION, "data", "reviews", "expanded_raw_benchmark");
const FINAL_DIR = path.join(SUBMISSION, "data", "reviews", "expanded_benchmark");
const STATE_FILE = path.join(RUN_DIR, "state.json");

const STAGE_LIMITS = { scope: 2500, specialistDefault: 6000, specialistMinimum: 2000, aggregate: 12000 };

function parseCsv(text) {
  const rows = [];
  let row = [], field = "", quoted = false;
  for (let i = 0; i < text.length; i++) {
    const ch = text[i];
    if (quoted) {
      if (ch === '"' && text[i + 1] === '"') { field += '"'; i++; }
      else if (ch === '"') quoted = false;
      else field += ch;
    } else if (ch === '"') quoted = true;
    else if (ch === ",") { row.push(field); field = ""; }
    else if (ch === "\n") { row.push(field.replace(/\r$/u, "")); rows.push(row); row = []; field = ""; }
    else field += ch;
  }
  if (field.length || row.length) { row.push(field.replace(/\r$/u, "")); rows.push(row); }
  const header = rows.shift();
  return rows.filter(r => r.some(Boolean)).map(r => Object.fromEntries(header.map((h, i) => [h, r[i] || ""])));
}

function ensureDirs() {
  for (const dir of [RUN_DIR, RAW_DIR, FINAL_DIR]) fs.mkdirSync(dir, { recursive: true });
}

function atomicJson(file, value) {
  const temp = `${file}.tmp`;
  fs.writeFileSync(temp, `${JSON.stringify(value, null, 2)}\n`, "utf8");
  fs.renameSync(temp, file);
}

function initialState() {
  return {
    model: MODEL,
    api_version: API_VERSION,
    budget_usd: BUDGET_USD,
    pricing: { batch_input_per_mtok: BATCH_INPUT_PER_MTOK, batch_output_per_mtok: BATCH_OUTPUT_PER_MTOK },
    configuration: { batch: true, adaptive_thinking: false, temperature: "omitted", tools: "none" },
    stages: {},
    completed_cost_usd: 0,
    usage: { input_tokens: 0, output_tokens: 0, cache_creation_input_tokens: 0, cache_read_input_tokens: 0 }
  };
}

function loadState() {
  ensureDirs();
  return fs.existsSync(STATE_FILE) ? JSON.parse(fs.readFileSync(STATE_FILE, "utf8")) : initialState();
}

function saveState(state) {
  atomicJson(STATE_FILE, state);
}

function loadKey() {
  if (!fs.existsSync(KEY_FILE)) throw new Error(`Missing credential file: ${KEY_FILE}`);
  const raw = fs.readFileSync(KEY_FILE, "utf8").trim();
  const match = raw.match(/(?:ANTHROPIC_API_KEY\s*=\s*)?["']?(sk-ant-[A-Za-z0-9_-]+)["']?/u);
  if (!match) throw new Error("anthropic_key.txt does not contain a recognisable Anthropic API key.");
  return match[1];
}

async function api(pathname, { method = "GET", body } = {}) {
  const response = await fetch(`${API}${pathname}`, {
    method,
    headers: {
      "x-api-key": loadKey(),
      "anthropic-version": API_VERSION,
      "content-type": "application/json"
    },
    body: body === undefined ? undefined : JSON.stringify(body)
  });
  const text = await response.text();
  if (!response.ok) {
    let message = text;
    try { message = JSON.parse(text)?.error?.message || text; } catch {}
    throw new Error(`Anthropic API ${response.status}: ${message}`);
  }
  if ((response.headers.get("content-type") || "").includes("jsonl")) return text;
  try { return JSON.parse(text); } catch { return text; }
}

function policies() {
  return parseCsv(fs.readFileSync(MANIFEST, "utf8")).filter(row => row.role === "benchmark_control");
}

function wikiByPolicy() {
  const map = new Map();
  for (const name of fs.readdirSync(WIKI_DIR).filter(n => n.endsWith(".md"))) {
    const text = fs.readFileSync(path.join(WIKI_DIR, name), "utf8");
    const id = text.match(/^citekey:\s*["']?([^"'\r\n]+)["']?\s*$/mu)?.[1];
    if (id) map.set(id, text);
  }
  return map;
}

function palette() {
  const text = fs.readFileSync(path.join(INSTRUMENT, "subfields.md"), "utf8");
  const map = new Map();
  for (const line of text.split(/\r?\n/u)) {
    if (!line.startsWith("|") || /^\|\s*(id|---)/u.test(line)) continue;
    const cells = line.split("|").slice(1, -1).map(x => x.trim());
    if (cells.length >= 4) map.set(cells[0], { id: cells[0], name: cells[1], viewpoint: cells[3] });
  }
  return { text, map };
}

function replaceAll(template, values) {
  let output = template;
  for (const [key, value] of Object.entries(values)) output = output.replaceAll(`{{${key}}}`, value);
  return output;
}

function runtimeTemplate(name) {
  const text = fs.readFileSync(path.join(INSTRUMENT, name), "utf8");
  const separator = text.match(/\r?\n---\r?\n/u);
  if (!separator || separator.index === undefined) throw new Error(`${name}: missing documentation/prompt separator`);
  return text.slice(separator.index + separator[0].length);
}

function request(customId, prompt, maxTokens) {
  return {
    custom_id: customId,
    params: {
      model: MODEL,
      max_tokens: maxTokens,
      messages: [{ role: "user", content: [{ type: "text", text: prompt }] }]
    }
  };
}

function estimateInputTokensForRequests(requests) {
  const chars = requests.reduce((sum, item) => sum + JSON.stringify(item.params.messages).length + 1000, 0);
  return Math.ceil(chars / 3);
}

function worstCost(requests) {
  const input = estimateInputTokensForRequests(requests);
  const output = requests.reduce((sum, item) => sum + item.params.max_tokens, 0);
  return { input_tokens: input, output_tokens: output, usd: input / 1e6 * BATCH_INPUT_PER_MTOK + output / 1e6 * BATCH_OUTPUT_PER_MTOK };
}

function actualCost(usage) {
  return usage.input_tokens / 1e6 * BATCH_INPUT_PER_MTOK + usage.output_tokens / 1e6 * BATCH_OUTPUT_PER_MTOK;
}

function textFromMessage(message) {
  return (message.content || []).filter(block => block.type === "text").map(block => block.text).join("\n").trim();
}

function parseModelJson(text) {
  let value = text.trim();
  value = value.replace(/^```(?:json)?\s*/iu, "").replace(/\s*```$/u, "");
  try { return JSON.parse(value); } catch {}
  const start = value.indexOf("{");
  const end = value.lastIndexOf("}");
  if (start >= 0 && end > start) return JSON.parse(value.slice(start, end + 1));
  throw new Error("Model response did not contain a parseable JSON object.");
}

function salvageCompleteFlags(text) {
  const matches = [...text.matchAll(/"flags"\s*:\s*\[/gu)];
  let best = [];
  for (const match of matches) {
    const flags = [];
    let depth = 0, start = -1, inString = false, escaped = false;
    for (let i = match.index + match[0].length; i < text.length; i++) {
      const ch = text[i];
      if (inString) {
        if (escaped) escaped = false;
        else if (ch === "\\") escaped = true;
        else if (ch === '"') inString = false;
        continue;
      }
      if (ch === '"') { inString = true; continue; }
      if (ch === "{") {
        if (depth === 0) start = i;
        depth++;
      } else if (ch === "}") {
        depth--;
        if (depth === 0 && start >= 0) {
          try { flags.push(JSON.parse(text.slice(start, i + 1))); } catch {}
          start = -1;
        }
      } else if (ch === "]" && depth === 0) break;
    }
    if (flags.length > best.length) best = flags;
  }
  return best;
}

function scopeRequests() {
  const sourceMap = wikiByPolicy();
  const { text: paletteText } = palette();
  const template = runtimeTemplate("scoping_prompt.md");
  return policies().map(policy => {
    const policyText = sourceMap.get(policy.policy_id);
    if (!policyText) throw new Error(`No wiki text found for ${policy.policy_id}`);
    let prompt = replaceAll(template, { POLICY_ID: policy.policy_id, POLICY_TITLE: policy.title, POLICY_TEXT: policyText });
    prompt += `\n\n--- BEGIN SUBFIELD PALETTE ---\n${paletteText}\n--- END SUBFIELD PALETTE ---\n\nReturn exactly this JSON shape and no additional fields: {"policy_summary":"...","panel":[{"subfield":"palette_id","reason":"..."}]}`;
    return request(`scope--${policy.policy_id}`, prompt, STAGE_LIMITS.scope);
  });
}

function normaliseScope(policyId, parsed) {
  const panel = Array.isArray(parsed.panel) ? parsed.panel : parsed.selected_subfields;
  const summary = parsed.policy_summary || parsed.economic_summary;
  if (typeof summary !== "string" || summary.length < 80) throw new Error(`${policyId}: invalid policy summary`);
  if (!Array.isArray(panel) || panel.length < 4 || panel.length > 8) throw new Error(`${policyId}: panel must contain 4-8 specialists`);
  const cleanPanel = panel.map(item => ({ subfield: String(item.subfield || item.id || "").trim(), reason: String(item.reason || "").trim() }));
  if (cleanPanel.some(item => !item.subfield || item.reason.length < 20)) throw new Error(`${policyId}: malformed panel entry`);
  if (new Set(cleanPanel.map(item => item.subfield)).size !== cleanPanel.length) throw new Error(`${policyId}: duplicate specialist`);
  return { policy_id: policyId, policy_summary: summary.trim(), panel: cleanPanel };
}

function specialistRequests(maxTokens = STAGE_LIMITS.specialistDefault) {
  const sourceMap = wikiByPolicy();
  const { map: fields } = palette();
  const template = runtimeTemplate("specialist_prompt.md");
  const schema = fs.readFileSync(path.join(INSTRUMENT, "specialist_schema.json"), "utf8");
  const rows = [];
  for (const policy of policies()) {
    const scopeFile = path.join(RAW_DIR, policy.policy_id, "scoping.json");
    if (!fs.existsSync(scopeFile)) throw new Error(`Missing completed scoping output for ${policy.policy_id}`);
    const scope = JSON.parse(fs.readFileSync(scopeFile, "utf8"));
    for (const selected of scope.panel) {
      const field = fields.get(selected.subfield) || { name: selected.subfield, viewpoint: selected.reason };
      let prompt = replaceAll(template, {
        SUBFIELD_NAME: field.name,
        SUBFIELD_VIEWPOINT: field.viewpoint,
        POLICY_ID: policy.policy_id,
        POLICY_TITLE: policy.title,
        POLICY_TEXT: sourceMap.get(policy.policy_id)
      });
      prompt += `\n\n--- BEGIN REQUIRED JSON SCHEMA ---\n${schema}\n--- END REQUIRED JSON SCHEMA ---`;
      rows.push(request(`spec--${policy.policy_id}--${selected.subfield}`, prompt, maxTokens));
    }
  }
  return rows;
}

function aggregateRequests() {
  const template = runtimeTemplate("aggregation_prompt.md");
  const schema = fs.readFileSync(path.join(INSTRUMENT, "aggregated_schema.json"), "utf8");
  return policies().map(policy => {
    const dir = path.join(RAW_DIR, policy.policy_id, "specialists");
    if (!fs.existsSync(dir)) throw new Error(`Missing specialists for ${policy.policy_id}`);
    const specialists = fs.readdirSync(dir).filter(name => name.endsWith(".json")).sort().map(name => JSON.parse(fs.readFileSync(path.join(dir, name), "utf8")));
    const expected = JSON.parse(fs.readFileSync(path.join(RAW_DIR, policy.policy_id, "scoping.json"), "utf8")).panel.length;
    if (specialists.length !== expected) throw new Error(`${policy.policy_id}: expected ${expected} specialist outputs, found ${specialists.length}`);
    let prompt = replaceAll(template, { POLICY_ID: policy.policy_id, SPECIALIST_OUTPUTS: JSON.stringify(specialists) });
    prompt += `\n\n--- BEGIN REQUIRED JSON SCHEMA ---\n${schema}\n--- END REQUIRED JSON SCHEMA ---`;
    return request(`agg--${policy.policy_id}`, prompt, STAGE_LIMITS.aggregate);
  });
}

async function submit(stage, requests, extra = {}) {
  const state = loadState();
  if (state.stages[stage]?.batch_id) throw new Error(`${stage} batch already exists; use poll or status.`);
  const bound = worstCost(requests);
  if (state.completed_cost_usd + bound.usd > BUDGET_USD) {
    throw new Error(`${stage} worst-case reservation $${bound.usd.toFixed(2)} plus completed $${state.completed_cost_usd.toFixed(2)} exceeds the $${BUDGET_USD} limit.`);
  }
  const response = await api("/messages/batches", { method: "POST", body: { requests } });
  state.stages[stage] = {
    batch_id: response.id,
    status: response.processing_status,
    submitted_at: response.created_at,
    request_count: requests.length,
    worst_case_reservation_usd: Number(bound.usd.toFixed(6)),
    estimated_input_tokens: bound.input_tokens,
    max_output_tokens: bound.output_tokens,
    ...extra
  };
  saveState(state);
  console.log(`${stage}: submitted ${requests.length} independent requests as ${response.id}`);
  console.log(`${stage}: worst-case batch reservation $${bound.usd.toFixed(2)}; hard project limit $${BUDGET_USD.toFixed(2)}`);
}

function stageUsage(lines) {
  const usage = { input_tokens: 0, output_tokens: 0, cache_creation_input_tokens: 0, cache_read_input_tokens: 0 };
  for (const line of lines) {
    if (line.result?.type !== "succeeded") continue;
    const u = line.result.message?.usage || {};
    usage.input_tokens += u.input_tokens || 0;
    usage.output_tokens += u.output_tokens || 0;
    usage.cache_creation_input_tokens += u.cache_creation_input_tokens || 0;
    usage.cache_read_input_tokens += u.cache_read_input_tokens || 0;
  }
  return usage;
}

function processScope(lines) {
  for (const line of lines) {
    if (line.result?.type !== "succeeded") throw new Error(`${line.custom_id}: ${line.result?.type || "unknown batch error"}`);
    const policyId = line.custom_id.replace(/^scope--/u, "");
    const dir = path.join(RAW_DIR, policyId);
    fs.mkdirSync(dir, { recursive: true });
    atomicJson(path.join(dir, "scoping_api.json"), line.result.message);
    atomicJson(path.join(dir, "scoping.json"), normaliseScope(policyId, parseModelJson(textFromMessage(line.result.message))));
  }
}

function processSpecialists(lines) {
  const notes = [];
  for (const line of lines) {
    if (line.result?.type !== "succeeded") throw new Error(`${line.custom_id}: ${line.result?.type || "unknown batch error"}`);
    const match = line.custom_id.match(/^spec--(.+)--([^-].*)$/u);
    if (!match) throw new Error(`Malformed specialist custom_id: ${line.custom_id}`);
    const [, policyId, subfield] = match;
    const responseText = textFromMessage(line.result.message);
    let parsed;
    try {
      parsed = parseModelJson(responseText);
    } catch (error) {
      const flags = salvageCompleteFlags(responseText);
      if (!flags.length) throw new Error(`${line.custom_id}: no complete flags recoverable from truncated JSON`);
      parsed = { policy_id: policyId, subfield, flags };
      notes.push({ custom_id: line.custom_id, stop_reason: line.result.message.stop_reason, action: "salvaged_complete_flags_and_discarded_incomplete_tail", recovered_flags: flags.length });
    }
    if (!Array.isArray(parsed.flags)) throw new Error(`${line.custom_id}: flags is not an array`);
    if (parsed.policy_id !== policyId || parsed.subfield !== subfield) {
      notes.push({ custom_id: line.custom_id, stop_reason: line.result.message.stop_reason, action: "normalised_identity_to_requested_policy_and_palette_id", returned_policy_id: parsed.policy_id, returned_subfield: parsed.subfield, recovered_flags: parsed.flags.length });
      parsed.policy_id = policyId;
      parsed.subfield = subfield;
    }
    const dir = path.join(RAW_DIR, policyId, "specialists");
    const apiDir = path.join(RAW_DIR, policyId, "specialist_api");
    fs.mkdirSync(dir, { recursive: true });
    fs.mkdirSync(apiDir, { recursive: true });
    atomicJson(path.join(apiDir, `${subfield}.json`), line.result.message);
    atomicJson(path.join(dir, `${subfield}.json`), parsed);
  }
  atomicJson(path.join(RUN_DIR, "specialist_ingestion_notes.json"), notes);
}

function processAggregates(lines) {
  const notes = [];
  for (const line of lines) {
    if (line.result?.type !== "succeeded") throw new Error(`${line.custom_id}: ${line.result?.type || "unknown batch error"}`);
    const policyId = line.custom_id.replace(/^agg--/u, "");
    const responseText = textFromMessage(line.result.message);
    const rawDir = path.join(RAW_DIR, policyId);
    fs.mkdirSync(rawDir, { recursive: true });
    atomicJson(path.join(rawDir, "aggregation_api.json"), line.result.message);
    let parsed;
    try {
      parsed = parseModelJson(responseText);
    } catch (error) {
      let flags = salvageCompleteFlags(responseText);
      const scope = JSON.parse(fs.readFileSync(path.join(rawDir, "scoping.json"), "utf8"));
      let action = "salvaged_complete_merged_flags_and_discarded_incomplete_tail";
      let limitation = "Top-level disagreements were unavailable because they followed the truncated flags array; per-flag disagreement fields are preserved.";
      if (flags.length < 3) {
        const specialistDir = path.join(rawDir, "specialists");
        flags = fs.readdirSync(specialistDir)
          .filter(name => name.endsWith(".json"))
          .sort()
          .flatMap(name => {
            const specialist = JSON.parse(fs.readFileSync(path.join(specialistDir, name), "utf8"));
            return specialist.flags.map(flag => ({ ...flag, subfields: [specialist.subfield] }));
          });
        if (!flags.length) throw new Error(`${line.custom_id}: no complete specialist flags available for deterministic fallback`);
        action = "fallback_to_unmerged_complete_specialist_flags_after_aggregate_preamble_exhausted_output";
        limitation = "No complete merged flag was available. Specialist flags are preserved unchanged and tagged with their originating subfield, but true duplicates remain unmerged and top-level disagreements are unavailable.";
      }
      parsed = {
        policy_id: policyId,
        policy_summary: scope.policy_summary,
        panel: scope.panel,
        flags,
        disagreements: []
      };
      notes.push({
        custom_id: line.custom_id,
        stop_reason: line.result.message.stop_reason,
        action,
        recovered_flags: flags.length,
        limitation
      });
    }
    if (parsed.policy_id !== policyId || !Array.isArray(parsed.flags) || !Array.isArray(parsed.panel)) throw new Error(`${line.custom_id}: invalid aggregated JSON identity`);
    atomicJson(path.join(FINAL_DIR, `${policyId}_review.json`), parsed);
  }
  atomicJson(path.join(RUN_DIR, "aggregate_ingestion_notes.json"), notes);
}

async function poll(stage) {
  const state = loadState();
  const record = state.stages[stage];
  if (!record?.batch_id) throw new Error(`No ${stage} batch has been submitted.`);
  if (record.status === "ended" && record.processed) {
    console.log(`${stage}: already ended and processed; cost $${record.actual_cost_usd.toFixed(4)}`);
    return;
  }
  const batch = await api(`/messages/batches/${record.batch_id}`);
  record.status = batch.processing_status;
  record.request_counts = batch.request_counts;
  console.log(`${stage}: ${batch.processing_status}; ${JSON.stringify(batch.request_counts)}`);
  if (batch.processing_status !== "ended") { saveState(state); return; }
  const jsonl = await api(`/messages/batches/${record.batch_id}/results`);
  fs.writeFileSync(path.join(RUN_DIR, `${stage}_results.jsonl`), jsonl, "utf8");
  const lines = jsonl.trim().split(/\r?\n/u).filter(Boolean).map(line => JSON.parse(line));
  const failures = lines.filter(line => line.result?.type !== "succeeded");
  if (failures.length) {
    atomicJson(path.join(RUN_DIR, `${stage}_failures.json`), failures);
    throw new Error(`${stage}: ${failures.length} batch requests failed; saved failure details without credentials.`);
  }
  const usage = stageUsage(lines);
  const cost = actualCost(usage);
  if (!record.billed) {
    record.usage = usage;
    record.actual_cost_usd = Number(cost.toFixed(6));
    record.billed = true;
    state.completed_cost_usd = Number((state.completed_cost_usd + cost).toFixed(6));
    for (const key of Object.keys(state.usage)) state.usage[key] += usage[key] || 0;
    saveState(state);
  }
  try {
    if (stage.startsWith("scope")) processScope(lines);
    else if (stage === "specialists") processSpecialists(lines);
    else if (stage === "aggregate") processAggregates(lines);
    else throw new Error(`Unknown stage ${stage}`);
  } catch (error) {
    record.processing_error = error.message;
    saveState(state);
    throw error;
  }
  record.processed = true;
  record.processing_error = null;
  if (stage.startsWith("scope")) state.active_scope_stage = stage;
  saveState(state);
  console.log(`${stage}: processed ${lines.length} results; actual batch cost $${cost.toFixed(4)}; cumulative $${state.completed_cost_usd.toFixed(4)}`);
}

async function submitSpecialists() {
  const state = loadState();
  if (!state.active_scope_stage || !state.stages[state.active_scope_stage]?.processed) throw new Error("A valid scoping batch must finish before specialist submission.");
  let maxTokens = STAGE_LIMITS.specialistDefault;
  let requests;
  let lastProjection;
  while (maxTokens >= STAGE_LIMITS.specialistMinimum) {
    requests = specialistRequests(maxTokens);
    const specBound = worstCost(requests);
    const futureAggregateInput = requests.length * maxTokens + 300000;
    const futureAggregateOutput = policies().length * STAGE_LIMITS.aggregate;
    const futureAggregateUsd = futureAggregateInput / 1e6 * BATCH_INPUT_PER_MTOK + futureAggregateOutput / 1e6 * BATCH_OUTPUT_PER_MTOK;
    lastProjection = { maxTokens, specialist: specBound.usd, aggregate: futureAggregateUsd, total: state.completed_cost_usd + specBound.usd + futureAggregateUsd };
    if (state.completed_cost_usd + specBound.usd + futureAggregateUsd <= BUDGET_USD) {
      await submit("specialists", requests, { per_request_max_tokens: maxTokens, reserved_future_aggregate_usd: Number(futureAggregateUsd.toFixed(6)) });
      return;
    }
    maxTokens -= 500;
  }
  throw new Error(`The scoped panel is too large to reserve safely within $${BUDGET_USD} at the minimum output cap. Last projection: specialist $${lastProjection.specialist.toFixed(2)}, aggregation $${lastProjection.aggregate.toFixed(2)}, cumulative $${lastProjection.total.toFixed(2)}.`);
}

function status() {
  const state = loadState();
  const panelCount = policies().reduce((sum, policy) => {
    const file = path.join(RAW_DIR, policy.policy_id, "scoping.json");
    return sum + (fs.existsSync(file) ? JSON.parse(fs.readFileSync(file, "utf8")).panel.length : 0);
  }, 0);
  console.log(JSON.stringify({ model: state.model, budget_usd: state.budget_usd, completed_cost_usd: state.completed_cost_usd, remaining_usd: Number((BUDGET_USD - state.completed_cost_usd).toFixed(6)), scoped_specialists: panelCount, stages: state.stages, usage: state.usage }, null, 2));
}

async function main() {
  const command = process.argv[2] || "status";
  if (command === "check") {
    loadKey();
    const scope = scopeRequests();
    console.log(`Credential: valid format and kept local; scored policies: ${scope.length}`);
    console.log(`Scoping worst-case reservation: $${worstCost(scope).usd.toFixed(2)} of $${BUDGET_USD.toFixed(2)}`);
  } else if (command === "submit-scope") await submit("scope", scopeRequests());
  else if (command === "submit-scope-retry") await submit("scope_retry", scopeRequests());
  else if (command === "submit-specialists") await submitSpecialists();
  else if (command === "submit-aggregate") {
    const state = loadState();
    if (!state.stages.specialists?.processed) throw new Error("Specialists must finish before aggregation.");
    await submit("aggregate", aggregateRequests());
  } else if (command === "reprocess-aggregate") {
    const state = loadState();
    const file = path.join(RUN_DIR, "aggregate_results.jsonl");
    if (!state.stages.aggregate?.billed || !fs.existsSync(file)) throw new Error("No completed local aggregation results are available to reprocess.");
    const lines = fs.readFileSync(file, "utf8").trim().split(/\r?\n/u).filter(Boolean).map(line => JSON.parse(line));
    processAggregates(lines);
    state.stages.aggregate.processed = true;
    state.stages.aggregate.processing_error = null;
    saveState(state);
    console.log(`aggregate: reprocessed ${lines.length} saved results locally; no API request and no additional cost.`);
  } else if (command === "poll") await poll(process.argv[3] || "scope");
  else if (command === "status") status();
  else throw new Error(`Unknown command: ${command}`);
}

main().catch(error => {
  console.error(`ERROR: ${error.message}`);
  process.exitCode = 1;
});
