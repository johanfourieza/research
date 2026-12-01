#!/usr/bin/env node
"use strict";

const fs = require("fs");
const path = require("path");

const root = path.resolve(__dirname, "..");
const draft = path.join(root, "survey", "expanded_flags_for_rating_draft.csv");
const reviewDir = path.join(root, "data", "reviews", "expanded");
const wikiDir = path.join(root, "data", "raw", "policies", "policy_wiki", "papers");
const output = path.join(root, "data", "reviews", "release_sample_source_check.csv");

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
  if (field || row.length) { row.push(field.replace(/\r$/u, "")); rows.push(row); }
  const header = rows.shift();
  return rows.filter(r => r.some(Boolean)).map(r => Object.fromEntries(header.map((h, i) => [h, r[i] || ""])));
}

function cell(value) {
  const text = String(value == null ? "" : value);
  return /[",\r\n]/u.test(text) ? `"${text.replace(/"/gu, '""')}"` : text;
}

function normalise(value) {
  return String(value || "").normalize("NFKD").replace(/[\u0300-\u036f]/gu, "").toLowerCase()
    .replace(/[^a-z0-9]+/gu, " ").replace(/\s+/gu, " ").trim();
}

function maxNgram(query, source, cap = 18) {
  const words = normalise(query).split(" ").filter(Boolean);
  for (let n = Math.min(cap, words.length); n >= 3; n--) {
    for (let i = 0; i + n <= words.length; i++) {
      if (source.includes(words.slice(i, i + n).join(" "))) return n;
    }
  }
  return 0;
}

function wikiFile(policyId) {
  const names = {
    business_licensing_2025: "business_licensing_full_2025.md",
    port_tariff_2025: "port_tariff_methodology_2025.md"
  };
  return path.join(wikiDir, names[policyId] || `${policyId}.md`);
}

const selected = parseCsv(fs.readFileSync(draft, "utf8"))
  .filter(row => row.source_admin === "ai")
  .sort((a, b) => a.source_flag_admin.localeCompare(b.source_flag_admin));
const unique = [...new Map(selected.map(row => [row.source_flag_admin, row])).values()];
const rows = [];
for (const item of unique) {
  const [policyId, rawIndex] = item.source_flag_admin.split(":");
  const flag = JSON.parse(fs.readFileSync(path.join(reviewDir, `${policyId}_review.json`), "utf8")).flags[Number(rawIndex) - 1];
  const sourceFile = wikiFile(policyId);
  if (!fs.existsSync(sourceFile)) throw new Error(`${policyId}: missing source wiki ${sourceFile}`);
  const source = normalise(fs.readFileSync(sourceFile, "utf8"));
  const anchorNgram = maxNgram(flag.provision_anchor, source);
  const provisionNgram = maxNgram(flag.provision, source);
  const machinePass = anchorNgram >= 5 || provisionNgram >= 7;
  rows.push({
    source_flag_admin: item.source_flag_admin,
    policy_id: policyId,
    flag_index: rawIndex,
    anchor_ngram: anchorNgram,
    provision_ngram: provisionNgram,
    machine_text_match: machinePass ? "yes" : "review",
    provision_anchor: flag.provision_anchor,
    provision: flag.provision
  });
}

const columns = ["source_flag_admin", "policy_id", "flag_index", "anchor_ngram", "provision_ngram", "machine_text_match", "provision_anchor", "provision"];
fs.writeFileSync(output, [columns.join(","), ...rows.map(row => columns.map(column => cell(row[column])).join(","))].join("\n") + "\n", "utf8");
const review = rows.filter(row => row.machine_text_match !== "yes");
console.log(`Checked ${rows.length} selected AI flags against local full text; ${rows.length - review.length} passed the exact-phrase diagnostic and ${review.length} require manual review.`);
console.log(`Wrote ${output}.`);
if (review.length) {
  review.forEach(row => console.log(`REVIEW ${row.source_flag_admin}: anchor_ngram=${row.anchor_ngram}, provision_ngram=${row.provision_ngram}`));
  process.exitCode = 2;
}
