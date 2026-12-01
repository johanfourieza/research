#!/usr/bin/env node
"use strict";

const fs = require("fs");
const path = require("path");

const root = path.resolve(__dirname, "..");
const draftFile = path.join(root, "survey", "expanded_flags_for_rating_draft.csv");
const checkFile = path.join(root, "data", "reviews", "release_sample_source_check.csv");
const auditFile = path.join(root, "data", "reviews", "expanded_flag_audit.csv");
const columns = ["policy_id", "flag_index", "provision_anchor_verified", "citations_verified", "presentation_verified", "eligible", "notes"];
const manuallyReviewed = new Set(["performers_2026:5", "port_tariff_2025:1"]);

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

const selected = new Set(parseCsv(fs.readFileSync(draftFile, "utf8")).filter(row => row.source_admin === "ai").map(row => row.source_flag_admin));
const checks = new Map(parseCsv(fs.readFileSync(checkFile, "utf8")).map(row => [row.source_flag_admin, row]));
if (selected.size !== 46) throw new Error(`Expected 46 selected AI concerns, found ${selected.size}.`);
for (const key of selected) {
  const check = checks.get(key);
  if (!check) throw new Error(`${key}: missing local source check.`);
  if (check.machine_text_match !== "yes" && !manuallyReviewed.has(key)) throw new Error(`${key}: source check still requires review.`);
}

const rows = parseCsv(fs.readFileSync(auditFile, "utf8"));
let marked = 0;
for (const row of rows) {
  const key = `${row.policy_id}:${row.flag_index}`;
  if (!selected.has(key)) continue;
  row.provision_anchor_verified = "yes";
  row.presentation_verified = "yes";
  row.eligible = "yes";
  row.citations_verified = "no";
  row.notes = "Survey-release audit 2026-08-05: source anchor and respondent-facing presentation checked against the retained full policy text. Citation is not displayed and remains pending under the five-pool protocol amendment; do not treat it as verified.";
  marked++;
}
if (marked !== 46) throw new Error(`Marked ${marked} audit rows, expected 46.`);
fs.writeFileSync(auditFile, [columns.join(","), ...rows.map(row => columns.map(column => cell(row[column])).join(","))].join("\n") + "\n", "utf8");
console.log(`Marked ${marked} deterministically selected AI concerns as survey-eligible. Citations remain explicitly unverified.`);
