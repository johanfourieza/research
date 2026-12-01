#!/usr/bin/env node
"use strict";

// Create or extend the review audit ledger without overwriting completed audit decisions.

const fs = require("fs");
const path = require("path");

const root = path.resolve(__dirname, "..");
const reviewDir = path.join(root, "data", "reviews", "expanded");
const auditFile = path.join(root, "data", "reviews", "expanded_flag_audit.csv");
const columns = ["policy_id", "flag_index", "provision_anchor_verified", "citations_verified", "presentation_verified", "eligible", "notes"];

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
  const header = rows.shift() || columns;
  return rows.filter(r => r.some(Boolean)).map(r => Object.fromEntries(header.map((h, i) => [h, r[i] || ""])));
}

function cell(value) {
  const text = String(value == null ? "" : value);
  return /[",\r\n]/u.test(text) ? `"${text.replace(/"/gu, '""')}"` : text;
}

const existing = fs.existsSync(auditFile) ? parseCsv(fs.readFileSync(auditFile, "utf8")) : [];
const byKey = new Map(existing.map(row => [`${row.policy_id}:${row.flag_index}`, row]));
const rows = [];
for (const name of fs.readdirSync(reviewDir).filter(n => n.endsWith("_review.json")).sort()) {
  const review = JSON.parse(fs.readFileSync(path.join(reviewDir, name), "utf8"));
  for (let index = 1; index <= review.flags.length; index++) {
    const key = `${review.policy_id}:${index}`;
    rows.push(byKey.get(key) || {
      policy_id: review.policy_id,
      flag_index: index,
      provision_anchor_verified: "no",
      citations_verified: "no",
      presentation_verified: "no",
      eligible: "no",
      notes: "Pending independent source-anchor, citation, and final presentation audit."
    });
  }
}

fs.writeFileSync(auditFile, [columns.join(","), ...rows.map(row => columns.map(column => cell(row[column])).join(","))].join("\n") + "\n", "utf8");
console.log(`Audit ledger contains ${rows.length} rows. Existing decisions were preserved; new rows remain ineligible until independently verified.`);
