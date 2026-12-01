#!/usr/bin/env node
"use strict";

const fs = require("fs");
const path = require("path");

const root = path.resolve(__dirname, "..");
const reviewDir = path.join(root, "data", "reviews", "expanded");
const files = fs.readdirSync(reviewDir).filter(name => name.endsWith("_review.json")).sort();
const methods = new Set(["incentives", "opportunity", "genequilibrium", "incidence", "identification", "strategic", "fiscal", "mechanism"]);
const strengths = new Set(["strong", "moderate", "suggestive", "theoretical"]);
const required = ["provision_anchor", "provision", "subfields", "method", "claim", "mechanism", "evidence", "evidence_strength", "disagreement", "direction"];
const errors = [];
const warnings = [];
const summary = [];

function clean(value) { return String(value == null ? "" : value).trim(); }
function checkLength(id, field, value, min, max) {
  const length = clean(value).length;
  if (length < min) errors.push(`${id}: ${field} length ${length}, expected at least ${min}`);
  if (length > max) warnings.push(`${id}: ${field} length ${length}, schema presentation maximum ${max}`);
}

if (files.length !== 16) errors.push(`Expected 16 review files, found ${files.length}`);

for (const name of files) {
  const id = name.replace(/_review\.json$/u, "");
  const review = JSON.parse(fs.readFileSync(path.join(reviewDir, name), "utf8"));
  if (review.policy_id !== id) errors.push(`${id}: policy_id mismatch (${review.policy_id})`);
  if (clean(review.policy_summary).length < 80) errors.push(`${id}: policy_summary is shorter than 80 characters`);
  if (!Array.isArray(review.panel) || review.panel.length < 4 || review.panel.length > 8) errors.push(`${id}: panel must contain 4-8 specialists`);
  if (!Array.isArray(review.flags) || review.flags.length < 3) errors.push(`${id}: fewer than 3 usable flags`);
  if (!Array.isArray(review.disagreements)) errors.push(`${id}: disagreements is not an array`);
  for (const [index, flag] of (review.flags || []).entries()) {
    const key = `${id}:${index + 1}`;
    for (const field of required) if (!(field in flag)) errors.push(`${key}: missing ${field}`);
    checkLength(key, "provision_anchor", flag.provision_anchor, 3, Number.MAX_SAFE_INTEGER);
    checkLength(key, "provision", flag.provision, 80, 600);
    checkLength(key, "claim", flag.claim, 40, 350);
    checkLength(key, "mechanism", flag.mechanism, 120, 1200);
    checkLength(key, "disagreement", flag.disagreement, 80, 700);
    checkLength(key, "direction", flag.direction, 50, 400);
    if (clean(flag.provision).split(/\s+/u).length < 20) errors.push(`${key}: provision has fewer than 20 words`);
    if (/\b(this provision|the same|viewed through)\b/iu.test(clean(flag.provision))) errors.push(`${key}: provision contains banned contextless wording`);
    if (!Array.isArray(flag.subfields) || !flag.subfields.length || flag.subfields.some(x => !clean(x))) errors.push(`${key}: invalid subfields`);
    if (!methods.has(flag.method)) errors.push(`${key}: invalid method ${flag.method}`);
    if (!strengths.has(flag.evidence_strength)) errors.push(`${key}: invalid evidence_strength ${flag.evidence_strength}`);
    if (!Array.isArray(flag.evidence)) errors.push(`${key}: evidence is not an array`);
    else {
      if (flag.evidence_strength === "theoretical" && flag.evidence.length) errors.push(`${key}: theoretical flag has citations`);
      if (flag.evidence_strength !== "theoretical" && !flag.evidence.length) errors.push(`${key}: non-theoretical flag has no citations`);
      for (const [eIndex, evidence] of flag.evidence.entries()) {
        if (!clean(evidence.citation) || !clean(evidence.supports)) errors.push(`${key}: incomplete evidence item ${eIndex + 1}`);
      }
    }
    for (const field of ["provision", "claim", "mechanism"]) {
      if (/[�]|â(?:€|†|€“|€”|€™)/u.test(clean(flag[field]))) errors.push(`${key}: ${field} contains probable encoding corruption`);
    }
  }
  summary.push({ policy_id: id, panel: review.panel?.length || 0, flags: review.flags?.length || 0 });
}

console.table(summary);
console.log(`Validated ${summary.reduce((sum, row) => sum + row.flags, 0)} final-review flags across ${files.length} policies.`);
if (warnings.length) console.warn(`${warnings.length} non-blocking maximum-length warning(s) recorded; no substantive text was silently truncated.`);
if (errors.length) {
  console.error(`Validation failed with ${errors.length} issue(s):`);
  errors.forEach(error => console.error(`- ${error}`));
  process.exit(1);
}
console.log("All blocking completeness and respondent-display checks passed.");
