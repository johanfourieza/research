#!/usr/bin/env node
"use strict";

const fs = require("fs");
const path = require("path");

const submission = path.resolve(__dirname, "..");
const reviewDir = path.join(submission, "data", "reviews", "pilot_v2");
const files = ["labour_law_2025_review.json", "bela_admissions_2025_review.json"];
const requiredTop = ["policy_id", "policy_summary", "panel", "flags", "disagreements"];
const requiredFlag = ["provision_anchor", "provision", "subfields", "method", "claim", "mechanism", "evidence", "evidence_strength", "disagreement", "direction"];
const methods = new Set(["incentives", "opportunity", "genequilibrium", "incidence", "identification", "strategic", "fiscal", "mechanism"]);
const strengths = new Set(["strong", "moderate", "suggestive", "theoretical"]);
const banned = /\b(this provision|the same|viewed through)\b/i;
const firstPerson = /\b(I|we|my|our|me|us)\b/;

function words(value) {
  return String(value).trim().split(/\s+/).filter(Boolean).length;
}

function assert(condition, message) {
  if (!condition) throw new Error(message);
}

for (const name of files) {
  const file = path.join(reviewDir, name);
  const review = JSON.parse(fs.readFileSync(file, "utf8"));
  const where = path.relative(submission, file);
  assert(Object.keys(review).sort().join("|") === requiredTop.slice().sort().join("|"), `${where}: unexpected or missing top-level fields`);
  assert(review.policy_summary.length >= 80, `${where}: policy_summary is too short`);
  assert(Array.isArray(review.panel) && review.panel.length >= 4, `${where}: panel is missing or implausibly small`);
  assert(Array.isArray(review.flags) && review.flags.length >= 3, `${where}: fewer than three flags`);

  review.flags.forEach((flag, index) => {
    const id = `${review.policy_id}:${index + 1}`;
    assert(Object.keys(flag).sort().join("|") === requiredFlag.slice().sort().join("|"), `${id}: unexpected or missing flag fields`);
    assert(flag.provision_anchor.length >= 3, `${id}: missing source anchor`);
    assert(flag.provision.length >= 80 && flag.provision.length <= 600, `${id}: provision length outside schema bounds`);
    assert(words(flag.provision) >= 20, `${id}: provision has fewer than 20 words`);
    assert(flag.claim.length >= 40 && flag.claim.length <= 350, `${id}: claim length outside schema bounds`);
    assert(flag.mechanism.length >= 120 && flag.mechanism.length <= 1200, `${id}: mechanism length outside schema bounds`);
    assert(flag.disagreement.length >= 80 && flag.disagreement.length <= 700, `${id}: disagreement length outside schema bounds`);
    assert(flag.direction.length >= 50 && flag.direction.length <= 400, `${id}: direction length outside schema bounds`);
    assert(Array.isArray(flag.subfields) && flag.subfields.length >= 1, `${id}: no subfields`);
    assert(methods.has(flag.method), `${id}: invalid method`);
    assert(strengths.has(flag.evidence_strength), `${id}: invalid evidence strength`);
    assert(Array.isArray(flag.evidence), `${id}: evidence is not an array`);
    assert(flag.evidence_strength === "theoretical" ? flag.evidence.length === 0 : flag.evidence.length >= 1, `${id}: evidence does not match evidence_strength`);
    for (const field of ["provision", "claim", "mechanism"]) {
      assert(!banned.test(flag[field]), `${id}: ${field} contains contextless wording`);
      assert(!firstPerson.test(flag[field]), `${id}: ${field} contains first-person narration`);
    }
  });

  review.disagreements.forEach((item, index) => {
    assert(item.provision.length >= 80, `${where}: disagreement ${index + 1} has a contextless provision`);
    assert(Array.isArray(item.positions) && item.positions.length >= 2, `${where}: disagreement ${index + 1} has fewer than two positions`);
  });

  console.log(`${where}: PASS (${review.flags.length} flags, ${review.disagreements.length} explicit disagreements)`);
}

