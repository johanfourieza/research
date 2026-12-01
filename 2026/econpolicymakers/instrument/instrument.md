# The review instrument (specification)

This file specifies the structured economic review applied identically to every sampled policy. It is the fixed research instrument of the proof of concept. Once frozen, the wording of the prompts in this folder is not changed; any change starts a new, separately labelled instrument version and is logged in `run_config.md`.

The instrument convenes a **panel of economist-specialists** to review each policy. Its job is to surface, for a given draft policy, a set of **flags** — specific, provision-anchored economic concerns — from a range of subfield viewpoints wide enough that the panel raises considerations a single reviewer would never reach. Each flag is grounded in verifiable evidence, honest about its strength, and explicit about where economists disagree. The instrument does not rewrite the policy, does not score it overall, and does not recommend a decision. It surfaces trade-offs and leaves judgement with the reader.

## Why a panel, and why many subfields

Economists disagree, and the disagreement is informative. A labour economist, a monetary economist, and a housing economist reviewing the same policy raise different concerns and sometimes reach opposing conclusions on the same provision. A single review pass, even one instructed to "be comprehensive," tends to converge on a few mainstream concerns and to under-represent genuinely divergent viewpoints. Convening a panel of specialists, each reviewing from their own subfield, recovers the diversity. The places where the panel disagrees are the places a policymaker most needs to see the trade-off.

This design also carries the paper's substantive claim. Economists earn their place in policymaking through the methods they apply — asking how agents respond, what is given up, what happens beyond the targeted market, who bears the cost, and what the evidence shows — not mainly through knowing more facts. Those methods add value even where the policy is not obviously about the economy, such as an eviction rule, an immigration procedure, or a land-tenure amendment. The panel is therefore convened for policies across the whole range of government, not only the obviously fiscal ones.

## Two axes: subfield and method

- **Subfield** (`subfields.md`): whose viewpoint reviews the policy. A palette of about thirty-three subfields, anchored to the JEL classification, from which the scoping step selects the relevant subset per policy. Not the same set every time.
- **Method** (`methods.md`): how economists reason. Eight cross-cutting analytical moves (incentives; opportunity cost; general equilibrium; incidence; causal identification and evidence; strategic and dynamic reasoning; fiscal cost; mechanism and implementation). Every flag names the method that reveals the concern.

A flag is the intersection of the two: a specific subfield applying a specific method to a specific provision.

## Architecture (three passes)

1. **Scoping** (`scoping_prompt.md`). One pass reads the policy and selects which specialists to convene from the palette, with a one-line reason each, deliberately including subfields whose viewpoints are likely to diverge. Output: an economic summary of the policy and the panel list. Most policies warrant four to twelve specialists; an economy-wide policy may warrant more.
2. **Specialist review** (`specialist_prompt.md`, run once per selected subfield, conforming to `specialist_schema.json`). Each specialist reviews from their subfield's viewpoint, independently of the others so viewpoints stay distinct, and produces flags tagged with the method used. A specialist with little to say returns few flags or none.
3. **Aggregation** (`aggregation_prompt.md`, conforming to `aggregated_schema.json`). One rapporteur pass merges true duplicates (recording every subfield that raised a concern), preserves every substantive flag including singletons, and records the provisions on which specialists reached opposing conclusions. The rapporteur assembles; it does not review, add flags, or add citations.

## Design principles

1. **Flag, do not decide.** Output is a list of concerns and the evidence behind them. No overall verdict, no redraft, no approve-or-reject.
2. **Anchor every flag to a provision.** A flag that does not name the clause or mechanism is not admissible. This is what makes each flag checkable.
3. **Evidence or honesty about its absence.** Every flag states its supporting evidence and rates its strength. Where the concern rests on economic reasoning without a specific empirical source, the flag is marked `theoretical` and cites nothing. Fabricating a citation is the one unrecoverable error, forbidden explicitly, and checked by the citation audit (protocol section 4).
4. **Preserve disagreement.** Divergent and singleton viewpoints are the point of the panel and are never dropped in aggregation.
5. **Select, do not pad.** The scoping step convenes the relevant specialists, including the ones that disagree, and stops. Breadth of relevant viewpoint, not breadth for its own sake.

## The flag schema (fixed)

Specialist flags carry: `provision`, `method`, `claim`, `mechanism`, `evidence` (each item a verifiable citation), `evidence_strength` (`strong`/`moderate`/`suggestive`/`theoretical`), `disagreement`, `direction`. The aggregated review adds `subfields` (which specialists raised the flag) and a top-level `disagreements` list. See the two schema files and the CODEBOOK.

## What the instrument must not do

- No overall score, grade, or recommendation.
- No redrafting of the policy text.
- No political judgement about the policy's goals — only the economic trade-offs of the chosen means.
- No citation a specialist is not confident exists. When unsure, mark `theoretical` and reason from principles, or omit.
- No flag without a named provision. No dropping of a minority viewpoint in aggregation.

## Output

Per policy: the scoping output, one specialist file per convened subfield (`data/reviews/<policy_id>/<subfield>.json`), and one aggregated review (`data/reviews/<policy_id>_review.json`) conforming to `aggregated_schema.json`. The pipeline flattens the aggregated flags to `data/reviews/<policy_id>_flags.csv`.
