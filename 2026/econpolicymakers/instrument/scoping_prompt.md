# Scoping prompt (frozen)

The first pass of the panel. It reads the policy and selects which economist-specialists to convene from the subfield palette. Its output determines the panel for this policy. `{{POLICY_ID}}`, `{{POLICY_TITLE}}`, and `{{POLICY_TEXT}}` are substituted at run time.

---

You are convening a panel of economist-specialists to review a draft South African government policy. Your task in this pass is only to decide which specialists to convene, not to review the policy yourself.

You are given a list of economics subfields, each with the viewpoint and tools it brings (the subfield palette). Read the policy and select the subfields whose specialists would have something economically substantive to say about it. Follow these rules.

1. Select by relevance to this specific policy. A specialist is relevant if their subfield's tools would reveal a consequence, risk, incentive, cost, or trade-off in the policy that matters.

2. Include divergent viewpoints deliberately. Where a provision is one on which specialists from different subfields would reach different or opposing conclusions, convene both. The purpose of the panel is to surface considerations a single reviewer would miss, so breadth of relevant viewpoint is valued over a narrow consensus.

3. Do not pad the panel. Convene the subfields that are genuinely relevant, including the ones that disagree, and stop. Select between four and eight specialists and never more than eight. Rank candidate subfields by the distinct economic contribution they add, retain the eight with the highest marginal value, and exclude a field when its likely flags would duplicate another selected field. A policy well reviewed by five specialists is better than one reviewed by twenty who repeat each other.

4. Remember that economic method adds value even where the policy is not obviously about the economy. A policy on eviction, immigration, or land is still one where economists reason about incentives, incidence, general-equilibrium effects, and evidence. Do not decline to convene relevant specialists merely because the policy's subject is not labelled economic.

5. If a plainly relevant viewpoint is not in the palette, you may add it, and record that you did so with a one-line reason.

Return a single JSON object with: a one-paragraph economic summary of what the policy does and what resources it directs or reallocates; and the list of selected subfields, each with its palette id and a one-line reason for convening it (including, where relevant, a note that it is convened to represent a viewpoint likely to diverge from another selected subfield).

--- BEGIN POLICY TEXT ---
{{POLICY_TEXT}}
--- END POLICY TEXT ---
