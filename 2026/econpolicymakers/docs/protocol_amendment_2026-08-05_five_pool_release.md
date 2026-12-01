# Protocol amendment: five 12-item survey pools

**Date:** 2026-08-05  
**Project:** Economics for policymakers: How AI can strengthen policymaking in South Africa  
**Ethics project ID:** 37197  
**Timing:** Adopted before recruitment links were distributed and before any survey response was collected.

## Reason

The three-form design required respondents to rate 20 concerns and was expected to exceed the available 20-minute participation window. The release instrument therefore uses five shorter pools so that the intended number of ratings per concern can be preserved by recruiting more respondents while reducing individual burden.

## Release design

- Five pools, labelled A to E, contain exactly 12 concern placements each.
- The target is 50 completed responses, allocated evenly at 10 per pool. Forty completions, or eight per pool, is the minimum operational target.
- The 60 placements comprise 46 AI concerns, four human concerns and ten control placements.
- The AI sample contains three concerns from each of the 15 core policies and one concern from the separately labelled NHI supplement.
- One concern from each of the four economist contributors is retained. Pools A to D contain one human concern; Pool E contains none.
- Every pool contains one positive and one negative control. The six unique controls occupy ten placements: four are repeated to form a connected A-B-C-D-E anchor chain. Repeated controls retain one logical flag identifier and are not double-counted.
- Selection continues to use the fixed seed `37197` and does not use predicted validity, importance, evidence strength or author preference.

## Release audit and citation timing

Survey release requires the selected AI concern's source anchor and respondent-facing presentation to be checked against the locally retained full policy text. Citations are administrative fields and are not displayed to respondents. Their verification is therefore deferred until after fieldwork but must be completed before analysis is finalised, any citation is used in the paper, or review outputs are released. A concern with a failed citation audit may remain part of the blind validity outcome, because the citation did not inform the rater, but the failed citation must be reported and removed from any evidentiary claim.

This separates survey safety from publication verification without recording unverified citations as verified. The audit ledger retains `citations_verified=no` until the independent citation audit is complete.

## Presentation and timing

The displayed policy context, provision and economic claim are unchanged. Where an AI mechanism exceeds 120 words, the survey preparation script may omit complete trailing sentences at a sentence boundary. It does not rewrite or complete model text; the full mechanism remains in the administrative review file. The output records `presentation_shortened=yes` for every such item. This presentation rule reduces reading burden while preserving the claim and the initial explanation of its mechanism.

The invitation should describe the survey as taking approximately 20 minutes. Completion time must be checked after the first few responses; recruitment should pause if the observed median materially exceeds the stated burden.

## Analysis consequence

The analysis must accept block labels A to E, cluster uncertainty by respondent, retain pool indicators, and use logical `flag_id` rather than placement `item_id` when repeated anchors are summarised. The four human concerns remain a descriptive benchmark rather than a precise estimate of human-review quality.
