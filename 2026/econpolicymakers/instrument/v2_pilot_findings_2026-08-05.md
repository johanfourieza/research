# v2 full-text and presentation pilot findings

## Result

The revised display structure passes on two contrasting policies: a 114-page labour-law consultation package containing two amendment bills and a 19-page set of public-school admission regulations. The pilot produced ten source-anchored concerns per policy. Every respondent-facing provision is self-contained, contains at least twenty words, and can be read without the policy title, department, clause number or surrounding text.

## Defects found and corrected

1. The schemas constrained the provision field but allowed short claims, mechanisms, disagreements and directions. Minimum and maximum lengths now apply to all display-relevant fields.
2. The prose prompts did not state the blind-presentation register as an explicit requirement. Both specialist and aggregation prompts now require complete sentences, correct grammar, no first-person or source-revealing remarks, and a common sober register.
3. The schemas described the evidence rule but did not enforce it. A theoretical flag must now have no citations, while every other evidence-strength category must contain at least one citation.
4. A character minimum alone does not guarantee a usable provision. The pilot validator and survey-preparation script both require at least twenty words and reject contextless phrases.

## What the pilot does not establish

No Anthropic or OpenAI API credential was available in the workspace. The pilot was therefore produced as an integrated Codex quality-assurance pass, not as independent Opus specialist calls. It must not be reported as the scored primary-model panel. The independent specialist architecture remains a requirement for the scored run.

## Decision

The wording and output contract are fit to freeze as instrument v2. The two pilot reviews remain in `submission/data/reviews/pilot_v2/` so that the survey builder cannot mistake them for scored reviews in `submission/data/reviews/expanded/`.

