# Recall benchmarks

These two files code the distinct economic issues raised in the two published expert critiques, **before** any LLM review of the same policies is read (protocol §6). They are the ground truth against which the recall of the LLM reviews is measured: recall is the share of these expert-identified issues that the frozen instrument independently surfaces.

- `recall_procurement.csv` — issues from Fourie (2026), "The procurement trap" (`3OurLongWalk/Posts/PublicProcurement/draft.md`), the expert critique of the 2026 draft Public Procurement Regulations.
- `recall_aipolicy.csv` — issues from Fourie (2026), "What the next draft needs to learn" (`3OurLongWalk/Posts/AIpol/blog/post.md`), the expert critique of the withdrawn 2026 draft National AI Policy.

Each row is one distinct economic issue, mapped to the instrument's lens set and to the key source the critique uses. When the LLM reviews are scored (Phase 4/5), a matching column records whether the instrument surfaced each issue (yes / partial / no), with the matching flag id. The coding here is deliberately fixed first so the match is not adjusted to flatter the result.
