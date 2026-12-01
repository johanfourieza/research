# Protocol amendment: sector-balanced validation corpus

**Date:** 4 August 2026  
**Project:** Economics for policymakers: How AI can strengthen policymaking in South Africa  
**Ethics project ID:** 37197

## Reason for the amendment

Before any rating responses were collected, inspection of the generated forms showed that the
validation material was not adequate for the paper's substantive claim. The 46 genuine concerns
in the superseded survey comprised 32 PIE eviction concerns and 14 AI-policy concerns. The six
additional items were controls. The exercise therefore measured performance mainly on housing and
eviction, despite the paper claiming that economic reasoning is useful across policy domains.

Inspection also showed that several displayed provisions were too abbreviated to be judged without
reconstructing missing legal context. Continuing with that form would confound the validity of the
economic reasoning with the rater's ability to guess what an unnamed provision governed.

No participant received the superseded survey. The design is amended before data collection.

## Revised policy corpus

The validation corpus contains 15 national draft instruments published for public comment between
1 July 2025 and 30 June 2026. Selection is purposive and sector-balanced rather than presented as a
random draw representative of every Gazette notice. The corpus covers:

- labour and employment;
- school admissions;
- renal-health regulation;
- telecommunications spectrum;
- energy-data regulation;
- trade and industrial policy;
- capital-flow management;
- maritime safety and recreational water-sport regulation;
- immigration and labour supply;
- port tariff and infrastructure regulation;
- small-business licensing;
- climate policy;
- employment in creative industries;
- AI and innovation policy; and
- land, housing and eviction.

The public-procurement regulations are reviewed as an external recall benchmark and retained as the
source domain for the positive controls, but no procurement flag enters the rating sample. Keeping
that instrument outside the scored corpus prevents overlap between ordinary AI items and controls.

The NHI Fund governance regulations, published shortly before the window, are included as a
separately labelled high-stakes health-financing supplement. They are never pooled silently into an
estimate described as applying only to the in-window corpus. The authoritative source manifest is
`data/raw/policies/source_manifest.csv`. The manifest therefore contains 17 source records: 15 core,
one supplement and one benchmark/control source.

On 5 August 2026, before any survey response was collected, the inaccessible Draft National Rail
Master Plan platform was replaced by the Ports Regulator's Review of the Port Tariff Methodology
for 2027/28–2029/30. The port document was published for stakeholder comment on 24 November 2025,
inside the study window, and comments closed on 30 January 2026. It is an official statutory-regulator
consultation rather than a Gazette notice; that source-type deviation is reported explicitly. The
replacement preserves transport-infrastructure coverage while supplying a complete, stable and
strongly economic source text.

This corpus is a maximum-variation validation set. It supports claims about whether the instrument
can produce valid concerns across markedly different policy settings. It does not support an
unqualified estimate of the prevalence of policy flaws in the full Gazette population.

## Review procedure

1. Obtain and archive the complete authoritative text of every draft instrument.
2. Run the same v2 scope-specialist-aggregate instrument on every document. Pilot summaries and
   the existing PIE provisions brief are not scored inputs.
3. Record model, provider, settings, run date and source checksum per policy.
4. Audit every citation before an item can enter the rating survey.
5. Do not remove a flag because it appears weak. After the mechanical admissibility and citation
   checks, survey flags are sampled without looking at their expected rating.

## Survey sampling and estimand

The primary estimand becomes **policy-balanced flag precision** across the expanded corpus. For
each core policy, sample three admissible AI flags using a fixed seed (`37197`). If a review emits
fewer than three admissible flags, include all of them and report that fact. Sample three flags from
the NHI supplement and label them separately in analysis.

Expected survey size before any shortfall is:

- 45 AI flags from the 15 in-window policies;
- 3 AI flags from the NHI supplement;
- 4 human flags, one sampled from each economist;
- 6 controls;
- **58 unique concerns**. One positive and one negative control are each repeated once as
  cross-form anchors, giving **60 item placements**, split evenly across three 20-item forms. The
  repeats keep the same logical flag identifier and are not double-counted in substantive estimates.

With approximately 30 raters divided evenly across three forms, each item receives approximately ten
ratings. Report pooled flag precision, policy-balanced precision, and policy-level estimates with
their necessarily wide uncertainty. The NHI supplement is reported separately.

## Human-generated material

The 16 concerns supplied by four senior retired economists remain valuable as a secondary benchmark
and as evidence that the survey contains concerns produced through more than one process. They no
longer determine the policy sample and are not matched policy by policy. To prevent one eviction
bill from dominating the expanded survey, one concern is sampled from each economist using the same
fixed seed. The paper may report their ratings descriptively, but it will not treat the resulting four
items as a precise estimate of human-review quality or make the AI-to-human ratio the headline
result.

## Presentation standard

Every rated item must be understandable on its own while remaining blind to whether a human or an
AI system produced it. Each item displays:

1. **Policy context:** one neutral sentence explaining what type of draft instrument is involved;
2. **Provision:** one or two sentences identifying the affected actor, required or permitted action,
   relevant condition, and sanction, benefit, threshold or funding rule where material;
3. **Concern:** one clear economic claim; and
4. **Reasoning:** the economic mechanism connecting the provision to the concern.

Clause numbers and exact titles remain in hidden administrative fields. They may be omitted from the
display, but their removal must never leave fragments such as "this provision", "the same faster
eviction", or "forfeiture, viewed through secured lending". Presentation editing may improve
grammar and supply source-grounded context; it may not change the economic interpretation.
