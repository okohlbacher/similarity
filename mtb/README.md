# Default MTB similarity metric

`dip-mtb-v0` compares the current state of molecular tumour board records across entity,
molecular findings, biomarkers, therapy and clinical attributes. Rule references below are
to **Scoring-Spec-v0**, with **Amendments** taking precedence; the rules are summarised here
because those specification documents are maintained outside this repository.

| Part | Rule and specification section |
|---|---|
| Entity | First matching ICD-10-GM rung: same full code → 1.0, same three-character category → 0.7, same neoplasm block → 0.4; otherwise 0. Granularity caps the score; concordance means rung ≤2 independently of granularity and weight (§3.1). |
| Molecular | First pair rung: 1 same gene/kind and allele (any fusion of the same driver); 2 same gene/allele group; 3 same gene/kind; 4 shared pathway. Resistance matches only resistance of the same gene, at rung 1 for equal alleles, otherwise 3 (§3.2.3). |
| Matching | λ by rung = 1 / 0.6 / 0.35 / 0.15, with no rarity factor. Canonical greedy one-to-one matching sorts edges by descending λ, then query and candidate indices in `(gene,kind,allele)` order (§§3.2.3–3.2.4). |
| Molecular score | For matched weight O: `O / (O + 1*(\|FQ\|-O) + 0.5*(\|FP\|-O))` (Tversky). Empty query or candidate without NGS is not assessable; a candidate with NGS but no scored features scores 0. Label rung comes from all allowed non-resistance edges (§3.2.5). |
| Biomarker | Mean equality of available active TMB, MSI and HRD classes; shared high TMB, unstable MSI or high HRD is defining (§3.3). |
| Therapy | Jaccard overlap of ATC sets, using exact codes or their first five characters (ATC4); empty sets are not assessable (§3.4). |
| Clinical | Mean of available active parts: age `max(0,1−\|Δ\|/25)`, equal sex 1 else 0, ECOG `max(0,1−\|Δ\|/2)` (§3.5). |

`IGNORE` removes query evidence from scores, filters and labels; switches override `MUST`.
Each `MUST` requires entity within the granularity cap, a molecular pair within the rung cap
(independent of matching), equal biomarker, shared therapy at the chosen granularity, age
distance ≤10 years, equal sex or ECOG distance ≤1. Missing values fail (§§3.6–3.7).
The expert filter requires assessability and score ≥0.3 for every modality at weight step ≥2
(§2.4). Weights map steps to 0/1/3/5; S uses a fixed total-weight denominator, with missing
parts contributing zero; C is the weighted assessable share (§3.8).

Labels are independent of weights and evaluated top-down (§5.1, amendment A1):

Each candidate's reason gives the first applicable rule and finding, starting with a capital
letter, without repeating the label; NONE reads "Keine Regel erfüllt". Summary responses keep
their RECIST code with a German display: CR "komplette Remission", PR "partielle Remission",
MR "geringes Ansprechen", SD "stabile Erkrankung", PD "progrediente Erkrankung",
NA "nicht auswertbar", NYA "noch nicht auswertbar". Unknown codes retain their recorded display.
Best-response selection and overview counts are unchanged.

| Label | First applicable rule |
|---|---|
| HIGH | Molecular rung 1–2 and (entity concordance, tumour-agnostic mode or ignored entity). |
| MEDIUM | Molecular rung 1–3, or shared defining biomarker. |
| LOW | Molecular rung 4, entity concordance, therapy score >0, or clinical score ≥0.9 with at least two compared parts. |
| NONE | Otherwise; resistance edges alone never establish a label. |

Extraction (§§1.3–1.4, 3.2.1–3.2.2): use all NGS reports and deduplicate `(gene,kind,allele)`.
ClinVar classes 4/5 are a stop-gap for oncogenicity; class 3 and low-level gains remain unscored.
Only high-level gain/loss CNVs with ≤3 distinct genes score. DNA/RNA fusions need a listed
driver (3′ preferred), without a read-count filter. Protein normalization removes reference,
`p.` and parentheses, translates amino acids and `Ter`, and trims; `X` stays `X`. Use protein,
else cDNA, as the allele. First matching role-table group wins; resistance has no group.
Main diagnosis is the first main-typed diagnosis, else the first; strip trailing `+*!`.
Age uses birth-to-`recordedOn` months/12. ECOG is latest (ties last in record order); TMB/HRD
use the latest report with a value (ties greatest report id). MSI precedence is unstable,
msi-low, stable; IHC is unused. ATC drugs exclude `not-done` therapies (§1.3).

Bundled resources (§§3.1–3.2.2, 7.1): `similarity/dip-mtb-v0.json` is descriptor **0.2.0**;
`mtb-role-table-v0.json` is **0.1.0-initial**, initial and **not clinically validated**;
curator and curated release procedure are still to be named by the molecular working group.
`icd10-blocks-v0.tsv` reports **v0-gm2025**, fixed to ICD-10-GM 2025 neoplasm blocks;
it is not a full catalogue and codes outside these blocks cannot share a block rung.
Gene symbols use trimmed upper-case record displays, falling back to the recorded code
(which may be an HGNC id); `hgnc=record-display` describes that source, not a catalogue
version (amendment A10). Resource ownership remains a maintainer responsibility.
