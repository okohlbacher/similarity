# Default rare-disease similarity metric

`dip-rd-v0` compares diagnosis, phenotype, genotype and clinical attributes of rare-disease
records. References are to **Scoring-Spec-v0** and its overriding **Amendments**, maintained
outside this repository; this page summarises the implemented rules.

| Part | Rule and specification section |
|---|---|
| Diagnosis | 1 for any shared non-unconfirmed Orphanet diagnosis code, 0 for disjoint nonempty sets, otherwise not assessable (§§1.5, 4.4; amendment A7). ICD-10-GM and Alpha-ID-SE do not participate. |
| Phenotype | Replace obsolete/alternative ids, reduce to leaves, then remove ignored leaves. IC-normalized best-match Resnik similarity uses the most informative common ancestor per query term; symmetric mode averages both directions (§§1.5, 4.2.2). |
| Evidence | Six size buckets each draw 2,000 profiles from the site's cohort term multiset, including the query, with Park–Miller seed 4242. `p=(count(null≥s−1e−12)+1)/(2000+1)`; `−log10(p)` thresholds 3.3/2/1.5 give HIGH/MEDIUM/LOW phenotype evidence (§4.2.4). Exclusion parameters and penalties are not supported. |
| Genotype | Include ACMG 3–5 or candidate variants, excluding incidental findings and CNV/SV affecting >3 distinct genes. Merge by gene and normalized cDNA allele (or `-`). Same allele is rung 1, same gene rung 2; compatible scores are 1/0.7, incompatible 0.3; take the best passing gene (§§4.3.1–4.3.2). |
| Inheritance | Biallelic evidence on both sides is required when the known modes are nonempty and all AR/XLR; homozygous, hemi, comp-het or two different allele keys suffice. X-linked is scored as recessive until the record model distinguishes dominant inheritance (amendment A7). |
| Clinical | Mean of available active onset-age-band and sex parts; age bands score 1 equal, 0.5 adjacent, else 0, sex scores equality (§§1.5, 4.5). |

Solved/unsolved pools use every diagnosis status (§4.1). `MUST` terms require the observed
phenotype term in candidate closure, genotype within the rung
cap, the diagnosis code, equal onset band or sex; matchmaking with active genotype requires
a passing shared gene (§4.7). `IGNORE`
removes query evidence, and expert filtering requires score ≥0.3 and assessability at weight
step ≥2 (§2.4). S and coverage use fixed weights 0/1/3/5 (§4.6). Labels combine phenotype
evidence, shared genes and inheritance compatibility; gene-first rules apply when matchmaking or the query
has no phenotype leaves (§5.2). The empirical null is drawn from the own cohort, so evidence
is cohort-dependent and is not calibrated against an external reference population (§4.2.4).

Each candidate's reason gives the first applicable rule and finding, starting with a capital
letter, without repeating the label; NONE reads "Keine Regel erfüllt". Prepared null distributions
are keyed by active phenotype leaves and mode. The `exclusionConflicts` response member stays
an empty array for contract compatibility.

The bundled `src/main/resources/de/dnpm/dip/similarity/rd/hpo-table.tsv` uses **HPO 2026-09-01**
and **phenotype.hpoa 2026-09-02**; `resources.hpo` reports the ontology release (§§4.2.1, 7.1).
Direct `is_a` parents define the hierarchy. For N=12,867 diseases with positive aspect-P
annotations (excluding NOT), `IC(t)=−ln(n_t/N)`, counting diseases annotated to t or descendants;
unannotated terms receive `ln(N)`. IC values are written to six decimals (§4.2.1).
The `replaced_by` column maps obsolete ids with a replacement and alternative ids to current
primary ids before leaf reduction; unresolved ids are ignored
with `UNKNOWN_TERMS`. Loading rejects unknown parents, cycles and multiple roots (§1.5).
The catalogue's HPO is not used yet: scoring retains its bundled hierarchy and IC snapshot
pending maintainer agreement on catalogue alignment and the runtime dependency.

To reproduce the table, place the pinned `hp.json` and `phenotype.hpoa` in an input directory
and run from the repository root:

```sh
python3 -I rd/tools/build_hpo_table.py /path/to/inputs
```

The builder's module docstring records release URLs and SHA-256 checksums; it reads local
files, verifies both digests and overwrites the bundled TSV deterministically (§4.2.1).
Review the resulting diff and run `sbt -batch clean test`. Updating a release requires changing
the pinned inputs/checksums, rebuilding, reviewing replacements and recording the new provenance.
`de/dnpm/dip/similarity/rd/descriptor.json` is descriptor **0.2.0**; gene symbols use record displays,
falling back to codes, without HGNC catalogue resolution (amendment A10).

This product uses the **Human Phenotype Ontology Consortium**'s HPO release **2026-09-01**
and annotations dated **2026-09-02**, transformed into the hierarchy/IC table above.
See the [HPO project](https://hpo.jax.org/) and its
[citation guidance](https://hpo.jax.org/app/citation).
Citation: Gargano et al., [The Human Phenotype Ontology in 2024: phenotypes around the world](https://doi.org/10.1093/nar/gkad1005),
*Nucleic Acids Research* 52(D1), D1333–D1346 (2024).
The [HPO licence terms](https://hpo.jax.org/app/license), also recorded by
[HL7](https://terminology.hl7.org/CodeSystem-HPO.html), require acknowledgement and proper
citation of the Consortium, dates/versions on publicly displayed files, and preservation of
HPO content and logical relationships; vocabulary changes belong with the HPO developers.
The requested online attribution includes the version and project link, and HPO requests its
logo. These data terms are separate from the repository's software licence; maintainers still
need to confirm redistribution of the derived table in released artifacts.
