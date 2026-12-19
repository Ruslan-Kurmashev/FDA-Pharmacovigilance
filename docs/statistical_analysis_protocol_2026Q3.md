# Statistical Analysis Protocol

**Project:** Post-Marketing Drug Safety Surveillance
**Author:** Ruslan Kurmashev
**Protocol version:** 1.0
**Data period:** FDA FAERS 2026Q3
**Defined in UTC:** 2026-12-14 20:44:55 UTC

## 1. Objective
Identify exploratory signals of disproportionate reporting
among reported drug ingredient labels and MedDRA PT labels.
This is an independent analytical project, not an FDA regulatory assessment.

## 2. Study design and data source
Retrospective analysis of the FDA FAERS 2026Q3 quarterly extract.
The retained data contain 421401 unique case identifiers.
FDA deleted cases, superseded versions and orphan rows were excluded.
The protocol was defined after descriptive data exploration
but before real-data disproportionality calculations.
It is not a prospectively registered confirmatory study.

## 3. Analytical cohorts
| Cohort | Cases | Role set |
|---|---:|---|
| ALL_CLEAN | 421401 | Not restricted |
| PS | 421330 | PS |
| PS_SS | 421329 | PS or SS |
| PS_MATCHED | 421329 | PS |
| PS_EXCLUDE_NO_AE_ONLY | 420959 | PS |
| PS_SS_EXCLUDE_NO_AE_ONLY | 420958 | PS or SS |

## 4. Exposure and event definitions
Use normalized reported PROD_AI and PT labels.
Preserve combination ingredient labels without splitting.
Do not infer missing ingredients or change reported roles.
Do not treat reported drug-event co-occurrence as causality.
NO ADVERSE EVENT is not a screening target.
Cases containing that term remain in the primary denominator.

## 5. Case-based contingency table
For each observed ingredient-event combination:
- a: cases containing both the target drug and target PT.
- b: cases containing the target drug without the target PT.
- c: cases containing the target PT without the target drug.
- d: cases containing neither in the analyzed role set.
All four cells are mutually exclusive.
N = a + b + c + d.
Drug absence refers to the analyzed role set, not confirmed non-exposure.

## 6. Statistical measures
ROR = (a*d)/(b*c).
SE(log ROR) = sqrt(1/a + 1/b + 1/c + 1/d).
95% CI = exp(log(ROR) +/- 1.96*SE).
PRR = [a/(a+b)]/[c/(c+d)].
Use Pearson chi-square with Yates continuity correction.

## 7. Screening criteria
ROR flag: a >= 3 and lower 95% confidence limit > 1.
PRR flag: a >= 3, PRR >= 2 and corrected chi-square >= 4.
Report the overlap of the two screening criteria separately.
Positive-cell pairs below three reports do not qualify for automated screening.
Zero-cell tables receive a separate review status.
No automatic continuity correction of effect estimates is used in the primary analysis.

## 8. Sensitivity analyses
Compare PS with PS plus SS.
Use the same eligible_ps_ss population for matched comparisons.
Evaluate exclusion of cases containing only NO ADVERSE EVENT.
Recalculate all marginal counts and denominators for each cohort.

## 9. Statistical and clinical interpretation
This is a database-wide exploratory screening exercise.
Multiple testing can generate chance findings.
No confirmatory or multiplicity-controlled inference is claimed.
Small-count estimates may be unstable.
Clinical review and independent evidence are required.
Concordance of ROR and PRR is not independent validation.

## 10. Limitations
- Single-quarter analysis.
- Case-version deduplication limited to available data.
- Possible residual duplicate reports across distinct CASEIDs.
- Under-reporting, stimulated reporting and reporting bias.
- Confounding by indication and concomitant medication.
- No population exposure denominators.
- No independent RxNorm or MedDRA dictionary validation.
- Reported labels may include non-clinical event concepts.
- Missing outcome codes do not establish non-seriousness.
- No estimation of incidence, comparative clinical risk or causality.

## 11. Reproducibility
Use R and DuckDB with preserved source databases.
Record source checksums, cohort definitions and statistical rules.
Validate contingency cell counts and formulas independently.
Document subsequent protocol amendments explicitly.
Export aggregate analytical results only.

## 12. References
- READUS-PV Statement: https://doi.org/10.1007/s40264-024-01421-9
- READUS-PV Explanation: https://doi.org/10.1007/s40264-024-01423-7
- Evans et al. (2001): https://doi.org/10.1002/pds.677
- Van Puijenbroek et al. (2002): https://doi.org/10.1002/pds.668
- EMA GVP: https://www.ema.europa.eu/en/human-regulatory-overview/post-authorisation/pharmacovigilance-post-authorisation/good-pharmacovigilance-practices-gvp
- FDA Data Mining: https://www.fda.gov/science-research/data-mining/data-mining-center-biologics-evaluation-and-research
- FDA quarterly extract documentation: ASC_NTS.pdf, Readme.pdf and FAQs.pdf.
