# FDA Pharmacovigilance

An open-source computational research project for post-marketing
drug safety surveillance using the FDA Adverse Event Reporting
System (FAERS).

**Author:** Ruslan Kurmashev  
**Version:** 1.0.0  
**Data period:** 2026 Q3  
**License:** MIT  

## Overview

This project implements a structured pharmacovigilance workflow
for processing, standardising, analysing and visualising
spontaneous adverse event reports.

The workflow integrates data quality assessment, case-level
data cleaning, drug exposure standardisation, adverse reaction
cohort construction, safety outcome classification,
disproportionality analysis and sensitivity analysis.

The project is intended for research, methodological
demonstration and reproducible drug safety analytics.

## Objectives

- Establish a transparent FAERS data processing workflow.
- Identify and document data quality limitations.
- Standardise clinical and drug exposure information.
- Construct analytical drug and adverse reaction cohorts.
- Perform statistical disproportionality screening.
- Evaluate the stability of findings through sensitivity analysis.
- Support reproducible pharmacovigilance research.

## Data Source

The project uses quarterly public FAERS data provided by the
United States Food and Drug Administration.

Official FDA resource:

https://www.fda.gov/drugs/questions-and-answers-fdas-adverse-event-reporting-system-faers/fda-adverse-event-reporting-system-faers-latest-quarterly-data-files

The FDA is the original data provider. This project is independent
and is not affiliated with or endorsed by the FDA.

## Analytical Workflow

1. Data extraction and inspection.
2. Raw database construction.
3. Data quality assessment.
4. Investigation of data quality findings.
5. Clean database construction.
6. Clinical and drug data standardisation.
7. Drug exposure cohort construction.
8. Adverse reaction cohort construction.
9. Safety outcome classification.
10. Statistical protocol definition.
11. Analysis integrity recovery, where applicable.
12. Disproportionality analysis.
13. Sensitivity analysis.
14. Reproducibility assessment.
15. Reporting and interactive visualisation.

The statistical protocol and analytical scripts provide the
authoritative implementation details.

## Technology Stack

- R 4.5.3
- DuckDB 2.0.0
- DBI 1.3.0
- SQL
- renv
- Quarto
- Shiny

Exact R package versions are recorded in `renv.lock`.

## Repository Structure

    FDA-Pharmacovigilance/
    |-- dashboard/
    |-- data/
    |-- database/
    |-- docs/
    |-- logs/
    |-- output/
    |-- reports/
    |-- scripts/
    |-- tests/
    |-- renv.lock
    |-- README.md
    |-- REPRODUCIBILITY.md
    |-- CHANGELOG.md
    |-- CITATION.cff
    |-- LICENSE
    `-- .gitignore

Generated databases, raw datasets and local package libraries
are not intended for inclusion in the source-code repository.

## Statistical Analysis

The project includes disproportionality screening and
sensitivity analyses for drug-event reporting associations.

The analytical definitions, cohort construction rules,
statistical formulas and screening criteria are documented in
the statistical protocol and corresponding R scripts.

Disproportionality findings represent reporting associations
and should not be interpreted as confirmed causal relationships.

## Reproducibility

The software environment is defined by `renv.lock`.

The project environment was restored and tested using R 4.5.3
on Windows 11 x64.

All 78 recorded package versions matched the restored
project library. DuckDB and DBI were functionally tested
in a separate R process.

See `REPRODUCIBILITY.md` for additional information.

## Interactive Dashboard

The Shiny application is located at:

    dashboard/app.R

After the required analytical outputs have been generated,
the dashboard can be launched from the project root using:

    shiny::runApp("dashboard")

## Research Report

The Quarto report source is located at:

    reports/14_pharmacovigilance_report.qmd

The report provides a structured presentation of the
pharmacovigilance workflow and analytical findings.

## Limitations

FAERS is a spontaneous reporting system and is subject to:

- Underreporting and selective reporting.
- Stimulated reporting and reporting bias.
- Duplicate and incomplete reports.
- Confounding by indication.
- Concomitant medication exposure.
- Missing clinical and demographic information.
- Absence of reliable population exposure denominators.

FAERS reporting frequencies cannot establish incidence rates,
absolute risks or causal effects.

Statistical reporting signals require further clinical,
epidemiological and regulatory evaluation.

## Intended Use

This project is intended for research and educational purposes.

It is not a clinical decision support system and must not be
used as a substitute for professional medical judgement,
regulatory safety assessment or clinical recommendations.

## Citation

Please use the citation metadata provided in `CITATION.cff`.

A persistent DOI will be added following archival publication.

## Author

Ruslan Kurmashev

Research interests include computational biology,
pharmacovigilance, biomedical data science and healthcare AI.

GitHub: https://github.com/Ruslan-Kurmashev

## License

The original source code is released under the MIT License.

Third-party data, documentation and software remain subject
to their respective terms and licenses.
