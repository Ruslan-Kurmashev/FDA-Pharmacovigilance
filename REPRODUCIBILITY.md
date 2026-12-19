# Reproducibility Guide

## Reference Environment

| Component | Version |
|---|---|
| R | 4.5.3 |
| Operating system | Windows 11 x64 |
| DuckDB | 2.0.0 |
| DBI | 1.3.0 |
| Recorded R packages | 78 |
| FAERS data period | 2026 Q3 |

## Environment Restoration

Clone the published repository and open R in its root directory.

Install renv if it is not already available:

    install.packages("renv")

Restore the recorded package versions:

    renv::restore(prompt = FALSE)

Package installation may require additional system dependencies,
compiler tools or access to archived package versions.

The lockfile is the authoritative dependency specification.

## Input Data

Obtain the corresponding quarterly FAERS dataset from the
official FDA source.

Preserve the original archive and record its provenance.

The original datasets and generated DuckDB databases are not
distributed as part of the source-code repository.

Consult the data extraction script and provenance records for
the expected input filenames and directory layout.

## Analytical Pipeline

The scripts directory contains the analytical implementation.

The principal workflow includes:

    02_extract_and_inspect.R
    03_import_raw_database.R
    04_data_quality_assessment.R
    04b_investigate_quality_findings.R
    05_build_clean_database.R
    06a_standardize_clinical_data.R
    06b_standardize_drug_data.R
    06c_build_drug_exposure_cohort.R
    07_build_reaction_cohort.R
    08_build_safety_outcomes.R
    09_define_statistical_protocol.R
    10_run_disproportionality_analysis.R
    11_run_sensitivity_analysis.R
    12_validate_reproducibility.R

The script `10a_recover_analysis_integrity.R` is an additional
recovery component. Its use should follow the conditions
documented in the script and associated provenance records.

Review the configuration and prerequisites of each script
before execution.

Do not run the recovery component unconditionally.

## Report Generation

With Quarto installed and the required analytical outputs
available, render the report from the project root:

    quarto render reports/14_pharmacovigilance_report.qmd

## Dashboard

Launch the dashboard from R:

    shiny::runApp("dashboard")

## Environment Validation

The restored reference environment contained all 78 packages
recorded in the lockfile.

Validation established:

- Zero missing recorded packages.
- Zero additional packages relative to the lockfile.
- Zero package version mismatches.
- Successful loading of DBI 1.3.0.
- Successful loading of DuckDB 2.0.0.
- Successful SQL table creation, insertion and aggregation.
- Successful execution in a separate R process.
- Unchanged lockfile during validation.

The restored environment used the existing renv package cache.

The package cache may be shared across projects while the
project library determines the selected package versions.

The renv dependency scanner reported 14 installed and recorded
packages that were not detected as directly used. These were
retained to preserve the original dependency specification.

## Reproducibility Boundaries

The reference environment was validated on Windows.

A completely cache-free installation on a separate machine
has not been established by the environment validation alone.

Cross-platform reproducibility may depend on operating system
configuration, compiler availability, package archives and
external software.

Scientific reproducibility should be assessed against the
statistical protocol, validation outputs and analytical
results, rather than package installation alone.
