
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 09: Statistical Analysis Protocol
# Author: Ruslan Kurmashev
# ============================================================

local({
  
  run_protocol <- function() {
    
    # --------------------------------------------------------
    # 1. Environment
    # --------------------------------------------------------
    
    project <- normalizePath(getwd(), winslash = "/")
    
    stopifnot(
      basename(project) == "FDA-Pharmacovigilance",
      requireNamespace("DBI", quietly = TRUE),
      requireNamespace("duckdb", quietly = TRUE)
    )
    
    analysis_db <- file.path(
      project,
      "database/fda_2026q3_analysis.duckdb"
    )
    
    protected <- file.path(
      project,
      c(
        "database/fda_2026q3.duckdb",
        "database/fda_2026q3_clean.duckdb",
        "database/fda_2026q3_analysis.duckdb"
      )
    )
    
    docs_dir <- file.path(project, "docs")
    output_dir <- file.path(project, "output")
    
    stopifnot(
      all(file.exists(protected)),
      dir.exists(docs_dir),
      dir.exists(output_dir)
    )
    
    protocol_path <- file.path(
      docs_dir,
      "statistical_analysis_protocol_2026Q3.md"
    )
    
    cohort_path <- file.path(
      output_dir,
      "pv_protocol_cohorts_2026Q3.csv"
    )
    
    tests_path <- file.path(
      output_dir,
      "pv_protocol_formula_tests_2026Q3.csv"
    )
    
    registry_path <- file.path(
      output_dir,
      "pv_statistical_protocol_2026Q3.csv"
    )
    
    provenance_path <- file.path(
      output_dir,
      "pv_protocol_provenance_2026Q3.csv"
    )
    
    output_paths <- c(
      protocol_path,
      cohort_path,
      tests_path,
      registry_path,
      provenance_path
    )
    
    if (any(file.exists(output_paths))) {
      stop(
        "Protocol files already exist. ",
        "No protocol overwrite permitted."
      )
    }
    
    md5_before <- unname(tools::md5sum(protected))
    
    stopifnot(!anyNA(md5_before))
    
    con <- DBI::dbConnect(
      duckdb::duckdb(),
      dbdir = analysis_db,
      read_only = TRUE
    )
    
    on.exit({
      
      if (!is.null(con)) {
        DBI::dbDisconnect(con, shutdown = TRUE)
      }
      
    }, add = TRUE)
    
    query <- function(sql) {
      DBI::dbGetQuery(con, sql)
    }
    
    cat("\n--- PROTOCOL ENVIRONMENT ---\n")
    cat("Database access: READ ONLY\n")
    
    duckdb_version <- query(
      "SELECT version() AS version"
    )$version[1]
    
    cat("DuckDB version:", duckdb_version, "\n")
    
    required <- c(
      "standardized_demo",
      "standardized_drug",
      "pv_case_drug",
      "pv_case_eligibility",
      "pv_case_reaction",
      "pv_case_reaction_burden",
      "pv_case_outcome",
      "pv_case_safety"
    )
    
    stopifnot(
      all(required %in% DBI::dbListTables(con))
    )
    
    # --------------------------------------------------------
    # 2. Verify analytical cohort definitions
    # --------------------------------------------------------
    
    cohort_counts <- query("

      SELECT

        COUNT(*) AS all_clean,

        COUNT(DISTINCT caseid)
          AS unique_cases,

        COUNT(*) FILTER (
          WHERE eligible_ps
        ) AS ps,

        COUNT(*) FILTER (
          WHERE eligible_ps_ss
        ) AS ps_ss,

        COUNT(*) FILTER (

          WHERE eligible_ps

            AND NOT (
              no_adverse_event_pt_present
              AND n_pt_labels = 1
            )

        ) AS ps_exclude_no_ae_only,

        COUNT(*) FILTER (

          WHERE eligible_ps_ss

            AND NOT (
              no_adverse_event_pt_present
              AND n_pt_labels = 1
            )

        ) AS ps_ss_exclude_no_ae_only,

        COUNT(*) FILTER (
          WHERE no_adverse_event_pt_present
            AND n_pt_labels = 1
        ) AS no_ae_only,

        COUNT(*) FILTER (
          WHERE eligible_ps_ss
            AND NOT eligible_ps
        ) AS invalid_eligibility

      FROM pv_case_safety

    ")
    
    stopifnot(
      
      cohort_counts$all_clean == 421401,
      
      cohort_counts$unique_cases == 421401,
      
      cohort_counts$ps == 421330,
      
      cohort_counts$ps_ss == 421329,
      
      cohort_counts$ps_exclude_no_ae_only ==
        420959,
      
      cohort_counts$ps_ss_exclude_no_ae_only ==
        420958,
      
      cohort_counts$no_ae_only == 371,
      
      cohort_counts$invalid_eligibility == 0
      
    )
    
    cohorts <- data.frame(
      
      Cohort = c(
        "ALL_CLEAN",
        "PS",
        "PS_SS",
        "PS_MATCHED",
        "PS_EXCLUDE_NO_AE_ONLY",
        "PS_SS_EXCLUDE_NO_AE_ONLY"
      ),
      
      Cases = as.numeric(c(
        cohort_counts$all_clean,
        cohort_counts$ps,
        cohort_counts$ps_ss,
        cohort_counts$ps_ss,
        cohort_counts$ps_exclude_no_ae_only,
        cohort_counts$ps_ss_exclude_no_ae_only
      )),
      
      Drug_Role = c(
        "Not restricted",
        "PS",
        "PS or SS",
        "PS",
        "PS",
        "PS or SS"
      ),
      
      Eligibility = c(
        "All retained cases",
        "eligible_ps",
        "eligible_ps_ss",
        "eligible_ps_ss",
        "eligible_ps and not NO_AE_ONLY",
        "eligible_ps_ss and not NO_AE_ONLY"
      ),
      
      Purpose = c(
        "Descriptive statistics",
        "Primary analysis",
        "Role sensitivity analysis",
        "Matched denominator comparison",
        "No-event sensitivity analysis",
        "Combined sensitivity analysis"
      ),
      
      stringsAsFactors = FALSE
      
    )
    
    cat("\n--- VERIFIED ANALYTICAL COHORTS ---\n")
    
    print(cohorts, row.names = FALSE)
    
    # --------------------------------------------------------
    # 3. Verify analytical associations
    # --------------------------------------------------------
    
    association_counts <- query("

      SELECT

        (
          SELECT COUNT(*)
          FROM pv_case_drug
        ) AS case_drug_pairs,

        (
          SELECT COUNT(*)
          FROM pv_case_reaction
        ) AS case_reaction_pairs,

        (
          SELECT COUNT(*)
          FROM pv_case_outcome
        ) AS case_outcome_pairs,

        (
          SELECT COUNT(*)
          FROM pv_case_drug
          WHERE has_ps
        ) AS ps_pairs,

        (
          SELECT COUNT(DISTINCT ingredient_label)
          FROM pv_case_drug
          WHERE has_ps
        ) AS ps_labels,

        (
          SELECT COUNT(DISTINCT reaction_pt)
          FROM pv_case_reaction
        ) AS reaction_labels,

        (
          SELECT COUNT(*)
          FROM pv_case_eligibility
          WHERE eligible_ps AND n_ps_labels <> 1
        ) AS invalid_ps_label_counts

    ")
    
    stopifnot(
      
      association_counts$case_drug_pairs == 638056,
      
      association_counts$case_reaction_pairs ==
        1339973,
      
      association_counts$case_outcome_pairs ==
        287712,
      
      association_counts$ps_pairs == 421330,
      
      association_counts$ps_labels == 2808,
      
      association_counts$reaction_labels == 12593,
      
      association_counts$invalid_ps_label_counts == 0
      
    )
    
    cat("\n--- VERIFIED ANALYTICAL ASSOCIATIONS ---\n")
    
    print(association_counts, row.names = FALSE)
    
    # --------------------------------------------------------
    # 4. Define disproportionality formulas
    # --------------------------------------------------------
    
    # Prototype for synthetic formula verification.
    # No real drug-event statistics are calculated here.
    
    pv_metrics <- function(a, b, c, d) {
      
      cells <- c(a, b, c, d)
      
      stopifnot(
        
        length(cells) == 4L,
        
        all(is.finite(cells)),
        
        all(cells >= 0),
        
        all(cells == floor(cells)),
        
        sum(cells) > 0
        
      )
      
      n <- sum(cells)
      
      if (any(cells == 0)) {
        
        return(data.frame(
          
          N = n,
          ROR = NA_real_,
          ROR_Lower95 = NA_real_,
          ROR_Upper95 = NA_real_,
          PRR = NA_real_,
          ChiSq_Yates = NA_real_,
          ROR_Flag = NA,
          PRR_Flag = NA,
          Status = "REVIEW_ZERO_CELL"
          
        ))
        
      }
      
      ror <- (a * d) / (b * c)
      
      se <- sqrt(
        1/a + 1/b + 1/c + 1/d
      )
      
      z <- 1.96
      
      lower <- exp(log(ror) - z * se)
      
      upper <- exp(log(ror) + z * se)
      
      prr <- (a / (a + b)) /
        (c / (c + d))
      
      yates <- n *
        max(abs(a*d - b*c) - n/2, 0)^2 /
        (
          (a+b) *
            (c+d) *
            (a+c) *
            (b+d)
        )
      
      data.frame(
        
        N = n,
        
        ROR = ror,
        
        ROR_Lower95 = lower,
        
        ROR_Upper95 = upper,
        
        PRR = prr,
        
        ChiSq_Yates = yates,
        
        ROR_Flag = a >= 3 && lower > 1,
        
        PRR_Flag = a >= 3 &&
          prr >= 2 &&
          yates >= 4,
        
        Status = if (a < 3) {
          "BELOW_MINIMUM_COUNT"
        } else {
          "ESTIMABLE"
        }
        
      )
      
    }
    
    # --------------------------------------------------------
    # 5. Synthetic formula verification
    # --------------------------------------------------------
    
    positive <- pv_metrics(20, 80, 40, 860)
    
    neutral <- pv_metrics(10, 90, 90, 810)
    
    sparse <- pv_metrics(2, 8, 5, 985)
    
    zero <- pv_metrics(5, 95, 0, 900)
    
    independent_chi <- unname(
      
      stats::chisq.test(
        
        matrix(
          c(20, 80, 40, 860),
          nrow = 2,
          byrow = TRUE
        ),
        
        correct = TRUE
        
      )$statistic
      
    )
    
    is_close <- function(x, y) {
      
      isTRUE(
        all.equal(x, y, tolerance = 1e-10)
      )
      
    }
    
    tests <- data.frame(
      
      Test = c(
        
        "Positive example ROR",
        
        "Positive example PRR",
        
        "Positive example Yates chi-square",
        
        "Positive example ROR criterion",
        
        "Positive example PRR criterion",
        
        "Neutral example ROR",
        
        "Neutral example PRR",
        
        "Neutral example no screening flags",
        
        "Sparse example minimum count",
        
        "Sparse example no screening flags",
        
        "Zero cell review status",
        
        "Zero cell no automated estimates"
        
      ),
      
      Passed = c(
        
        is_close(positive$ROR, 5.375),
        
        is_close(positive$PRR, 4.5),
        
        is_close(
          positive$ChiSq_Yates,
          independent_chi
        ),
        
        isTRUE(positive$ROR_Flag),
        
        isTRUE(positive$PRR_Flag),
        
        is_close(neutral$ROR, 1),
        
        is_close(neutral$PRR, 1),
        
        !neutral$ROR_Flag &&
          !neutral$PRR_Flag,
        
        sparse$Status ==
          "BELOW_MINIMUM_COUNT",
        
        !sparse$ROR_Flag &&
          !sparse$PRR_Flag,
        
        zero$Status ==
          "REVIEW_ZERO_CELL",
        
        is.na(zero$ROR) &&
          is.na(zero$PRR) &&
          is.na(zero$ROR_Flag) &&
          is.na(zero$PRR_Flag)
        
      ),
      
      stringsAsFactors = FALSE
      
    )
    
    cat("\n--- SYNTHETIC FORMULA EXAMPLE ---\n")
    print(positive, row.names = FALSE)
    
    cat("\n--- FORMULA VALIDATION TESTS ---\n")
    print(tests, row.names = FALSE)
    
    stopifnot(all(tests$Passed))
    
    # --------------------------------------------------------
    # 6. Statistical protocol registry
    # --------------------------------------------------------
    
    registry <- data.frame(
      
      Parameter = c(
        
        "Protocol version",
        "Study design",
        "Data period",
        "Analytical unit",
        "Primary population",
        "Primary exposure",
        "Exposure identity",
        "Event identity",
        "Reference group",
        "Pair construction",
        "Primary metric",
        "Secondary metric",
        "Minimum joint count",
        "ROR screening criterion",
        "PRR screening criterion",
        "Confidence interval",
        "Chi-square method",
        "Zero cells",
        "No adverse event target",
        "Combination products",
        "Missing ingredient labels",
        "Outcome interpretation",
        "Multiplicity",
        "Sensitivity analyses",
        "Signal interpretation",
        "Causal inference"
        
      ),
      
      Specification = c(
        
        "1.0",
        
        "Exploratory retrospective disproportionality analysis",
        
        "FDA FAERS 2026Q3",
        
        "Unique retained CASEID",
        
        "421330 eligible PS cases",
        
        "Reported primary suspect role",
        
        "Normalized reported PROD_AI label",
        
        "Normalized reported MedDRA PT label",
        
        "Cases in the same cohort without the target ingredient in the analyzed role set",
        
        "Observed unique case-drug-event combinations",
        
        "Reporting odds ratio",
        
        "Proportional reporting ratio",
        
        "a >= 3 for automated screening",
        
        "a >= 3 and lower ROR 95% CI > 1",
        
        "a >= 3 and PRR >= 2 and Yates chi-square >= 4",
        
        "Log-Wald 95% CI for ROR; z = 1.96",
        
        "Pearson chi-square with Yates correction",
        
        "No automatic estimate or flag; separate review",
        
        "Exclude NO ADVERSE EVENT as a target PT; retain reports in primary denominator",
        
        "Preserve complete reported ingredient labels",
        
        "No imputation",
        
        "Reported outcome codes; absence is not confirmed non-seriousness",
        
        "Exploratory screening; no confirmatory significance claims or multiplicity-controlled inference",
        
        "PS plus SS, matched PS denominator, exclude NO_AE_ONLY cases",
        
        "Signals of disproportionate reporting requiring further evaluation",
        
        "Not performed"
        
      ),
      
      stringsAsFactors = FALSE
      
    )
    
    cat("\n--- STATISTICAL PROTOCOL REGISTRY ---\n")
    
    print(registry, row.names = FALSE)
    
    # --------------------------------------------------------
    # 7. Source integrity verification
    # --------------------------------------------------------
    
    DBI::dbDisconnect(con, shutdown = TRUE)
    
    con <- NULL
    
    md5_after <- unname(tools::md5sum(protected))
    
    stopifnot(
      identical(md5_before, md5_after)
    )
    
    provenance <- data.frame(
      
      File = basename(protected),
      
      MD5_At_Protocol_Definition = md5_before,
      
      Unchanged = md5_before == md5_after,
      
      Protocol_UTC = format(
        Sys.time(),
        tz = "UTC",
        usetz = TRUE
      ),
      
      R_Version = R.version.string,
      
      DuckDB_Version = duckdb_version,
      
      stringsAsFactors = FALSE
      
    )
    
    # --------------------------------------------------------
    # 8. Formal statistical analysis protocol
    # --------------------------------------------------------
    
    protocol <- c(
      
      "# Statistical Analysis Protocol",
      
      "",
      
      "**Project:** Post-Marketing Drug Safety Surveillance",
      
      "**Author:** Ruslan Kurmashev",
      
      "**Protocol version:** 1.0",
      
      "**Data period:** FDA FAERS 2026Q3",
      
      paste0(
        "**Defined in UTC:** ",
        provenance$Protocol_UTC[1]
      ),
      
      "",
      
      "## 1. Objective",
      
      "Identify exploratory signals of disproportionate reporting",
      "among reported drug ingredient labels and MedDRA PT labels.",
      "This is an independent analytical project, not an FDA regulatory assessment.",
      
      "",
      
      "## 2. Study design and data source",
      
      "Retrospective analysis of the FDA FAERS 2026Q3 quarterly extract.",
      "The retained data contain 421401 unique case identifiers.",
      "FDA deleted cases, superseded versions and orphan rows were excluded.",
      "The protocol was defined after descriptive data exploration",
      "but before real-data disproportionality calculations.",
      "It is not a prospectively registered confirmatory study.",
      
      "",
      
      "## 3. Analytical cohorts",
      
      "| Cohort | Cases | Role set |",
      
      "|---|---:|---|",
      
      paste0(
        "| ", cohorts$Cohort,
        " | ", cohorts$Cases,
        " | ", cohorts$Drug_Role, " |"
      ),
      
      "",
      
      "## 4. Exposure and event definitions",
      
      "Use normalized reported PROD_AI and PT labels.",
      "Preserve combination ingredient labels without splitting.",
      "Do not infer missing ingredients or change reported roles.",
      "Do not treat reported drug-event co-occurrence as causality.",
      "NO ADVERSE EVENT is not a screening target.",
      "Cases containing that term remain in the primary denominator.",
      
      "",
      
      "## 5. Case-based contingency table",
      
      "For each observed ingredient-event combination:",
      
      "- a: cases containing both the target drug and target PT.",
      
      "- b: cases containing the target drug without the target PT.",
      
      "- c: cases containing the target PT without the target drug.",
      
      "- d: cases containing neither in the analyzed role set.",
      
      "All four cells are mutually exclusive.",
      
      "N = a + b + c + d.",
      
      "Drug absence refers to the analyzed role set, not confirmed non-exposure.",
      
      "",
      
      "## 6. Statistical measures",
      
      "ROR = (a*d)/(b*c).",
      
      "SE(log ROR) = sqrt(1/a + 1/b + 1/c + 1/d).",
      
      "95% CI = exp(log(ROR) +/- 1.96*SE).",
      
      "PRR = [a/(a+b)]/[c/(c+d)].",
      
      "Use Pearson chi-square with Yates continuity correction.",
      
      "",
      
      "## 7. Screening criteria",
      
      "ROR flag: a >= 3 and lower 95% confidence limit > 1.",
      
      "PRR flag: a >= 3, PRR >= 2 and corrected chi-square >= 4.",
      
      "Report the overlap of the two screening criteria separately.",
      
      "Positive-cell pairs below three reports do not qualify for automated screening.",
      
      "Zero-cell tables receive a separate review status.",
      
      "No automatic continuity correction of effect estimates is used in the primary analysis.",
      
      "",
      
      "## 8. Sensitivity analyses",
      
      "Compare PS with PS plus SS.",
      
      "Use the same eligible_ps_ss population for matched comparisons.",
      
      "Evaluate exclusion of cases containing only NO ADVERSE EVENT.",
      
      "Recalculate all marginal counts and denominators for each cohort.",
      
      "",
      
      "## 9. Statistical and clinical interpretation",
      
      "This is a database-wide exploratory screening exercise.",
      
      "Multiple testing can generate chance findings.",
      
      "No confirmatory or multiplicity-controlled inference is claimed.",
      
      "Small-count estimates may be unstable.",
      
      "Clinical review and independent evidence are required.",
      
      "Concordance of ROR and PRR is not independent validation.",
      
      "",
      
      "## 10. Limitations",
      
      "- Single-quarter analysis.",
      
      "- Case-version deduplication limited to available data.",
      
      "- Possible residual duplicate reports across distinct CASEIDs.",
      
      "- Under-reporting, stimulated reporting and reporting bias.",
      
      "- Confounding by indication and concomitant medication.",
      
      "- No population exposure denominators.",
      
      "- No independent RxNorm or MedDRA dictionary validation.",
      
      "- Reported labels may include non-clinical event concepts.",
      
      "- Missing outcome codes do not establish non-seriousness.",
      
      "- No estimation of incidence, comparative clinical risk or causality.",
      
      "",
      
      "## 11. Reproducibility",
      
      "Use R and DuckDB with preserved source databases.",
      
      "Record source checksums, cohort definitions and statistical rules.",
      
      "Validate contingency cell counts and formulas independently.",
      
      "Document subsequent protocol amendments explicitly.",
      
      "Export aggregate analytical results only.",
      
      "",
      
      "## 12. References",
      
      "- READUS-PV Statement: https://doi.org/10.1007/s40264-024-01421-9",
      
      "- READUS-PV Explanation: https://doi.org/10.1007/s40264-024-01423-7",
      
      "- Evans et al. (2001): https://doi.org/10.1002/pds.677",
      
      "- Van Puijenbroek et al. (2002): https://doi.org/10.1002/pds.668",
      
      "- EMA GVP: https://www.ema.europa.eu/en/human-regulatory-overview/post-authorisation/pharmacovigilance-post-authorisation/good-pharmacovigilance-practices-gvp",
      
      "- FDA Data Mining: https://www.fda.gov/science-research/data-mining/data-mining-center-biologics-evaluation-and-research",
      
      "- FDA quarterly extract documentation: ASC_NTS.pdf, Readme.pdf and FAQs.pdf."
      
    )
    
    # --------------------------------------------------------
    # 9. Save protocol and audit files
    # --------------------------------------------------------
    
    writeLines(
      protocol,
      protocol_path,
      useBytes = TRUE
    )
    
    write.csv(
      cohorts,
      cohort_path,
      row.names = FALSE
    )
    
    write.csv(
      tests,
      tests_path,
      row.names = FALSE
    )
    
    write.csv(
      registry,
      registry_path,
      row.names = FALSE
    )
    
    write.csv(
      provenance,
      provenance_path,
      row.names = FALSE
    )
    
    stopifnot(
      all(file.exists(output_paths))
    )
    
    # --------------------------------------------------------
    # 10. Final summary
    # --------------------------------------------------------
    
    cat("\n============================================================\n")
    cat("FDA STATISTICAL ANALYSIS PROTOCOL SUMMARY\n")
    cat("============================================================\n")
    
    cat("Period: 2026Q3\n")
    
    cat("Protocol version: 1.0\n")
    
    cat("Clean cases:", cohort_counts$all_clean, "\n")
    
    cat("Primary PS cohort:", cohort_counts$ps, "\n")
    
    cat("PS plus SS cohort:", cohort_counts$ps_ss, "\n")
    
    cat(
      "PS excluding NO_AE_ONLY:",
      cohort_counts$ps_exclude_no_ae_only,
      "\n"
    )
    
    cat(
      "PS_SS excluding NO_AE_ONLY:",
      cohort_counts$ps_ss_exclude_no_ae_only,
      "\n"
    )
    
    cat("Primary metric: ROR\n")
    
    cat("Secondary metric: PRR\n")
    
    cat("Minimum screening count: 3\n")
    
    cat("Analytical cohorts verified:", nrow(cohorts), "\n")
    
    cat(
      "Synthetic formula tests:",
      sum(tests$Passed),
      "/", nrow(tests), "\n"
    )
    
    cat(
      "Protocol parameters:",
      nrow(registry), "\n"
    )
    
    cat("Protocol saved:", protocol_path, "\n")
    
    cat(
      "Protocol MD5:",
      unname(tools::md5sum(protocol_path)),
      "\n"
    )
    
    cat("Files created:", length(output_paths), "\n")
    
    cat("All three databases unchanged: YES\n")
    cat("Real drug-event ROR calculated: NO\n")
    cat("Real drug-event PRR calculated: NO\n")
    cat("Clinical safety signals validated: NO\n")
    cat("Statistical protocol saved: YES\n")
    cat("GitHub changes: NONE\n")
    
    cat("\nSTAGE 09 COMPLETED\n")
    
  }
  
  run_protocol()
  
})
