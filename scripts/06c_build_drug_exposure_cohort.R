
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 06C: Drug Exposure Cohort Construction
# Author: Ruslan Kurmashev
# ============================================================

local({
  
  run_exposure_construction <- function() {
    
    # --------------------------------------------------------
    # 1. Project configuration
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
        "database/fda_2026q3_clean.duckdb"
      )
    )
    
    output_dir <- file.path(project, "output")
    
    stopifnot(
      all(file.exists(c(analysis_db, protected))),
      dir.exists(output_dir)
    )
    
    md5_before <- unname(tools::md5sum(protected))
    
    stopifnot(!anyNA(md5_before))
    
    started <- Sys.time()
    
    con <- DBI::dbConnect(
      duckdb::duckdb(),
      dbdir = analysis_db
    )
    
    transaction_active <- FALSE
    
    on.exit({
      
      if (!is.null(con)) {
        
        if (transaction_active) {
          try(DBI::dbRollback(con), silent = TRUE)
        }
        
        try(
          DBI::dbDisconnect(con, shutdown = TRUE),
          silent = TRUE
        )
        
      }
      
    }, add = TRUE)
    
    execute <- function(sql) {
      invisible(DBI::dbExecute(con, sql))
    }
    
    query <- function(sql) {
      DBI::dbGetQuery(con, sql)
    }
    
    scalar <- function(sql) {
      as.numeric(query(sql)[[1]][1])
    }
    
    existing <- DBI::dbListTables(con)
    
    required <- c(
      "standardized_demo",
      "standardized_drug",
      "drug_product_mapping"
    )
    
    targets <- c(
      "pv_case_drug",
      "pv_case_eligibility",
      "pv_exposure_cohort_summary",
      "pv_exposure_role_summary",
      "pv_drug_separator_review",
      "pv_top_ps_ingredients",
      "pv_exposure_validation",
      "pv_exposure_dictionary",
      "pv_exposure_rules"
    )
    
    stopifnot(all(required %in% existing))
    
    if (any(targets %in% existing)) {
      stop(
        "Stage 06C tables already exist. ",
        "No overwrite permitted."
      )
    }
    
    execute("SET threads = 2")
    
    cat("\n--- EXPOSURE CONSTRUCTION ENVIRONMENT ---\n")
    
    print(query("SHOW DATABASES"))
    
    # --------------------------------------------------------
    # 2. Validate source data
    # --------------------------------------------------------
    
    demo_rows <- scalar("
      SELECT COUNT(*)
      FROM standardized_demo
    ")
    
    drug_rows <- scalar("
      SELECT COUNT(*)
      FROM standardized_drug
    ")
    
    stopifnot(
      demo_rows == 421401,
      drug_rows == 1582966
    )
    
    source_ps <- query("
      SELECT

        COUNT(*) AS ps_rows,

        COUNT(DISTINCT caseid)
          AS ps_cases,

        COUNT(DISTINCT prod_ai_std)
          AS ps_ingredient_labels,

        COUNT(*) FILTER (
          WHERE ingredient_status <> 'REPORTED_LABEL'
             OR prod_ai_std IS NULL
        ) AS ps_rows_without_ingredient

      FROM standardized_drug
      WHERE role_std = 'PS'
    ")
    
    cat("\n--- SOURCE PRIMARY SUSPECT PROFILE ---\n")
    
    print(source_ps, row.names = FALSE)
    
    stopifnot(
      source_ps$ps_rows == 525588,
      source_ps$ps_cases == 421330,
      source_ps$ps_rows_without_ingredient == 0
    )
    
    # --------------------------------------------------------
    # 3. Start transactional processing
    # --------------------------------------------------------
    
    DBI::dbBegin(con)
    
    transaction_active <- TRUE
    
    # --------------------------------------------------------
    # 4. Build unique case-ingredient associations
    # --------------------------------------------------------
    
    # One row per CASEID and reported ingredient label.
    #
    # Only reported PS and SS roles are included.
    # Combination labels are preserved.
    # Missing ingredients are not inferred.
    # Source row multiplicity remains available.
    
    execute("

      CREATE TABLE pv_case_drug AS

      SELECT

        caseid,

        prod_ai_std AS ingredient_label,

        BOOL_OR(role_std = 'PS') AS has_ps,

        BOOL_OR(role_std = 'SS') AS has_ss,

        COUNT(*) AS source_drug_rows,

        COUNT(*) FILTER (
          WHERE role_std = 'PS'
        ) AS source_ps_rows,

        COUNT(*) FILTER (
          WHERE role_std = 'SS'
        ) AS source_ss_rows,

        COUNT(DISTINCT drug_seq)
          AS distinct_drug_sequences

      FROM standardized_drug

      WHERE role_std IN ('PS', 'SS')

        AND ingredient_status = 'REPORTED_LABEL'

        AND prod_ai_std IS NOT NULL

      GROUP BY
        caseid,
        prod_ai_std

    ")
    
    # --------------------------------------------------------
    # 5. Build report-level eligibility
    # --------------------------------------------------------
    
    execute("

      CREATE TABLE pv_case_eligibility AS

      WITH source_roles AS (

        SELECT

          caseid,

          COUNT(*) FILTER (
            WHERE role_std = 'PS'
          ) AS reported_ps_rows,

          COUNT(*) FILTER (
            WHERE role_std = 'SS'
          ) AS reported_ss_rows,

          COUNT(*) FILTER (
            WHERE role_std = 'PS'
              AND (
                ingredient_status <> 'REPORTED_LABEL'
                OR prod_ai_std IS NULL
              )
          ) AS missing_ps_ingredient_rows,

          COUNT(*) FILTER (
            WHERE role_std = 'SS'
              AND (
                ingredient_status <> 'REPORTED_LABEL'
                OR prod_ai_std IS NULL
              )
          ) AS missing_ss_ingredient_rows

        FROM standardized_drug

        GROUP BY caseid

      ),

      exposures AS (

        SELECT

          caseid,

          COUNT(*) FILTER (
            WHERE has_ps
          ) AS n_ps_labels,

          COUNT(*) FILTER (
            WHERE has_ss
          ) AS n_ss_labels,

          COUNT(*) AS n_suspect_labels

        FROM pv_case_drug

        GROUP BY caseid

      ),

      combined AS (

        SELECT

          d.caseid,
          d.primaryid,

          COALESCE(s.reported_ps_rows, 0)
            AS reported_ps_rows,

          COALESCE(s.reported_ss_rows, 0)
            AS reported_ss_rows,

          COALESCE(s.missing_ps_ingredient_rows, 0)
            AS missing_ps_ingredient_rows,

          COALESCE(s.missing_ss_ingredient_rows, 0)
            AS missing_ss_ingredient_rows,

          COALESCE(e.n_ps_labels, 0)
            AS n_ps_labels,

          COALESCE(e.n_ss_labels, 0)
            AS n_ss_labels,

          COALESCE(e.n_suspect_labels, 0)
            AS n_suspect_labels

        FROM standardized_demo d

        LEFT JOIN source_roles s
          ON d.caseid = s.caseid

        LEFT JOIN exposures e
          ON d.caseid = e.caseid

      )

      SELECT

        *,

        (
          n_ps_labels > 0
          AND missing_ps_ingredient_rows = 0
        ) AS eligible_ps,

        (
          n_ps_labels > 0
          AND missing_ps_ingredient_rows = 0
          AND missing_ss_ingredient_rows = 0
        ) AS eligible_ps_ss,

        CASE

          WHEN reported_ps_rows = 0

            THEN 'NO_REPORTED_PS'

          WHEN missing_ps_ingredient_rows > 0

            THEN 'INCOMPLETE_PS_INGREDIENT'

          WHEN n_ps_labels = 0

            THEN 'NO_IDENTIFIED_PS_LABEL'

          ELSE 'ELIGIBLE'

        END AS ps_eligibility_status

      FROM combined

    ")
    
    # --------------------------------------------------------
    # 6. Summarize analytical cohorts
    # --------------------------------------------------------
    
    cohort_summary <- query("

      SELECT

        COUNT(*) AS total_clean_cases,

        COUNT(DISTINCT caseid)
          AS unique_cases,

        COUNT(*) FILTER (
          WHERE eligible_ps
        ) AS eligible_ps_cases,

        COUNT(*) FILTER (
          WHERE NOT eligible_ps
        ) AS excluded_from_ps,

        COUNT(*) FILTER (
          WHERE reported_ps_rows = 0
        ) AS cases_without_reported_ps,

        COUNT(*) FILTER (
          WHERE missing_ps_ingredient_rows > 0
        ) AS cases_with_missing_ps_ingredient,

        COUNT(*) FILTER (
          WHERE missing_ss_ingredient_rows > 0
        ) AS cases_with_missing_ss_ingredient,

        COUNT(*) FILTER (
          WHERE eligible_ps_ss
        ) AS eligible_ps_ss_cases,

        COUNT(*) FILTER (
          WHERE eligible_ps
            AND NOT eligible_ps_ss
        ) AS additional_ps_ss_exclusions,

        COUNT(*) FILTER (
          WHERE n_ps_labels > 1
        ) AS cases_with_multiple_ps_labels

      FROM pv_case_eligibility

    ")
    
    cat("\n--- ANALYTICAL COHORT SUMMARY ---\n")
    
    print(cohort_summary, row.names = FALSE)
    
    stopifnot(
      
      cohort_summary$total_clean_cases == demo_rows,
      
      cohort_summary$unique_cases == demo_rows,
      
      cohort_summary$eligible_ps_cases == 421330,
      
      cohort_summary$excluded_from_ps == 71,
      
      cohort_summary$cases_without_reported_ps == 71,
      
      cohort_summary$cases_with_missing_ps_ingredient == 0,
      
      cohort_summary$cases_with_missing_ss_ingredient == 1
      
    )
    
    # --------------------------------------------------------
    # 7. Drug role and association profile
    # --------------------------------------------------------
    
    exposure_summary <- query("

      SELECT

        COUNT(*) AS unique_case_ingredient_pairs,

        COUNT(*) FILTER (
          WHERE has_ps
        ) AS primary_suspect_pairs,

        COUNT(*) FILTER (
          WHERE has_ss
        ) AS secondary_suspect_pairs,

        COUNT(*) FILTER (
          WHERE has_ps AND has_ss
        ) AS pairs_with_both_roles,

        COUNT(DISTINCT ingredient_label)
          AS unique_suspect_labels,

        COUNT(DISTINCT ingredient_label) FILTER (
          WHERE has_ps
        ) AS unique_primary_suspect_labels,

        SUM(source_drug_rows)
          AS represented_source_rows,

        SUM(source_ps_rows)
          AS represented_ps_rows,

        SUM(source_ss_rows)
          AS represented_ss_rows,

        SUM(source_drug_rows - 1)
          AS excess_rows_collapsed_in_pairs,

        SUM(source_ps_rows) -
          COUNT(*) FILTER (WHERE has_ps)
          AS excess_ps_rows_collapsed

      FROM pv_case_drug

    ")
    
    cat("\n--- DRUG EXPOSURE ASSOCIATION SUMMARY ---\n")
    
    print(exposure_summary, row.names = FALSE)
    
    # --------------------------------------------------------
    # 8. Improved combination-label profiling
    # --------------------------------------------------------
    
    # CHR(92) represents the backslash character.
    # Separators are not automatically interpreted as
    # evidence of multi-ingredient products.
    
    separator_review <- query("

      SELECT

        COUNT(*) AS reported_ingredient_rows,

        COUNT(*) FILTER (
          WHERE contains(prod_ai_std, chr(92))
        ) AS backslash_rows,

        COUNT(DISTINCT prod_ai_std) FILTER (
          WHERE contains(prod_ai_std, chr(92))
        ) AS backslash_labels,

        COUNT(*) FILTER (
          WHERE contains(prod_ai_std, ';')
        ) AS semicolon_rows,

        COUNT(*) FILTER (
          WHERE contains(prod_ai_std, '+')
        ) AS plus_rows,

        COUNT(*) FILTER (
          WHERE contains(prod_ai_std, '/')
        ) AS slash_rows,

        COUNT(*) FILTER (
          WHERE contains(prod_ai_std, ',')
        ) AS comma_rows,

        COUNT(*) FILTER (
          WHERE contains(prod_ai_std, ' AND ')
        ) AS and_rows,

        COUNT(*) FILTER (
          WHERE contains(prod_ai_std, chr(92))
             OR contains(prod_ai_std, ';')
             OR contains(prod_ai_std, '+')
             OR contains(prod_ai_std, '/')
             OR contains(prod_ai_std, ',')
             OR contains(prod_ai_std, ' AND ')
        ) AS rows_with_any_separator,

        COUNT(*) FILTER (
          WHERE role_std = 'PS'
            AND contains(prod_ai_std, chr(92))
        ) AS ps_rows_with_backslash

      FROM standardized_drug

      WHERE ingredient_status = 'REPORTED_LABEL'

    ")
    
    cat("\n--- REVISED COMBINATION LABEL PROFILE ---\n")
    
    print(separator_review, row.names = FALSE)
    
    # --------------------------------------------------------
    # 9. Top PS labels in the eligible cohort
    # --------------------------------------------------------
    
    top_ps <- query("

      SELECT

        p.ingredient_label,

        COUNT(*) AS primary_suspect_cases,

        ROUND(

          COUNT(*) * 100.0 /

          (
            SELECT COUNT(*)
            FROM pv_case_eligibility
            WHERE eligible_ps
          ),

          4

        ) AS percent_of_ps_cohort

      FROM pv_case_drug p

      INNER JOIN pv_case_eligibility e

        ON p.caseid = e.caseid

      WHERE p.has_ps
        AND e.eligible_ps

      GROUP BY p.ingredient_label

      ORDER BY primary_suspect_cases DESC,
               ingredient_label

      LIMIT 30

    ")
    
    cat("\n--- TOP 30 PRIMARY SUSPECT LABELS ---\n")
    
    print(top_ps, row.names = FALSE)
    
    # --------------------------------------------------------
    # 10. Validate analytical associations
    # --------------------------------------------------------
    
    validation <- query("

      SELECT

        (

          SELECT COUNT(*)

          FROM (

            SELECT caseid, ingredient_label

            FROM pv_case_drug

            GROUP BY ALL

            HAVING COUNT(*) > 1

          )

        ) AS duplicate_case_ingredient_keys,

        (

          SELECT COUNT(*)

          FROM pv_case_drug p

          WHERE NOT EXISTS (

            SELECT 1

            FROM standardized_demo d

            WHERE d.caseid = p.caseid

          )

        ) AS orphan_case_ingredient_pairs,

        (

          SELECT COUNT(*)

          FROM pv_case_drug

          WHERE caseid IS NULL
             OR ingredient_label IS NULL
             OR TRIM(ingredient_label) = ''

        ) AS missing_association_keys,

        (

          SELECT COUNT(*)

          FROM pv_case_drug

          WHERE NOT has_ps AND NOT has_ss

        ) AS invalid_role_associations,

        (

          SELECT COUNT(*)

          FROM pv_case_eligibility

          WHERE eligible_ps_ss
            AND NOT eligible_ps

        ) AS invalid_sensitivity_eligibility,

        (

          SELECT COUNT(*)

          FROM pv_case_drug p

          WHERE NOT EXISTS (

            SELECT 1

            FROM standardized_drug s

            WHERE s.caseid = p.caseid

              AND s.prod_ai_std =
                p.ingredient_label

              AND s.role_std IN ('PS', 'SS')

              AND s.ingredient_status =
                'REPORTED_LABEL'

          )

        ) AS associations_without_source

    ")
    
    cat("\n--- ANALYTICAL EXPOSURE VALIDATION ---\n")
    
    print(validation, row.names = FALSE)
    
    stopifnot(
      
      all(unlist(validation, use.names = FALSE) == 0),
      
      exposure_summary$represented_ps_rows ==
        source_ps$ps_rows,
      
      exposure_summary$unique_primary_suspect_labels ==
        source_ps$ps_ingredient_labels
      
    )
    
    # Verify all reported suspect rows with available
    # ingredient labels are represented.
    
    expected_suspect_rows <- scalar("

      SELECT COUNT(*)

      FROM standardized_drug

      WHERE role_std IN ('PS', 'SS')

        AND ingredient_status = 'REPORTED_LABEL'

        AND prod_ai_std IS NOT NULL

    ")
    
    stopifnot(
      
      exposure_summary$represented_source_rows ==
        expected_suspect_rows,
      
      exposure_summary$primary_suspect_pairs +
        exposure_summary$secondary_suspect_pairs -
        exposure_summary$pairs_with_both_roles ==
        
        exposure_summary$unique_case_ingredient_pairs
      
    )
    
    # Verify the exact set of case-ingredient-role
    # combinations in both directions.
    
    source_role_mismatches <- scalar("

      WITH expected AS (

        SELECT DISTINCT
          caseid,
          prod_ai_std AS ingredient_label,
          role_std

        FROM standardized_drug

        WHERE role_std IN ('PS', 'SS')

          AND ingredient_status = 'REPORTED_LABEL'

          AND prod_ai_std IS NOT NULL

      ),

      observed AS (

        SELECT
          caseid,
          ingredient_label,
          'PS' AS role_std

        FROM pv_case_drug
        WHERE has_ps

        UNION ALL

        SELECT
          caseid,
          ingredient_label,
          'SS' AS role_std

        FROM pv_case_drug
        WHERE has_ss

      ),

      missing_pairs AS (

        SELECT * FROM expected
        EXCEPT
        SELECT * FROM observed

      ),

      unexpected_pairs AS (

        SELECT * FROM observed
        EXCEPT
        SELECT * FROM expected

      )

      SELECT

        (SELECT COUNT(*) FROM missing_pairs) +

        (SELECT COUNT(*) FROM unexpected_pairs)

    ")
    
    stopifnot(source_role_mismatches == 0)
    
    validation$source_role_set_mismatches <-
      source_role_mismatches
    
    # --------------------------------------------------------
    # 11. Analytical data dictionary
    # --------------------------------------------------------
    
    dictionary <- data.frame(
      
      Table = c(
        
        rep("pv_case_drug", 8),
        
        rep("pv_case_eligibility", 12)
        
      ),
      
      Variable = c(
        
        "caseid",
        "ingredient_label",
        "has_ps",
        "has_ss",
        "source_drug_rows",
        "source_ps_rows",
        "source_ss_rows",
        "distinct_drug_sequences",
        
        "caseid",
        "primaryid",
        "reported_ps_rows",
        "reported_ss_rows",
        "missing_ps_ingredient_rows",
        "missing_ss_ingredient_rows",
        "n_ps_labels",
        "n_ss_labels",
        "n_suspect_labels",
        "eligible_ps",
        "eligible_ps_ss",
        "ps_eligibility_status"
        
      ),
      
      Definition = c(
        
        "Retained FAERS case identifier",
        "Normalized reported PROD_AI label",
        "At least one reported primary suspect row",
        "At least one reported secondary suspect row",
        "Number of represented suspect drug rows",
        "Number of represented PS rows",
        "Number of represented SS rows",
        "Number of distinct reported drug sequences",
        
        "Retained FAERS case identifier",
        "Retained report identifier",
        "Number of reported PS source rows",
        "Number of reported SS source rows",
        "PS rows without usable ingredient label",
        "SS rows without usable ingredient label",
        "Distinct identified PS labels",
        "Distinct identified SS labels",
        "Distinct identified PS or SS labels",
        "Eligibility for primary PS analysis",
        "Eligibility for complete PS plus SS sensitivity analysis",
        "Reason for primary cohort eligibility or exclusion"
        
      ),
      
      stringsAsFactors = FALSE
      
    )
    
    # --------------------------------------------------------
    # 12. Methodological rule registry
    # --------------------------------------------------------
    
    rules <- data.frame(
      
      Rule_ID = sprintf("EXP-%03d", 1:10),
      
      Rule = c(
        
        "Use retained CASEID as the analytical unit",
        
        "Use normalized reported ingredient labels",
        
        "Create one association per case and ingredient label",
        
        "Preserve PS and SS role indicators separately",
        
        "Exclude non-suspect roles from exposure association table",
        
        "Require identified PS label for primary analysis",
        
        "Preserve reports without PS in the descriptive database",
        
        "Require complete suspect ingredient information for PS plus SS sensitivity cohort",
        
        "Preserve combination labels without automatic splitting",
        
        "Do not infer missing ingredients or change reported roles"
        
      ),
      
      Status = rep("APPLIED", 10),
      
      stringsAsFactors = FALSE
      
    )
    
    # --------------------------------------------------------
    # 13. Store aggregate audit tables
    # --------------------------------------------------------
    
    audit_tables <- list(
      
      pv_exposure_cohort_summary =
        cohort_summary,
      
      pv_exposure_role_summary =
        exposure_summary,
      
      pv_drug_separator_review =
        separator_review,
      
      pv_top_ps_ingredients =
        top_ps,
      
      pv_exposure_validation =
        validation,
      
      pv_exposure_dictionary =
        dictionary,
      
      pv_exposure_rules =
        rules
      
    )
    
    for (name in names(audit_tables)) {
      
      DBI::dbWriteTable(
        
        con,
        name,
        audit_tables[[name]],
        overwrite = FALSE,
        row.names = FALSE
        
      )
      
    }
    
    # --------------------------------------------------------
    # 14. Verify preservation of source tables
    # --------------------------------------------------------
    
    stopifnot(
      
      scalar("
        SELECT COUNT(*)
        FROM standardized_demo
      ") == demo_rows,
      
      scalar("
        SELECT COUNT(*)
        FROM standardized_drug
      ") == drug_rows,
      
      identical(
        md5_before,
        unname(tools::md5sum(protected))
      )
      
    )
    
    # --------------------------------------------------------
    # 15. Commit and close
    # --------------------------------------------------------
    
    DBI::dbCommit(con)
    
    transaction_active <- FALSE
    
    DBI::dbDisconnect(con, shutdown = TRUE)
    
    con <- NULL
    
    # --------------------------------------------------------
    # 16. Export aggregate results only
    # --------------------------------------------------------
    
    for (name in names(audit_tables)) {
      
      write.csv(
        
        audit_tables[[name]],
        
        file.path(
          output_dir,
          paste0(name, "_2026Q3.csv")
        ),
        
        row.names = FALSE,
        na = ""
        
      )
      
    }
    
    elapsed <- as.numeric(
      
      difftime(
        Sys.time(),
        started,
        units = "secs"
      )
      
    )
    
    # --------------------------------------------------------
    # 17. Final summary
    # --------------------------------------------------------
    
    cat("\n============================================================\n")
    cat("FDA DRUG EXPOSURE COHORT SUMMARY\n")
    cat("============================================================\n")
    
    cat("Period: 2026Q3\n")
    
    cat(
      "Total clean cases:",
      demo_rows, "\n"
    )
    
    cat(
      "Primary analysis cohort:",
      cohort_summary$eligible_ps_cases, "\n"
    )
    
    cat(
      "Cases excluded from primary analysis:",
      cohort_summary$excluded_from_ps, "\n"
    )
    
    cat(
      "PS plus SS sensitivity cohort:",
      cohort_summary$eligible_ps_ss_cases, "\n"
    )
    
    cat(
      "Unique case-ingredient associations:",
      exposure_summary$unique_case_ingredient_pairs,
      "\n"
    )
    
    cat(
      "Unique primary suspect associations:",
      exposure_summary$primary_suspect_pairs,
      "\n"
    )
    
    cat(
      "Unique primary suspect ingredient labels:",
      exposure_summary$unique_primary_suspect_labels,
      "\n"
    )
    
    cat(
      "Source suspect rows represented:",
      expected_suspect_rows, "\n"
    )
    
    cat(
      "Excess PS rows collapsed:",
      exposure_summary$excess_ps_rows_collapsed,
      "\n"
    )
    
    cat(
      "Ingredient rows containing backslash:",
      separator_review$backslash_rows, "\n"
    )
    
    cat(
      "Ingredient labels containing backslash:",
      separator_review$backslash_labels, "\n"
    )
    
    cat(
      "Source-role set mismatches:",
      source_role_mismatches, "\n"
    )
    
    cat(
      "Validation checks:",
      ncol(validation), "\n"
    )
    
    cat(
      "Execution time (seconds):",
      round(elapsed, 2), "\n"
    )
    
    cat("Analytical key uniqueness: PASS\n")
    cat("Case linkage integrity: PASS\n")
    cat("Source association reconciliation: PASS\n")
    cat("Raw and clean database integrity: PASS\n")
    cat("Original drug rows removed: 0\n")
    cat("Missing ingredients imputed: NO\n")
    cat("Combination labels split: NO\n")
    cat("Reported drug roles changed: NO\n")
    cat("Exposure cohorts created: YES\n")
    cat("Signal detection performed: NO\n")
    cat("GitHub changes: NONE\n")
    
    cat("\nSTAGE 06C COMPLETED\n")
    
  }
  
  run_exposure_construction()
  
})
