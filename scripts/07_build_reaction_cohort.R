
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 07: Reaction Data Standardization and Case Associations
# Author: Ruslan Kurmashev
# ============================================================

local({
  
  run_reaction_analysis <- function() {
    
    # --------------------------------------------------------
    # 1. Project configuration
    # --------------------------------------------------------
    
    project <- normalizePath(getwd(), winslash = "/")
    
    stopifnot(
      basename(project) == "FDA-Pharmacovigilance",
      requireNamespace("DBI", quietly = TRUE),
      requireNamespace("duckdb", quietly = TRUE)
    )
    
    raw_db <- file.path(
      project, "database/fda_2026q3.duckdb"
    )
    
    clean_db <- file.path(
      project, "database/fda_2026q3_clean.duckdb"
    )
    
    analysis_db <- file.path(
      project, "database/fda_2026q3_analysis.duckdb"
    )
    
    output_dir <- file.path(project, "output")
    
    protected <- c(raw_db, clean_db)
    
    stopifnot(
      all(file.exists(c(protected, analysis_db))),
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
      "pv_case_drug",
      "pv_case_eligibility"
    )
    
    targets <- c(
      "standardized_reac",
      "pv_case_reaction",
      "pv_case_reaction_burden",
      "pv_reaction_summary",
      "pv_reaction_burden_stats",
      "pv_reaction_burden_distribution",
      "pv_reaction_top_terms",
      "pv_reaction_cohort_coverage",
      "pv_rechallenge_profile",
      "pv_reaction_validation",
      "pv_reaction_dictionary",
      "pv_reaction_rules"
    )
    
    stopifnot(all(required %in% existing))
    
    if (any(targets %in% existing)) {
      
      stop(
        "Stage 07 tables already exist. ",
        "No overwrite permitted."
      )
      
    }
    
    execute("SET threads = 2")
    
    execute(paste0(
      "ATTACH ",
      DBI::dbQuoteString(con, clean_db),
      " AS clean_src (READ_ONLY)"
    ))
    
    cat("\n--- REACTION ANALYSIS ENVIRONMENT ---\n")
    
    print(query("SHOW DATABASES"))
    
    cat("Clean database access: READ ONLY\n")
    
    # --------------------------------------------------------
    # 2. Verify source baseline
    # --------------------------------------------------------
    
    source_rows <- scalar("
      SELECT COUNT(*)
      FROM clean_src.main.clean_reac
    ")
    
    demo_rows <- scalar("
      SELECT COUNT(*)
      FROM standardized_demo
    ")
    
    ps_cases <- scalar("
      SELECT COUNT(*)
      FROM pv_case_eligibility
      WHERE eligible_ps
    ")
    
    ps_ss_cases <- scalar("
      SELECT COUNT(*)
      FROM pv_case_eligibility
      WHERE eligible_ps_ss
    ")
    
    stopifnot(
      source_rows == 1362195,
      demo_rows == 421401,
      ps_cases == 421330,
      ps_ss_cases == 421329
    )
    
    original_profile <- query("
      SELECT

        COUNT(*) AS reaction_rows,

        COUNT(DISTINCT caseid)
          AS distinct_cases,

        COUNT(DISTINCT pt)
          AS original_unique_pt,

        COUNT(*) FILTER (
          WHERE pt IS NULL
             OR TRIM(pt) = ''
        ) AS missing_pt,

        COUNT(*) FILTER (
          WHERE drug_rec_act IS NOT NULL
            AND TRIM(drug_rec_act) <> ''
        ) AS rows_with_recur_information

      FROM clean_src.main.clean_reac
    ")
    
    cat("\n--- ORIGINAL REACTION PROFILE ---\n")
    print(original_profile, row.names = FALSE)
    
    stopifnot(
      original_profile$distinct_cases == demo_rows,
      original_profile$missing_pt == 0
    )
    
    # --------------------------------------------------------
    # 3. Start transactional processing
    # --------------------------------------------------------
    
    DBI::dbBegin(con)
    
    transaction_active <- TRUE
    
    # --------------------------------------------------------
    # 4. Conservative reaction text normalization
    # --------------------------------------------------------
    
    # Use reported MedDRA PT labels.
    # Normalize case and whitespace only.
    # Do not recode or merge medically distinct terms.
    # Preserve all original REAC fields.
    
    execute("

      CREATE TABLE standardized_reac AS

      SELECT

        *,

        NULLIF(

          UPPER(TRIM(regexp_replace(
            COALESCE(pt, ''),
            '[[:space:]]+',
            ' ',
            'g'
          ))),

          ''

        ) AS reaction_pt,

        NULLIF(

          UPPER(TRIM(regexp_replace(
            COALESCE(drug_rec_act, ''),
            '[[:space:]]+',
            ' ',
            'g'
          ))),

          ''

        ) AS recur_text_std

      FROM clean_src.main.clean_reac

    ")
    
    # --------------------------------------------------------
    # 5. Verify preservation of original source rows
    # --------------------------------------------------------
    
    original_schema <- query("
      DESCRIBE clean_src.main.clean_reac
    ")
    
    new_schema <- query("
      DESCRIBE standardized_reac
    ")
    
    original_fields <- original_schema$column_name
    
    stopifnot(
      
      length(original_fields) == 4L,
      
      nrow(new_schema) == 6L,
      
      identical(
        original_fields,
        head(new_schema$column_name, 4)
      ),
      
      identical(
        original_schema$column_type,
        head(new_schema$column_type, 4)
      ),
      
      scalar("
        SELECT COUNT(*)
        FROM standardized_reac
      ") == source_rows
      
    )
    
    quoted_fields <- paste(
      
      as.character(
        DBI::dbQuoteIdentifier(
          con, original_fields
        )
      ),
      
      collapse = ", "
      
    )
    
    source_mismatches <- scalar(paste0(
      
      "SELECT COUNT(*) FROM (",
      
      "SELECT ", quoted_fields,
      " FROM standardized_reac ",
      
      "EXCEPT ALL ",
      
      "SELECT ", quoted_fields,
      " FROM clean_src.main.clean_reac",
      
      ") AS differences"
      
    ))
    
    stopifnot(source_mismatches == 0)
    
    cat("\n--- ORIGINAL FIELD PRESERVATION ---\n")
    cat("Original variables preserved: 4\n")
    cat("Original row multiset mismatches: 0\n")
    
    # --------------------------------------------------------
    # 6. Build unique case-reaction associations
    # --------------------------------------------------------
    
    execute("

      CREATE TABLE pv_case_reaction AS

      SELECT

        caseid,

        reaction_pt,

        COUNT(*) AS source_reaction_rows,

        COUNT(*) FILTER (
          WHERE recur_text_std IS NOT NULL
        ) AS rows_with_recur_information

      FROM standardized_reac

      WHERE reaction_pt IS NOT NULL

      GROUP BY
        caseid,
        reaction_pt

    ")
    
    reaction_summary <- query("

      SELECT

        COUNT(*) AS unique_case_reaction_pairs,

        COUNT(DISTINCT caseid)
          AS represented_cases,

        COUNT(DISTINCT reaction_pt)
          AS unique_reaction_labels,

        SUM(source_reaction_rows)
          AS represented_source_rows,

        SUM(source_reaction_rows - 1)
          AS excess_rows_collapsed,

        COUNT(*) FILTER (
          WHERE source_reaction_rows > 1
        ) AS repeated_case_reaction_groups,

        MAX(source_reaction_rows)
          AS maximum_rows_per_case_reaction

      FROM pv_case_reaction

    ")
    
    cat("\n--- CASE-REACTION ASSOCIATION SUMMARY ---\n")
    print(reaction_summary, row.names = FALSE)
    
    stopifnot(
      
      reaction_summary$represented_cases ==
        demo_rows,
      
      reaction_summary$represented_source_rows ==
        source_rows,
      
      reaction_summary$unique_case_reaction_pairs +
        reaction_summary$excess_rows_collapsed ==
        source_rows
      
    )
    
    normalization_summary <- query("
      SELECT

        COUNT(DISTINCT pt)
          AS original_unique_pt,

        COUNT(DISTINCT reaction_pt)
          AS normalized_unique_pt,

        COUNT(*) FILTER (
          WHERE pt IS DISTINCT FROM reaction_pt
        ) AS normalized_text_changes,

        COUNT(*) FILTER (
          WHERE reaction_pt IS NULL
        ) AS missing_normalized_pt

      FROM standardized_reac
    ")
    
    cat("\n--- REACTION TERM NORMALIZATION ---\n")
    print(normalization_summary, row.names = FALSE)
    
    stopifnot(
      normalization_summary$missing_normalized_pt == 0
    )
    
    # --------------------------------------------------------
    # 7. Build reaction burden per case
    # --------------------------------------------------------
    
    execute("

      CREATE TABLE pv_case_reaction_burden AS

      WITH grouped AS (

        SELECT

          caseid,

          COUNT(*) AS n_distinct_reactions,

          SUM(source_reaction_rows)
            AS n_source_reaction_rows

        FROM pv_case_reaction

        GROUP BY caseid

      )

      SELECT

        e.caseid,

        COALESCE(
          g.n_distinct_reactions, 0
        ) AS n_distinct_reactions,

        COALESCE(
          g.n_source_reaction_rows, 0
        ) AS n_source_reaction_rows,

        e.eligible_ps,

        e.eligible_ps_ss

      FROM pv_case_eligibility e

      LEFT JOIN grouped g

        ON e.caseid = g.caseid

    ")
    
    burden_stats <- query("

      WITH cohorts AS (

        SELECT
          'ALL_CLEAN' AS cohort,
          n_distinct_reactions
        FROM pv_case_reaction_burden

        UNION ALL

        SELECT
          'PS' AS cohort,
          n_distinct_reactions
        FROM pv_case_reaction_burden
        WHERE eligible_ps

        UNION ALL

        SELECT
          'PS_SS' AS cohort,
          n_distinct_reactions
        FROM pv_case_reaction_burden
        WHERE eligible_ps_ss

      )

      SELECT

        cohort,

        COUNT(*) AS cases,

        MIN(n_distinct_reactions)
          AS minimum_reactions,

        ROUND(AVG(n_distinct_reactions), 4)
          AS mean_reactions,

        quantile_cont(n_distinct_reactions, 0.25)
          AS q1,

        MEDIAN(n_distinct_reactions)
          AS median_reactions,

        quantile_cont(n_distinct_reactions, 0.75)
          AS q3,

        MAX(n_distinct_reactions)
          AS maximum_reactions

      FROM cohorts

      GROUP BY cohort

      ORDER BY cohort

    ")
    
    cat("\n--- REACTION BURDEN STATISTICS ---\n")
    print(burden_stats, row.names = FALSE)
    
    burden_distribution <- query("

      WITH grouped AS (

        SELECT

          CASE

            WHEN n_distinct_reactions = 0
              THEN '0'

            WHEN n_distinct_reactions = 1
              THEN '1'

            WHEN n_distinct_reactions <= 3
              THEN '2-3'

            WHEN n_distinct_reactions <= 5
              THEN '4-5'

            WHEN n_distinct_reactions <= 10
              THEN '6-10'

            WHEN n_distinct_reactions <= 20
              THEN '11-20'

            ELSE '21+'

          END AS reaction_group

        FROM pv_case_reaction_burden

      )

      SELECT

        reaction_group,

        COUNT(*) AS cases,

        ROUND(
          COUNT(*) * 100.0 /
          (SELECT COUNT(*) FROM grouped),
          4
        ) AS percent

      FROM grouped

      GROUP BY reaction_group

      ORDER BY MIN(

        CASE reaction_group
          WHEN '0' THEN 0
          WHEN '1' THEN 1
          WHEN '2-3' THEN 2
          WHEN '4-5' THEN 3
          WHEN '6-10' THEN 4
          WHEN '11-20' THEN 5
          ELSE 6
        END

      )

    ")
    
    cat("\n--- REACTIONS PER CASE DISTRIBUTION ---\n")
    print(burden_distribution, row.names = FALSE)
    
    stopifnot(
      
      sum(as.numeric(burden_distribution$cases)) ==
        demo_rows
      
    )
    
    # --------------------------------------------------------
    # 8. Verify reaction coverage in analytical cohorts
    # --------------------------------------------------------
    
    coverage <- query("

      SELECT

        COUNT(*) AS all_clean_cases,

        COUNT(*) FILTER (
          WHERE n_distinct_reactions = 0
        ) AS clean_cases_without_reaction,

        COUNT(*) FILTER (
          WHERE eligible_ps
        ) AS eligible_ps_cases,

        COUNT(*) FILTER (
          WHERE eligible_ps
            AND n_distinct_reactions = 0
        ) AS ps_cases_without_reaction,

        COUNT(*) FILTER (
          WHERE eligible_ps_ss
        ) AS eligible_ps_ss_cases,

        COUNT(*) FILTER (
          WHERE eligible_ps_ss
            AND n_distinct_reactions = 0
        ) AS ps_ss_cases_without_reaction

      FROM pv_case_reaction_burden

    ")
    
    cat("\n--- ANALYTICAL COHORT REACTION COVERAGE ---\n")
    print(coverage, row.names = FALSE)
    
    stopifnot(
      
      coverage$all_clean_cases == demo_rows,
      
      coverage$eligible_ps_cases == ps_cases,
      
      coverage$eligible_ps_ss_cases == ps_ss_cases,
      
      coverage$clean_cases_without_reaction == 0,
      
      coverage$ps_cases_without_reaction == 0,
      
      coverage$ps_ss_cases_without_reaction == 0
      
    )
    
    # --------------------------------------------------------
    # 9. Most frequently reported reaction labels
    # --------------------------------------------------------
    
    # Count distinct case-reaction pairs, not source rows.
    # Percentages describe reports, not adverse event incidence.
    
    top_terms <- query("

      WITH denominators AS (

        SELECT

          COUNT(*) AS n_all,

          COUNT(*) FILTER (
            WHERE eligible_ps
          ) AS n_ps,

          COUNT(*) FILTER (
            WHERE eligible_ps_ss
          ) AS n_ps_ss

        FROM pv_case_eligibility

      ),

      frequencies AS (

        SELECT

          r.reaction_pt,

          COUNT(*) AS all_clean_cases,

          COUNT(*) FILTER (
            WHERE e.eligible_ps
          ) AS ps_cases,

          COUNT(*) FILTER (
            WHERE e.eligible_ps_ss
          ) AS ps_ss_cases

        FROM pv_case_reaction r

        INNER JOIN pv_case_eligibility e
          ON r.caseid = e.caseid

        GROUP BY r.reaction_pt

      )

      SELECT

        f.*,

        ROUND(
          f.all_clean_cases * 100.0 / d.n_all,
          4
        ) AS percent_all,

        ROUND(
          f.ps_cases * 100.0 / d.n_ps,
          4
        ) AS percent_ps,

        ROUND(
          f.ps_ss_cases * 100.0 / d.n_ps_ss,
          4
        ) AS percent_ps_ss

      FROM frequencies f

      CROSS JOIN denominators d

      ORDER BY
        f.ps_cases DESC,
        f.reaction_pt

      LIMIT 30

    ")
    
    cat("\n--- TOP 30 REPORTED MEDDRA PT LABELS ---\n")
    print(top_terms, row.names = FALSE)
    
    # --------------------------------------------------------
    # 10. Profile reported recurrence information
    # --------------------------------------------------------
    
    # DRUG_REC_ACT is not counted as a separate event.
    # Do not attribute recurrence to a specific drug.
    # Do not interpret populated text as verified causality.
    
    rechallenge_profile <- query("

      SELECT

        COUNT(*) AS total_reaction_rows,

        COUNT(*) FILTER (
          WHERE recur_text_std IS NOT NULL
        ) AS rows_with_recur_information,

        COUNT(DISTINCT caseid) FILTER (
          WHERE recur_text_std IS NOT NULL
        ) AS cases_with_recur_information,

        COUNT(DISTINCT recur_text_std)
          AS distinct_recur_text_values,

        COUNT(*) FILTER (
          WHERE recur_text_std = reaction_pt
        ) AS rows_with_matching_text,

        COUNT(*) FILTER (
          WHERE recur_text_std IS NOT NULL
            AND recur_text_std <> reaction_pt
        ) AS rows_with_different_text

      FROM standardized_reac

    ")
    
    cat("\n--- REPORTED RECURRENCE INFORMATION ---\n")
    print(rechallenge_profile, row.names = FALSE)
    
    # --------------------------------------------------------
    # 11. Validate analytical associations
    # --------------------------------------------------------
    
    validation <- query("

      SELECT

        (
          SELECT COUNT(*)

          FROM (
            SELECT caseid, reaction_pt
            FROM pv_case_reaction
            GROUP BY ALL
            HAVING COUNT(*) > 1
          ) t

        ) AS duplicate_case_reaction_keys,

        (
          SELECT COUNT(*)

          FROM pv_case_reaction r

          WHERE NOT EXISTS (
            SELECT 1
            FROM standardized_demo d
            WHERE d.caseid = r.caseid
          )

        ) AS orphan_case_reaction_pairs,

        (
          SELECT COUNT(*)

          FROM pv_case_reaction

          WHERE caseid IS NULL
             OR TRIM(caseid) = ''
             OR reaction_pt IS NULL
             OR TRIM(reaction_pt) = ''

        ) AS missing_association_keys,

        (
          SELECT COUNT(*)

          FROM pv_case_reaction

          WHERE source_reaction_rows < 1

             OR rows_with_recur_information < 0

             OR rows_with_recur_information >
                source_reaction_rows

        ) AS invalid_source_row_counts,

        (
          SELECT COUNT(*)

          FROM standardized_reac r

          WHERE NOT EXISTS (

            SELECT 1
            FROM standardized_demo d
            WHERE d.caseid = r.caseid
              AND d.primaryid = r.primaryid

          )

        ) AS source_case_report_mismatches,

        (
          SELECT COUNT(*)

          FROM pv_case_reaction_burden

          WHERE n_distinct_reactions = 0

        ) AS cases_without_reactions

    ")
    
    # Compare expected and observed associations
    # including their represented source row counts.
    
    association_mismatches <- scalar("

      WITH expected AS (

        SELECT

          caseid,

          reaction_pt,

          COUNT(*) AS n,

          COUNT(*) FILTER (
            WHERE recur_text_std IS NOT NULL
          ) AS recur_n

        FROM standardized_reac

        WHERE reaction_pt IS NOT NULL

        GROUP BY caseid, reaction_pt

      ),

      observed AS (

        SELECT

          caseid,

          reaction_pt,

          source_reaction_rows AS n,

          rows_with_recur_information AS recur_n

        FROM pv_case_reaction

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

        (SELECT COUNT(*) FROM missing_pairs)

        +

        (SELECT COUNT(*) FROM unexpected_pairs)

    ")
    
    validation$source_association_mismatches <-
      association_mismatches
    
    validation$original_row_multiset_mismatches <-
      source_mismatches
    
    cat("\n--- REACTION ASSOCIATION VALIDATION ---\n")
    print(validation, row.names = FALSE)
    
    stopifnot(
      all(unlist(validation, use.names = FALSE) == 0)
    )
    
    # --------------------------------------------------------
    # 12. Derived variable dictionary
    # --------------------------------------------------------
    
    dictionary <- data.frame(
      
      Table = c(
        
        rep("standardized_reac", 2),
        
        rep("pv_case_reaction", 4),
        
        rep("pv_case_reaction_burden", 5)
        
      ),
      
      Variable = c(
        
        "reaction_pt",
        "recur_text_std",
        
        "caseid",
        "reaction_pt",
        "source_reaction_rows",
        "rows_with_recur_information",
        
        "caseid",
        "n_distinct_reactions",
        "n_source_reaction_rows",
        "eligible_ps",
        "eligible_ps_ss"
        
      ),
      
      Definition = c(
        
        "Reported PT label normalized for case and whitespace",
        
        "Normalized reported drug recurrence text",
        
        "Retained FAERS case identifier",
        
        "Unique normalized PT label within a case",
        
        "Number of original rows represented by the pair",
        
        "Source rows with non-empty recurrence text",
        
        "Retained FAERS case identifier",
        
        "Number of distinct reported reaction labels",
        
        "Number of original reaction rows",
        
        "Eligibility for primary suspect analysis",
        
        "Eligibility for PS plus SS sensitivity analysis"
        
      ),
      
      stringsAsFactors = FALSE
      
    )
    
    # --------------------------------------------------------
    # 13. Methodological rule registry
    # --------------------------------------------------------
    
    rules <- data.frame(
      
      Rule_ID = sprintf("REAC-%03d", 1:10),
      
      Rule = c(
        
        "Preserve all original REAC variables",
        
        "Use reported MedDRA PT labels",
        
        "Normalize case and whitespace only",
        
        "Do not infer MedDRA codes or SOC categories",
        
        "Create one association per case and reaction label",
        
        "Preserve represented source row counts",
        
        "Verify reaction coverage in all cohorts",
        
        "Do not count DRUG_REC_ACT as a separate reaction",
        
        "Do not infer specific drug causality from recurrence information",
        
        "Interpret frequencies as reporting counts rather than incidence"
        
      ),
      
      Status = rep("APPLIED", 10),
      
      stringsAsFactors = FALSE
      
    )
    
    # --------------------------------------------------------
    # 14. Store aggregate audit tables
    # --------------------------------------------------------
    
    summary_table <- cbind(
      
      original_profile,
      
      normalization_summary[
        , setdiff(
          names(normalization_summary),
          names(original_profile)
        ),
        drop = FALSE
      ],
      
      reaction_summary
      
    )
    
    audit_tables <- list(
      
      pv_reaction_summary =
        summary_table,
      
      pv_reaction_burden_stats =
        burden_stats,
      
      pv_reaction_burden_distribution =
        burden_distribution,
      
      pv_reaction_top_terms =
        top_terms,
      
      pv_reaction_cohort_coverage =
        coverage,
      
      pv_rechallenge_profile =
        rechallenge_profile,
      
      pv_reaction_validation =
        validation,
      
      pv_reaction_dictionary =
        dictionary,
      
      pv_reaction_rules =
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
    # 15. Final source integrity checks
    # --------------------------------------------------------
    
    stopifnot(
      
      scalar("
        SELECT COUNT(*)
        FROM standardized_demo
      ") == demo_rows,
      
      scalar("
        SELECT COUNT(*)
        FROM standardized_drug
      ") == 1582966,
      
      scalar("
        SELECT COUNT(*)
        FROM standardized_reac
      ") == source_rows,
      
      scalar("
        SELECT COUNT(*)
        FROM pv_case_drug
      ") == 638056,
      
      scalar("
        SELECT COUNT(*)
        FROM pv_case_reaction_burden
      ") == demo_rows,
      
      identical(
        md5_before,
        unname(tools::md5sum(protected))
      )
      
    )
    
    # --------------------------------------------------------
    # 16. Commit and close database
    # --------------------------------------------------------
    
    DBI::dbCommit(con)
    
    transaction_active <- FALSE
    
    execute("DETACH clean_src")
    
    DBI::dbDisconnect(con, shutdown = TRUE)
    
    con <- NULL
    
    stopifnot(
      
      identical(
        md5_before,
        unname(tools::md5sum(protected))
      )
      
    )
    
    # --------------------------------------------------------
    # 17. Export aggregate reports only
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
    # 18. Final summary
    # --------------------------------------------------------
    
    cat("\n============================================================\n")
    cat("FDA REACTION DATA ANALYSIS SUMMARY\n")
    cat("============================================================\n")
    
    cat("Period: 2026Q3\n")
    
    cat("Clean cases:", demo_rows, "\n")
    
    cat("Source reaction rows:", source_rows, "\n")
    
    cat(
      
      "Original unique PT labels:",
      
      original_profile$original_unique_pt,
      
      "\n"
      
    )
    
    cat(
      
      "Normalized unique PT labels:",
      
      normalization_summary$normalized_unique_pt,
      
      "\n"
      
    )
    
    cat(
      
      "Unique case-reaction associations:",
      
      reaction_summary$unique_case_reaction_pairs,
      
      "\n"
      
    )
    
    cat(
      
      "Excess reaction rows collapsed:",
      
      reaction_summary$excess_rows_collapsed,
      
      "\n"
      
    )
    
    cat(
      
      "Repeated case-reaction groups:",
      
      reaction_summary$repeated_case_reaction_groups,
      
      "\n"
      
    )
    
    cat(
      
      "Cases with reported recurrence information:",
      
      rechallenge_profile$cases_with_recur_information,
      
      "\n"
      
    )
    
    cat("Primary suspect cohort:", ps_cases, "\n")
    
    cat("PS plus SS cohort:", ps_ss_cases, "\n")
    
    cat("Missing reaction labels: 0\n")
    
    cat("Cases without reactions: 0\n")
    
    cat(
      
      "Source association mismatches:",
      
      association_mismatches,
      
      "\n"
      
    )
    
    cat(
      
      "Validation checks:",
      
      ncol(validation),
      
      "\n"
      
    )
    
    cat(
      
      "Aggregate reports exported:",
      
      length(audit_tables),
      
      "\n"
      
    )
    
    cat(
      
      "Execution time (seconds):",
      
      round(elapsed, 2),
      
      "\n"
      
    )
    
    cat("Original field preservation: PASS\n")
    cat("Analytical key uniqueness: PASS\n")
    cat("Case linkage integrity: PASS\n")
    cat("Source association reconciliation: PASS\n")
    cat("Reaction cohort coverage: PASS\n")
    cat("Raw and clean database integrity: PASS\n")
    cat("Original reaction rows removed: 0\n")
    cat("External MedDRA dictionary applied: NO\n")
    cat("Reaction causality inferred: NO\n")
    cat("Signal detection performed: NO\n")
    cat("GitHub changes: NONE\n")
    
    cat("\nSTAGE 07 COMPLETED\n")
    
  }
  
  run_reaction_analysis()
  
})
