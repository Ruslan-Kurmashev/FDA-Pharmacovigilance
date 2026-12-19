
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 08: Safety Outcomes and Seriousness Assessment
# Author: Ruslan Kurmashev
# ============================================================

local({
  
  run_outcome_analysis <- function() {
    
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
    
    required <- c(
      "standardized_demo",
      "pv_case_drug",
      "pv_case_eligibility",
      "pv_case_reaction",
      "pv_case_reaction_burden"
    )
    
    targets <- c(
      "pv_case_outcome",
      "pv_case_safety",
      "pv_outcome_summary",
      "pv_outcome_cohort_summary",
      "pv_outcome_code_frequency",
      "pv_death_pt_outcome_overlap",
      "pv_no_adverse_event_profile",
      "pv_outcome_validation",
      "pv_outcome_dictionary",
      "pv_outcome_rules"
    )
    
    existing <- DBI::dbListTables(con)
    
    stopifnot(all(required %in% existing))
    
    if (any(targets %in% existing)) {
      stop(
        "Stage 08 tables already exist. ",
        "No overwrite permitted."
      )
    }
    
    execute("SET threads = 2")
    
    execute(paste0(
      "ATTACH ",
      DBI::dbQuoteString(con, clean_db),
      " AS clean_src (READ_ONLY)"
    ))
    
    cat("\n--- SAFETY OUTCOME ENVIRONMENT ---\n")
    
    print(query("SHOW DATABASES"))
    
    cat("Clean database access: READ ONLY\n")
    
    # --------------------------------------------------------
    # 2. Validate source baseline
    # --------------------------------------------------------
    
    source_rows <- scalar("
      SELECT COUNT(*)
      FROM clean_src.main.clean_outc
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
      source_rows == 287712,
      demo_rows == 421401,
      ps_cases == 421330,
      ps_ss_cases == 421329
    )
    
    original_profile <- query("

      SELECT

        COUNT(*) AS outcome_rows,

        COUNT(DISTINCT caseid)
          AS cases_with_outcome,

        COUNT(DISTINCT outc_cod)
          AS distinct_outcome_codes,

        COUNT(*) FILTER (
          WHERE outc_cod IS NULL
             OR TRIM(outc_cod) = ''
        ) AS missing_outcome_codes,

        COUNT(*) FILTER (
          WHERE outc_cod IS NOT NULL

            AND UPPER(TRIM(outc_cod))
              NOT IN ('DE','LT','HO','DS','CA','RI','OT')
        ) AS undocumented_outcome_codes

      FROM clean_src.main.clean_outc

    ")
    
    cat("\n--- ORIGINAL OUTCOME PROFILE ---\n")
    
    print(original_profile, row.names = FALSE)
    
    stopifnot(
      original_profile$missing_outcome_codes == 0,
      original_profile$undocumented_outcome_codes == 0
    )
    
    # --------------------------------------------------------
    # 3. Begin transactional processing
    # --------------------------------------------------------
    
    DBI::dbBegin(con)
    
    transaction_active <- TRUE
    
    # --------------------------------------------------------
    # 4. Unique case-outcome associations
    # --------------------------------------------------------
    
    execute("

      CREATE TABLE pv_case_outcome AS

      SELECT

        caseid,

        UPPER(TRIM(outc_cod))
          AS outcome_code,

        COUNT(*) AS source_outcome_rows

      FROM clean_src.main.clean_outc

      GROUP BY
        caseid,
        UPPER(TRIM(outc_cod))

    ")
    
    association_summary <- query("

      SELECT

        COUNT(*) AS unique_case_outcome_pairs,

        COUNT(DISTINCT caseid)
          AS represented_cases,

        COUNT(DISTINCT outcome_code)
          AS unique_outcome_codes,

        SUM(source_outcome_rows)
          AS represented_source_rows,

        SUM(source_outcome_rows - 1)
          AS excess_rows_collapsed

      FROM pv_case_outcome

    ")
    
    cat("\n--- CASE-OUTCOME ASSOCIATION SUMMARY ---\n")
    
    print(association_summary, row.names = FALSE)
    
    stopifnot(
      association_summary$represented_source_rows ==
        source_rows,
      
      association_summary$represented_cases ==
        original_profile$cases_with_outcome
    )
    
    # --------------------------------------------------------
    # 5. Report-level safety outcomes
    # --------------------------------------------------------
    
    # A FALSE outcome flag means the code was not recorded.
    # It does not establish that the outcome did not occur.
    #
    # No OUTC record does not mean a non-serious case.
    
    execute("

      CREATE TABLE pv_case_safety AS

      WITH outcomes AS (

        SELECT

          caseid,

          COUNT(*) AS n_outcome_codes,

          BOOL_OR(outcome_code = 'DE')
            AS reported_death,

          BOOL_OR(outcome_code = 'LT')
            AS reported_life_threatening,

          BOOL_OR(outcome_code = 'HO')
            AS reported_hospitalization,

          BOOL_OR(outcome_code = 'DS')
            AS reported_disability,

          BOOL_OR(outcome_code = 'CA')
            AS reported_congenital_anomaly,

          BOOL_OR(outcome_code = 'RI')
            AS reported_required_intervention,

          BOOL_OR(outcome_code = 'OT')
            AS reported_other_serious

        FROM pv_case_outcome

        GROUP BY caseid

      ),

      reactions AS (

        SELECT

          caseid,

          COUNT(*) AS n_pt_labels,

          BOOL_OR(reaction_pt = 'DEATH')
            AS death_pt_present,

          BOOL_OR(reaction_pt = 'NO ADVERSE EVENT')
            AS no_adverse_event_pt_present

        FROM pv_case_reaction

        GROUP BY caseid

      )

      SELECT

        e.caseid,
        e.primaryid,
        e.eligible_ps,
        e.eligible_ps_ss,

        COALESCE(o.n_outcome_codes, 0)
          AS n_outcome_codes,

        o.caseid IS NOT NULL
          AS has_reported_serious_outcome,

        CASE

          WHEN o.caseid IS NULL
            THEN 'NO_OUTCOME_CODE_REPORTED'

          ELSE 'SERIOUS_OUTCOME_REPORTED'

        END AS outcome_reporting_status,

        COALESCE(o.reported_death, FALSE)
          AS reported_death,

        COALESCE(o.reported_life_threatening, FALSE)
          AS reported_life_threatening,

        COALESCE(o.reported_hospitalization, FALSE)
          AS reported_hospitalization,

        COALESCE(o.reported_disability, FALSE)
          AS reported_disability,

        COALESCE(o.reported_congenital_anomaly, FALSE)
          AS reported_congenital_anomaly,

        COALESCE(o.reported_required_intervention, FALSE)
          AS reported_required_intervention,

        COALESCE(o.reported_other_serious, FALSE)
          AS reported_other_serious,

        COALESCE(r.death_pt_present, FALSE)
          AS death_pt_present,

        COALESCE(r.no_adverse_event_pt_present, FALSE)
          AS no_adverse_event_pt_present,

        COALESCE(r.n_pt_labels, 0)
          AS n_pt_labels

      FROM pv_case_eligibility e

      LEFT JOIN outcomes o
        ON e.caseid = o.caseid

      LEFT JOIN reactions r
        ON e.caseid = r.caseid

    ")
    
    # --------------------------------------------------------
    # 6. Outcome reporting summary
    # --------------------------------------------------------
    
    outcome_summary <- query("

      SELECT

        COUNT(*) AS total_cases,

        COUNT(*) FILTER (
          WHERE has_reported_serious_outcome
        ) AS cases_with_reported_serious_outcome,

        COUNT(*) FILTER (
          WHERE NOT has_reported_serious_outcome
        ) AS cases_without_outcome_code,

        COUNT(*) FILTER (
          WHERE n_outcome_codes > 1
        ) AS cases_with_multiple_outcomes,

        SUM(n_outcome_codes)
          AS total_case_outcome_pairs,

        MAX(n_outcome_codes)
          AS maximum_outcomes_per_case,

        ROUND(

          COUNT(*) FILTER (
            WHERE has_reported_serious_outcome
          ) * 100.0 / COUNT(*),

          4

        ) AS percent_with_reported_serious_outcome

      FROM pv_case_safety

    ")
    
    cat("\n--- SAFETY OUTCOME SUMMARY ---\n")
    
    print(outcome_summary, row.names = FALSE)
    
    stopifnot(
      
      outcome_summary$total_cases == demo_rows,
      
      outcome_summary$total_case_outcome_pairs ==
        association_summary$unique_case_outcome_pairs,
      
      outcome_summary$cases_with_reported_serious_outcome ==
        original_profile$cases_with_outcome,
      
      outcome_summary$cases_with_reported_serious_outcome +
        outcome_summary$cases_without_outcome_code ==
        demo_rows
      
    )
    
    # --------------------------------------------------------
    # 7. Cohort-specific outcome reporting
    # --------------------------------------------------------
    
    execute("

      CREATE TEMP VIEW safety_cohorts AS

      SELECT
        'ALL_CLEAN' AS cohort,
        *
      FROM pv_case_safety

      UNION ALL

      SELECT
        'PS' AS cohort,
        *
      FROM pv_case_safety
      WHERE eligible_ps

      UNION ALL

      SELECT
        'PS_SS' AS cohort,
        *
      FROM pv_case_safety
      WHERE eligible_ps_ss

    ")
    
    cohort_summary <- query("

      SELECT

        cohort,

        COUNT(*) AS total_cases,

        COUNT(*) FILTER (
          WHERE has_reported_serious_outcome
        ) AS cases_with_outcome,

        COUNT(*) FILTER (
          WHERE NOT has_reported_serious_outcome
        ) AS cases_without_outcome,

        COUNT(*) FILTER (
          WHERE n_outcome_codes > 1
        ) AS multiple_outcome_cases,

        COUNT(*) FILTER (
          WHERE reported_death
        ) AS reported_death_cases,

        COUNT(*) FILTER (
          WHERE reported_hospitalization
        ) AS reported_hospitalization_cases,

        COUNT(*) FILTER (
          WHERE reported_life_threatening
        ) AS reported_life_threatening_cases,

        ROUND(

          COUNT(*) FILTER (
            WHERE has_reported_serious_outcome
          ) * 100.0 / COUNT(*),

          4

        ) AS percent_with_outcome

      FROM safety_cohorts

      GROUP BY cohort
      ORDER BY cohort

    ")
    
    cat("\n--- SAFETY OUTCOMES BY COHORT ---\n")
    
    print(cohort_summary, row.names = FALSE)
    
    expected_cohorts <- c(
      ALL_CLEAN = demo_rows,
      PS = ps_cases,
      PS_SS = ps_ss_cases
    )
    
    stopifnot(
      
      all(
        as.numeric(cohort_summary$total_cases) ==
          unname(
            expected_cohorts[cohort_summary$cohort]
          )
      )
      
    )
    
    # --------------------------------------------------------
    # 8. Outcome code frequency
    # --------------------------------------------------------
    
    # Report-based denominators are used throughout.
    # Outcome categories may overlap.
    
    code_frequency <- query("

      WITH denominators AS (

        SELECT

          cohort,

          COUNT(*) AS total_cases,

          COUNT(*) FILTER (
            WHERE has_reported_serious_outcome
          ) AS cases_with_outcome

        FROM safety_cohorts

        GROUP BY cohort

      ),

      codes AS (

        SELECT * FROM (

          VALUES

            ('DE', 'Death'),

            ('LT', 'Life-threatening'),

            ('HO', 'Hospitalization'),

            ('DS', 'Disability'),

            ('CA', 'Congenital anomaly'),

            ('RI', 'Required intervention'),

            ('OT', 'Other serious medical event')

        ) AS t(outcome_code, outcome_label)

      ),

      frequencies AS (

        SELECT

          s.cohort,

          o.outcome_code,

          COUNT(*) AS outcome_cases

        FROM safety_cohorts s

        INNER JOIN pv_case_outcome o
          ON s.caseid = o.caseid

        GROUP BY s.cohort, o.outcome_code

      )

      SELECT

        d.cohort,

        c.outcome_code,

        c.outcome_label,

        COALESCE(f.outcome_cases, 0)
          AS outcome_cases,

        d.total_cases,

        d.cases_with_outcome,

        ROUND(

          COALESCE(f.outcome_cases, 0) *
          100.0 / NULLIF(d.total_cases, 0),

          4

        ) AS percent_all_cohort_cases,

        ROUND(

          COALESCE(f.outcome_cases, 0) *
          100.0 / NULLIF(d.cases_with_outcome, 0),

          4

        ) AS percent_cases_with_outcome

      FROM denominators d

      CROSS JOIN codes c

      LEFT JOIN frequencies f

        ON d.cohort = f.cohort

        AND c.outcome_code = f.outcome_code

      ORDER BY
        d.cohort,
        outcome_cases DESC,
        c.outcome_code

    ")
    
    cat("\n--- OUTCOME CODE FREQUENCY ---\n")
    
    print(code_frequency, row.names = FALSE)
    
    stopifnot(
      nrow(code_frequency) == 21L,
      
      sum(as.numeric(
        code_frequency$outcome_cases[
          code_frequency$cohort == "ALL_CLEAN"
        ]
      )) ==
        association_summary$unique_case_outcome_pairs
    )
    
    # --------------------------------------------------------
    # 9. Death outcome versus DEATH reaction PT
    # --------------------------------------------------------
    
    # These are distinct reporting variables.
    # Differences are not automatically data errors.
    
    death_overlap <- query("

      SELECT

        cohort,

        reported_death AS death_outcome_code,

        death_pt_present,

        COUNT(*) AS cases

      FROM safety_cohorts

      GROUP BY
        cohort,
        reported_death,
        death_pt_present

      ORDER BY
        cohort,
        death_outcome_code DESC,
        death_pt_present DESC

    ")
    
    cat("\n--- DEATH PT AND OUTCOME CODE OVERLAP ---\n")
    
    print(death_overlap, row.names = FALSE)
    
    # --------------------------------------------------------
    # 10. NO ADVERSE EVENT term investigation
    # --------------------------------------------------------
    
    no_ae_profile <- query("

      WITH classified AS (

        SELECT

          cohort,

          has_reported_serious_outcome,

          CASE

            WHEN no_adverse_event_pt_present
              AND n_pt_labels = 1

              THEN 'NO_AE_ONLY'

            WHEN no_adverse_event_pt_present
              AND n_pt_labels > 1

              THEN 'NO_AE_WITH_OTHER_PT'

            ELSE 'NO_AE_TERM_ABSENT'

          END AS reaction_reporting_category

        FROM safety_cohorts

      )

      SELECT

        cohort,

        reaction_reporting_category,

        COUNT(*) AS cases,

        COUNT(*) FILTER (
          WHERE has_reported_serious_outcome
        ) AS cases_with_serious_outcome_code

      FROM classified

      GROUP BY
        cohort,
        reaction_reporting_category

      ORDER BY
        cohort,
        reaction_reporting_category

    ")
    
    cat("\n--- NO ADVERSE EVENT TERM PROFILE ---\n")
    
    print(no_ae_profile, row.names = FALSE)
    
    stopifnot(
      
      sum(as.numeric(
        no_ae_profile$cases[
          no_ae_profile$cohort == "ALL_CLEAN" &
            no_ae_profile$reaction_reporting_category %in%
            c("NO_AE_ONLY", "NO_AE_WITH_OTHER_PT")
        ]
      )) == 6832
      
    )
    
    # --------------------------------------------------------
    # 11. Validate analytical tables
    # --------------------------------------------------------
    
    validation <- query("

      SELECT

        (

          SELECT COUNT(*)

          FROM (

            SELECT caseid, outcome_code

            FROM pv_case_outcome

            GROUP BY ALL

            HAVING COUNT(*) > 1

          )

        ) AS duplicate_case_outcome_keys,

        (

          SELECT COUNT(*)

          FROM pv_case_outcome o

          WHERE NOT EXISTS (

            SELECT 1

            FROM standardized_demo d

            WHERE d.caseid = o.caseid

          )

        ) AS orphan_case_outcome_pairs,

        (

          SELECT COUNT(*)

          FROM pv_case_outcome

          WHERE caseid IS NULL
             OR outcome_code IS NULL

        ) AS missing_association_keys,

        (

          SELECT COUNT(*)

          FROM (

            SELECT caseid

            FROM pv_case_safety

            GROUP BY caseid

            HAVING COUNT(*) > 1

          )

        ) AS duplicate_safety_case_keys,

        (

          SELECT COUNT(*)

          FROM pv_case_safety

          WHERE has_reported_serious_outcome
            IS DISTINCT FROM (n_outcome_codes > 0)

        ) AS inconsistent_reporting_status,

        (

          SELECT COUNT(*)

          FROM pv_case_safety

          WHERE n_outcome_codes < 0

             OR n_outcome_codes > 7

             OR n_outcome_codes <>

                CAST(reported_death AS INTEGER)
                + CAST(reported_life_threatening AS INTEGER)
                + CAST(reported_hospitalization AS INTEGER)
                + CAST(reported_disability AS INTEGER)
                + CAST(reported_congenital_anomaly AS INTEGER)
                + CAST(reported_required_intervention AS INTEGER)
                + CAST(reported_other_serious AS INTEGER)

        ) AS inconsistent_outcome_flags,

        (

          SELECT COUNT(*)

          FROM clean_src.main.clean_outc o

          WHERE NOT EXISTS (

            SELECT 1

            FROM standardized_demo d

            WHERE d.caseid = o.caseid

              AND d.primaryid = o.primaryid

          )

        ) AS source_case_report_mismatches,

        (

          SELECT COUNT(*)

          FROM pv_case_safety

          WHERE n_pt_labels < 1

        ) AS cases_without_pt_labels

    ")
    
    # Verify source and analytical associations
    # in both directions, including source counts.
    
    association_mismatches <- scalar("

      WITH expected AS (

        SELECT

          caseid,

          UPPER(TRIM(outc_cod))
            AS outcome_code,

          COUNT(*) AS source_outcome_rows

        FROM clean_src.main.clean_outc

        GROUP BY ALL

      ),

      missing_pairs AS (

        SELECT * FROM expected

        EXCEPT

        SELECT * FROM pv_case_outcome

      ),

      unexpected_pairs AS (

        SELECT * FROM pv_case_outcome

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
    
    safety_key_mismatches <- scalar("

      WITH missing_keys AS (

        SELECT caseid, primaryid

        FROM standardized_demo

        EXCEPT

        SELECT caseid, primaryid

        FROM pv_case_safety

      ),

      unexpected_keys AS (

        SELECT caseid, primaryid

        FROM pv_case_safety

        EXCEPT

        SELECT caseid, primaryid

        FROM standardized_demo

      )

      SELECT

        (SELECT COUNT(*) FROM missing_keys)

        +

        (SELECT COUNT(*) FROM unexpected_keys)

    ")
    
    validation$safety_key_set_mismatches <-
      safety_key_mismatches
    
    cat("\n--- SAFETY OUTCOME VALIDATION ---\n")
    
    print(validation, row.names = FALSE)
    
    stopifnot(
      
      all(unlist(
        validation, use.names = FALSE
      ) == 0),
      
      scalar("
        SELECT COUNT(*)
        FROM pv_case_safety
      ") == demo_rows,
      
      scalar("
        SELECT COUNT(DISTINCT caseid)
        FROM pv_case_safety
      ") == demo_rows
      
    )
    
    for (cohort_name in names(expected_cohorts)) {
      
      stopifnot(
        
        sum(as.numeric(
          death_overlap$cases[
            death_overlap$cohort == cohort_name
          ]
        )) == expected_cohorts[[cohort_name]],
        
        sum(as.numeric(
          no_ae_profile$cases[
            no_ae_profile$cohort == cohort_name
          ]
        )) == expected_cohorts[[cohort_name]]
        
      )
      
    }
    
    # --------------------------------------------------------
    # 12. Data dictionary
    # --------------------------------------------------------
    
    dictionary <- data.frame(
      
      Table = c(
        
        rep("pv_case_outcome", 3),
        
        rep("pv_case_safety", 17)
        
      ),
      
      Variable = c(
        
        "caseid",
        "outcome_code",
        "source_outcome_rows",
        
        "caseid",
        "primaryid",
        "eligible_ps",
        "eligible_ps_ss",
        "n_outcome_codes",
        "has_reported_serious_outcome",
        "outcome_reporting_status",
        "reported_death",
        "reported_life_threatening",
        "reported_hospitalization",
        "reported_disability",
        "reported_congenital_anomaly",
        "reported_required_intervention",
        "reported_other_serious",
        "death_pt_present",
        "no_adverse_event_pt_present",
        "n_pt_labels"
        
      ),
      
      Definition = c(
        
        "Retained FAERS case identifier",
        "Normalized FDA outcome code",
        "Number of represented source OUTC rows",
        
        "Retained FAERS case identifier",
        "Retained FAERS report identifier",
        "Primary suspect cohort eligibility",
        "PS plus SS cohort eligibility",
        "Number of distinct reported outcome codes",
        "Presence of at least one reported seriousness outcome code",
        "Availability of reported seriousness outcome information",
        "Presence of outcome code DE",
        "Presence of outcome code LT",
        "Presence of outcome code HO",
        "Presence of outcome code DS",
        "Presence of outcome code CA",
        "Presence of outcome code RI",
        "Presence of outcome code OT",
        "Presence of reaction PT DEATH",
        "Presence of reaction PT NO ADVERSE EVENT",
        "Number of unique reported PT labels"
        
      ),
      
      stringsAsFactors = FALSE
      
    )
    
    for (tab in unique(dictionary$Table)) {
      
      actual_columns <- query(
        paste("DESCRIBE", tab)
      )$column_name
      
      documented_columns <- dictionary$Variable[
        dictionary$Table == tab
      ]
      
      stopifnot(
        identical(
          actual_columns,
          documented_columns
        )
      )
      
    }
    
    # --------------------------------------------------------
    # 13. Methodological rule registry
    # --------------------------------------------------------
    
    rules <- data.frame(
      
      Rule_ID = sprintf("OUTC-%03d", 1:10),
      
      Rule = c(
        
        "Use documented FDA outcome codes",
        
        "Create unique case-outcome associations",
        
        "Preserve source outcome row counts",
        
        "Allow multiple outcomes within a case",
        
        "Retain all cleaned cases in the safety table",
        
        "Do not classify missing OUTC records as non-serious",
        
        "Do not interpret absent outcome codes as confirmed absence",
        
        "Keep DE outcome and DEATH PT separate",
        
        "Profile NO ADVERSE EVENT without automatically removing cases",
        
        "Do not interpret reporting proportions as clinical risk"
        
      ),
      
      Status = rep("APPLIED", 10),
      
      stringsAsFactors = FALSE
      
    )
    
    # --------------------------------------------------------
    # 14. Store aggregate audit tables
    # --------------------------------------------------------
    
    summary_table <- cbind(
      
      original_profile,
      
      association_summary,
      
      outcome_summary
      
    )
    
    audit_tables <- list(
      
      pv_outcome_summary =
        summary_table,
      
      pv_outcome_cohort_summary =
        cohort_summary,
      
      pv_outcome_code_frequency =
        code_frequency,
      
      pv_death_pt_outcome_overlap =
        death_overlap,
      
      pv_no_adverse_event_profile =
        no_ae_profile,
      
      pv_outcome_validation =
        validation,
      
      pv_outcome_dictionary =
        dictionary,
      
      pv_outcome_rules =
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
        FROM pv_case_drug
      ") == 638056,
      
      scalar("
        SELECT COUNT(*)
        FROM pv_case_reaction
      ") == 1339973,
      
      scalar("
        SELECT COUNT(*)
        FROM clean_src.main.clean_outc
      ") == source_rows,
      
      identical(
        md5_before,
        unname(tools::md5sum(protected))
      )
      
    )
    
    # --------------------------------------------------------
    # 16. Commit and close database
    # --------------------------------------------------------
    
    execute("DROP VIEW safety_cohorts")
    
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
    cat("FDA SAFETY OUTCOMES ANALYSIS SUMMARY\n")
    cat("============================================================\n")
    
    cat("Period: 2026Q3\n")
    
    cat("Clean cases:", demo_rows, "\n")
    
    cat("Source outcome rows:", source_rows, "\n")
    
    cat(
      
      "Unique case-outcome associations:",
      
      association_summary$unique_case_outcome_pairs,
      
      "\n"
      
    )
    
    cat(
      
      "Cases with reported serious outcome:",
      
      outcome_summary$cases_with_reported_serious_outcome,
      
      "\n"
      
    )
    
    cat(
      
      "Cases without outcome information:",
      
      outcome_summary$cases_without_outcome_code,
      
      "\n"
      
    )
    
    cat(
      
      "Cases with multiple outcomes:",
      
      outcome_summary$cases_with_multiple_outcomes,
      
      "\n"
      
    )
    
    cat(
      
      "Percentage with reported serious outcome:",
      
      outcome_summary$percent_with_reported_serious_outcome,
      
      "\n"
      
    )
    
    cat("Primary suspect cohort:", ps_cases, "\n")
    
    cat("PS plus SS cohort:", ps_ss_cases, "\n")
    
    cat("Missing outcome codes: 0\n")
    
    cat("Undocumented outcome codes: 0\n")
    
    cat(
      
      "Source association mismatches:",
      
      association_mismatches,
      
      "\n"
      
    )
    
    cat("Validation checks:", ncol(validation), "\n")
    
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
    
    cat("Case uniqueness: PASS\n")
    cat("Outcome association integrity: PASS\n")
    cat("Source association reconciliation: PASS\n")
    cat("Raw and clean database integrity: PASS\n")
    cat("Original records modified: NO\n")
    cat("Cases excluded: 0\n")
    cat("Missing outcomes imputed: NO\n")
    cat("Non-serious status inferred: NO\n")
    cat("Death outcome and death PT compared: YES\n")
    cat("NO ADVERSE EVENT terms investigated: YES\n")
    cat("Signal detection performed: NO\n")
    cat("GitHub changes: NONE\n")
    
    cat("\nSTAGE 08 COMPLETED\n")
    
  }
  
  run_outcome_analysis()
  
})
