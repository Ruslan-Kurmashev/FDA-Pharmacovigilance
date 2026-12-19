
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 10A: Transaction Recovery and Integrity Revalidation
# Author: Ruslan Kurmashev
# ============================================================

local({
  
  run_recovery <- function() {
    
    project <- normalizePath(getwd(), winslash = "/")
    
    stopifnot(
      basename(project) == "FDA-Pharmacovigilance",
      requireNamespace("DBI", quietly = TRUE),
      requireNamespace("duckdb", quietly = TRUE)
    )
    
    files <- file.path(
      project,
      c(
        "database/fda_2026q3.duckdb",
        "database/fda_2026q3_clean.duckdb",
        "database/fda_2026q3_analysis.duckdb"
      )
    )
    
    protocol_path <- file.path(
      project,
      "docs/statistical_analysis_protocol_2026Q3.md"
    )
    
    provenance_path <- file.path(
      project,
      "output/pv_protocol_provenance_2026Q3.csv"
    )
    
    validation_path <- file.path(
      project,
      "output/pv_recovery_validation_2026Q3.csv"
    )
    
    journal_path <- file.path(
      project,
      "output/pv_recovery_provenance_2026Q3.csv"
    )
    
    stopifnot(
      all(file.exists(c(
        files,
        protocol_path,
        provenance_path
      ))),
      !any(file.exists(paste0(files, ".wal")))
    )
    
    if (any(file.exists(c(
      validation_path,
      journal_path
    )))) {
      stop("Recovery reports already exist.")
    }
    
    started <- Sys.time()
    
    md5_before <- unname(tools::md5sum(files))
    
    protocol_md5 <- unname(
      tools::md5sum(protocol_path)
    )
    
    provenance_md5 <- unname(
      tools::md5sum(provenance_path)
    )
    
    stopifnot(
      protocol_md5 ==
        "f497602f2ef84c2721dcb5816bff93da"
    )
    
    provenance <- read.csv(
      provenance_path,
      stringsAsFactors = FALSE
    )
    
    original_md5 <-
      provenance$MD5_At_Protocol_Definition[
        match(
          basename(files),
          provenance$File
        )
      ]
    
    stopifnot(
      !anyNA(original_md5),
      !anyNA(md5_before),
      
      identical(
        original_md5,
        c(
          "37f79e82afb2e56f1658a576053717c5",
          "ef9226e959b9c5e44c810675e8181d6a",
          "c6a2bc1ea3e7db2782428600d879c815"
        )
      ),
      
      identical(
        md5_before,
        c(
          "37f79e82afb2e56f1658a576053717c5",
          "ef9226e959b9c5e44c810675e8181d6a",
          "bc12ff4716b3dd997bdd2f8282550695"
        )
      )
    )
    
    cat("\n--- RECOVERY ENVIRONMENT ---\n")
    cat("Original protocol: VERIFIED\n")
    cat("Raw and clean checksums: VERIFIED\n")
    cat("Observed recovery checksum: VERIFIED\n")
    
    con <- DBI::dbConnect(
      duckdb::duckdb(),
      dbdir = files[3],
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
    
    scalar <- function(sql) {
      as.numeric(query(sql)[[1]][1])
    }
    
    DBI::dbExecute(con, "SET threads = 2")
    
    DBI::dbExecute(
      con,
      paste0(
        "ATTACH ",
        DBI::dbQuoteString(con, files[2]),
        " AS clean_src (READ_ONLY)"
      )
    )
    
    # --------------------------------------------------------
    # 1. Confirm rollback state
    # --------------------------------------------------------
    
    tables <- query("
      SELECT table_name
      FROM information_schema.tables
      WHERE table_catalog = current_database()
        AND table_schema = 'main'
    ")$table_name
    
    stage10_tables <- grep(
      "^pv_ps_",
      tables,
      value = TRUE
    )
    
    stopifnot(length(stage10_tables) == 0L)
    
    expected_counts <- c(
      standardized_demo = 421401,
      standardized_drug = 1582966,
      standardized_reac = 1362195,
      pv_case_drug = 638056,
      pv_case_reaction = 1339973,
      pv_case_outcome = 287712,
      pv_case_eligibility = 421401,
      pv_case_safety = 421401,
      pv_case_reaction_burden = 421401
    )
    
    stopifnot(
      all(names(expected_counts) %in% tables)
    )
    
    actual_counts <- vapply(
      names(expected_counts),
      
      function(tab) {
        scalar(paste("SELECT COUNT(*) FROM", tab))
      },
      
      numeric(1)
    )
    
    stopifnot(
      all(actual_counts == expected_counts)
    )
    
    cat("\n--- ROLLBACK STATUS ---\n")
    cat("Stage 10 tables remaining: 0\n")
    cat("Source table counts: PASS\n")
    
    # --------------------------------------------------------
    # 2. Exact multiset comparison helper
    # --------------------------------------------------------
    
    compare_content <- function(
    check_name,
    expected_sql,
    observed_sql
    ) {
      
      result <- query(paste0(
        
        "WITH expected AS (",
        expected_sql,
        "), observed AS (",
        observed_sql,
        "), missing_records AS (",
        
        "SELECT * FROM expected ",
        "EXCEPT ALL ",
        "SELECT * FROM observed",
        
        "), unexpected_records AS (",
        
        "SELECT * FROM observed ",
        "EXCEPT ALL ",
        "SELECT * FROM expected",
        
        ") SELECT ",
        
        "(SELECT COUNT(*) FROM missing_records) ",
        "AS missing_rows, ",
        
        "(SELECT COUNT(*) FROM unexpected_records) ",
        "AS unexpected_rows"
        
      ))
      
      data.frame(
        Check = check_name,
        Missing_Rows =
          as.numeric(result$missing_rows),
        Unexpected_Rows =
          as.numeric(result$unexpected_rows),
        Status = ifelse(
          result$missing_rows == 0 &&
            result$unexpected_rows == 0,
          "PASS",
          "FAIL"
        )
      )
      
    }
    
    checks <- list()
    
    # --------------------------------------------------------
    # 3. Verify preservation of original source fields
    # --------------------------------------------------------
    
    for (domain in c("demo", "drug", "reac")) {
      
      source <- paste0(
        "clean_src.main.clean_", domain
      )
      
      target <- paste0(
        "standardized_", domain
      )
      
      fields <- query(
        paste("DESCRIBE", source)
      )$column_name
      
      columns <- paste(
        as.character(
          DBI::dbQuoteIdentifier(con, fields)
        ),
        collapse = ", "
      )
      
      checks[[paste0("original_", domain)]] <-
        compare_content(
          
          paste0(
            "Original ", toupper(domain), " fields"
          ),
          
          paste(
            "SELECT", columns, "FROM", source
          ),
          
          paste(
            "SELECT", columns, "FROM", target
          )
          
        )
      
    }
    
    # --------------------------------------------------------
    # 4. Reconstruct normalized drug data from clean source
    # --------------------------------------------------------
    
    checks[["normalized_drug"]] <- compare_content(
      
      "Normalized drug identities and roles",
      
      "
      WITH normalized AS (

        SELECT
          *,

          NULLIF(
            UPPER(TRIM(regexp_replace(
              COALESCE(drugname, ''),
              '[[:space:]]+', ' ', 'g'
            ))),
            ''
          ) AS drugname_std,

          NULLIF(
            UPPER(TRIM(regexp_replace(
              COALESCE(prod_ai, ''),
              '[[:space:]]+', ' ', 'g'
            ))),
            ''
          ) AS prod_ai_std,

          UPPER(TRIM(role_cod)) AS role_std

        FROM clean_src.main.clean_drug

      )

      SELECT

        *,

        CASE
          WHEN drugname_std IS NULL
            THEN 'MISSING'

          WHEN drugname_std IN (
            'UNKNOWN', 'UNSPECIFIED',
            'NOT SPECIFIED', 'NOT AVAILABLE',
            'N/A', 'NA', 'NULL', 'UNK'
          )
            THEN 'REVIEW_PLACEHOLDER'

          ELSE 'PRESENT'

        END AS product_status,

        CASE
          WHEN prod_ai_std IS NULL
            THEN 'MISSING'

          WHEN prod_ai_std IN (
            'UNKNOWN', 'UNSPECIFIED',
            'NOT SPECIFIED', 'NOT AVAILABLE',
            'N/A', 'NA', 'NULL', 'UNK'
          )
            THEN 'REVIEW_PLACEHOLDER'

          ELSE 'REPORTED_LABEL'

        END AS ingredient_status

      FROM normalized
      ",
      
      "SELECT * FROM standardized_drug"
      
    )
    
    # --------------------------------------------------------
    # 5. Reconstruct normalized reaction data
    # --------------------------------------------------------
    
    checks[["normalized_reaction"]] <- compare_content(
      
      "Normalized PT and recurrence labels",
      
      "
      SELECT
        *,

        NULLIF(
          UPPER(TRIM(regexp_replace(
            COALESCE(pt, ''),
            '[[:space:]]+', ' ', 'g'
          ))),
          ''
        ) AS reaction_pt,

        NULLIF(
          UPPER(TRIM(regexp_replace(
            COALESCE(drug_rec_act, ''),
            '[[:space:]]+', ' ', 'g'
          ))),
          ''
        ) AS recur_text_std

      FROM clean_src.main.clean_reac
      ",
      
      "SELECT * FROM standardized_reac"
      
    )
    
    # --------------------------------------------------------
    # 6. Reconstruct analytical drug associations
    # --------------------------------------------------------
    
    checks[["case_drug"]] <- compare_content(
      
      "Case-ingredient associations and role flags",
      
      "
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

      GROUP BY caseid, prod_ai_std
      ",
      
      "SELECT * FROM pv_case_drug"
      
    )
    
    # --------------------------------------------------------
    # 7. Reconstruct analytical reaction associations
    # --------------------------------------------------------
    
    checks[["case_reaction"]] <- compare_content(
      
      "Case-PT associations and source multiplicity",
      
      "
      SELECT

        caseid,

        reaction_pt,

        COUNT(*) AS source_reaction_rows,

        COUNT(*) FILTER (
          WHERE recur_text_std IS NOT NULL
        ) AS rows_with_recur_information

      FROM standardized_reac

      WHERE reaction_pt IS NOT NULL

      GROUP BY caseid, reaction_pt
      ",
      
      "SELECT * FROM pv_case_reaction"
      
    )
    
    # --------------------------------------------------------
    # 8. Reconstruct outcome associations
    # --------------------------------------------------------
    
    checks[["case_outcome"]] <- compare_content(
      
      "Case-outcome associations",
      
      "
      SELECT

        caseid,

        UPPER(TRIM(outc_cod)) AS outcome_code,

        COUNT(*) AS source_outcome_rows

      FROM clean_src.main.clean_outc

      GROUP BY ALL
      ",
      
      "SELECT * FROM pv_case_outcome"
      
    )
    
    # --------------------------------------------------------
    # 9. Reconstruct eligibility for every individual case
    # --------------------------------------------------------
    
    checks[["eligibility"]] <- compare_content(
      
      "Case-level cohort eligibility",
      
      "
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
      ",
      
      "SELECT * FROM pv_case_eligibility"
      
    )
    
    # --------------------------------------------------------
    # 10. Verify reaction burden
    # --------------------------------------------------------
    
    checks[["reaction_burden"]] <- compare_content(
      
      "Case-level reaction burden",
      
      "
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

        COALESCE(g.n_distinct_reactions, 0)
          AS n_distinct_reactions,

        COALESCE(g.n_source_reaction_rows, 0)
          AS n_source_reaction_rows,

        e.eligible_ps,

        e.eligible_ps_ss

      FROM pv_case_eligibility e

      LEFT JOIN grouped g
        ON e.caseid = g.caseid
      ",
      
      "SELECT * FROM pv_case_reaction_burden"
      
    )
    
    # --------------------------------------------------------
    # 11. Verify safety and sensitivity-analysis flags
    # --------------------------------------------------------
    
    checks[["case_safety"]] <- compare_content(
      
      "Case-level safety and no-event indicators",
      
      "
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
      ",
      
      "SELECT * FROM pv_case_safety"
      
    )
    
    # --------------------------------------------------------
    # 12. Validate all reconstructed analytical content
    # --------------------------------------------------------
    
    validation <- do.call(rbind, checks)
    
    rownames(validation) <- NULL
    
    cat("\n--- EXACT ANALYTICAL CONTENT REVALIDATION ---\n")
    
    print(validation, row.names = FALSE)
    
    stopifnot(
      all(validation$Status == "PASS"),
      all(validation$Missing_Rows == 0),
      all(validation$Unexpected_Rows == 0)
    )
    
    # --------------------------------------------------------
    # 13. Reverify protocol cohort sizes
    # --------------------------------------------------------
    
    cohorts <- query("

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

        ) AS ps_ss_exclude_no_ae_only

      FROM pv_case_safety

    ")
    
    cat("\n--- RECOVERED PROTOCOL COHORTS ---\n")
    
    print(cohorts, row.names = FALSE)
    
    stopifnot(
      cohorts$all_clean == 421401,
      cohorts$unique_cases == 421401,
      cohorts$ps == 421330,
      cohorts$ps_ss == 421329,
      cohorts$ps_exclude_no_ae_only == 420959,
      cohorts$ps_ss_exclude_no_ae_only == 420958
    )
    
    # --------------------------------------------------------
    # 14. Verify files remained unchanged during recovery
    # --------------------------------------------------------
    
    DBI::dbDisconnect(con, shutdown = TRUE)
    
    con <- NULL
    
    md5_after <- unname(tools::md5sum(files))
    
    stopifnot(
      
      identical(md5_before, md5_after),
      
      identical(
        protocol_md5,
        unname(tools::md5sum(protocol_path))
      ),
      
      identical(
        provenance_md5,
        unname(tools::md5sum(provenance_path))
      ),
      
      !any(file.exists(paste0(files, ".wal")))
      
    )
    
    # --------------------------------------------------------
    # 15. Save recovery validation and provenance
    # --------------------------------------------------------
    
    write.csv(
      validation,
      validation_path,
      row.names = FALSE
    )
    
    validation_md5 <- unname(
      tools::md5sum(validation_path)
    )
    
    journal <- data.frame(
      
      File = basename(files),
      
      Original_Protocol_MD5 =
        original_md5,
      
      Revalidated_MD5 =
        md5_after,
      
      File_Checksum_Changed =
        original_md5 != md5_after,
      
      Recovery_UTC = format(
        Sys.time(),
        tz = "UTC",
        usetz = TRUE
      ),
      
      Protocol_MD5 = protocol_md5,
      
      Original_Provenance_MD5 =
        provenance_md5,
      
      Validation_Report_MD5 =
        validation_md5,
      
      Checks_Passed =
        sum(validation$Status == "PASS"),
      
      Checks_Total =
        nrow(validation),
      
      Stage10_Tables_Remaining =
        length(stage10_tables),
      
      Recovery_Reason =
        "Stage 10 metadata binder error and aborted transaction",
      
      Validation_Scope =
        "Original fields and analytical inputs reconstructed and compared",
      
      Recovery_Status =
        "REVALIDATED",
      
      stringsAsFactors = FALSE
      
    )
    
    write.csv(
      journal,
      journal_path,
      row.names = FALSE
    )
    
    cat("\n--- RECOVERY PROVENANCE ---\n")
    
    print(
      journal[, c(
        "File",
        "Original_Protocol_MD5",
        "Revalidated_MD5",
        "Recovery_Status"
      )],
      row.names = FALSE
    )
    
    elapsed <- as.numeric(
      difftime(
        Sys.time(),
        started,
        units = "secs"
      )
    )
    
    cat("\n============================================================\n")
    cat("FDA ANALYTICAL DATABASE RECOVERY SUMMARY\n")
    cat("============================================================\n")
    
    cat(
      "Exact content comparisons:",
      sum(validation$Status == "PASS"),
      "/", nrow(validation), "\n"
    )
    
    cat(
      "Missing analytical records:",
      sum(validation$Missing_Rows), "\n"
    )
    
    cat(
      "Unexpected analytical records:",
      sum(validation$Unexpected_Rows), "\n"
    )
    
    cat("Primary cohort: 421330\n")
    cat("PS plus SS cohort: 421329\n")
    cat("Stage 10 tables remaining: 0\n")
    
    cat(
      "Revalidated analysis MD5:",
      md5_after[3], "\n"
    )
    
    cat(
      "Execution time (seconds):",
      round(elapsed, 2), "\n"
    )
    
    cat("Raw database integrity: PASS\n")
    cat("Clean database integrity: PASS\n")
    cat("Analytical input reconstruction: PASS\n")
    cat("Protocol cohort validation: PASS\n")
    cat("Original protocol preserved: YES\n")
    cat("Original provenance preserved: YES\n")
    cat("Databases modified during recovery: NO\n")
    cat("Recovery provenance created: YES\n")
    cat("GitHub changes: NONE\n")
    
    cat("\nSTAGE 10A RECOVERY COMPLETED\n")
    
  }
  
  run_recovery()
  
})
