
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 05: Clean Database and Case Deduplication
# Author: Ruslan Kurmashev
# ============================================================

local({
  
  run_cleaning <- function() {
    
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
    
    output_dir <- file.path(project, "output")
    
    stopifnot(
      file.exists(raw_db),
      dir.exists(output_dir)
    )
    
    if (file.exists(clean_db)) {
      stop("Clean database already exists. No overwrite allowed.")
    }
    
    started <- Sys.time()
    
    raw_md5_before <- unname(tools::md5sum(raw_db))
    
    stopifnot(!is.na(raw_md5_before))
    
    temp_db <- tempfile(
      pattern = "clean_build_",
      tmpdir = dirname(clean_db),
      fileext = ".duckdb"
    )
    
    con <- NULL
    
    on.exit({
      
      if (!is.null(con)) {
        try(
          DBI::dbDisconnect(con, shutdown = TRUE),
          silent = TRUE
        )
      }
      
      unlink(c(temp_db, paste0(temp_db, ".wal")))
      
    }, add = TRUE)
    
    con <- DBI::dbConnect(
      duckdb::duckdb(),
      dbdir = temp_db
    )
    
    execute <- function(sql) {
      invisible(DBI::dbExecute(con, sql))
    }
    
    query <- function(sql) {
      DBI::dbGetQuery(con, sql)
    }
    
    scalar <- function(sql) {
      as.numeric(query(sql)[[1]][1])
    }
    
    execute("SET threads = 2")
    
    execute(paste0(
      "ATTACH ",
      DBI::dbQuoteString(con, raw_db),
      " AS raw_src (READ_ONLY)"
    ))
    
    cat("\n--- CLEANING ENVIRONMENT ---\n")
    
    cat("Raw database:", raw_db, "\n")
    cat("Raw database access: READ ONLY\n")
    cat("Target database:", clean_db, "\n")
    
    print(query("SHOW DATABASES"))
    
    # --------------------------------------------------------
    # 2. Verify raw data baseline
    # --------------------------------------------------------
    
    domains <- c(
      "DEMO", "DRUG", "REAC", "OUTC",
      "RPSR", "THER", "INDI"
    )
    
    expected_raw <- c(
      DEMO = 421404,
      DRUG = 1582986,
      REAC = 1362203,
      OUTC = 287715,
      RPSR = 10055,
      THER = 334474,
      INDI = 1073897
    )
    
    expected_deleted <- c(
      DEMO = 2,
      DRUG = 10,
      REAC = 5,
      OUTC = 1,
      RPSR = 0,
      THER = 5,
      INDI = 4
    )
    
    expected_orphans <- c(
      DEMO = 0,
      DRUG = 3,
      REAC = 2,
      OUTC = 1,
      RPSR = 0,
      THER = 3,
      INDI = 0
    )
    
    raw_table <- function(domain) {
      paste0("raw_src.main.raw_", tolower(domain))
    }
    
    clean_table <- function(domain) {
      paste0("clean_", tolower(domain))
    }
    
    actual_raw <- vapply(
      domains,
      function(domain) {
        scalar(paste(
          "SELECT COUNT(*) FROM",
          raw_table(domain)
        ))
      },
      numeric(1)
    )
    
    stopifnot(
      all(actual_raw == expected_raw[domains])
    )
    
    # Verify DEMO identifier integrity before ranking.
    
    invalid_demo <- scalar("
      SELECT COUNT(*)
      FROM raw_src.main.raw_demo
      WHERE primaryid IS NULL
         OR TRIM(primaryid) = ''
         OR caseid IS NULL
         OR TRIM(caseid) = ''
         OR TRY_CAST(caseversion AS BIGINT) IS NULL
         OR TRY_CAST(caseversion AS BIGINT) < 1
    ")
    
    duplicate_primaryids <- scalar("
      SELECT COUNT(*)
      FROM (
        SELECT primaryid
        FROM raw_src.main.raw_demo
        GROUP BY primaryid
        HAVING COUNT(*) > 1
      )
    ")
    
    version_ties <- scalar("
      SELECT COUNT(*)
      FROM (
        SELECT
          caseid,
          TRY_CAST(caseversion AS BIGINT) AS version
        FROM raw_src.main.raw_demo
        GROUP BY ALL
        HAVING COUNT(*) > 1
      )
    ")
    
    stopifnot(
      invalid_demo == 0,
      duplicate_primaryids == 0,
      version_ties == 0
    )
    
    cat("\n--- RAW BASELINE ---\n")
    cat("Source rows:", sum(actual_raw), "\n")
    cat("DEMO key integrity: PASS\n")
    cat("Case version ties: 0\n")
    
    # --------------------------------------------------------
    # 3. Create deleted-case reference table
    # --------------------------------------------------------
    
    invalid_delete_lines <- scalar("
      SELECT COUNT(*)
      FROM raw_src.main.raw_deleted_lines
      WHERE raw_line IS NOT NULL
        AND TRIM(raw_line) <> ''
        AND NOT regexp_full_match(
          TRIM(raw_line), '[0-9]+'
        )
    ")
    
    stopifnot(invalid_delete_lines == 0)
    
    execute("
      CREATE TABLE ref_deleted_cases AS

      SELECT DISTINCT
        TRIM(raw_line) AS caseid

      FROM raw_src.main.raw_deleted_lines

      WHERE regexp_full_match(
        TRIM(raw_line), '[0-9]+'
      )
    ")
    
    deleted_count <- scalar("
      SELECT COUNT(*) FROM ref_deleted_cases
    ")
    
    stopifnot(deleted_count == 4215)
    
    cat("\n--- DELETE REFERENCE ---\n")
    cat("Listed deleted cases:", deleted_count, "\n")
    
    # --------------------------------------------------------
    # 4. Determine case eligibility
    # --------------------------------------------------------
    
    execute("
      CREATE TABLE case_disposition AS

      WITH ranked_cases AS (

        SELECT

          primaryid,
          caseid,
          caseversion,
          fda_dt,

          ROW_NUMBER() OVER (
            PARTITION BY caseid
            ORDER BY
              TRY_CAST(caseversion AS BIGINT) DESC,
              fda_dt DESC,
              primaryid DESC
          ) AS version_rank

        FROM raw_src.main.raw_demo

      )

      SELECT

        r.*,

        CASE

          WHEN x.caseid IS NOT NULL
            THEN 'FDA_DELETED'

          WHEN r.version_rank > 1
            THEN 'SUPERSEDED_VERSION'

          ELSE 'RETAINED'

        END AS decision

      FROM ranked_cases r

      LEFT JOIN ref_deleted_cases x
        ON r.caseid = x.caseid
    ")
    
    case_flow <- query("
      SELECT
        decision,
        COUNT(*) AS report_rows,
        COUNT(DISTINCT caseid) AS distinct_cases

      FROM case_disposition

      GROUP BY decision
      ORDER BY decision
    ")
    
    cat("\n--- CASE DISPOSITION ---\n")
    print(case_flow, row.names = FALSE)
    
    retained_demo <- scalar("
      SELECT COUNT(*) FROM case_disposition
      WHERE decision = 'RETAINED'
    ")
    
    deleted_demo <- scalar("
      SELECT COUNT(*) FROM case_disposition
      WHERE decision = 'FDA_DELETED'
    ")
    
    superseded_demo <- scalar("
      SELECT COUNT(*) FROM case_disposition
      WHERE decision = 'SUPERSEDED_VERSION'
    ")
    
    stopifnot(
      retained_demo == 421401,
      deleted_demo == 2,
      superseded_demo == 1,
      
      retained_demo +
        deleted_demo +
        superseded_demo == expected_raw["DEMO"]
    )
    
    # --------------------------------------------------------
    # 5. Build clean clinical tables
    # --------------------------------------------------------
    
    # Exact duplicate rows are preserved at this stage.
    # Only case eligibility and linkage exclusions are applied.
    
    reconciliation_list <- vector(
      "list", length(domains)
    )
    
    for (i in seq_along(domains)) {
      
      domain <- domains[i]
      source <- raw_table(domain)
      target <- clean_table(domain)
      
      cat("\n--- PROCESSING:", domain, "---\n")
      
      execute(paste0(
        
        "CREATE TEMP VIEW stage_rows AS ",
        
        "SELECT r.*, ",
        
        "CASE ",
        
        "WHEN x.caseid IS NOT NULL ",
        "THEN 'FDA_DELETED' ",
        
        "WHEN r.primaryid IS NULL ",
        "OR TRIM(r.primaryid) = '' ",
        "OR r.caseid IS NULL ",
        "OR TRIM(r.caseid) = '' ",
        "THEN 'MISSING_KEY' ",
        
        "WHEN d.primaryid IS NULL ",
        "THEN 'ORPHAN_PRIMARYID' ",
        
        "WHEN r.caseid IS DISTINCT FROM d.caseid ",
        "THEN 'CASEID_MISMATCH' ",
        
        "ELSE d.decision END AS row_decision ",
        
        "FROM ", source, " r ",
        
        "LEFT JOIN case_disposition d ",
        "ON r.primaryid = d.primaryid ",
        
        "LEFT JOIN ref_deleted_cases x ",
        "ON r.caseid = x.caseid"
        
      ))
      
      counts <- query("
        SELECT

          COUNT(*) AS raw_rows,

          COUNT(*) FILTER (
            WHERE row_decision = 'RETAINED'
          ) AS retained_rows,

          COUNT(*) FILTER (
            WHERE row_decision = 'FDA_DELETED'
          ) AS deleted_rows,

          COUNT(*) FILTER (
            WHERE row_decision = 'SUPERSEDED_VERSION'
          ) AS superseded_rows,

          COUNT(*) FILTER (
            WHERE row_decision = 'ORPHAN_PRIMARYID'
          ) AS orphan_rows,

          COUNT(*) FILTER (
            WHERE row_decision = 'CASEID_MISMATCH'
          ) AS mismatch_rows,

          COUNT(*) FILTER (
            WHERE row_decision = 'MISSING_KEY'
          ) AS missing_key_rows

        FROM stage_rows
      ")
      
      execute(paste0(
        
        "CREATE TABLE ", target, " AS ",
        
        "SELECT * EXCLUDE (row_decision) ",
        
        "FROM stage_rows ",
        
        "WHERE row_decision = 'RETAINED'"
        
      ))
      
      clean_rows <- scalar(paste(
        "SELECT COUNT(*) FROM", target
      ))
      
      reconciled_total <- sum(
        as.numeric(counts[1, 2:7])
      )
      
      stopifnot(
        
        counts$raw_rows == expected_raw[domain],
        
        counts$raw_rows == reconciled_total,
        
        counts$deleted_rows ==
          expected_deleted[domain],
        
        counts$orphan_rows ==
          expected_orphans[domain],
        
        counts$mismatch_rows == 0,
        
        counts$missing_key_rows == 0,
        
        clean_rows == counts$retained_rows
        
      )
      
      source_schema <- query(
        paste("DESCRIBE", source)
      )
      
      target_schema <- query(
        paste("DESCRIBE", target)
      )
      
      stopifnot(
        
        identical(
          source_schema$column_name,
          target_schema$column_name
        ),
        
        identical(
          source_schema$column_type,
          target_schema$column_type
        )
        
      )
      
      reconciliation_list[[i]] <- cbind(
        
        Table = domain,
        
        counts,
        
        clean_rows = clean_rows,
        
        total_excluded =
          as.numeric(counts$raw_rows) - clean_rows,
        
        row_balance_verified = TRUE,
        
        schema_preserved = TRUE
        
      )
      
      print(
        reconciliation_list[[i]],
        row.names = FALSE
      )
      
      execute("DROP VIEW stage_rows")
      
    }
    
    reconciliation <- do.call(
      rbind, reconciliation_list
    )
    
    cat("\n--- CLEANING RECONCILIATION ---\n")
    print(reconciliation, row.names = FALSE)
    
    # --------------------------------------------------------
    # 6. Verify clean DEMO
    # --------------------------------------------------------
    
    clean_demo_summary <- query("
      SELECT

        COUNT(*) AS total_reports,

        COUNT(DISTINCT primaryid)
          AS distinct_primaryids,

        COUNT(DISTINCT caseid)
          AS distinct_caseids,

        COUNT(*) FILTER (
          WHERE primaryid IS NULL
             OR caseid IS NULL
        ) AS missing_keys

      FROM clean_demo
    ")
    
    cat("\n--- CLEAN DEMO SUMMARY ---\n")
    print(clean_demo_summary, row.names = FALSE)
    
    stopifnot(
      
      clean_demo_summary$total_reports == 421401,
      
      clean_demo_summary$distinct_primaryids == 421401,
      
      clean_demo_summary$distinct_caseids == 421401,
      
      clean_demo_summary$missing_keys == 0
      
    )
    
    # --------------------------------------------------------
    # 7. Validate cross-domain integrity
    # --------------------------------------------------------
    
    integrity <- do.call(
      
      rbind,
      
      lapply(domains, function(domain) {
        
        tab <- clean_table(domain)
        
        deleted_remaining <- scalar(paste0(
          
          "SELECT COUNT(*) FROM ", tab, " c ",
          
          "WHERE EXISTS (",
          
          "SELECT 1 FROM ref_deleted_cases x ",
          "WHERE x.caseid = c.caseid",
          
          ")"
          
        ))
        
        orphan_remaining <- scalar(paste0(
          
          "SELECT COUNT(*) FROM ", tab, " c ",
          
          "WHERE NOT EXISTS (",
          
          "SELECT 1 FROM clean_demo d ",
          
          "WHERE d.primaryid = c.primaryid ",
          "AND d.caseid = c.caseid",
          
          ")"
          
        ))
        
        superseded_remaining <- scalar(paste0(
          
          "SELECT COUNT(*) FROM ", tab, " c ",
          
          "WHERE EXISTS (",
          
          "SELECT 1 FROM case_disposition d ",
          "WHERE d.primaryid = c.primaryid ",
          "AND d.decision = 'SUPERSEDED_VERSION'",
          
          ")"
          
        ))
        
        data.frame(
          
          Table = domain,
          
          Deleted_Cases_Remaining =
            deleted_remaining,
          
          Orphan_Or_Mismatch_Rows =
            orphan_remaining,
          
          Superseded_Rows_Remaining =
            superseded_remaining,
          
          Status = ifelse(
            
            deleted_remaining +
              orphan_remaining +
              superseded_remaining == 0,
            
            "PASS", "FAIL"
            
          )
          
        )
        
      })
      
    )
    
    cat("\n--- CLEAN REFERENTIAL INTEGRITY ---\n")
    print(integrity, row.names = FALSE)
    
    stopifnot(all(integrity$Status == "PASS"))
    
    # --------------------------------------------------------
    # 8. Verify drug-level linkage
    # --------------------------------------------------------
    
    ther_unmatched <- scalar("
      SELECT COUNT(*)

      FROM clean_ther t

      WHERE NOT EXISTS (

        SELECT 1 FROM clean_drug d

        WHERE d.primaryid = t.primaryid
          AND d.caseid = t.caseid
          AND d.drug_seq = t.dsg_drug_seq

      )
    ")
    
    indi_unmatched <- scalar("
      SELECT COUNT(*)

      FROM clean_indi i

      WHERE NOT EXISTS (

        SELECT 1 FROM clean_drug d

        WHERE d.primaryid = i.primaryid
          AND d.caseid = i.caseid
          AND d.drug_seq = i.indi_drug_seq

      )
    ")
    
    drug_linkage <- data.frame(
      
      Table = c("THER", "INDI"),
      
      Unmatched_Rows = c(
        ther_unmatched,
        indi_unmatched
      )
      
    )
    
    drug_linkage$Status <- ifelse(
      drug_linkage$Unmatched_Rows == 0,
      "PASS", "FAIL"
    )
    
    cat("\n--- CLEAN DRUG-LEVEL LINKAGE ---\n")
    print(drug_linkage, row.names = FALSE)
    
    stopifnot(
      ther_unmatched == 0,
      indi_unmatched == 0
    )
    
    # --------------------------------------------------------
    # 9. Verify minimum analytical completeness
    # --------------------------------------------------------
    
    completeness <- query("
      SELECT

        COUNT(*) AS total_reports,

        COUNT(*) FILTER (
          WHERE NOT EXISTS (
            SELECT 1
            FROM clean_drug d
            WHERE d.primaryid = m.primaryid
          )
        ) AS reports_without_drugs,

        COUNT(*) FILTER (
          WHERE NOT EXISTS (
            SELECT 1
            FROM clean_reac r
            WHERE r.primaryid = m.primaryid
          )
        ) AS reports_without_reactions

      FROM clean_demo m
    ")
    
    cat("\n--- CLEAN REPORT COMPLETENESS ---\n")
    print(completeness, row.names = FALSE)
    
    stopifnot(
      
      completeness$reports_without_drugs == 0,
      
      completeness$reports_without_reactions == 0
      
    )
    
    # --------------------------------------------------------
    # 10. Post-cleaning duplicate profile
    # --------------------------------------------------------
    
    duplicate_profile <- do.call(
      
      rbind,
      
      lapply(domains, function(domain) {
        
        tab <- clean_table(domain)
        
        stats <- query(paste0(
          
          "WITH grouped_rows AS (",
          
          "SELECT *, COUNT(*) AS n ",
          "FROM ", tab, " GROUP BY ALL ",
          "HAVING COUNT(*) > 1",
          
          ") ",
          
          "SELECT COUNT(*) AS duplicate_groups, ",
          
          "COALESCE(SUM(n - 1), 0) ",
          "AS excess_identical_rows ",
          
          "FROM grouped_rows"
          
        ))
        
        cbind(Table = domain, stats)
        
      })
      
    )
    
    cat("\n--- REMAINING IDENTICAL ROWS ---\n")
    print(duplicate_profile, row.names = FALSE)
    
    cat("Exact duplicate removal: NOT PERFORMED\n")
    
    # --------------------------------------------------------
    # 11. Save processing rules
    # --------------------------------------------------------
    
    cleaning_rules <- data.frame(
      
      Rule_ID = sprintf("CL-%03d", 1:10),
      
      Rule = c(
        
        "Exclude cases listed in FDA DELETE",
        
        "Retain latest available case version",
        
        "Exclude orphan child records",
        
        "Exclude inconsistent case identifiers",
        
        "Preserve exact duplicate source rows",
        
        "Preserve repeated drug sequence rows",
        
        "Preserve missing clinical information",
        
        "Preserve original date precision",
        
        "Preserve original occupation codes",
        
        "Preserve original drug role codes"
        
      ),
      
      Status = c(
        
        "APPLIED",
        "APPLIED",
        "APPLIED",
        "VALIDATED",
        "PRESERVED",
        "PRESERVED",
        "PRESERVED",
        "PRESERVED",
        "PRESERVED",
        "PRESERVED"
        
      ),
      
      Basis = c(
        
        "FDA FAQ 44",
        "FDA FAQ 1, 2 and 29",
        "Project referential integrity policy",
        "Project referential integrity policy",
        "Project analytical deduplication policy",
        "FDA FAQ 52",
        "FDA FAQ 32",
        "FDA FAQ 3",
        "FDA 2026Q3 demographic report",
        "Project primary analysis policy"
        
      ),
      
      stringsAsFactors = FALSE
      
    )
    
    # --------------------------------------------------------
    # 12. Store audit metadata
    # --------------------------------------------------------
    
    metadata <- data.frame(
      
      Period = "2026Q3",
      
      Source_Database = basename(raw_db),
      
      Source_MD5 = raw_md5_before,
      
      Processing_UTC = format(
        Sys.time(),
        tz = "UTC",
        usetz = TRUE
      ),
      
      Raw_Clinical_Rows = sum(actual_raw),
      
      Clean_Clinical_Rows =
        sum(as.numeric(reconciliation$clean_rows)),
      
      Retained_Cases = retained_demo,
      
      Exact_Deduplication = "NOT PERFORMED",
      
      Drug_Standardization = "NOT PERFORMED",
      
      stringsAsFactors = FALSE
      
    )
    
    audit_tables <- list(
      
      cleaning_metadata = metadata,
      
      cleaning_rules = cleaning_rules,
      
      cleaning_reconciliation = reconciliation,
      
      case_flow_summary = case_flow,
      
      clean_integrity_summary = integrity,
      
      clean_drug_linkage_summary = drug_linkage,
      
      clean_duplicate_profile = duplicate_profile,
      
      clean_completeness_summary = completeness
      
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
    # 13. Verify final record balance
    # --------------------------------------------------------
    
    total_raw <- sum(
      as.numeric(reconciliation$raw_rows)
    )
    
    total_clean <- sum(
      as.numeric(reconciliation$clean_rows)
    )
    
    total_excluded <- sum(
      as.numeric(reconciliation$total_excluded)
    )
    
    total_deleted <- sum(
      as.numeric(reconciliation$deleted_rows)
    )
    
    total_superseded <- sum(
      as.numeric(reconciliation$superseded_rows)
    )
    
    total_orphans <- sum(
      as.numeric(reconciliation$orphan_rows)
    )
    
    stopifnot(
      
      total_raw == 5072734,
      
      total_deleted == 27,
      
      total_orphans == 9,
      
      total_raw == total_clean + total_excluded,
      
      total_excluded ==
        total_deleted +
        total_superseded +
        total_orphans
      
    )
    
    # --------------------------------------------------------
    # 14. Close and finalize database
    # --------------------------------------------------------
    
    execute("DETACH raw_src")
    
    DBI::dbDisconnect(con, shutdown = TRUE)
    
    con <- NULL
    
    raw_md5_after <- unname(
      tools::md5sum(raw_db)
    )
    
    stopifnot(
      identical(raw_md5_before, raw_md5_after),
      !file.exists(clean_db)
    )
    
    stopifnot(
      file.rename(temp_db, clean_db)
    )
    
    # --------------------------------------------------------
    # 15. Export aggregate audit reports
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
        Sys.time(), started, units = "secs"
      )
    )
    
    # --------------------------------------------------------
    # 16. Final summary
    # --------------------------------------------------------
    
    cat("\n============================================================\n")
    cat("FDA CLEAN DATABASE SUMMARY\n")
    cat("============================================================\n")
    
    cat("Period: 2026Q3\n")
    cat("Raw clinical rows:", total_raw, "\n")
    cat("Clean clinical rows:", total_clean, "\n")
    cat("Total excluded rows:", total_excluded, "\n")
    cat("FDA deleted-case rows:", total_deleted, "\n")
    cat("Superseded-version rows:", total_superseded, "\n")
    cat("Orphan rows:", total_orphans, "\n")
    
    cat("Original DEMO reports: 421404\n")
    cat("Retained DEMO reports:", retained_demo, "\n")
    cat("Distinct retained CASEID: 421401\n")
    
    cat(
      "Remaining excess identical rows:",
      sum(as.numeric(
        duplicate_profile$excess_identical_rows
      )),
      "\n"
    )
    
    cat("Row reconciliation: PASS\n")
    cat("Schema preservation: PASS\n")
    cat("Case uniqueness: PASS\n")
    cat("Cross-domain integrity: PASS\n")
    cat("Drug-level linkage: PASS\n")
    cat("Drug and reaction coverage: PASS\n")
    
    cat(
      "Clean database size (MiB):",
      round(file.info(clean_db)$size / 1024^2, 2),
      "\n"
    )
    
    cat(
      "Execution time (seconds):",
      round(elapsed, 2),
      "\n"
    )
    
    cat("Raw database integrity: PASS\n")
    cat("Raw database modified: NO\n")
    cat("Exact duplicates removed: NO\n")
    cat("Dates imputed: NO\n")
    cat("Drug names standardized: NO\n")
    cat("Drug roles changed: NO\n")
    cat("Clean database created: YES\n")
    cat("Audit reports exported: YES\n")
    cat("GitHub changes: NONE\n")
    
    cat("\nSTAGE 05 COMPLETED\n")
    
  }
  
  run_cleaning()
  
})
