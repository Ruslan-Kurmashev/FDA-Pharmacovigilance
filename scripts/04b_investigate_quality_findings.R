
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 04B: Investigation of Data Quality Findings
# Author: Ruslan Kurmashev
# ============================================================

local({
  
  run_investigation <- function() {
    
    # --------------------------------------------------------
    # 1. Environment
    # --------------------------------------------------------
    
    project <- normalizePath(getwd(), winslash = "/")
    
    stopifnot(
      basename(project) == "FDA-Pharmacovigilance"
    )
    
    db_path <- file.path(
      project,
      "database/fda_2026q3.duckdb"
    )
    
    output_dir <- file.path(project, "output")
    
    stopifnot(
      file.exists(db_path),
      dir.exists(output_dir)
    )
    
    md5_before <- unname(tools::md5sum(db_path))
    
    stopifnot(!is.na(md5_before))
    
    con <- DBI::dbConnect(
      duckdb::duckdb(),
      dbdir = db_path,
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
    
    export <- function(dat, filename) {
      
      write.csv(
        dat,
        file.path(output_dir, filename),
        row.names = FALSE,
        na = ""
      )
      
    }
    
    DBI::dbExecute(con, "SET threads = 2")
    
    cat("\n--- INVESTIGATION ENVIRONMENT ---\n")
    cat("Period: 2026Q3\n")
    cat("Database access: READ ONLY\n")
    
    # --------------------------------------------------------
    # 2. Validate deleted-case file structure
    # --------------------------------------------------------
    
    deleted_structure <- query("
      SELECT

        COUNT(*) AS physical_lines,

        COUNT(*) FILTER (
          WHERE raw_line IS NULL
             OR TRIM(raw_line) = ''
        ) AS blank_lines,

        COUNT(*) FILTER (
          WHERE regexp_full_match(
            TRIM(raw_line), '[0-9]+'
          )
        ) AS numeric_lines,

        COUNT(DISTINCT TRIM(raw_line)) FILTER (
          WHERE regexp_full_match(
            TRIM(raw_line), '[0-9]+'
          )
        ) AS unique_numeric_ids

      FROM raw_deleted_lines
    ")
    
    cat("\n--- DELETE FILE VALIDATION ---\n")
    print(deleted_structure, row.names = FALSE)
    
    stopifnot(
      
      deleted_structure$physical_lines ==
        deleted_structure$blank_lines +
        deleted_structure$numeric_lines,
      
      deleted_structure$numeric_lines ==
        deleted_structure$unique_numeric_ids
      
    )
    
    deleted_cte <- "
      deleted_ids AS (

        SELECT DISTINCT
          TRIM(raw_line) AS caseid

        FROM raw_deleted_lines

        WHERE regexp_full_match(
          TRIM(raw_line), '[0-9]+'
        )

      )
    "
    
    # --------------------------------------------------------
    # 3. Deleted-case overlap
    # --------------------------------------------------------
    
    deleted_overlap <- query(paste0(
      
      "WITH ", deleted_cte, "

      SELECT

        (SELECT COUNT(*) FROM deleted_ids)
          AS listed_deleted_cases,

        COUNT(DISTINCT d.caseid)
          AS deleted_cases_present_in_demo,

        COUNT(d.primaryid)
          AS demo_reports_matching_delete,

        (SELECT COUNT(*) FROM deleted_ids)
          - COUNT(DISTINCT d.caseid)
          AS deleted_cases_not_in_demo

      FROM deleted_ids x

      LEFT JOIN raw_demo d
        ON x.caseid = d.caseid

      "
      
    ))
    
    cat("\n--- DELETED CASE OVERLAP ---\n")
    print(deleted_overlap, row.names = FALSE)
    
    export(
      deleted_overlap,
      "dq_deleted_case_overlap_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 4. Deleted-case records across tables
    # --------------------------------------------------------
    
    domains <- c(
      "DEMO", "DRUG", "REAC", "OUTC",
      "RPSR", "THER", "INDI"
    )
    
    deleted_by_table <- do.call(
      
      rbind,
      
      lapply(domains, function(domain) {
        
        tab <- paste0("raw_", tolower(domain))
        
        result <- query(paste0(
          
          "WITH ", deleted_cte, "

          SELECT

            COUNT(*) AS affected_rows,

            COUNT(DISTINCT t.primaryid)
              AS affected_primaryids,

            COUNT(DISTINCT t.caseid)
              AS affected_caseids

          FROM ", tab, " t

          INNER JOIN deleted_ids d
            ON t.caseid = d.caseid

          "
          
        ))
        
        cbind(Table = domain, result)
        
      })
      
    )
    
    cat("\n--- DELETE MATCHES BY TABLE ---\n")
    print(deleted_by_table, row.names = FALSE)
    
    export(
      deleted_by_table,
      "dq_deleted_records_by_table_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 5. Investigate orphan records
    # --------------------------------------------------------
    
    child_domains <- setdiff(domains, "DEMO")
    
    orphan_sql <- paste(
      
      vapply(child_domains, function(domain) {
        
        tab <- paste0("raw_", tolower(domain))
        
        paste0(
          
          "SELECT '", domain, "' AS domain, ",
          "c.primaryid, c.caseid ",
          "FROM ", tab, " c ",
          
          "WHERE c.primaryid IS NOT NULL ",
          "AND TRIM(c.primaryid) <> '' ",
          
          "AND NOT EXISTS (",
          
          "SELECT 1 FROM raw_demo d ",
          "WHERE d.primaryid = c.primaryid",
          
          ")"
          
        )
        
      }, character(1)),
      
      collapse = " UNION ALL "
      
    )
    
    orphan_summary <- query(paste0(
      
      "WITH ", deleted_cte, ",

      orphan_records AS (", orphan_sql, "),

      demo_caseids AS (

        SELECT DISTINCT caseid
        FROM raw_demo

      )

      SELECT

        o.domain AS domain,

        COUNT(*) AS orphan_rows,

        COUNT(DISTINCT o.primaryid)
          AS orphan_primaryids,

        COUNT(DISTINCT o.caseid)
          AS orphan_caseids,

        COUNT(*) FILTER (
          WHERE x.caseid IS NOT NULL
        ) AS matching_delete_list,

        COUNT(*) FILTER (
          WHERE d.caseid IS NOT NULL
        ) AS case_exists_under_other_primaryid,

        COUNT(*) FILTER (
          WHERE x.caseid IS NULL
            AND d.caseid IS NULL
        ) AS unexplained_orphan_rows

      FROM orphan_records o

      LEFT JOIN deleted_ids x
        ON o.caseid = x.caseid

      LEFT JOIN demo_caseids d
        ON o.caseid = d.caseid

      GROUP BY o.domain

      ORDER BY o.domain

      "
      
    ))
    
    cat("\n--- ORPHAN RECORD INVESTIGATION ---\n")
    print(orphan_summary, row.names = FALSE)
    
    export(
      orphan_summary,
      "dq_orphan_investigation_2026Q3.csv"
    )
    
    orphan_total <- query(paste0(
      
      "WITH orphan_records AS (",
      orphan_sql,
      ")

      SELECT

        COUNT(*) AS total_orphan_rows,

        COUNT(DISTINCT primaryid)
          AS distinct_orphan_primaryids,

        COUNT(DISTINCT caseid)
          AS distinct_orphan_caseids

      FROM orphan_records"
      
    ))
    
    cat("\n--- UNIQUE ORPHAN IDENTIFIERS ---\n")
    print(orphan_total, row.names = FALSE)
    
    export(
      orphan_total,
      "dq_orphan_totals_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 6. Investigate repeated case versions
    # --------------------------------------------------------
    
    version_review <- query(paste0(
      
      "WITH ", deleted_cte, ",

      repeated_cases AS (

        SELECT caseid

        FROM raw_demo

        GROUP BY caseid

        HAVING COUNT(*) > 1

      )

      SELECT

        COUNT(*) AS report_rows,

        COUNT(DISTINCT d.caseid)
          AS repeated_cases,

        MIN(TRY_CAST(d.caseversion AS BIGINT))
          AS minimum_version,

        MAX(TRY_CAST(d.caseversion AS BIGINT))
          AS maximum_version,

        MIN(d.fda_dt) AS earliest_fda_date,

        MAX(d.fda_dt) AS latest_fda_date,

        COUNT(*) FILTER (
          WHERE x.caseid IS NOT NULL
        ) AS rows_matching_delete

      FROM raw_demo d

      INNER JOIN repeated_cases r
        ON d.caseid = r.caseid

      LEFT JOIN deleted_ids x
        ON d.caseid = x.caseid

      "
      
    ))
    
    cat("\n--- REPEATED CASE VERSION REVIEW ---\n")
    print(version_review, row.names = FALSE)
    
    export(
      version_review,
      "dq_repeated_case_review_2026Q3.csv"
    )
    
    # Check whether the same case/version combination
    # is represented by more than one report.
    
    version_ties <- query("
      WITH grouped_versions AS (

        SELECT

          caseid,

          TRY_CAST(caseversion AS BIGINT)
            AS caseversion_numeric,

          COUNT(*) AS n

        FROM raw_demo

        GROUP BY ALL

        HAVING COUNT(*) > 1

      )

      SELECT

        COUNT(*) AS repeated_case_version_groups,

        COALESCE(SUM(n - 1), 0)
          AS excess_case_version_rows

      FROM grouped_versions
    ")
    
    cat("\n--- CASE VERSION TIES ---\n")
    print(version_ties, row.names = FALSE)
    
    export(
      version_ties,
      "dq_case_version_ties_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 7. Distinguish drug rows from drug sequence keys
    # --------------------------------------------------------
    
    suspect_review <- query("
      WITH drug_profiles AS (

        SELECT

          primaryid,

          COUNT(*) FILTER (
            WHERE UPPER(TRIM(role_cod)) = 'PS'
          ) AS ps_rows,

          COUNT(DISTINCT drug_seq) FILTER (
            WHERE UPPER(TRIM(role_cod)) = 'PS'
              AND drug_seq IS NOT NULL
              AND TRIM(drug_seq) <> ''
          ) AS ps_drug_sequences,

          COUNT(DISTINCT drug_seq) FILTER (
            WHERE UPPER(TRIM(role_cod))
              IN ('PS', 'SS')
              AND drug_seq IS NOT NULL
              AND TRIM(drug_seq) <> ''
          ) AS ps_ss_drug_sequences,

          COUNT(*) FILTER (
            WHERE UPPER(TRIM(role_cod)) = 'PS'
              AND (
                drug_seq IS NULL
                OR TRIM(drug_seq) = ''
              )
          ) AS ps_missing_sequence_rows

        FROM raw_drug

        GROUP BY primaryid

      )

      SELECT

        COUNT(*) AS demo_reports,

        COUNT(*) FILTER (
          WHERE COALESCE(p.ps_rows, 0) = 0
        ) AS reports_without_ps,

        COUNT(*) FILTER (
          WHERE p.ps_rows > 1
        ) AS reports_with_multiple_ps_rows,

        COUNT(*) FILTER (
          WHERE p.ps_drug_sequences > 1
        ) AS reports_with_multiple_ps_sequences,

        COUNT(*) FILTER (
          WHERE p.ps_rows > 1
            AND p.ps_drug_sequences = 1
            AND p.ps_missing_sequence_rows = 0
        ) AS multiple_ps_rows_one_sequence,

        COUNT(*) FILTER (
          WHERE COALESCE(
            p.ps_ss_drug_sequences, 0
          ) = 0
        ) AS reports_without_ps_ss_sequence,

        COALESCE(
          SUM(p.ps_missing_sequence_rows), 0
        ) AS ps_rows_missing_drug_sequence

      FROM raw_demo d

      LEFT JOIN drug_profiles p
        ON d.primaryid = p.primaryid
    ")
    
    cat("\n--- PRIMARY SUSPECT DRUG REVIEW ---\n")
    print(suspect_review, row.names = FALSE)
    
    export(
      suspect_review,
      "dq_primary_suspect_review_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 8. Resolve OCCP_COD reference discrepancy
    # --------------------------------------------------------
    
    hp_observed <- query("
      SELECT COUNT(*) AS n

      FROM raw_demo

      WHERE UPPER(TRIM(occp_cod)) = 'HP'
    ")
    
    hp_fda_expected <- 87730
    
    hp_actual <- as.numeric(hp_observed$n)
    
    hp_match <- hp_actual == hp_fda_expected
    
    terminology_review <- data.frame(
      
      Table = "DEMO",
      
      Variable = "occp_cod",
      
      Code = "HP",
      
      FDA_Expected = hp_fda_expected,
      
      Observed = hp_actual,
      
      Difference = hp_actual - hp_fda_expected,
      
      Match = hp_match,
      
      Technical_Specification = "ASC_NTS.pdf, page 5",
      
      Quarterly_Reference = "DEMO26Q3.pdf, page 3",
      
      Decision = if (hp_match) {
        
        "Accept HP for 2026Q3; preserve original code"
        
      } else {
        
        "Further investigation required"
        
      },
      
      stringsAsFactors = FALSE
      
    )
    
    cat("\n--- OCCP_COD RECONCILIATION ---\n")
    print(terminology_review, row.names = FALSE)
    
    export(
      terminology_review,
      "dq_occupation_code_review_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 9. Generate reviewed terminology report
    # --------------------------------------------------------
    
    original_terminology <- read.csv(
      
      file.path(
        output_dir,
        "dq_terminology_frequency_2026Q3.csv"
      ),
      
      stringsAsFactors = FALSE
      
    )
    
    revised_terminology <- original_terminology
    
    hp_rows <- with(
      
      revised_terminology,
      
      Table == "DEMO" &
        Variable == "occp_cod" &
        !is.na(Normalized_Code) &
        Normalized_Code == "HP"
      
    )
    
    stopifnot(
      sum(hp_rows) == 1L,
      sum(revised_terminology$Rows[hp_rows]) ==
        hp_actual
    )
    
    if (hp_match) {
      
      revised_terminology$Status[hp_rows] <-
        "ACCEPTED_QUARTERLY_REFERENCE"
      
    }
    
    remaining_undocumented <- sum(
      
      revised_terminology$Rows[
        revised_terminology$Status ==
          "REVIEW_UNDOCUMENTED"
      ],
      
      na.rm = TRUE
      
    )
    
    export(
      revised_terminology,
      "dq_terminology_reviewed_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 10. Update assessment without overwriting original
    # --------------------------------------------------------
    
    original_assessment <- read.csv(
      
      file.path(
        output_dir,
        "dq_assessment_summary_2026Q3.csv"
      ),
      
      stringsAsFactors = FALSE
      
    )
    
    reviewed_assessment <- original_assessment
    
    qc14 <- reviewed_assessment$Rule_ID == "QC-14"
    
    stopifnot(sum(qc14) == 1L)
    
    reviewed_assessment$Findings[qc14] <-
      remaining_undocumented
    
    reviewed_assessment$Status[qc14] <-
      ifelse(
        remaining_undocumented == 0,
        "PASS",
        "REVIEW"
      )
    
    reviewed_assessment$Review_Notes <- ""
    
    reviewed_assessment$Review_Notes[qc14] <-
      paste(
        "HP evaluated against the official",
        "2026Q3 demographic frequency report;",
        "original values retained."
      )
    
    cat("\n--- REVIEWED QUALITY ASSESSMENT ---\n")
    print(reviewed_assessment, row.names = FALSE)
    
    export(
      reviewed_assessment,
      "dq_assessment_reviewed_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 11. Verify database integrity
    # --------------------------------------------------------
    
    DBI::dbDisconnect(con, shutdown = TRUE)
    
    con <- NULL
    
    md5_after <- unname(tools::md5sum(db_path))
    
    stopifnot(
      identical(md5_before, md5_after)
    )
    
    # --------------------------------------------------------
    # 12. Final summary
    # --------------------------------------------------------
    
    cat("\n============================================================\n")
    cat("FDA DATA QUALITY INVESTIGATION SUMMARY\n")
    cat("============================================================\n")
    
    cat(
      "Deleted case identifiers:",
      deleted_structure$unique_numeric_ids,
      "\n"
    )
    
    cat(
      "Deleted cases present in DEMO:",
      deleted_overlap$deleted_cases_present_in_demo,
      "\n"
    )
    
    cat(
      "DEMO reports matching DELETE:",
      deleted_overlap$demo_reports_matching_delete,
      "\n"
    )
    
    cat(
      "Total orphan rows:",
      orphan_total$total_orphan_rows,
      "\n"
    )
    
    cat(
      "Distinct orphan PRIMARYID:",
      orphan_total$distinct_orphan_primaryids,
      "\n"
    )
    
    cat(
      "Orphan rows matching DELETE:",
      sum(as.numeric(
        orphan_summary$matching_delete_list
      )),
      "\n"
    )
    
    cat(
      "Case version ties:",
      version_ties$repeated_case_version_groups,
      "\n"
    )
    
    cat(
      "Reports with multiple PS sequences:",
      suspect_review$reports_with_multiple_ps_sequences,
      "\n"
    )
    
    cat(
      "Multiple PS rows but one sequence:",
      suspect_review$multiple_ps_rows_one_sequence,
      "\n"
    )
    
    cat("HP reference match:", hp_match, "\n")
    
    cat(
      "Remaining undocumented code counts:",
      remaining_undocumented,
      "\n"
    )
    
    cat(
      "PASS:",
      sum(reviewed_assessment$Status == "PASS"),
      "\n"
    )
    
    cat(
      "REVIEW:",
      sum(reviewed_assessment$Status == "REVIEW"),
      "\n"
    )
    
    cat(
      "INFORMATIONAL:",
      sum(
        reviewed_assessment$Status ==
          "INFORMATIONAL"
      ),
      "\n"
    )
    
    cat("Original audit preserved: YES\n")
    cat("Database integrity: PASS\n")
    cat("Database modified: NO\n")
    cat("Records deleted: NO\n")
    cat("GitHub changes: NONE\n")
    
    cat("\nSTAGE 04B COMPLETED\n")
    
  }
  
  run_investigation()
  
})
