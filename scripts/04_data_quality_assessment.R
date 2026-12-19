
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 04A: Raw Clinical Data Quality Assessment
# Author: Ruslan Kurmashev
# ============================================================

local({
  
  run_quality_assessment <- function() {
    
    # --------------------------------------------------------
    # 1. Project configuration
    # --------------------------------------------------------
    
    project <- normalizePath(getwd(), winslash = "/")
    
    stopifnot(
      basename(project) == "FDA-Pharmacovigilance"
    )
    
    db_path <- file.path(
      project,
      "database/fda_2026q3.duckdb"
    )
    
    output_dir <- file.path(
      project,
      "output"
    )
    
    stopifnot(
      file.exists(db_path),
      dir.exists(output_dir),
      requireNamespace("DBI", quietly = TRUE),
      requireNamespace("duckdb", quietly = TRUE)
    )
    
    started <- Sys.time()
    
    db_md5_before <- unname(
      tools::md5sum(db_path)
    )
    
    con <- DBI::dbConnect(
      duckdb::duckdb(),
      dbdir = db_path,
      read_only = TRUE
    )
    
    on.exit({
      
      if (!is.null(con)) {
        DBI::dbDisconnect(
          con,
          shutdown = TRUE
        )
      }
      
    }, add = TRUE)
    
    DBI::dbExecute(
      con,
      "SET threads = 2"
    )
    
    query <- function(sql) {
      DBI::dbGetQuery(con, sql)
    }
    
    scalar <- function(sql) {
      as.numeric(query(sql)[[1]][1])
    }
    
    missing_sql <- function(column) {
      paste0(
        "(",
        column,
        " IS NULL OR TRIM(",
        column,
        ") = '')"
      )
    }
    
    valid_sql <- function(column) {
      paste0(
        "NOT ",
        missing_sql(column)
      )
    }
    
    tables <- c(
      "DEMO", "DRUG", "REAC", "OUTC",
      "RPSR", "THER", "INDI"
    )
    
    table_name <- function(domain) {
      paste0("raw_", tolower(domain))
    }
    
    save_result <- function(dat, filename) {
      
      write.csv(
        dat,
        file.path(output_dir, filename),
        row.names = FALSE,
        na = ""
      )
      
    }
    
    cat("\n--- DATA QUALITY ENVIRONMENT ---\n")
    
    print(query(
      "SELECT version() AS duckdb_version"
    ))
    
    cat("Database:", db_path, "\n")
    cat("Access mode: READ ONLY\n")
    
    # --------------------------------------------------------
    # 2. Validate database inventory
    # --------------------------------------------------------
    
    reference <- c(
      DEMO = 421404,
      DRUG = 1582986,
      REAC = 1362203,
      OUTC = 287715,
      RPSR = 10055,
      THER = 334474,
      INDI = 1073897
    )
    
    required_tables <- c(
      paste0("raw_", tolower(tables)),
      "raw_deleted_lines",
      "import_metadata",
      "raw_missing_profile",
      "fda_reference_null_counts"
    )
    
    stopifnot(all(
      required_tables %in% DBI::dbListTables(con)
    ))
    
    observed <- vapply(
      tables,
      function(domain) {
        scalar(paste(
          "SELECT COUNT(*) FROM",
          table_name(domain)
        ))
      },
      numeric(1)
    )
    
    stopifnot(all(
      observed == unname(reference[tables])
    ))
    
    cat("\n--- DATABASE INVENTORY ---\n")
    
    print(
      data.frame(
        Table = tables,
        Rows = observed,
        FDA_Expected = unname(reference[tables]),
        Match = observed == unname(reference[tables])
      ),
      row.names = FALSE
    )
    
    # --------------------------------------------------------
    # 3. Case and report identifiers
    # --------------------------------------------------------
    
    case_summary <- query("
      SELECT
        COUNT(*) AS total_reports,

        COUNT(DISTINCT primaryid)
          AS distinct_primaryid,

        COUNT(DISTINCT caseid)
          AS distinct_caseid,

        COUNT(*) FILTER (
          WHERE primaryid IS NULL
             OR TRIM(primaryid) = ''
        ) AS missing_primaryid,

        COUNT(*) FILTER (
          WHERE caseid IS NULL
             OR TRIM(caseid) = ''
        ) AS missing_caseid,

        COUNT(*) FILTER (
          WHERE caseversion IS NULL
             OR TRIM(caseversion) = ''
        ) AS missing_caseversion,

        COUNT(*) FILTER (
          WHERE caseversion IS NOT NULL
            AND TRIM(caseversion) <> ''
            AND (
              NOT regexp_full_match(
                TRIM(caseversion), '[0-9]+'
              )
              OR TRY_CAST(caseversion AS BIGINT) IS NULL
              OR TRY_CAST(caseversion AS BIGINT) < 1
            )
        ) AS invalid_caseversion

      FROM raw_demo
    ")
    
    cat("\n--- CASE AND REPORT IDENTIFIERS ---\n")
    print(case_summary, row.names = FALSE)
    
    primary_duplicates <- query("
      WITH duplicate_groups AS (

        SELECT primaryid, COUNT(*) AS n

        FROM raw_demo

        WHERE primaryid IS NOT NULL
          AND TRIM(primaryid) <> ''

        GROUP BY primaryid

        HAVING COUNT(*) > 1

      )

      SELECT

        COUNT(*) AS duplicate_primaryid_groups,

        COALESCE(SUM(n), 0)
          AS rows_in_duplicate_groups,

        COALESCE(SUM(n - 1), 0)
          AS excess_primaryid_rows

      FROM duplicate_groups
    ")
    
    cat("\n--- PRIMARYID UNIQUENESS ---\n")
    print(primary_duplicates)
    
    case_versions <- query("
      WITH case_groups AS (

        SELECT

          caseid,

          COUNT(*) AS n_reports,

          COUNT(DISTINCT caseversion)
            AS n_versions,

          MAX(TRY_CAST(caseversion AS BIGINT))
            AS max_version

        FROM raw_demo

        WHERE caseid IS NOT NULL
          AND TRIM(caseid) <> ''

        GROUP BY caseid

      )

      SELECT

        COUNT(*) AS distinct_cases,

        COUNT(*) FILTER (
          WHERE n_reports > 1
        ) AS cases_with_multiple_rows,

        COUNT(*) FILTER (
          WHERE n_versions > 1
        ) AS cases_with_multiple_versions,

        COALESCE(SUM(n_reports - 1), 0)
          AS excess_rows_by_caseid,

        MAX(max_version)
          AS maximum_observed_version

      FROM case_groups
    ")
    
    cat("\n--- CASE VERSION PROFILE ---\n")
    print(case_versions)
    
    version_distribution <- query("
      SELECT
        caseversion,
        COUNT(*) AS reports

      FROM raw_demo

      GROUP BY caseversion

      ORDER BY
        TRY_CAST(caseversion AS BIGINT) NULLS LAST,
        caseversion
    ")
    
    cat("\n--- CASE VERSION DISTRIBUTION ---\n")
    
    print(
      head(version_distribution, 20),
      row.names = FALSE
    )
    
    save_result(
      case_summary,
      "dq_case_identifiers_2026Q3.csv"
    )
    
    save_result(
      primary_duplicates,
      "dq_primaryid_duplicates_2026Q3.csv"
    )
    
    save_result(
      case_versions,
      "dq_case_versions_2026Q3.csv"
    )
    
    save_result(
      version_distribution,
      "dq_version_distribution_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 4. Missing identifiers and exact duplicate records
    # --------------------------------------------------------
    
    quality_results <- vector(
      "list",
      length(tables)
    )
    
    for (i in seq_along(tables)) {
      
      domain <- tables[i]
      tab <- table_name(domain)
      
      cat("\nPROFILING TABLE:", domain, "\n")
      
      identifiers <- query(paste0(
        "SELECT COUNT(*) AS total_rows, ",
        
        "COUNT(*) FILTER (WHERE ",
        missing_sql("primaryid"),
        ") AS missing_primaryid, ",
        
        "COUNT(*) FILTER (WHERE ",
        missing_sql("caseid"),
        ") AS missing_caseid, ",
        
        "COUNT(DISTINCT primaryid) ",
        "AS distinct_primaryid ",
        
        "FROM ", tab
      ))
      
      duplicate_stats <- query(paste0(
        
        "WITH grouped_rows AS (",
        
        "SELECT *, COUNT(*) AS group_size ",
        "FROM ", tab, " GROUP BY ALL ",
        "HAVING COUNT(*) > 1",
        
        ") ",
        
        "SELECT COUNT(*) AS duplicate_groups, ",
        
        "COALESCE(SUM(group_size), 0) ",
        "AS rows_in_duplicate_groups, ",
        
        "COALESCE(SUM(group_size - 1), 0) ",
        "AS excess_identical_rows ",
        
        "FROM grouped_rows"
        
      ))
      
      quality_results[[i]] <- cbind(
        Table = domain,
        identifiers,
        duplicate_stats
      )
      
    }
    
    table_quality <- do.call(
      rbind,
      quality_results
    )
    
    cat("\n--- TABLE QUALITY PROFILE ---\n")
    print(table_quality, row.names = FALSE)
    
    save_result(
      table_quality,
      "dq_table_quality_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 5. Referential integrity with DEMO
    # --------------------------------------------------------
    
    child_tables <- setdiff(
      tables,
      "DEMO"
    )
    
    linkage_results <- lapply(
      child_tables,
      function(domain) {
        
        tab <- table_name(domain)
        
        orphan_rows <- scalar(paste0(
          
          "SELECT COUNT(*) FROM ", tab, " c ",
          
          "WHERE ", valid_sql("c.primaryid"),
          
          " AND NOT EXISTS (",
          
          "SELECT 1 FROM raw_demo d ",
          "WHERE d.primaryid = c.primaryid",
          
          ")"
          
        ))
        
        case_mismatch <- scalar(paste0(
          
          "SELECT COUNT(*) FROM ", tab, " c ",
          
          "WHERE ", valid_sql("c.primaryid"),
          " AND ", valid_sql("c.caseid"),
          
          " AND EXISTS (",
          
          "SELECT 1 FROM raw_demo d ",
          "WHERE d.primaryid = c.primaryid",
          
          ") AND NOT EXISTS (",
          
          "SELECT 1 FROM raw_demo d ",
          "WHERE d.primaryid = c.primaryid ",
          "AND d.caseid = c.caseid",
          
          ")"
          
        ))
        
        data.frame(
          Table = domain,
          Total_Rows = unname(reference[domain]),
          Orphan_PrimaryID_Rows = orphan_rows,
          CaseID_Pair_Mismatches = case_mismatch
        )
        
      }
    )
    
    linkage <- do.call(
      rbind,
      linkage_results
    )
    
    cat("\n--- REFERENTIAL INTEGRITY ---\n")
    print(linkage, row.names = FALSE)
    
    save_result(
      linkage,
      "dq_referential_integrity_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 6. Drug sequence multiplicity
    # --------------------------------------------------------
    
    drug_sequence <- query("
      WITH drug_groups AS (

        SELECT
          primaryid,
          drug_seq,
          COUNT(*) AS n

        FROM raw_drug

        WHERE primaryid IS NOT NULL
          AND TRIM(primaryid) <> ''
          AND drug_seq IS NOT NULL
          AND TRIM(drug_seq) <> ''

        GROUP BY primaryid, drug_seq

      )

      SELECT

        COUNT(*) AS distinct_drug_keys,

        COUNT(*) FILTER (
          WHERE n > 1
        ) AS repeated_drug_key_groups,

        COALESCE(SUM(n) FILTER (
          WHERE n > 1
        ), 0) AS rows_in_repeated_groups,

        MAX(n) AS max_rows_per_drug_key

      FROM drug_groups
    ")
    
    cat("\n--- DRUG SEQUENCE MULTIPLICITY ---\n")
    print(drug_sequence)
    
    cat(
      "Repeated drug keys are not automatically errors.\n"
    )
    
    save_result(
      drug_sequence,
      "dq_drug_sequence_profile_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 7. Therapy and indication drug linkage
    # --------------------------------------------------------
    
    drug_linkage <- do.call(
      rbind,
      lapply(
        c(THER = "dsg_drug_seq",
          INDI = "indi_drug_seq"),
        function(x) {
          NULL
        }
      )
    )
    
    drug_children <- c(
      THER = "dsg_drug_seq",
      INDI = "indi_drug_seq"
    )
    
    drug_linkage <- do.call(
      rbind,
      lapply(
        names(drug_children),
        function(domain) {
          
          tab <- table_name(domain)
          seq_col <- drug_children[[domain]]
          
          missing_key <- scalar(paste0(
            
            "SELECT COUNT(*) FROM ", tab, " c ",
            
            "WHERE ",
            missing_sql("c.primaryid"),
            
            " OR ",
            missing_sql(paste0("c.", seq_col))
            
          ))
          
          unmatched <- scalar(paste0(
            
            "SELECT COUNT(*) FROM ", tab, " c ",
            
            "WHERE ", valid_sql("c.primaryid"),
            
            " AND ",
            valid_sql(paste0("c.", seq_col)),
            
            " AND NOT EXISTS (",
            
            "SELECT 1 FROM raw_drug d ",
            "WHERE d.primaryid = c.primaryid ",
            "AND d.drug_seq = c.", seq_col,
            
            ")"
            
          ))
          
          data.frame(
            Table = domain,
            Total_Rows = unname(reference[domain]),
            Missing_Drug_Link_Key = missing_key,
            Unmatched_Drug_Key_Rows = unmatched
          )
          
        }
      )
    )
    
    cat("\n--- DRUG-LEVEL LINKAGE ---\n")
    print(drug_linkage, row.names = FALSE)
    
    save_result(
      drug_linkage,
      "dq_drug_linkage_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 8. Report completeness
    # --------------------------------------------------------
    
    completeness <- do.call(
      rbind,
      lapply(
        child_tables,
        function(domain) {
          
          tab <- table_name(domain)
          
          without_child <- scalar(paste0(
            
            "SELECT COUNT(*) FROM raw_demo d ",
            
            "WHERE ", valid_sql("d.primaryid"),
            
            " AND NOT EXISTS (",
            
            "SELECT 1 FROM ", tab, " c ",
            "WHERE c.primaryid = d.primaryid",
            
            ")"
            
          ))
          
          eligible_rows <- scalar(paste0(
            
            "SELECT COUNT(*) FROM raw_demo d ",
            "WHERE ", valid_sql("d.primaryid")
            
          ))
          
          data.frame(
            Child_Table = domain,
            DEMO_Rows_With_Valid_ID = eligible_rows,
            DEMO_Rows_With_Child =
              eligible_rows - without_child,
            DEMO_Rows_Without_Child = without_child,
            Coverage_Percent = round(
              100 * (eligible_rows - without_child) /
                eligible_rows,
              4
            )
          )
          
        }
      )
    )
    
    cat("\n--- REPORT COMPLETENESS ---\n")
    print(completeness, row.names = FALSE)
    
    save_result(
      completeness,
      "dq_report_completeness_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 9. Controlled terminology profiling
    # --------------------------------------------------------
    
    terminology_specs <- list(
      
      list(
        table = "DEMO",
        field = "i_f_code",
        allowed = c("I", "F")
      ),
      
      list(
        table = "DEMO",
        field = "sex",
        allowed = c("M", "F", "UNK")
      ),
      
      list(
        table = "DEMO",
        field = "age_cod",
        allowed = c(
          "DEC", "YR", "MON", "WK", "DY", "HR"
        )
      ),
      
      list(
        table = "DEMO",
        field = "age_grp",
        allowed = c("N", "I", "C", "T", "A", "E")
      ),
      
      list(
        table = "DEMO",
        field = "wt_cod",
        allowed = c("KG", "LBS", "GMS")
      ),
      
      list(
        table = "DEMO",
        field = "rept_cod",
        allowed = c(
          "EXP", "PER", "DIR", "5DAY", "30DAY"
        )
      ),
      
      list(
        table = "DEMO",
        field = "occp_cod",
        allowed = c("MD", "PH", "OT", "LW", "CN")
      ),
      
      list(
        table = "DRUG",
        field = "role_cod",
        allowed = c("PS", "SS", "C", "I", "DN")
      ),
      
      list(
        table = "DRUG",
        field = "val_vbm",
        allowed = c("1", "2")
      ),
      
      list(
        table = "DRUG",
        field = "dechal",
        allowed = c("Y", "N", "U", "D")
      ),
      
      list(
        table = "DRUG",
        field = "rechal",
        allowed = c("Y", "N", "U", "D")
      ),
      
      list(
        table = "OUTC",
        field = "outc_cod",
        allowed = c(
          "DE", "LT", "HO", "DS", "CA", "RI", "OT"
        )
      ),
      
      list(
        table = "RPSR",
        field = "rpsr_cod",
        allowed = c(
          "FGN", "SDY", "LIT", "CSM", "HP",
          "UF", "CR", "DT", "OTH"
        )
      ),
      
      list(
        table = "THER",
        field = "dur_cod",
        allowed = c(
          "YR", "MON", "WK", "DAY", "HR", "MIN", "SEC"
        )
      )
      
    )
    
    terminology <- do.call(
      rbind,
      lapply(
        terminology_specs,
        function(spec) {
          
          freq <- query(paste0(
            
            "SELECT ", spec$field, " AS code, ",
            
            "COUNT(*) AS n ",
            
            "FROM ", table_name(spec$table),
            
            " GROUP BY ", spec$field,
            
            " ORDER BY n DESC"
            
          ))
          
          normalized <- toupper(
            trimws(freq$code)
          )
          
          missing <- is.na(normalized) |
            normalized == ""
          
          status <- ifelse(
            missing,
            "MISSING",
            ifelse(
              normalized %in% spec$allowed,
              "DOCUMENTED",
              "REVIEW_UNDOCUMENTED"
            )
          )
          
          data.frame(
            Table = spec$table,
            Variable = spec$field,
            Raw_Code = freq$code,
            Normalized_Code = normalized,
            Rows = as.numeric(freq$n),
            Status = status
          )
          
        }
      )
    )
    
    terminology_summary <- aggregate(
      Rows ~ Table + Variable + Status,
      data = terminology,
      FUN = sum
    )
    
    cat("\n--- CONTROLLED TERMINOLOGY SUMMARY ---\n")
    print(terminology_summary, row.names = FALSE)
    
    undocumented <- terminology[
      terminology$Status == "REVIEW_UNDOCUMENTED",
    ]
    
    cat("\n--- UNDOCUMENTED CODES FOR REVIEW ---\n")
    print(undocumented, row.names = FALSE)
    
    save_result(
      terminology,
      "dq_terminology_frequency_2026Q3.csv"
    )
    
    save_result(
      terminology_summary,
      "dq_terminology_summary_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 10. Date completeness and validity
    # --------------------------------------------------------
    
    date_specs <- list(
      
      DEMO = c(
        "event_dt",
        "mfr_dt",
        "init_fda_dt",
        "fda_dt",
        "rept_dt"
      ),
      
      DRUG = "exp_dt",
      
      THER = c("start_dt", "end_dt")
      
    )
    
    date_results <- list()
    
    k <- 0L
    
    for (domain in names(date_specs)) {
      
      for (field in date_specs[[domain]]) {
        
        k <- k + 1L
        
        sql <- paste0(
          
          "WITH classified AS (",
          
          "SELECT CASE ",
          
          "WHEN ", missing_sql(field),
          
          " THEN 'MISSING' ",
          
          "WHEN regexp_full_match(TRIM(",
          field, "), '[0-9]{8}') ",
          
          "AND TRY_CAST(",
          
          "SUBSTR(TRIM(", field, "), 1, 4) || '-' || ",
          
          "SUBSTR(TRIM(", field, "), 5, 2) || '-' || ",
          
          "SUBSTR(TRIM(", field, "), 7, 2) AS DATE",
          
          ") IS NOT NULL THEN 'FULL_DATE' ",
          
          "WHEN regexp_full_match(TRIM(",
          field, "), '[0-9]{6}') ",
          
          "AND TRY_CAST(",
          
          "SUBSTR(TRIM(", field, "), 1, 4) || '-' || ",
          
          "SUBSTR(TRIM(", field, "), 5, 2) || '-01' ",
          
          "AS DATE) IS NOT NULL ",
          
          "THEN 'YEAR_MONTH' ",
          
          "WHEN regexp_full_match(TRIM(",
          field, "), '[0-9]{4}') ",
          
          "AND TRY_CAST(TRIM(", field,
          
          ") || '-01-01' AS DATE) IS NOT NULL ",
          
          "THEN 'YEAR_ONLY' ",
          
          "ELSE 'REVIEW_INVALID_FORMAT_OR_DATE' ",
          
          "END AS date_status ",
          
          "FROM ", table_name(domain),
          
          ") ",
          
          "SELECT date_status, COUNT(*) AS n ",
          
          "FROM classified GROUP BY date_status"
          
        )
        
        res <- query(sql)
        
        date_results[[k]] <- data.frame(
          Table = domain,
          Variable = field,
          Date_Status = res$date_status,
          Rows = as.numeric(res$n)
        )
        
      }
      
    }
    
    date_profile <- do.call(
      rbind,
      date_results
    )
    
    cat("\n--- DATE QUALITY PROFILE ---\n")
    print(date_profile, row.names = FALSE)
    
    save_result(
      date_profile,
      "dq_date_profile_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 11. Primary suspect drug availability
    # --------------------------------------------------------
    
    suspect_summary <- query("
      WITH report_roles AS (

        SELECT

          primaryid,

          COUNT(*) FILTER (
            WHERE UPPER(TRIM(role_cod)) = 'PS'
          ) AS ps_rows,

          COUNT(*) FILTER (
            WHERE UPPER(TRIM(role_cod)) IN ('PS', 'SS')
          ) AS suspect_rows

        FROM raw_drug

        WHERE primaryid IS NOT NULL
          AND TRIM(primaryid) <> ''

        GROUP BY primaryid

      )

      SELECT

        COUNT(*) AS reports_with_drug_records,

        COUNT(*) FILTER (
          WHERE ps_rows = 0
        ) AS reports_without_ps,

        COUNT(*) FILTER (
          WHERE ps_rows > 1
        ) AS reports_with_multiple_ps_rows,

        COUNT(*) FILTER (
          WHERE suspect_rows = 0
        ) AS reports_without_ps_or_ss

      FROM report_roles
    ")
    
    cat("\n--- PRIMARY SUSPECT PROFILE ---\n")
    print(suspect_summary)
    
    save_result(
      suspect_summary,
      "dq_suspect_drug_profile_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 12. Deleted case file structure
    # --------------------------------------------------------
    
    deleted <- query("
      SELECT line_number, raw_line
      FROM raw_deleted_lines
      ORDER BY line_number
    ")
    
    cleaned_lines <- trimws(
      sub("^\ufeff", "", deleted$raw_line)
    )
    
    blank_lines <- is.na(cleaned_lines) |
      !nzchar(cleaned_lines)
    
    numeric_lines <- !blank_lines &
      grepl("^[0-9]+$", cleaned_lines)
    
    header_lines <- !blank_lines &
      tolower(cleaned_lines) %in% c(
        "caseid",
        "case_id",
        "case id",
        "case number",
        "case_number"
      )
    
    other_lines <- !blank_lines &
      !numeric_lines &
      !header_lines
    
    candidate_ids <- cleaned_lines[numeric_lines]
    
    delete_summary <- data.frame(
      
      Physical_Lines = nrow(deleted),
      
      Blank_Lines = sum(blank_lines),
      
      Recognized_Header_Lines = sum(header_lines),
      
      Numeric_ID_Candidate_Lines =
        sum(numeric_lines),
      
      Unique_Numeric_ID_Candidates =
        length(unique(candidate_ids)),
      
      Repeated_Numeric_ID_Candidates =
        sum(duplicated(candidate_ids)),
      
      Other_Format_Lines =
        sum(other_lines)
      
    )
    
    cat("\n--- DELETED CASE FILE STRUCTURE ---\n")
    print(delete_summary, row.names = FALSE)
    
    cat(
      "Recognized header:",
      paste(
        unique(cleaned_lines[header_lines]),
        collapse = ", "
      ),
      "\n"
    )
    
    if (any(other_lines)) {
      
      # Show structure without displaying identifiers.
      
      patterns <- gsub(
        "[0-9]",
        "9",
        cleaned_lines[other_lines]
      )
      
      patterns <- gsub(
        "[A-Za-z]",
        "A",
        patterns
      )
      
      cat("\nOther line format patterns:\n")
      
      print(
        head(
          sort(table(patterns), decreasing = TRUE),
          10
        )
      )
      
    }
    
    save_result(
      delete_summary,
      "dq_deleted_file_structure_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 13. Missing data overview
    # --------------------------------------------------------
    
    missing_profile <- query("
      SELECT *
      FROM raw_missing_profile

      ORDER BY Missing_Percent DESC
    ")
    
    cat("\n--- TOP 15 MISSING FIELDS ---\n")
    
    print(
      head(missing_profile, 15),
      row.names = FALSE
    )
    
    # --------------------------------------------------------
    # 14. Consolidated DQ assessment
    # --------------------------------------------------------
    
    assessment <- data.frame(
      
      Rule_ID = sprintf("QC-%02d", 1:15),
      
      Check = c(
        
        "Missing DEMO primaryid",
        
        "Duplicate DEMO primaryid groups",
        
        "Missing DEMO caseid",
        
        "Missing DEMO caseversion",
        
        "Invalid DEMO caseversion",
        
        "Cases with multiple observed versions",
        
        "Missing primaryid in child tables",
        
        "Child rows without DEMO primaryid",
        
        "Child caseid pair mismatches",
        
        "Repeated drug sequence groups",
        
        "Drug-child rows with missing link key",
        
        "Drug-child rows with unmatched drug key",
        
        "Excess identical rows across tables",
        
        "Undocumented terminology values (rows)",
        
        "Invalid or unsupported date values"
        
      ),
      
      Findings = c(
        
        as.numeric(case_summary$missing_primaryid),
        
        as.numeric(
          primary_duplicates$duplicate_primaryid_groups
        ),
        
        as.numeric(case_summary$missing_caseid),
        
        as.numeric(case_summary$missing_caseversion),
        
        as.numeric(case_summary$invalid_caseversion),
        
        as.numeric(
          case_versions$cases_with_multiple_versions
        ),
        
        sum(as.numeric(
          table_quality$missing_primaryid[
            table_quality$Table != "DEMO"
          ]
        )),
        
        sum(linkage$Orphan_PrimaryID_Rows),
        
        sum(linkage$CaseID_Pair_Mismatches),
        
        as.numeric(
          drug_sequence$repeated_drug_key_groups
        ),
        
        sum(drug_linkage$Missing_Drug_Link_Key),
        
        sum(drug_linkage$Unmatched_Drug_Key_Rows),
        
        sum(as.numeric(
          table_quality$excess_identical_rows
        )),
        
        sum(undocumented$Rows),
        
        sum(date_profile$Rows[
          date_profile$Date_Status ==
            "REVIEW_INVALID_FORMAT_OR_DATE"
        ])
        
      ),
      
      Classification = c(
        
        "KEY_INTEGRITY",
        
        "KEY_INTEGRITY",
        
        "KEY_INTEGRITY",
        
        "KEY_INTEGRITY",
        
        "FORMAT",
        
        "VERSION_PROFILE",
        
        "KEY_INTEGRITY",
        
        "REFERENTIAL_INTEGRITY",
        
        "REFERENTIAL_INTEGRITY",
        
        "EXPECTED_MULTIPLICITY",
        
        "LINKAGE_REVIEW",
        
        "LINKAGE_REVIEW",
        
        "DUPLICATE_REVIEW",
        
        "TERMINOLOGY_REVIEW",
        
        "DATE_REVIEW"
        
      )
      
    )
    
    assessment$Status <- ifelse(
      
      assessment$Classification %in% c(
        "VERSION_PROFILE",
        "EXPECTED_MULTIPLICITY"
      ),
      
      "INFORMATIONAL",
      
      ifelse(
        assessment$Findings == 0,
        "PASS",
        "REVIEW"
      )
      
    )
    
    cat("\n--- CONSOLIDATED DATA QUALITY ASSESSMENT ---\n")
    print(assessment, row.names = FALSE)
    
    save_result(
      assessment,
      "dq_assessment_summary_2026Q3.csv"
    )
    
    # --------------------------------------------------------
    # 15. Close database and verify integrity
    # --------------------------------------------------------
    
    DBI::dbDisconnect(
      con,
      shutdown = TRUE
    )
    
    con <- NULL
    
    db_md5_after <- unname(
      tools::md5sum(db_path)
    )
    
    db_unchanged <- identical(
      db_md5_before,
      db_md5_after
    )
    
    stopifnot(db_unchanged)
    
    elapsed <- as.numeric(
      difftime(
        Sys.time(),
        started,
        units = "secs"
      )
    )
    
    # --------------------------------------------------------
    # 16. Final summary
    # --------------------------------------------------------
    
    cat("\n============================================================\n")
    cat("FDA DATA QUALITY ASSESSMENT SUMMARY\n")
    cat("============================================================\n")
    
    cat("Period: 2026Q3\n")
    cat("Total clinical rows:", sum(observed), "\n")
    
    cat(
      "DEMO report rows:",
      as.numeric(case_summary$total_reports), "\n"
    )
    
    cat(
      "Distinct PRIMARYID:",
      as.numeric(case_summary$distinct_primaryid), "\n"
    )
    
    cat(
      "Distinct CASEID:",
      as.numeric(case_summary$distinct_caseid), "\n"
    )
    
    cat(
      "Cases with multiple observed versions:",
      as.numeric(
        case_versions$cases_with_multiple_versions
      ),
      "\n"
    )
    
    cat(
      "Orphan child rows:",
      sum(linkage$Orphan_PrimaryID_Rows), "\n"
    )
    
    cat(
      "Case ID pair mismatches:",
      sum(linkage$CaseID_Pair_Mismatches), "\n"
    )
    
    cat(
      "Unmatched drug linkage rows:",
      sum(drug_linkage$Unmatched_Drug_Key_Rows), "\n"
    )
    
    cat(
      "Repeated drug sequence groups:",
      as.numeric(
        drug_sequence$repeated_drug_key_groups
      ),
      "\n"
    )
    
    cat(
      "Excess identical rows:",
      sum(as.numeric(
        table_quality$excess_identical_rows
      )),
      "\n"
    )
    
    cat(
      "Deleted ID candidates:",
      length(unique(candidate_ids)), "\n"
    )
    
    cat("DQ checks:", nrow(assessment), "\n")
    
    cat(
      "PASS:",
      sum(assessment$Status == "PASS"), "\n"
    )
    
    cat(
      "REVIEW:",
      sum(assessment$Status == "REVIEW"), "\n"
    )
    
    cat(
      "INFORMATIONAL:",
      sum(assessment$Status == "INFORMATIONAL"), "\n"
    )
    
    cat(
      "Execution time (seconds):",
      round(elapsed, 2), "\n"
    )
    
    cat("Database integrity:", db_unchanged, "\n")
    cat("Database modified: NO\n")
    cat("Records deleted: NO\n")
    cat("Dates imputed: NO\n")
    cat("Drug names modified: NO\n")
    cat("Quality reports exported: YES\n")
    cat("GitHub changes: NONE\n")
    
    cat("\nSTAGE 04A COMPLETED\n")
    
  }
  
  run_quality_assessment()
  
})
