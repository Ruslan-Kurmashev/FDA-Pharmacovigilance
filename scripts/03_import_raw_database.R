
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 03: Raw Database Creation and Import
# Author: Ruslan Kurmashev
# ============================================================

local({
  
  run_import <- function() {
    
    # --------------------------------------------------------
    # 1. Project configuration
    # --------------------------------------------------------
    
    project <- normalizePath(getwd(), winslash = "/")
    
    stopifnot(
      basename(project) == "FDA-Pharmacovigilance"
    )
    
    packages <- c("DBI", "duckdb", "readr")
    
    stopifnot(all(vapply(
      packages,
      requireNamespace,
      logical(1),
      quietly = TRUE
    )))
    
    period <- "2026Q3"
    
    extract_dir <- file.path(
      project, "data/extracted", period
    )
    
    db_path <- file.path(
      project, "database", "fda_2026q3.duckdb"
    )
    
    stopifnot(dir.exists(extract_dir))
    
    if (file.exists(db_path)) {
      stop(
        "Database already exists. ",
        "No existing database will be overwritten."
      )
    }
    
    # --------------------------------------------------------
    # 2. FDA reference counts
    # --------------------------------------------------------
    
    reference <- data.frame(
      Table = c(
        "DEMO", "DRUG", "REAC", "OUTC",
        "RPSR", "THER", "INDI"
      ),
      Expected_Rows = c(
        421404,
        1582986,
        1362203,
        287715,
        10055,
        334474,
        1073897
      ),
      Expected_Columns = c(
        25, 20, 4, 3, 3, 7, 4
      ),
      stringsAsFactors = FALSE
    )
    
    reference$Source <- paste0(
      reference$Table, "26Q3.pdf"
    )
    
    cat("\n--- FDA REFERENCE COUNTS ---\n")
    
    print(reference, row.names = FALSE)
    
    # --------------------------------------------------------
    # 3. Load previous inventory and schema
    # --------------------------------------------------------
    
    inventory <- read.csv(
      file.path(
        project,
        "logs/extracted_file_inventory_2026Q3.csv"
      ),
      colClasses = "character"
    )
    
    schema <- read.csv(
      file.path(
        project,
        "output/fda_schema_2026Q3.csv"
      ),
      colClasses = "character"
    )
    
    files <- file.path(
      "ASCII",
      paste0(reference$Table, "26Q3.txt")
    )
    
    delete_file <- "Deleted/DELETE26Q3.txt"
    
    required_files <- c(files, delete_file)
    
    file_paths <- file.path(
      extract_dir, required_files
    )
    
    stopifnot(all(file.exists(file_paths)))
    
    inventory_index <- match(
      required_files, inventory$File
    )
    
    stopifnot(!anyNA(inventory_index))
    
    current_md5 <- unname(
      tools::md5sum(file_paths)
    )
    
    expected_md5 <- inventory$MD5[
      inventory_index
    ]
    
    stopifnot(
      !anyNA(current_md5),
      identical(current_md5, expected_md5)
    )
    
    cat("\n--- SOURCE INTEGRITY ---\n")
    cat("MD5 verification: PASS\n")
    cat("Source files verified:", length(file_paths), "\n")
    
    # --------------------------------------------------------
    # 4. Create temporary database
    # --------------------------------------------------------
    
    temp_db <- tempfile(
      pattern = "fda_import_",
      tmpdir = dirname(db_path),
      fileext = ".duckdb"
    )
    
    con <- NULL
    
    on.exit({
      
      if (!is.null(con)) {
        try(
          DBI::dbDisconnect(
            con, shutdown = TRUE
          ),
          silent = TRUE
        )
      }
      
      unlink(c(temp_db, paste0(temp_db, ".wal")))
      
    }, add = TRUE)
    
    con <- DBI::dbConnect(
      duckdb::duckdb(),
      dbdir = temp_db
    )
    
    DBI::dbExecute(
      con, "SET threads = 2"
    )
    
    cat("\n--- DUCKDB ENVIRONMENT ---\n")
    
    print(DBI::dbGetQuery(
      con, "SELECT version() AS version"
    ))
    
    # --------------------------------------------------------
    # 5. Import each FDA table
    # --------------------------------------------------------
    
    import_results <- vector(
      "list", nrow(reference)
    )
    
    missing_results <- vector(
      "list", nrow(reference)
    )
    
    for (i in seq_len(nrow(reference))) {
      
      domain <- reference$Table[i]
      
      path <- file.path(
        extract_dir, files[i]
      )
      
      table_name <- paste0(
        "raw_", tolower(domain)
      )
      
      cat("\n============================================\n")
      cat("IMPORTING:", domain, "\n")
      cat("============================================\n")
      
      started <- Sys.time()
      
      # FDA ASCII format uses the dollar delimiter.
      # Preserve identifiers and partial dates as text.
      # Interpret empty fields as missing values.
      
      dat <- readr::read_delim(
        file = path,
        delim = "$",
        quote = "",
        escape_double = FALSE,
        escape_backslash = FALSE,
        col_names = TRUE,
        col_types = readr::cols(
          .default = readr::col_character()
        ),
        na = "",
        trim_ws = FALSE,
        skip_empty_rows = FALSE,
        name_repair = "minimal",
        locale = readr::locale(
          encoding = "UTF-8"
        ),
        num_threads = 2,
        progress = FALSE,
        show_col_types = FALSE,
        lazy = FALSE
      )
      
      parse_problems <- nrow(
        readr::problems(dat)
      )
      
      cat("Parsing problems:", parse_problems, "\n")
      
      if (parse_problems > 0L) {
        stop(
          "Parsing problems detected in ",
          domain,
          ". Import stopped without discarding rows."
        )
      }
      
      expected_names <- schema$Variable[
        schema$Table == domain
      ]
      
      stopifnot(
        identical(names(dat), expected_names),
        ncol(dat) == reference$Expected_Columns[i],
        all(vapply(
          dat, is.character, logical(1)
        ))
      )
      
      imported_rows <- nrow(dat)
      
      # Preserve raw missingness statistics.
      
      missing_counts <- vapply(
        dat,
        function(x) as.numeric(sum(is.na(x))),
        numeric(1)
      )
      
      missing_results[[i]] <- data.frame(
        Table = domain,
        Variable = names(dat),
        Rows = imported_rows,
        Missing_Count = unname(missing_counts),
        Missing_Percent = if (imported_rows > 0) {
          round(
            unname(missing_counts) /
              imported_rows * 100,
            4
          )
        } else {
          NA_real_
        }
      )
      
      # Write all columns into DuckDB.
      
      DBI::dbWriteTable(
        con,
        table_name,
        as.data.frame(dat),
        overwrite = FALSE,
        row.names = FALSE
      )
      
      db_rows <- as.numeric(
        DBI::dbGetQuery(
          con,
          paste0(
            "SELECT COUNT(*) AS n FROM ",
            table_name
          )
        )$n
      )
      
      db_schema <- DBI::dbGetQuery(
        con,
        paste("DESCRIBE", table_name)
      )
      
      stopifnot(
        db_rows == imported_rows,
        identical(
          db_schema$column_name,
          expected_names
        ),
        all(
          db_schema$column_type == "VARCHAR"
        )
      )
      
      row_match <- db_rows ==
        reference$Expected_Rows[i]
      
      elapsed <- as.numeric(
        difftime(
          Sys.time(),
          started,
          units = "secs"
        )
      )
      
      import_results[[i]] <- data.frame(
        Table = domain,
        Database_Table = table_name,
        FDA_Expected_Rows =
          reference$Expected_Rows[i],
        Imported_Rows = imported_rows,
        Database_Rows = db_rows,
        Difference = db_rows -
          reference$Expected_Rows[i],
        Columns = ncol(dat),
        Parse_Problems = parse_problems,
        All_VARCHAR = TRUE,
        FDA_Count_Match = row_match,
        Import_Seconds = round(elapsed, 2)
      )
      
      cat(
        "Expected FDA rows:",
        reference$Expected_Rows[i], "\n"
      )
      
      cat("Imported rows:", imported_rows, "\n")
      cat("DuckDB rows:", db_rows, "\n")
      cat("Columns:", ncol(dat), "\n")
      cat("FDA count match:", row_match, "\n")
      cat("All columns VARCHAR: TRUE\n")
      
      rm(dat)
      invisible(gc())
      
    }
    
    # --------------------------------------------------------
    # 6. Preserve deleted-case file
    # --------------------------------------------------------
    
    deletion_lines <- readLines(
      file.path(extract_dir, delete_file),
      warn = FALSE,
      encoding = "UTF-8"
    )
    
    stopifnot(length(deletion_lines) > 0L)
    
    deletion_raw <- data.frame(
      line_number = seq_along(deletion_lines),
      raw_line = deletion_lines,
      stringsAsFactors = FALSE
    )
    
    DBI::dbWriteTable(
      con,
      "raw_deleted_lines",
      deletion_raw,
      overwrite = FALSE,
      row.names = FALSE
    )
    
    deleted_line_count <- as.numeric(
      DBI::dbGetQuery(
        con,
        "SELECT COUNT(*) AS n FROM raw_deleted_lines"
      )$n
    )
    
    stopifnot(
      deleted_line_count == length(deletion_lines)
    )
    
    cat("\n--- DELETE FILE INSPECTION ---\n")
    
    cat(
      "Physical text lines:",
      deleted_line_count, "\n"
    )
    
    cat(
      "Blank lines:",
      sum(!nzchar(trimws(deletion_lines))), "\n"
    )
    
    cat(
      "First line contains only digits:",
      grepl(
        "^[0-9]+$",
        trimws(deletion_lines[1])
      ),
      "\n"
    )
    
    cat("Deleted cases excluded: NOT YET\n")
    
    # --------------------------------------------------------
    # 7. Build reconciliation reports
    # --------------------------------------------------------
    
    reconciliation <- do.call(
      rbind, import_results
    )
    
    missing_profile <- do.call(
      rbind, missing_results
    )
    
    cat("\n--- IMPORT RECONCILIATION ---\n")
    
    print(
      reconciliation,
      row.names = FALSE
    )
    
    write.csv(
      reconciliation,
      file.path(
        project,
        "output/fda_import_reconciliation_2026Q3.csv"
      ),
      row.names = FALSE
    )
    
    write.csv(
      missing_profile,
      file.path(
        project,
        "output/fda_raw_missing_profile_2026Q3.csv"
      ),
      row.names = FALSE
    )
    
    # --------------------------------------------------------
    # 8. Compare selected FDA missing-value counts
    # --------------------------------------------------------
    
    reference_missing <- data.frame(
      Table = c(
        rep("DEMO", 6),
        rep("DRUG", 3),
        "REAC",
        rep("THER", 4)
      ),
      Variable = c(
        "age", "age_cod", "age_grp",
        "event_dt", "wt", "occr_country",
        "prod_ai", "drugname", "dose_vbm",
        "pt",
        "start_dt", "end_dt", "dur", "dur_cod"
      ),
      FDA_Missing_Count = c(
        151800, 151800, 297699,
        235937, 346139, 49806,
        39004, 0, 543318,
        0,
        32726, 167261, 178710, 178713
      )
    )
    
    null_reconciliation <- merge(
      reference_missing,
      missing_profile,
      by = c("Table", "Variable"),
      all.x = TRUE,
      sort = FALSE
    )
    
    null_reconciliation$Difference <-
      null_reconciliation$Missing_Count -
      null_reconciliation$FDA_Missing_Count
    
    null_reconciliation$Match <-
      null_reconciliation$Difference == 0
    
    cat("\n--- FDA MISSING VALUE RECONCILIATION ---\n")
    
    print(
      null_reconciliation,
      row.names = FALSE
    )
    
    write.csv(
      null_reconciliation,
      file.path(
        project,
        "output/fda_null_reconciliation_2026Q3.csv"
      ),
      row.names = FALSE
    )
    
    # --------------------------------------------------------
    # 9. Database metadata
    # --------------------------------------------------------
    
    DBI::dbWriteTable(
      con,
      "import_metadata",
      reconciliation
    )
    
    DBI::dbWriteTable(
      con,
      "raw_missing_profile",
      missing_profile
    )
    
    DBI::dbWriteTable(
      con,
      "fda_reference_null_counts",
      null_reconciliation
    )
    
    cat("\n--- DATABASE TABLES ---\n")
    
    print(DBI::dbListTables(con))
    
    # --------------------------------------------------------
    # 10. Final source integrity verification
    # --------------------------------------------------------
    
    stopifnot(
      identical(
        current_md5,
        unname(tools::md5sum(file_paths))
      )
    )
    
    all_rows_match <- all(
      reconciliation$FDA_Count_Match
    )
    
    null_matches <- sum(
      null_reconciliation$Match,
      na.rm = TRUE
    )
    
    # --------------------------------------------------------
    # 11. Finalize database
    # --------------------------------------------------------
    
    if (!all_rows_match) {
      
      stop(
        "FDA row-count discrepancy detected. ",
        "Review reconciliation CSV before proceeding. ",
        "Temporary database will be removed."
      )
      
    }
    
    DBI::dbDisconnect(
      con,
      shutdown = TRUE
    )
    
    con <- NULL
    
    stopifnot(!file.exists(db_path))
    
    stopifnot(
      file.rename(temp_db, db_path)
    )
    
    # --------------------------------------------------------
    # 12. Final import summary
    # --------------------------------------------------------
    
    cat("\n============================================\n")
    cat("FDA RAW DATABASE IMPORT SUMMARY\n")
    cat("============================================\n")
    
    cat("Period:", period, "\n")
    
    cat(
      "Clinical tables:",
      nrow(reconciliation), "/7\n"
    )
    
    cat(
      "FDA expected total rows:",
      sum(reference$Expected_Rows), "\n"
    )
    
    cat(
      "Actual imported total rows:",
      sum(reconciliation$Imported_Rows), "\n"
    )
    
    cat(
      "Total original variables:",
      sum(reconciliation$Columns), "\n"
    )
    
    cat(
      "FDA row-count checks:",
      sum(reconciliation$FDA_Count_Match),
      "/7\n"
    )
    
    cat(
      "FDA missing-count matches:",
      null_matches,
      "/", nrow(null_reconciliation),
      "\n"
    )
    
    cat(
      "Parsing problems:",
      sum(reconciliation$Parse_Problems), "\n"
    )
    
    cat(
      "DELETE file text lines:",
      deleted_line_count, "\n"
    )
    
    cat(
      "Database size (MiB):",
      round(file.info(db_path)$size / 1024^2, 2),
      "\n"
    )
    
    cat("Database:", db_path, "\n")
    cat("Original source files modified: NO\n")
    cat("Records deduplicated: NO\n")
    cat("Deleted cases excluded: NO\n")
    cat("Drug names standardized: NO\n")
    cat("Raw database created: YES\n")
    cat("GitHub changes: NONE\n")
    
    cat("\nSTAGE 03 COMPLETED\n")
    
  }
  
  run_import()
  
})
