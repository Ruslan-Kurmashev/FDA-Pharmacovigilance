
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 02A: Archive Extraction and Structure Inspection
# Author: Ruslan Kurmashev
# ============================================================

local({
  
  # ----------------------------------------------------------
  # 1. Verify project environment
  # ----------------------------------------------------------
  
  project <- normalizePath(
    getwd(),
    winslash = "/"
  )
  
  stopifnot(
    basename(project) == "FDA-Pharmacovigilance"
  )
  
  raw_zip <- file.path(
    project,
    "data/raw/faers_ascii_2026q3.zip"
  )
  
  stopifnot(file.exists(raw_zip))
  
  period <- "2026Q3"
  
  cat("\n--- PROJECT INFORMATION ---\n")
  
  cat("Project:", project, "\n")
  cat("Period:", period, "\n")
  cat("Archive:", basename(raw_zip), "\n")
  
  # ----------------------------------------------------------
  # 2. Verify original archive integrity
  # ----------------------------------------------------------
  
  provenance_file <- file.path(
    project,
    "logs/data_provenance.csv"
  )
  
  stopifnot(file.exists(provenance_file))
  
  provenance <- read.csv(
    provenance_file,
    colClasses = "character",
    stringsAsFactors = FALSE
  )
  
  recorded_md5 <- provenance$MD5[
    provenance$Archive == basename(raw_zip)
  ]
  
  current_md5 <- unname(
    tools::md5sum(raw_zip)
  )
  
  stopifnot(
    length(recorded_md5) == 1L,
    !is.na(current_md5),
    identical(current_md5, recorded_md5)
  )
  
  cat("\n--- ARCHIVE INTEGRITY ---\n")
  
  cat("Recorded MD5:", recorded_md5, "\n")
  cat("Current MD5:", current_md5, "\n")
  cat("Archive integrity: PASS\n")
  
  # ----------------------------------------------------------
  # 3. Prepare extraction directories
  # ----------------------------------------------------------
  
  extract_dir <- file.path(
    project,
    "data/extracted",
    period
  )
  
  docs_dir <- file.path(
    project,
    "docs",
    period
  )
  
  dir.create(
    extract_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  dir.create(
    docs_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  # ----------------------------------------------------------
  # 4. Inspect archive paths before extraction
  # ----------------------------------------------------------
  
  archive <- unzip(
    raw_zip,
    list = TRUE
  )
  
  stopifnot(nrow(archive) > 0L)
  
  unsafe_paths <-
    grepl("^/", archive$Name) |
    grepl("^[A-Za-z]:", archive$Name) |
    grepl("(^|/)\\.\\.(/|$)", archive$Name) |
    grepl("\\\\", archive$Name)
  
  stopifnot(
    !any(unsafe_paths),
    !anyDuplicated(tolower(archive$Name))
  )
  
  file_entries <- archive[
    !endsWith(archive$Name, "/"),
    ,
    drop = FALSE
  ]
  
  extracted_paths <- file.path(
    extract_dir,
    file_entries$Name
  )
  
  # ----------------------------------------------------------
  # 5. Extract original files
  # ----------------------------------------------------------
  
  cat("\n--- EXTRACTING FDA ARCHIVE ---\n")
  
  missing_files <- !file.exists(
    extracted_paths
  )
  
  if (any(missing_files)) {
    
    utils::unzip(
      zipfile = raw_zip,
      files = file_entries$Name[missing_files],
      exdir = extract_dir,
      overwrite = FALSE
    )
    
  } else {
    
    cat("All archive files already extracted.\n")
    
  }
  
  stopifnot(
    all(file.exists(extracted_paths))
  )
  
  # ----------------------------------------------------------
  # 6. Verify extracted file sizes
  # ----------------------------------------------------------
  
  actual_sizes <- file.info(
    extracted_paths
  )$size
  
  size_checks <- actual_sizes ==
    file_entries$Length
  
  stopifnot(
    !anyNA(size_checks),
    all(size_checks)
  )
  
  inventory <- data.frame(
    File = file_entries$Name,
    Expected_Bytes = file_entries$Length,
    Extracted_Bytes = actual_sizes,
    Size_Verified = size_checks,
    MD5 = unname(
      tools::md5sum(extracted_paths)
    ),
    stringsAsFactors = FALSE
  )
  
  inventory$Size_MiB <- round(
    inventory$Extracted_Bytes / 1024^2,
    3
  )
  
  cat("\n--- EXTRACTED FILE INVENTORY ---\n")
  
  print(
    inventory[
      ,
      c("File", "Size_MiB", "Size_Verified")
    ],
    row.names = FALSE
  )
  
  write.csv(
    inventory,
    file.path(
      project,
      "logs/extracted_file_inventory_2026Q3.csv"
    ),
    row.names = FALSE
  )
  
  # ----------------------------------------------------------
  # 7. Copy official FDA documentation
  # ----------------------------------------------------------
  
  pdf_files <- extracted_paths[
    grepl(
      "\\.pdf$",
      extracted_paths,
      ignore.case = TRUE
    )
  ]
  
  stopifnot(
    !anyDuplicated(tolower(basename(pdf_files)))
  )
  
  for (pdf in pdf_files) {
    
    destination <- file.path(
      docs_dir,
      basename(pdf)
    )
    
    if (!file.exists(destination)) {
      
      stopifnot(
        file.copy(
          pdf,
          destination,
          overwrite = FALSE
        )
      )
      
    }
    
    stopifnot(
      identical(
        unname(tools::md5sum(pdf)),
        unname(tools::md5sum(destination))
      )
    )
    
  }
  
  cat("\n--- FDA DOCUMENTATION ---\n")
  
  print(list.files(docs_dir))
  
  # ----------------------------------------------------------
  # 8. Identify clinical data tables
  # ----------------------------------------------------------
  
  expected_tables <- c(
    "DEMO",
    "DRUG",
    "REAC",
    "OUTC",
    "RPSR",
    "THER",
    "INDI"
  )
  
  table_paths <- vapply(
    expected_tables,
    function(table) {
      
      matches <- extracted_paths[
        grepl(
          paste0("^", table, ".*\\.TXT$"),
          toupper(basename(extracted_paths))
        )
      ]
      
      if (length(matches) != 1L) {
        
        stop(
          paste(
            "Expected exactly one file for",
            table
          )
        )
        
      }
      
      matches
      
    },
    character(1)
  )
  
  cat("\n--- CLINICAL TABLES ---\n")
  
  print(table_paths)
  
  # ----------------------------------------------------------
  # 9. Inspect headers without importing patient reports
  # ----------------------------------------------------------
  
  schema_list <- lapply(
    expected_tables,
    function(table) {
      
      path <- table_paths[[table]]
      
      header <- readLines(
        path,
        n = 1L,
        warn = FALSE
      )
      
      stopifnot(
        length(header) == 1L
      )
      
      columns <- strsplit(
        header,
        "$",
        fixed = TRUE
      )[[1]]
      
      columns <- sub(
        "^\ufeff",
        "",
        columns
      )
      
      columns <- trimws(columns)
      
      stopifnot(
        length(columns) > 1L,
        all(nzchar(columns)),
        !anyDuplicated(toupper(columns))
      )
      
      data.frame(
        Table = table,
        File = basename(path),
        Position = seq_along(columns),
        Variable = columns,
        stringsAsFactors = FALSE
      )
      
    }
  )
  
  schema <- do.call(
    rbind,
    schema_list
  )
  
  rownames(schema) <- NULL
  
  cat("\n--- DATA TABLE SCHEMAS ---\n")
  
  for (table in expected_tables) {
    
    cat("\nTABLE:", table, "\n")
    
    variables <- schema$Variable[
      schema$Table == table
    ]
    
    cat(
      "Variables:",
      length(variables),
      "\n"
    )
    
    print(variables)
    
  }
  
  write.csv(
    schema,
    file.path(
      project,
      "output/fda_schema_2026Q3.csv"
    ),
    row.names = FALSE
  )
  
  # ----------------------------------------------------------
  # 10. Identify additional archive files
  # ----------------------------------------------------------
  
  additional_files <- setdiff(
    extracted_paths,
    c(unname(table_paths), pdf_files)
  )
  
  cat("\n--- ADDITIONAL FDA FILES ---\n")
  
  print(basename(additional_files))
  
  # ----------------------------------------------------------
  # 11. Dataset structure summary
  # ----------------------------------------------------------
  
  table_summary <- data.frame(
    Table = expected_tables,
    File = basename(unname(table_paths)),
    Size_MiB = round(
      file.info(unname(table_paths))$size / 1024^2,
      3
    ),
    Variables = vapply(
      expected_tables,
      function(table) {
        sum(schema$Table == table)
      },
      integer(1)
    ),
    stringsAsFactors = FALSE
  )
  
  cat("\n--- DATASET STRUCTURE SUMMARY ---\n")
  
  print(
    table_summary,
    row.names = FALSE
  )
  
  write.csv(
    table_summary,
    file.path(
      project,
      "output/fda_table_structure_2026Q3.csv"
    ),
    row.names = FALSE
  )
  
  # ----------------------------------------------------------
  # 12. Verify original archive remains unchanged
  # ----------------------------------------------------------
  
  final_md5 <- unname(
    tools::md5sum(raw_zip)
  )
  
  stopifnot(
    identical(current_md5, final_md5)
  )
  
  # ----------------------------------------------------------
  # 13. Final assessment
  # ----------------------------------------------------------
  
  cat("\n============================================================\n")
  cat("FDA DATA EXPLORATION SUMMARY\n")
  cat("============================================================\n")
  
  cat("Period:", period, "\n")
  cat("Archive integrity: PASS\n")
  cat("Extracted files:", length(extracted_paths), "\n")
  
  cat(
    "Total extracted size (MiB):",
    round(sum(actual_sizes) / 1024^2, 2),
    "\n"
  )
  
  cat(
    "File size checks:",
    sum(size_checks), "/", length(size_checks),
    "\n"
  )
  
  cat(
    "Clinical tables identified:",
    length(table_paths), "/7\n"
  )
  
  cat(
    "Total variable positions:",
    nrow(schema),
    "\n"
  )
  
  cat("Documentation files:", length(pdf_files), "\n")
  cat("Additional files:", length(additional_files), "\n")
  cat("Schema inventory saved: YES\n")
  cat("Documentation reviewed: NOT YET\n")
  cat("Clinical records imported: NO\n")
  cat("Original archive modified: NO\n")
  cat("GitHub changes: NONE\n")
  
  cat("\nSTAGE 02A COMPLETED\n")
  
})
