
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 06A: Clinical and Demographic Data Standardization
# Author: Ruslan Kurmashev
# ============================================================

local({
  
  run_standardization <- function() {
    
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
    
    stopifnot(
      file.exists(raw_db),
      file.exists(clean_db),
      dir.exists(output_dir)
    )
    
    if (file.exists(analysis_db)) {
      stop("Analysis database already exists. No overwrite allowed.")
    }
    
    started <- Sys.time()
    
    protected_files <- c(raw_db, clean_db)
    
    md5_before <- unname(
      tools::md5sum(protected_files)
    )
    
    stopifnot(!anyNA(md5_before))
    
    temp_db <- tempfile(
      pattern = "analysis_build_",
      tmpdir = dirname(analysis_db),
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
      DBI::dbQuoteString(con, clean_db),
      " AS clean_src (READ_ONLY)"
    ))
    
    cat("\n--- STANDARDIZATION ENVIRONMENT ---\n")
    
    print(query("SHOW DATABASES"))
    
    cat("Clean database access: READ ONLY\n")
    
    source_rows <- scalar("
      SELECT COUNT(*)
      FROM clean_src.main.clean_demo
    ")
    
    stopifnot(source_rows == 421401)
    
    # --------------------------------------------------------
    # 2. Profile original age and weight units
    # --------------------------------------------------------
    
    original_age_units <- query("
      SELECT
        age_cod AS original_unit,
        COUNT(*) AS reports,
        COUNT(age) AS non_null_age_values
      FROM clean_src.main.clean_demo
      GROUP BY age_cod
      ORDER BY reports DESC
    ")
    
    original_weight_units <- query("
      SELECT
        wt_cod AS original_unit,
        COUNT(*) AS reports,
        COUNT(wt) AS non_null_weight_values
      FROM clean_src.main.clean_demo
      GROUP BY wt_cod
      ORDER BY reports DESC
    ")
    
    cat("\n--- ORIGINAL AGE UNITS ---\n")
    print(original_age_units, row.names = FALSE)
    
    cat("\n--- ORIGINAL WEIGHT UNITS ---\n")
    print(original_weight_units, row.names = FALSE)
    
    # --------------------------------------------------------
    # 3. Create standardized demographic table
    # --------------------------------------------------------
    
    # Approximate calendar conversion:
    # 1 year = 365.25 days
    # 1 month = 1/12 year
    # 1 pound = 0.45359237 kg
    #
    # Original fields are preserved.
    # No missing values are imputed.
    
    execute("

      CREATE TABLE standardized_demo AS

      WITH parsed AS (

        SELECT

          *,

          TRY_CAST(
            NULLIF(TRIM(age), '') AS DOUBLE
          ) AS age_value_num,

          UPPER(TRIM(age_cod)) AS age_unit_std,

          TRY_CAST(
            NULLIF(TRIM(wt), '') AS DOUBLE
          ) AS weight_value_num,

          UPPER(TRIM(wt_cod)) AS weight_unit_std

        FROM clean_src.main.clean_demo

      ),

      converted AS (

        SELECT

          *,

          CASE

            WHEN age_value_num IS NULL
              OR NOT isfinite(age_value_num)
              OR age_value_num < 0
            THEN NULL

            WHEN age_unit_std = 'YR'
              THEN age_value_num

            WHEN age_unit_std = 'DEC'
              THEN age_value_num * 10

            WHEN age_unit_std = 'MON'
              THEN age_value_num / 12.0

            WHEN age_unit_std = 'WK'
              THEN age_value_num * 7.0 / 365.25

            WHEN age_unit_std = 'DY'
              THEN age_value_num / 365.25

            WHEN age_unit_std = 'HR'
              THEN age_value_num / 24.0 / 365.25

            ELSE NULL

          END AS age_years,

          CASE

            WHEN weight_value_num IS NULL
              OR NOT isfinite(weight_value_num)
              OR weight_value_num < 0
            THEN NULL

            WHEN weight_unit_std = 'KG'
              THEN weight_value_num

            WHEN weight_unit_std = 'LBS'
              THEN weight_value_num * 0.45359237

            WHEN weight_unit_std = 'GMS'
              THEN weight_value_num / 1000.0

            ELSE NULL

          END AS weight_kg,

          CASE

            WHEN sex IS NULL OR TRIM(sex) = ''
              THEN 'Missing'

            WHEN UPPER(TRIM(sex)) = 'M'
              THEN 'Male'

            WHEN UPPER(TRIM(sex)) = 'F'
              THEN 'Female'

            WHEN UPPER(TRIM(sex)) = 'UNK'
              THEN 'Unknown'

            ELSE 'Review'

          END AS sex_standardized,

          CASE

            WHEN occp_cod IS NULL
              OR TRIM(occp_cod) = ''
              THEN 'Missing'

            WHEN UPPER(TRIM(occp_cod)) = 'MD'
              THEN 'Physician'

            WHEN UPPER(TRIM(occp_cod)) = 'PH'
              THEN 'Pharmacist'

            WHEN UPPER(TRIM(occp_cod)) = 'HP'
              THEN 'Healthcare professional'

            WHEN UPPER(TRIM(occp_cod)) = 'OT'
              THEN 'Other health professional'

            WHEN UPPER(TRIM(occp_cod)) = 'LW'
              THEN 'Lawyer'

            WHEN UPPER(TRIM(occp_cod)) = 'CN'
              THEN 'Consumer'

            ELSE 'Review'

          END AS reporter_occupation,

          CASE

            WHEN regexp_full_match(
              TRIM(event_dt), '[0-9]{8}'
            )

            THEN TRY_CAST(

              SUBSTR(TRIM(event_dt), 1, 4)
              || '-' ||
              SUBSTR(TRIM(event_dt), 5, 2)
              || '-' ||
              SUBSTR(TRIM(event_dt), 7, 2)

              AS DATE

            )

            ELSE NULL

          END AS event_date

        FROM parsed

      )

      SELECT

        *,

        CASE

          WHEN age IS NULL OR TRIM(age) = ''
            THEN 'MISSING_VALUE'

          WHEN age_value_num IS NULL
            OR NOT isfinite(age_value_num)
            OR age_value_num < 0
            THEN 'REVIEW_INVALID_VALUE'

          WHEN age_unit_std IS NULL
            OR age_unit_std = ''
            THEN 'MISSING_UNIT'

          WHEN age_years IS NULL
            THEN 'REVIEW_UNSUPPORTED_UNIT'

          WHEN NOT isfinite(age_years)
            OR age_years > 120
            THEN 'REVIEW_RANGE'

          ELSE 'STANDARDIZED'

        END AS age_status,

        CASE

          WHEN wt IS NULL OR TRIM(wt) = ''
            THEN 'MISSING_VALUE'

          WHEN weight_value_num IS NULL
            OR NOT isfinite(weight_value_num)
            OR weight_value_num < 0
            THEN 'REVIEW_INVALID_VALUE'

          WHEN weight_unit_std IS NULL
            OR weight_unit_std = ''
            THEN 'MISSING_UNIT'

          WHEN weight_kg IS NULL
            THEN 'REVIEW_UNSUPPORTED_UNIT'

          WHEN NOT isfinite(weight_kg)
            OR weight_kg = 0
            OR weight_kg > 300
            THEN 'REVIEW_RANGE'

          ELSE 'STANDARDIZED'

        END AS weight_status,

        CASE

          WHEN event_dt IS NULL
            OR TRIM(event_dt) = ''
            THEN 'MISSING'

          WHEN event_date IS NOT NULL
            THEN 'FULL_DATE'

          WHEN regexp_full_match(
            TRIM(event_dt), '[0-9]{6}'
          )

          AND TRY_CAST(

            SUBSTR(TRIM(event_dt), 1, 4)
            || '-' ||
            SUBSTR(TRIM(event_dt), 5, 2)
            || '-01' AS DATE

          ) IS NOT NULL

            THEN 'YEAR_MONTH'

          WHEN regexp_full_match(
            TRIM(event_dt), '[0-9]{4}'
          )

          AND TRY_CAST(
            TRIM(event_dt) || '-01-01' AS DATE
          ) IS NOT NULL

            THEN 'YEAR_ONLY'

          ELSE 'REVIEW_INVALID_DATE'

        END AS event_date_precision

      FROM converted

    ")
    
    # --------------------------------------------------------
    # 4. Validate record counts and keys
    # --------------------------------------------------------
    
    standardized_summary <- query("
      SELECT

        COUNT(*) AS total_reports,

        COUNT(DISTINCT primaryid)
          AS unique_primaryids,

        COUNT(DISTINCT caseid)
          AS unique_caseids,

        COUNT(age_years)
          AS reports_with_age_years,

        COUNT(weight_kg)
          AS reports_with_weight_kg,

        COUNT(event_date)
          AS reports_with_full_event_date

      FROM standardized_demo
    ")
    
    cat("\n--- STANDARDIZED DEMOGRAPHIC SUMMARY ---\n")
    print(standardized_summary, row.names = FALSE)
    
    stopifnot(
      
      standardized_summary$total_reports ==
        source_rows,
      
      standardized_summary$unique_primaryids ==
        source_rows,
      
      standardized_summary$unique_caseids ==
        source_rows
      
    )
    
    # --------------------------------------------------------
    # 5. Verify preservation of all original DEMO fields
    # --------------------------------------------------------
    
    original_schema <- query("
      DESCRIBE clean_src.main.clean_demo
    ")
    
    new_schema <- query("
      DESCRIBE standardized_demo
    ")
    
    original_fields <- original_schema$column_name
    
    stopifnot(
      
      length(original_fields) == 25L,
      
      identical(
        original_fields,
        head(new_schema$column_name, 25)
      ),
      
      identical(
        original_schema$column_type,
        head(new_schema$column_type, 25)
      )
      
    )
    
    value_comparisons <- vapply(
      
      original_fields,
      
      function(field) {
        
        column <- as.character(
          DBI::dbQuoteIdentifier(con, field)
        )
        
        paste0(
          "s.", column,
          " IS DISTINCT FROM o.", column
        )
        
      },
      
      character(1)
      
    )
    
    original_value_mismatches <- scalar(paste0(
      
      "SELECT COUNT(*) ",
      
      "FROM standardized_demo s ",
      
      "FULL OUTER JOIN clean_src.main.clean_demo o ",
      
      "ON s.primaryid = o.primaryid ",
      
      "WHERE ",
      
      paste(value_comparisons, collapse = " OR ")
      
    ))
    
    stopifnot(original_value_mismatches == 0)
    
    cat("\n--- ORIGINAL FIELD PRESERVATION ---\n")
    cat("Original DEMO variables: 25\n")
    cat("Original value mismatches: 0\n")
    cat("Original field preservation: PASS\n")
    
    # --------------------------------------------------------
    # 6. Standardization status profiles
    # --------------------------------------------------------
    
    age_quality <- query("
      SELECT
        age_status,
        COUNT(*) AS reports,
        ROUND(COUNT(*) * 100.0 / 421401, 4)
          AS percent
      FROM standardized_demo
      GROUP BY age_status
      ORDER BY reports DESC
    ")
    
    weight_quality <- query("
      SELECT
        weight_status,
        COUNT(*) AS reports,
        ROUND(COUNT(*) * 100.0 / 421401, 4)
          AS percent
      FROM standardized_demo
      GROUP BY weight_status
      ORDER BY reports DESC
    ")
    
    date_quality <- query("
      SELECT
        event_date_precision,
        COUNT(*) AS reports
      FROM standardized_demo
      GROUP BY event_date_precision
      ORDER BY reports DESC
    ")
    
    cat("\n--- AGE STANDARDIZATION QUALITY ---\n")
    print(age_quality, row.names = FALSE)
    
    cat("\n--- WEIGHT STANDARDIZATION QUALITY ---\n")
    print(weight_quality, row.names = FALSE)
    
    cat("\n--- EVENT DATE PRECISION ---\n")
    print(date_quality, row.names = FALSE)
    
    stopifnot(
      
      sum(as.numeric(age_quality$reports)) ==
        source_rows,
      
      sum(as.numeric(weight_quality$reports)) ==
        source_rows,
      
      sum(as.numeric(date_quality$reports)) ==
        source_rows
      
    )
    
    # --------------------------------------------------------
    # 7. Validate derived values
    # --------------------------------------------------------
    
    # These are consistency checks, not clinical adjudication.
    
    validation <- query("
      SELECT

        COUNT(*) FILTER (
          WHERE age_status = 'STANDARDIZED'
            AND (
              age_years IS NULL
              OR age_years < 0
              OR age_years > 120
              OR NOT isfinite(age_years)
            )
        ) AS inconsistent_standardized_age,

        COUNT(*) FILTER (
          WHERE weight_status = 'STANDARDIZED'
            AND (
              weight_kg IS NULL
              OR weight_kg <= 0
              OR weight_kg > 300
              OR NOT isfinite(weight_kg)
            )
        ) AS inconsistent_standardized_weight,

        COUNT(*) FILTER (
          WHERE event_date_precision <> 'FULL_DATE'
            AND event_date IS NOT NULL
        ) AS partial_dates_converted_to_full,

        COUNT(*) FILTER (
          WHERE age_status = 'MISSING_VALUE'
            AND age_years IS NOT NULL
        ) AS imputed_age_values,

        COUNT(*) FILTER (
          WHERE weight_status = 'MISSING_VALUE'
            AND weight_kg IS NOT NULL
        ) AS imputed_weight_values

      FROM standardized_demo
    ")
    
    cat("\n--- DERIVED VALUE VALIDATION ---\n")
    print(validation, row.names = FALSE)
    
    stopifnot(
      all(unlist(validation, use.names = FALSE) == 0)
    )
    
    # --------------------------------------------------------
    # 8. Profile potentially unusual clinical values
    # --------------------------------------------------------
    
    clinical_review <- query("
      SELECT

        COUNT(*) FILTER (
          WHERE age_years = 0
        ) AS reported_age_zero,

        COUNT(*) FILTER (
          WHERE age_years > 120
        ) AS age_above_120_years,

        COUNT(*) FILTER (
          WHERE weight_kg = 0
        ) AS reported_weight_zero,

        COUNT(*) FILTER (
          WHERE weight_kg > 300
        ) AS weight_above_300_kg,

        COUNT(*) FILTER (
          WHERE age_value_num < 0
        ) AS negative_raw_age,

        COUNT(*) FILTER (
          WHERE weight_value_num < 0
        ) AS negative_raw_weight

      FROM standardized_demo
    ")
    
    cat("\n--- CLINICAL RANGE REVIEW ---\n")
    print(clinical_review, row.names = FALSE)
    
    cat("Review thresholds are project-defined.\n")
    cat("No reports excluded based on these thresholds.\n")
    
    # --------------------------------------------------------
    # 9. Descriptive statistics
    # --------------------------------------------------------
    
    age_statistics <- query("
      SELECT

        COUNT(*) AS evaluable_reports,

        ROUND(MIN(age_years), 4) AS minimum,

        ROUND(AVG(age_years), 2) AS mean,

        ROUND(
          quantile_cont(age_years, 0.25), 2
        ) AS q1,

        ROUND(MEDIAN(age_years), 2) AS median,

        ROUND(
          quantile_cont(age_years, 0.75), 2
        ) AS q3,

        ROUND(MAX(age_years), 2) AS maximum

      FROM standardized_demo

      WHERE age_status = 'STANDARDIZED'
    ")
    
    weight_statistics <- query("
      SELECT

        COUNT(*) AS evaluable_reports,

        ROUND(MIN(weight_kg), 4) AS minimum,

        ROUND(AVG(weight_kg), 2) AS mean,

        ROUND(
          quantile_cont(weight_kg, 0.25), 2
        ) AS q1,

        ROUND(MEDIAN(weight_kg), 2) AS median,

        ROUND(
          quantile_cont(weight_kg, 0.75), 2
        ) AS q3,

        ROUND(MAX(weight_kg), 2) AS maximum

      FROM standardized_demo

      WHERE weight_status = 'STANDARDIZED'
    ")
    
    cat("\n--- AGE STATISTICS (YEARS) ---\n")
    print(age_statistics, row.names = FALSE)
    
    cat("\n--- WEIGHT STATISTICS (KG) ---\n")
    print(weight_statistics, row.names = FALSE)
    
    # --------------------------------------------------------
    # 10. Standardized age groups
    # --------------------------------------------------------
    
    age_distribution <- query("
      WITH grouped AS (

        SELECT

          CASE

            WHEN age_status <> 'STANDARDIZED'
              THEN 'Unknown or review'

            WHEN age_years < 1
              THEN 'Under 1'

            WHEN age_years < 12
              THEN '1-11'

            WHEN age_years < 18
              THEN '12-17'

            WHEN age_years < 40
              THEN '18-39'

            WHEN age_years < 65
              THEN '40-64'

            WHEN age_years < 80
              THEN '65-79'

            ELSE '80 and over'

          END AS analytical_age_group

        FROM standardized_demo

      )

      SELECT
        analytical_age_group,
        COUNT(*) AS reports,
        ROUND(COUNT(*) * 100.0 / 421401, 4)
          AS percent

      FROM grouped
      GROUP BY analytical_age_group
      ORDER BY reports DESC
    ")
    
    sex_distribution <- query("
      SELECT
        sex_standardized,
        COUNT(*) AS reports,
        ROUND(COUNT(*) * 100.0 / 421401, 4)
          AS percent
      FROM standardized_demo
      GROUP BY sex_standardized
      ORDER BY reports DESC
    ")
    
    occupation_distribution <- query("
      SELECT
        reporter_occupation,
        COUNT(*) AS reports,
        ROUND(COUNT(*) * 100.0 / 421401, 4)
          AS percent
      FROM standardized_demo
      GROUP BY reporter_occupation
      ORDER BY reports DESC
    ")
    
    cat("\n--- ANALYTICAL AGE DISTRIBUTION ---\n")
    print(age_distribution, row.names = FALSE)
    
    cat("\n--- STANDARDIZED SEX DISTRIBUTION ---\n")
    print(sex_distribution, row.names = FALSE)
    
    cat("\n--- REPORTER OCCUPATION DISTRIBUTION ---\n")
    print(occupation_distribution, row.names = FALSE)
    
    stopifnot(
      
      sum(as.numeric(age_distribution$reports)) ==
        source_rows,
      
      sum(as.numeric(sex_distribution$reports)) ==
        source_rows,
      
      sum(as.numeric(occupation_distribution$reports)) ==
        source_rows
      
    )
    
    # --------------------------------------------------------
    # 11. Derived variable data dictionary
    # --------------------------------------------------------
    
    derived_dictionary <- data.frame(
      
      Variable = c(
        
        "age_value_num",
        "age_unit_std",
        "weight_value_num",
        "weight_unit_std",
        "age_years",
        "weight_kg",
        "sex_standardized",
        "reporter_occupation",
        "event_date",
        "age_status",
        "weight_status",
        "event_date_precision"
        
      ),
      
      Source = c(
        
        "age",
        "age_cod",
        "wt",
        "wt_cod",
        "age + age_cod",
        "wt + wt_cod",
        "sex",
        "occp_cod",
        "event_dt",
        "age + age_cod",
        "wt + wt_cod",
        "event_dt"
        
      ),
      
      Definition = c(
        
        "Parsed numeric age before unit conversion",
        
        "Trimmed uppercase age unit",
        
        "Parsed numeric weight before unit conversion",
        
        "Trimmed uppercase weight unit",
        
        "Approximate reported age in years",
        
        "Reported weight converted to kilograms",
        
        "Standardized reported sex category",
        
        "Standardized reporter occupation",
        
        "Calendar event date when fully available",
        
        "Age conversion and review status",
        
        "Weight conversion and review status",
        
        "Precision and validity of reported event date"
        
      ),
      
      Basis = c(
        
        "FDA ASC_NTS",
        
        "FDA ASC_NTS",
        
        "FDA ASC_NTS",
        
        "FDA ASC_NTS",
        
        "FDA ASC_NTS; project conversion convention",
        
        "FDA ASC_NTS; standard unit conversion",
        
        "FDA ASC_NTS",
        
        "FDA ASC_NTS and DEMO26Q3 reference",
        
        "FDA ASC_NTS and FAQ 3",
        
        "Project quality policy",
        
        "Project quality policy",
        
        "FDA date formats; project classification"
        
      ),
      
      stringsAsFactors = FALSE
      
    )
    
    derived_fields <- setdiff(
      new_schema$column_name,
      original_fields
    )
    
    stopifnot(
      
      setequal(
        derived_fields,
        derived_dictionary$Variable
      )
      
    )
    
    derived_dictionary$Storage_Type <-
      new_schema$column_type[
        match(
          derived_dictionary$Variable,
          new_schema$column_name
        )
      ]
    
    # --------------------------------------------------------
    # 12. Standardization rule registry
    # --------------------------------------------------------
    
    rules <- data.frame(
      
      Rule_ID = sprintf("STD-%03d", 1:10),
      
      Rule = c(
        
        "Preserve all original DEMO fields",
        
        "Convert documented age units to years",
        
        "Convert documented weight units to kilograms",
        
        "Preserve missing and unknown sex separately",
        
        "Recognize HP occupation code for 2026Q3",
        
        "Convert only complete valid event dates",
        
        "Retain partial date precision",
        
        "Flag age above 120 years for review",
        
        "Flag zero weight or weight above 300 kg",
        
        "Do not impute or exclude clinical reports"
        
      ),
      
      Basis = c(
        
        "Project data provenance policy",
        
        "FDA age units",
        
        "FDA weight units",
        
        "FDA demographic specification",
        
        "FDA DEMO26Q3 frequency report",
        
        "FDA date precision policy",
        
        "FDA FAQ 3",
        
        "Project review threshold; not FDA rule",
        
        "Project review threshold; not FDA rule",
        
        "Project missing data policy"
        
      ),
      
      stringsAsFactors = FALSE
      
    )
    
    # --------------------------------------------------------
    # 13. Store aggregate audit results
    # --------------------------------------------------------
    
    audit_tables <- list(
      
      standardized_demo_summary =
        standardized_summary,
      
      std_original_age_units =
        original_age_units,
      
      std_original_weight_units =
        original_weight_units,
      
      std_age_quality =
        age_quality,
      
      std_weight_quality =
        weight_quality,
      
      std_event_date_quality =
        date_quality,
      
      std_validation =
        validation,
      
      std_clinical_range_review =
        clinical_review,
      
      std_age_statistics =
        age_statistics,
      
      std_weight_statistics =
        weight_statistics,
      
      std_age_distribution =
        age_distribution,
      
      std_sex_distribution =
        sex_distribution,
      
      std_occupation_distribution =
        occupation_distribution,
      
      std_derived_dictionary =
        derived_dictionary,
      
      std_rule_registry =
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
    
    cat("\n--- ANALYSIS DATABASE TABLES ---\n")
    print(DBI::dbListTables(con))
    
    # --------------------------------------------------------
    # 14. Verify source databases and finalize
    # --------------------------------------------------------
    
    execute("DETACH clean_src")
    
    DBI::dbDisconnect(con, shutdown = TRUE)
    
    con <- NULL
    
    md5_after <- unname(
      tools::md5sum(protected_files)
    )
    
    stopifnot(
      
      identical(md5_before, md5_after),
      
      !file.exists(analysis_db)
      
    )
    
    stopifnot(
      file.rename(temp_db, analysis_db)
    )
    
    # --------------------------------------------------------
    # 15. Export aggregate results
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
    # 16. Final summary
    # --------------------------------------------------------
    
    cat("\n============================================================\n")
    cat("FDA CLINICAL STANDARDIZATION SUMMARY\n")
    cat("============================================================\n")
    
    cat("Period: 2026Q3\n")
    
    cat(
      "Reports retained:",
      source_rows, "\n"
    )
    
    cat(
      "Original variables preserved:",
      length(original_fields), "\n"
    )
    
    cat(
      "New derived variables:",
      length(derived_fields), "\n"
    )
    
    cat(
      "Total standardized DEMO variables:",
      nrow(new_schema), "\n"
    )
    
    cat(
      "Reports with converted age:",
      standardized_summary$reports_with_age_years,
      "\n"
    )
    
    cat(
      "Reports with converted weight:",
      standardized_summary$reports_with_weight_kg,
      "\n"
    )
    
    cat(
      "Reports with full event date:",
      standardized_summary$reports_with_full_event_date,
      "\n"
    )
    
    cat(
      "Age review reports:",
      sum(as.numeric(age_quality$reports[
        startsWith(age_quality$age_status, "REVIEW")
      ])),
      "\n"
    )
    
    cat(
      "Weight review reports:",
      sum(as.numeric(weight_quality$reports[
        startsWith(weight_quality$weight_status, "REVIEW")
      ])),
      "\n"
    )
    
    cat(
      "Standardization rules:",
      nrow(rules), "\n"
    )
    
    cat(
      "Aggregate reports exported:",
      length(audit_tables), "\n"
    )
    
    cat(
      "Analysis database size (MiB):",
      round(
        file.info(analysis_db)$size / 1024^2,
        2
      ),
      "\n"
    )
    
    cat(
      "Execution time (seconds):",
      round(elapsed, 2), "\n"
    )
    
    cat("Record count preservation: PASS\n")
    cat("Case uniqueness: PASS\n")
    cat("Original field preservation: PASS\n")
    cat("Derived value validation: PASS\n")
    cat("Raw database integrity: PASS\n")
    cat("Clean database integrity: PASS\n")
    cat("Records excluded: 0\n")
    cat("Missing values imputed: NO\n")
    cat("Partial dates imputed: NO\n")
    cat("Drug names standardized: NO\n")
    cat("Analysis database created: YES\n")
    cat("GitHub changes: NONE\n")
    
    cat("\nSTAGE 06A COMPLETED\n")
    
  }
  
  run_standardization()
  
})
