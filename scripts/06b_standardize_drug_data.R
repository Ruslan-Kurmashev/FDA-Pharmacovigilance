
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 06B: Drug Name and Active Ingredient Standardization
# Author: Ruslan Kurmashev
# ============================================================

local({
  
  run_drug_standardization <- function() {
    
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
    
    target_tables <- c(
      "standardized_drug",
      "drug_product_mapping",
      "drug_std_summary",
      "drug_ingredient_coverage",
      "drug_mapping_summary",
      "drug_missing_mapping_candidates",
      "drug_top_ingredients",
      "drug_role_profile",
      "drug_sequence_conflicts",
      "drug_separator_profile",
      "drug_std_dictionary",
      "drug_std_rules"
    )
    
    existing <- DBI::dbListTables(con)
    
    stopifnot("standardized_demo" %in% existing)
    
    if (any(target_tables %in% existing)) {
      
      stop(
        "Stage 06B tables already exist. ",
        "No existing tables will be overwritten."
      )
      
    }
    
    execute("SET threads = 2")
    
    execute(paste0(
      "ATTACH ",
      DBI::dbQuoteString(con, clean_db),
      " AS clean_src (READ_ONLY)"
    ))
    
    cat("\n--- DRUG STANDARDIZATION ENVIRONMENT ---\n")
    
    print(query("SHOW DATABASES"))
    
    cat("Clean database access: READ ONLY\n")
    
    source_rows <- scalar("
      SELECT COUNT(*)
      FROM clean_src.main.clean_drug
    ")
    
    demo_rows <- scalar("
      SELECT COUNT(*)
      FROM standardized_demo
    ")
    
    stopifnot(
      source_rows == 1582966,
      demo_rows == 421401
    )
    
    # --------------------------------------------------------
    # 2. Original drug dictionary profile
    # --------------------------------------------------------
    
    original_profile <- query("
      SELECT

        COUNT(*) AS total_drug_rows,

        COUNT(DISTINCT caseid)
          AS distinct_cases,

        COUNT(DISTINCT drugname)
          AS original_unique_drugnames,

        COUNT(DISTINCT prod_ai)
          AS original_unique_ingredient_labels,

        COUNT(*) FILTER (
          WHERE drugname IS NULL
             OR TRIM(drugname) = ''
        ) AS missing_drugnames,

        COUNT(*) FILTER (
          WHERE prod_ai IS NULL
             OR TRIM(prod_ai) = ''
        ) AS missing_ingredients

      FROM clean_src.main.clean_drug
    ")
    
    cat("\n--- ORIGINAL DRUG DICTIONARY ---\n")
    print(original_profile, row.names = FALSE)
    
    # --------------------------------------------------------
    # 3. Begin transactional processing
    # --------------------------------------------------------
    
    DBI::dbBegin(con)
    
    transaction_active <- TRUE
    
    # --------------------------------------------------------
    # 4. Conservative text normalization
    # --------------------------------------------------------
    
    # Only normalize case and whitespace.
    # Preserve punctuation, salts and combination labels.
    # Do not infer missing active ingredients.
    
    execute("

      CREATE TABLE standardized_drug AS

      WITH normalized AS (

        SELECT

          *,

          NULLIF(

            UPPER(TRIM(regexp_replace(

              COALESCE(drugname, ''),
              '[[:space:]]+',
              ' ',
              'g'

            ))),

            ''

          ) AS drugname_std,

          NULLIF(

            UPPER(TRIM(regexp_replace(

              COALESCE(prod_ai, ''),
              '[[:space:]]+',
              ' ',
              'g'

            ))),

            ''

          ) AS prod_ai_std,

          UPPER(TRIM(role_cod))
            AS role_std

        FROM clean_src.main.clean_drug

      )

      SELECT

        *,

        CASE

          WHEN drugname_std IS NULL
            THEN 'MISSING'

          WHEN drugname_std IN (

            'UNKNOWN',
            'UNSPECIFIED',
            'NOT SPECIFIED',
            'NOT AVAILABLE',
            'N/A',
            'NA',
            'NULL',
            'UNK'

          )

            THEN 'REVIEW_PLACEHOLDER'

          ELSE 'PRESENT'

        END AS product_status,

        CASE

          WHEN prod_ai_std IS NULL
            THEN 'MISSING'

          WHEN prod_ai_std IN (

            'UNKNOWN',
            'UNSPECIFIED',
            'NOT SPECIFIED',
            'NOT AVAILABLE',
            'N/A',
            'NA',
            'NULL',
            'UNK'

          )

            THEN 'REVIEW_PLACEHOLDER'

          ELSE 'REPORTED_LABEL'

        END AS ingredient_status

      FROM normalized

    ")
    
    # --------------------------------------------------------
    # 5. Validate original row and field preservation
    # --------------------------------------------------------
    
    original_schema <- query("
      DESCRIBE clean_src.main.clean_drug
    ")
    
    new_schema <- query("
      DESCRIBE standardized_drug
    ")
    
    original_fields <- original_schema$column_name
    
    stopifnot(
      
      length(original_fields) == 20L,
      
      identical(
        original_fields,
        head(new_schema$column_name, 20)
      ),
      
      identical(
        original_schema$column_type,
        head(new_schema$column_type, 20)
      ),
      
      nrow(new_schema) == 25L,
      
      scalar("
        SELECT COUNT(*)
        FROM standardized_drug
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
    
    # EXCEPT ALL preserves duplicate multiplicity.
    # This verifies the original row multiset.
    
    source_mismatches <- scalar(paste0(
      
      "SELECT COUNT(*) FROM (",
      
      "SELECT ", quoted_fields,
      " FROM standardized_drug ",
      
      "EXCEPT ALL ",
      
      "SELECT ", quoted_fields,
      " FROM clean_src.main.clean_drug",
      
      ") AS differences"
      
    ))
    
    stopifnot(source_mismatches == 0)
    
    cat("\n--- ORIGINAL FIELD PRESERVATION ---\n")
    
    cat("Original variables preserved: 20\n")
    cat("Original row multiset mismatches: 0\n")
    cat("Original field preservation: PASS\n")
    
    # --------------------------------------------------------
    # 6. Standardized dictionary profile
    # --------------------------------------------------------
    
    standardized_summary <- query("
      SELECT

        COUNT(*) AS total_drug_rows,

        COUNT(DISTINCT caseid)
          AS distinct_cases,

        COUNT(DISTINCT drugname_std)
          AS normalized_unique_drugnames,

        COUNT(DISTINCT prod_ai_std)
          AS normalized_unique_ingredient_labels,

        COUNT(*) FILTER (
          WHERE ingredient_status = 'REPORTED_LABEL'
        ) AS rows_with_reported_ingredient,

        COUNT(*) FILTER (
          WHERE ingredient_status = 'MISSING'
        ) AS rows_missing_ingredient,

        COUNT(*) FILTER (
          WHERE ingredient_status = 'REVIEW_PLACEHOLDER'
        ) AS ingredient_placeholder_rows,

        COUNT(*) FILTER (
          WHERE drugname IS DISTINCT FROM drugname_std
        ) AS drugname_text_changes,

        COUNT(*) FILTER (
          WHERE prod_ai IS DISTINCT FROM prod_ai_std
        ) AS ingredient_text_changes

      FROM standardized_drug
    ")
    
    cat("\n--- STANDARDIZED DRUG DICTIONARY ---\n")
    
    print(standardized_summary, row.names = FALSE)
    
    stopifnot(
      standardized_summary$distinct_cases == demo_rows
    )
    
    # --------------------------------------------------------
    # 7. Ingredient availability by drug role
    # --------------------------------------------------------
    
    ingredient_coverage <- query("
      SELECT

        role_std,

        ingredient_status,

        COUNT(*) AS drug_rows,

        COUNT(DISTINCT caseid)
          AS distinct_cases

      FROM standardized_drug

      GROUP BY role_std, ingredient_status

      ORDER BY role_std, ingredient_status
    ")
    
    cat("\n--- INGREDIENT COVERAGE BY DRUG ROLE ---\n")
    
    print(ingredient_coverage, row.names = FALSE)
    
    stopifnot(
      sum(as.numeric(ingredient_coverage$drug_rows)) ==
        source_rows
    )
    
    # --------------------------------------------------------
    # 8. Observed product-to-ingredient mappings
    # --------------------------------------------------------
    
    # These are data-derived associations.
    # They are not independently validated drug identities.
    
    execute("

      CREATE TABLE drug_product_mapping AS

      WITH grouped AS (

        SELECT

          drugname_std,

          COUNT(*) AS drug_rows,

          COUNT(*) FILTER (

            WHERE ingredient_status = 'REPORTED_LABEL'

          ) AS rows_with_ingredient,

          COUNT(*) FILTER (

            WHERE ingredient_status = 'MISSING'

          ) AS rows_missing_ingredient,

          COUNT(DISTINCT prod_ai_std) FILTER (

            WHERE ingredient_status = 'REPORTED_LABEL'

          ) AS distinct_ingredient_labels,

          MIN(prod_ai_std) FILTER (

            WHERE ingredient_status = 'REPORTED_LABEL'

          ) AS first_observed_ingredient

        FROM standardized_drug

        WHERE product_status = 'PRESENT'

        GROUP BY drugname_std

      )

      SELECT

        * EXCLUDE (first_observed_ingredient),

        CASE

          WHEN distinct_ingredient_labels = 0

            THEN 'NO_OBSERVED_MAPPING'

          WHEN distinct_ingredient_labels = 1

            THEN 'SINGLE_OBSERVED_LABEL'

          ELSE 'MULTIPLE_OBSERVED_LABELS'

        END AS mapping_status,

        CASE

          WHEN distinct_ingredient_labels = 1

            THEN first_observed_ingredient

          ELSE NULL

        END AS candidate_ingredient

      FROM grouped

    ")
    
    mapping_summary <- query("
      SELECT

        mapping_status,

        COUNT(*) AS distinct_product_names,

        SUM(drug_rows) AS drug_rows,

        SUM(rows_missing_ingredient)
          AS missing_ingredient_rows

      FROM drug_product_mapping

      GROUP BY mapping_status

      ORDER BY distinct_product_names DESC
    ")
    
    cat("\n--- PRODUCT-TO-INGREDIENT MAPPING ---\n")
    
    print(mapping_summary, row.names = FALSE)
    
    # --------------------------------------------------------
    # 9. Missing ingredient recovery candidates
    # --------------------------------------------------------
    
    # Do not populate missing PROD_AI values.
    # Identify candidates requiring further validation.
    
    missing_candidates <- query("
      WITH classified AS (

        SELECT

          d.caseid,
          d.role_std,

          CASE

            WHEN d.product_status <> 'PRESENT'

              THEN 'PRODUCT_NAME_REVIEW'

            WHEN m.mapping_status = 'SINGLE_OBSERVED_LABEL'

              THEN 'SINGLE_LABEL_CANDIDATE'

            WHEN m.mapping_status = 'MULTIPLE_OBSERVED_LABELS'

              THEN 'AMBIGUOUS_MAPPING'

            ELSE 'NO_OBSERVED_MAPPING'

          END AS recovery_status

        FROM standardized_drug d

        LEFT JOIN drug_product_mapping m

          ON d.drugname_std = m.drugname_std

        WHERE d.ingredient_status = 'MISSING'

      )

      SELECT

        recovery_status,

        role_std,

        COUNT(*) AS drug_rows,

        COUNT(DISTINCT caseid)
          AS distinct_cases

      FROM classified

      GROUP BY recovery_status, role_std

      ORDER BY recovery_status, role_std
    ")
    
    cat("\n--- MISSING INGREDIENT RECOVERY CANDIDATES ---\n")
    
    print(missing_candidates, row.names = FALSE)
    
    stopifnot(
      
      sum(as.numeric(missing_candidates$drug_rows)) ==
        
        as.numeric(
          standardized_summary$rows_missing_ingredient
        )
      
    )
    
    # --------------------------------------------------------
    # 10. Profile reported ingredient labels
    # --------------------------------------------------------
    
    top_ingredients <- query("
      SELECT

        prod_ai_std AS ingredient_label,

        COUNT(*) AS drug_rows,

        COUNT(DISTINCT caseid)
          AS distinct_cases,

        COUNT(DISTINCT caseid) FILTER (

          WHERE role_std = 'PS'

        ) AS primary_suspect_cases

      FROM standardized_drug

      WHERE ingredient_status = 'REPORTED_LABEL'

      GROUP BY prod_ai_std

      ORDER BY primary_suspect_cases DESC,
               ingredient_label

      LIMIT 30
    ")
    
    cat("\n--- TOP 30 REPORTED INGREDIENT LABELS ---\n")
    
    print(top_ingredients, row.names = FALSE)
    
    # --------------------------------------------------------
    # 11. Drug role profile
    # --------------------------------------------------------
    
    role_profile <- query("
      SELECT

        role_std,

        COUNT(*) AS drug_rows,

        COUNT(DISTINCT caseid)
          AS distinct_cases,

        COUNT(DISTINCT prod_ai_std) FILTER (

          WHERE ingredient_status = 'REPORTED_LABEL'

        ) AS distinct_ingredient_labels

      FROM standardized_drug

      GROUP BY role_std

      ORDER BY drug_rows DESC
    ")
    
    cat("\n--- STANDARDIZED DRUG ROLE PROFILE ---\n")
    
    print(role_profile, row.names = FALSE)
    
    # --------------------------------------------------------
    # 12. Ingredient consistency within drug sequence
    # --------------------------------------------------------
    
    sequence_conflicts <- query("
      WITH grouped AS (

        SELECT

          primaryid,
          drug_seq,

          COUNT(*) AS drug_rows,

          COUNT(DISTINCT drugname_std)
            AS product_labels,

          COUNT(DISTINCT prod_ai_std) FILTER (

            WHERE ingredient_status = 'REPORTED_LABEL'

          ) AS ingredient_labels

        FROM standardized_drug

        WHERE drug_seq IS NOT NULL
          AND TRIM(drug_seq) <> ''

        GROUP BY primaryid, drug_seq

      )

      SELECT

        COUNT(*) AS drug_sequence_groups,

        COUNT(*) FILTER (

          WHERE product_labels > 1

        ) AS groups_with_multiple_product_labels,

        COUNT(*) FILTER (

          WHERE ingredient_labels > 1

        ) AS groups_with_multiple_ingredient_labels,

        COUNT(*) FILTER (

          WHERE ingredient_labels = 0

        ) AS groups_without_reported_ingredient

      FROM grouped
    ")
    
    cat("\n--- DRUG SEQUENCE INGREDIENT CONSISTENCY ---\n")
    
    print(sequence_conflicts, row.names = FALSE)
    
    # --------------------------------------------------------
    # 13. Potential combination-label patterns
    # --------------------------------------------------------
    
    # Separators are exploratory indicators only.
    # They do not prove that a product is a combination.
    
    separator_profile <- query("
      SELECT

        COUNT(*) AS reported_ingredient_rows,

        COUNT(*) FILTER (

          WHERE contains(prod_ai_std, ';')

        ) AS semicolon_rows,

        COUNT(*) FILTER (

          WHERE contains(prod_ai_std, '+')

        ) AS plus_sign_rows,

        COUNT(*) FILTER (

          WHERE contains(prod_ai_std, '/')

        ) AS slash_rows,

        COUNT(*) FILTER (

          WHERE contains(prod_ai_std, ',')

        ) AS comma_rows,

        COUNT(*) FILTER (

          WHERE contains(prod_ai_std, ' AND ')

        ) AS and_separator_rows,

        COUNT(*) FILTER (

          WHERE contains(prod_ai_std, ';')
             OR contains(prod_ai_std, '+')
             OR contains(prod_ai_std, '/')
             OR contains(prod_ai_std, ',')
             OR contains(prod_ai_std, ' AND ')

        ) AS rows_with_any_candidate_separator

      FROM standardized_drug

      WHERE ingredient_status = 'REPORTED_LABEL'
    ")
    
    cat("\n--- POTENTIAL COMBINATION LABEL PATTERNS ---\n")
    
    print(separator_profile, row.names = FALSE)
    
    # --------------------------------------------------------
    # 14. Analytical data dictionary
    # --------------------------------------------------------
    
    dictionary <- data.frame(
      
      Variable = c(
        
        "drugname_std",
        "prod_ai_std",
        "role_std",
        "product_status",
        "ingredient_status"
        
      ),
      
      Source = c(
        
        "drugname",
        "prod_ai",
        "role_cod",
        "drugname_std",
        "prod_ai_std"
        
      ),
      
      Definition = c(
        
        "Reported product name with normalized case and whitespace",
        
        "Reported ingredient label with normalized case and whitespace",
        
        "Normalized reported drug role",
        
        "Availability or placeholder review status of product name",
        
        "Availability or placeholder review status of ingredient label"
        
      ),
      
      Type = rep("VARCHAR", 5),
      
      stringsAsFactors = FALSE
      
    )
    
    # --------------------------------------------------------
    # 15. Standardization rules
    # --------------------------------------------------------
    
    rules <- data.frame(
      
      Rule_ID = sprintf("DRUG-%03d", 1:10),
      
      Rule = c(
        
        "Preserve all original DRUG fields",
        
        "Normalize product name case and whitespace",
        
        "Normalize ingredient label case and whitespace",
        
        "Preserve original role and derive normalized role",
        
        "Flag possible placeholder values for review",
        
        "Preserve combination labels and punctuation",
        
        "Profile exact-name product-to-ingredient associations",
        
        "Flag missing ingredient mapping candidates",
        
        "Do not automatically resolve ambiguous mappings",
        
        "Do not impute or remove original drug rows"
        
      ),
      
      Status = rep("APPLIED", 10),
      
      stringsAsFactors = FALSE
      
    )
    
    # --------------------------------------------------------
    # 16. Store aggregate audit tables
    # --------------------------------------------------------
    
    summary_table <- cbind(
      
      original_profile,
      
      standardized_summary[
        
        , setdiff(
          names(standardized_summary),
          c("total_drug_rows", "distinct_cases")
        ),
        
        drop = FALSE
        
      ]
      
    )
    
    audit_tables <- list(
      
      drug_std_summary = summary_table,
      
      drug_ingredient_coverage =
        ingredient_coverage,
      
      drug_mapping_summary =
        mapping_summary,
      
      drug_missing_mapping_candidates =
        missing_candidates,
      
      drug_top_ingredients =
        top_ingredients,
      
      drug_role_profile =
        role_profile,
      
      drug_sequence_conflicts =
        sequence_conflicts,
      
      drug_separator_profile =
        separator_profile,
      
      drug_std_dictionary =
        dictionary,
      
      drug_std_rules =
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
    # 17. Final validations
    # --------------------------------------------------------
    
    invalid_roles <- scalar("
      SELECT COUNT(*)

      FROM standardized_drug

      WHERE role_std IS NULL

         OR role_std NOT IN ('PS', 'SS', 'C', 'I', 'DN')
    ")
    
    stopifnot(
      
      invalid_roles == 0,
      
      scalar("
        SELECT COUNT(*)
        FROM standardized_drug
      ") == source_rows,
      
      scalar("
        SELECT COUNT(*)
        FROM standardized_demo
      ") == demo_rows,
      
      sum(as.numeric(
        role_profile$drug_rows
      )) == source_rows
      
    )
    
    # --------------------------------------------------------
    # 18. Commit and close database
    # --------------------------------------------------------
    
    DBI::dbCommit(con)
    
    transaction_active <- FALSE
    
    execute("DETACH clean_src")
    
    DBI::dbDisconnect(con, shutdown = TRUE)
    
    con <- NULL
    
    md5_after <- unname(
      tools::md5sum(protected)
    )
    
    stopifnot(
      identical(md5_before, md5_after)
    )
    
    # --------------------------------------------------------
    # 19. Export aggregate results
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
    # 20. Final summary
    # --------------------------------------------------------
    
    cat("\n============================================================\n")
    cat("FDA DRUG STANDARDIZATION SUMMARY\n")
    cat("============================================================\n")
    
    cat("Period: 2026Q3\n")
    
    cat("Drug rows retained:", source_rows, "\n")
    
    cat("Distinct cases:", demo_rows, "\n")
    
    cat("Original variables preserved: 20\n")
    cat("New derived variables: 5\n")
    cat("Total standardized DRUG variables: 25\n")
    
    cat(
      
      "Original unique drug names:",
      
      original_profile$original_unique_drugnames,
      
      "\n"
      
    )
    
    cat(
      
      "Normalized unique drug names:",
      
      standardized_summary$normalized_unique_drugnames,
      
      "\n"
      
    )
    
    cat(
      
      "Original unique ingredient labels:",
      
      original_profile$original_unique_ingredient_labels,
      
      "\n"
      
    )
    
    cat(
      
      "Normalized unique ingredient labels:",
      
      standardized_summary$normalized_unique_ingredient_labels,
      
      "\n"
      
    )
    
    cat(
      
      "Missing ingredient rows:",
      
      standardized_summary$rows_missing_ingredient,
      
      "\n"
      
    )
    
    cat(
      
      "Potential ingredient placeholders:",
      
      standardized_summary$ingredient_placeholder_rows,
      
      "\n"
      
    )
    
    cat(
      
      "Single-label recovery candidate rows:",
      
      sum(as.numeric(
        missing_candidates$drug_rows[
          missing_candidates$recovery_status ==
            "SINGLE_LABEL_CANDIDATE"
        ]
      )),
      
      "\n"
      
    )
    
    cat(
      
      "Ambiguous recovery candidate rows:",
      
      sum(as.numeric(
        missing_candidates$drug_rows[
          missing_candidates$recovery_status ==
            "AMBIGUOUS_MAPPING"
        ]
      )),
      
      "\n"
      
    )
    
    cat("Invalid drug roles:", invalid_roles, "\n")
    
    cat("Standardization rules:", nrow(rules), "\n")
    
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
    
    cat("Row count preservation: PASS\n")
    cat("Original field preservation: PASS\n")
    cat("Raw database integrity: PASS\n")
    cat("Clean database integrity: PASS\n")
    cat("Drug rows removed: 0\n")
    cat("Missing ingredients imputed: NO\n")
    cat("External dictionary applied: NO\n")
    cat("Combination labels split: NO\n")
    cat("Mapping candidates identified: YES\n")
    cat("GitHub changes: NONE\n")
    
    cat("\nSTAGE 06B COMPLETED\n")
    
  }
  
  run_drug_standardization()
  
})
