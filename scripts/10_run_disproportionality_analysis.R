
# ============================================================
# FDA Pharmacovigilance Data Analytics
# Stage 10: Primary Disproportionality Analysis
# Author: Ruslan Kurmashev
# Protocol: Version 1.0
# ============================================================

local({

  run_disproportionality <- function() {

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

    protected <- c(raw_db, clean_db)

    protocol_path <- file.path(
      project,
      "docs/statistical_analysis_protocol_2026Q3.md"
    )

    output_dir <- file.path(project, "output")

    provenance_path <- file.path(
      output_dir,
      "pv_protocol_provenance_2026Q3.csv"
    )

    stopifnot(
      all(file.exists(c(
        protected,
        analysis_db,
        protocol_path,
        provenance_path
      ))),
      dir.exists(output_dir)
    )

    started <- Sys.time()

    md5_before <- unname(
      tools::md5sum(protected)
    )

    protocol_md5 <- unname(
      tools::md5sum(protocol_path)
    )

    stopifnot(
      !anyNA(md5_before),

      protocol_md5 ==
        "f497602f2ef84c2721dcb5816bff93da"
    )

    # Verify databases against protocol provenance.

    provenance <- read.csv(
      provenance_path,
      stringsAsFactors = FALSE
    )

    database_files <- c(
      protected,
      analysis_db
    )

    expected_md5 <-
      provenance$MD5_At_Protocol_Definition[
        match(
          basename(database_files),
          provenance$File
        )
      ]

    # Accept only original or formally revalidated input provenance.
    current_md5 <- unname(tools::md5sum(database_files))
    expected_md5 <- unname(expected_md5)

    stopifnot(
      nrow(provenance) == length(database_files),
      anyDuplicated(provenance$File) == 0L,
      setequal(provenance$File, basename(database_files)),
      !anyNA(expected_md5),
      !anyNA(current_md5),
      !any(file.exists(paste0(database_files, ".wal"))),
      identical(expected_md5, c(
        "37f79e82afb2e56f1658a576053717c5",
        "ef9226e959b9c5e44c810675e8181d6a",
        "c6a2bc1ea3e7db2782428600d879c815"
      )),
      identical(current_md5[1:2], expected_md5[1:2])
    )

    provenance_mode <- "ORIGINAL_PROTOCOL"

    if (!identical(current_md5, expected_md5)) {

      recovery_path <- file.path(
        output_dir, "pv_recovery_provenance_2026Q3.csv"
      )
      validation_path <- file.path(
        output_dir, "pv_recovery_validation_2026Q3.csv"
      )

      stopifnot(
        file.exists(recovery_path),
        file.exists(validation_path)
      )

      recovery <- read.csv(
        recovery_path, stringsAsFactors = FALSE
      )
      recovery_validation <- read.csv(
        validation_path, stringsAsFactors = FALSE
      )

      required_recovery_fields <- c(
        "File", "Original_Protocol_MD5", "Revalidated_MD5",
        "Recovery_Status", "Checks_Passed", "Checks_Total",
        "Stage10_Tables_Remaining", "Protocol_MD5",
        "Original_Provenance_MD5", "Validation_Report_MD5"
      )
      required_validation_fields <- c(
        "Check", "Missing_Rows", "Unexpected_Rows", "Status"
      )

      stopifnot(
        all(required_recovery_fields %in% names(recovery)),
        all(required_validation_fields %in% names(recovery_validation)),
        nrow(recovery) == length(database_files),
        anyDuplicated(recovery$File) == 0L,
        setequal(recovery$File, basename(database_files)),
        !anyNA(recovery[, required_recovery_fields, drop = FALSE]),
        !anyNA(recovery_validation[, required_validation_fields, drop = FALSE])
      )

      recovery <- recovery[
        match(basename(database_files), recovery$File),
        , drop = FALSE
      ]

      original_provenance_md5 <- unname(
        tools::md5sum(provenance_path)
      )
      recovery_validation_md5 <- unname(
        tools::md5sum(validation_path)
      )

      required_checks <- c(
        "Original DEMO fields",
        "Original DRUG fields",
        "Original REAC fields",
        "Normalized drug identities and roles",
        "Normalized PT and recurrence labels",
        "Case-ingredient associations and role flags",
        "Case-PT associations and source multiplicity",
        "Case-outcome associations",
        "Case-level cohort eligibility",
        "Case-level reaction burden",
        "Case-level safety and no-event indicators"
      )

      stopifnot(
        nrow(recovery_validation) == 11L,
        anyDuplicated(recovery_validation$Check) == 0L,
        setequal(recovery_validation$Check, required_checks),
        all(recovery_validation$Status == "PASS"),
        all(recovery_validation$Missing_Rows == 0),
        all(recovery_validation$Unexpected_Rows == 0),
        all(recovery$Recovery_Status == "REVALIDATED"),
        all(recovery$Checks_Passed == 11),
        all(recovery$Checks_Total == 11),
        all(recovery$Stage10_Tables_Remaining == 0),
        all(recovery$Protocol_MD5 == protocol_md5),
        all(recovery$Original_Provenance_MD5 == original_provenance_md5),
        all(recovery$Validation_Report_MD5 == recovery_validation_md5),
        identical(unname(recovery$Original_Protocol_MD5), expected_md5),
        identical(unname(recovery$Revalidated_MD5), current_md5),
        identical(current_md5[3], "bc12ff4716b3dd997bdd2f8282550695")
      )

      provenance_mode <- "REVALIDATED_AFTER_ROLLBACK"

      cat("\n--- RECOVERY PROVENANCE VALIDATION ---\n")
      cat("Original protocol: PASS\n")
      cat("Original provenance: PASS\n")
      cat("Recovery validation report: PASS\n")
      cat("Exact content comparisons: 11/11\n")
      cat("Revalidated database checksum: PASS\n")

    }

    cat("\n--- PROTOCOL INTEGRITY ---\n")
    cat("Protocol version: 1.0\n")
    cat("Protocol MD5:", protocol_md5, "\n")
    cat("Protocol integrity: PASS\n")
    cat("Provenance mode:", provenance_mode, "\n")
    cat("Raw database MD5:", current_md5[1], "\n")
    cat("Clean database MD5:", current_md5[2], "\n")
    cat("Analysis database MD5:", current_md5[3], "\n")
    cat("Database provenance: PASS\n")

    # --------------------------------------------------------
    # 2. Database connection
    # --------------------------------------------------------

    con <- DBI::dbConnect(
      duckdb::duckdb(),
      dbdir = analysis_db
    )

    transaction_active <- FALSE

    on.exit({

      if (!is.null(con)) {

        if (transaction_active) {
          try(
            DBI::dbRollback(con),
            silent = TRUE
          )
        }

        try(
          DBI::dbDisconnect(
            con, shutdown = TRUE
          ),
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
      "standardized_drug",
      "standardized_reac",
      "pv_case_drug",
      "pv_case_reaction",
      "pv_case_eligibility",
      "pv_case_safety"
    )

    targets <- c(
      "pv_ps_drug_margins",
      "pv_ps_event_margins",
      "pv_ps_disproportionality",
      "pv_ps_screening_summary",
      "pv_ps_validation",
      "pv_ps_independent_checks",
      "pv_ps_formula_tests",
      "pv_ps_top_sdr",
      "pv_ps_run_metadata"
    )

    existing <- DBI::dbListTables(con)

    stopifnot(
      all(required %in% existing)
    )

    if (any(targets %in% existing)) {
      stop(
        "Stage 10 tables already exist. ",
        "No overwrite permitted."
      )
    }

    output_paths <- file.path(
      output_dir,
      paste0(targets, "_2026Q3.csv")
    )

    if (any(file.exists(output_paths))) {
      stop("Stage 10 output files already exist.")
    }

    execute("SET threads = 2")

    cat("\n--- ANALYSIS ENVIRONMENT ---\n")

    print(query("SHOW DATABASES"))

    # --------------------------------------------------------
    # 3. Reusable SQL statistical engine
    # --------------------------------------------------------

    # Input: a, b, c, d and n.
    #
    # Explicit DOUBLE arithmetic prevents integer overflow.
    # No continuity correction of ROR or PRR.
    # All zero-cell tables receive a separate review status.

    metrics_sql <- function(input_sql) {

      paste0(

        "WITH contingency AS (",

        input_sql,

        "),

        numeric_cells AS (

          SELECT

            *,

            CAST(a AS DOUBLE) AS aa,
            CAST(b AS DOUBLE) AS bb,
            CAST(c AS DOUBLE) AS cc,
            CAST(d AS DOUBLE) AS dd,
            CAST(n AS DOUBLE) AS nn,

            (a = 0 OR b = 0 OR c = 0 OR d = 0)
              AS has_zero_cell

          FROM contingency

        ),

        measures AS (

          SELECT

            *,

            CASE WHEN NOT has_zero_cell

              THEN aa * dd / (bb * cc)

            END AS ror,

            CASE WHEN NOT has_zero_cell

              THEN SQRT(
                1.0/aa + 1.0/bb +
                1.0/cc + 1.0/dd
              )

            END AS se_log_ror,

            CASE WHEN NOT has_zero_cell

              THEN

                (aa / (aa + bb)) /
                (cc / (cc + dd))

            END AS prr,

            CASE WHEN NOT has_zero_cell

              THEN

                nn * POWER(

                  GREATEST(
                    ABS(aa*dd - bb*cc) - nn/2.0,
                    0.0
                  ),

                  2

                ) /

                (
                  (aa+bb) *
                  (cc+dd) *
                  (aa+cc) *
                  (bb+dd)
                )

            END AS chisq_yates

          FROM numeric_cells

        ),

        intervals AS (

          SELECT

            *,

            EXP(
              LN(ror) - 1.96 * se_log_ror
            ) AS ror_lower95,

            EXP(
              LN(ror) + 1.96 * se_log_ror
            ) AS ror_upper95

          FROM measures

        ),

        screening AS (

          SELECT

            *,

            CASE WHEN NOT has_zero_cell

              THEN a >= 3 AND ror_lower95 > 1

            END AS ror_flag,

            CASE WHEN NOT has_zero_cell

              THEN

                a >= 3
                AND prr >= 2
                AND chisq_yates >= 4

            END AS prr_flag

          FROM intervals

        )

        SELECT

          * EXCLUDE (aa, bb, cc, dd, nn),

          CASE

            WHEN has_zero_cell
              THEN 'REVIEW_ZERO_CELL'

            WHEN a < 3
              THEN 'BELOW_MINIMUM_COUNT'

            WHEN ror_flag AND prr_flag
              THEN 'BOTH_CRITERIA'

            WHEN ror_flag
              THEN 'ROR_ONLY'

            WHEN prr_flag
              THEN 'PRR_ONLY'

            ELSE 'NO_FLAG'

          END AS screening_status

        FROM screening"

      )

    }

    # --------------------------------------------------------
    # 4. Independent R implementation
    # --------------------------------------------------------

    r_reference <- function(a, b, c, d) {

      x <- as.numeric(c(a, b, c, d))

      stopifnot(
        all(is.finite(x)),
        all(x >= 0),
        all(x == floor(x)),
        sum(x) > 0
      )

      if (any(x == 0)) {

        return(list(

          ror = NA_real_,
          ror_lower95 = NA_real_,
          ror_upper95 = NA_real_,
          prr = NA_real_,
          chisq_yates = NA_real_,
          ror_flag = NA,
          prr_flag = NA,
          screening_status = "REVIEW_ZERO_CELL"

        ))

      }

      a <- x[1]
      b <- x[2]
      c <- x[3]
      d <- x[4]

      ror <- (a*d)/(b*c)

      se <- sqrt(
        1/a + 1/b + 1/c + 1/d
      )

      lower <- exp(log(ror) - 1.96*se)
      upper <- exp(log(ror) + 1.96*se)

      prr <- (a/(a+b))/(c/(c+d))

      chi <- unname(

        suppressWarnings(

          stats::chisq.test(

            matrix(
              c(a,b,c,d),
              nrow = 2,
              byrow = TRUE
            ),

            correct = TRUE

          )$statistic

        )

      )

      ror_flag <- a >= 3 && lower > 1

      prr_flag <- a >= 3 &&
        prr >= 2 &&
        chi >= 4

      status <- if (a < 3) {

        "BELOW_MINIMUM_COUNT"

      } else if (ror_flag && prr_flag) {

        "BOTH_CRITERIA"

      } else if (ror_flag) {

        "ROR_ONLY"

      } else if (prr_flag) {

        "PRR_ONLY"

      } else {

        "NO_FLAG"

      }

      list(
        ror = ror,
        ror_lower95 = lower,
        ror_upper95 = upper,
        prr = prr,
        chisq_yates = chi,
        ror_flag = ror_flag,
        prr_flag = prr_flag,
        screening_status = status
      )

    }

    same_number <- function(x, y) {

      isTRUE(
        all.equal(
          as.numeric(x),
          as.numeric(y),
          tolerance = 1e-8
        )
      )

    }

    compare_metrics <- function(row, ref) {

      metric_names <- c(
        "ror",
        "ror_lower95",
        "ror_upper95",
        "prr",
        "chisq_yates"
      )

      numeric_match <- all(

        vapply(

          metric_names,

          function(field) {

            same_number(
              row[[field]],
              ref[[field]]
            )

          },

          logical(1)

        )

      )

      flags_match <- identical(
        as.logical(row$ror_flag),
        as.logical(ref$ror_flag)
      ) && identical(
        as.logical(row$prr_flag),
        as.logical(ref$prr_flag)
      )

      status_match <- identical(
        as.character(row$screening_status),
        as.character(ref$screening_status)
      )

      numeric_match &&
        flags_match &&
        status_match

    }

    # --------------------------------------------------------
    # 5. Verify the actual SQL engine using synthetic data
    # --------------------------------------------------------

    synthetic <- query(metrics_sql("

      SELECT

        *,

        a+b+c+d AS n

      FROM (

        VALUES

          ('POSITIVE', 20, 80, 40, 860),

          ('NEUTRAL', 10, 90, 90, 810),

          ('SPARSE', 2, 8, 5, 985),

          ('ZERO_C', 5, 95, 0, 900),

          ('ZERO_B', 5, 0, 20, 975),

          ('ZERO_D', 10, 20, 30, 0),

          ('ZERO_A', 0, 20, 30, 950),

          ('LARGE_COUNTS',
            100000, 100000, 100000, 100000),

          ('NEGATIVE_ASSOCIATION',
            5, 95, 500, 400)

      ) AS t(test_name, a, b, c, d)

    "))

    formula_tests <- do.call(

      rbind,

      lapply(seq_len(nrow(synthetic)), function(i) {

        row <- synthetic[i, , drop = FALSE]

        ref <- r_reference(
          row$a,
          row$b,
          row$c,
          row$d
        )

        data.frame(

          Test = row$test_name,

          SQL_R_Match =
            compare_metrics(row, ref),

          Status = row$screening_status

        )

      })

    )

    cat("\n--- SQL FORMULA VALIDATION ---\n")
    print(formula_tests, row.names = FALSE)

    stopifnot(all(formula_tests$SQL_R_Match))

    # Additional fixed reference checks.

    positive <- synthetic[
      synthetic$test_name == "POSITIVE", ]

    stopifnot(
      same_number(positive$ror, 5.375),
      same_number(positive$prr, 4.5),
      positive$ror_flag,
      positive$prr_flag
    )

    # --------------------------------------------------------
    # 6. Begin transactional processing
    # --------------------------------------------------------

    DBI::dbBegin(con)

    transaction_active <- TRUE

    # --------------------------------------------------------
    # 7. Construct primary analysis population
    # --------------------------------------------------------

    execute("

      CREATE TEMP TABLE ps_population AS

      SELECT caseid

      FROM pv_case_eligibility

      WHERE eligible_ps

    ")

    N <- scalar("
      SELECT COUNT(*)
      FROM ps_population
    ")

    stopifnot(N == 421330)

    execute("

      CREATE TEMP TABLE ps_drugs AS

      SELECT

        d.caseid,
        d.ingredient_label

      FROM pv_case_drug d

      INNER JOIN ps_population p

        ON d.caseid = p.caseid

      WHERE d.has_ps

    ")

    # Each eligible PS case must contain exactly
    # one reported ingredient label in this quarter.

    exposure_errors <- scalar("

      SELECT COUNT(*)

      FROM (

        SELECT

          p.caseid,

          COUNT(d.ingredient_label) AS n

        FROM ps_population p

        LEFT JOIN ps_drugs d

          ON p.caseid = d.caseid

        GROUP BY p.caseid

        HAVING COUNT(d.ingredient_label) <> 1

      ) t

    ")

    stopifnot(exposure_errors == 0)

    execute("

      CREATE TEMP TABLE ps_events AS

      SELECT

        r.caseid,
        r.reaction_pt

      FROM pv_case_reaction r

      INNER JOIN ps_population p

        ON r.caseid = p.caseid

      WHERE r.reaction_pt <> 'NO ADVERSE EVENT'

    ")

    # NO ADVERSE EVENT-only cases remain in N.

    cat("\n--- PRIMARY POPULATION ---\n")
    cat("Eligible PS cases:", N, "\n")

    cat(
      "PS exposure associations:",
      scalar("SELECT COUNT(*) FROM ps_drugs"),
      "\n"
    )

    cat(
      "Target reaction associations:",
      scalar("SELECT COUNT(*) FROM ps_events"),
      "\n"
    )

    # --------------------------------------------------------
    # 8. Calculate drug and event margins
    # --------------------------------------------------------

    execute("

      CREATE TABLE pv_ps_drug_margins AS

      SELECT

        ingredient_label,

        COUNT(*) AS drug_cases

      FROM ps_drugs

      GROUP BY ingredient_label

    ")

    execute("

      CREATE TABLE pv_ps_event_margins AS

      SELECT

        reaction_pt,

        COUNT(*) AS event_cases

      FROM ps_events

      GROUP BY reaction_pt

    ")

    drug_labels <- scalar("
      SELECT COUNT(*)
      FROM pv_ps_drug_margins
    ")

    event_labels <- scalar("
      SELECT COUNT(*)
      FROM pv_ps_event_margins
    ")

    stopifnot(

      drug_labels == 2808,

      scalar("
        SELECT SUM(drug_cases)
        FROM pv_ps_drug_margins
      ") == N,

      scalar("
        SELECT COUNT(*)
        FROM pv_ps_event_margins
        WHERE reaction_pt = 'NO ADVERSE EVENT'
      ") == 0

    )

    cat("\n--- ANALYTICAL MARGINS ---\n")
    cat("Drug labels:", drug_labels, "\n")
    cat("Target PT labels:", event_labels, "\n")

    cat(
      "Possible drug-event combinations:",
      drug_labels * event_labels,
      "\n"
    )

    # --------------------------------------------------------
    # 9. Construct observed joint counts
    # --------------------------------------------------------

    execute("

      CREATE TEMP TABLE ps_joint_counts AS

      SELECT

        d.ingredient_label,

        r.reaction_pt,

        COUNT(*) AS a

      FROM ps_drugs d

      INNER JOIN ps_events r

        ON d.caseid = r.caseid

      GROUP BY

        d.ingredient_label,
        r.reaction_pt

    ")

    joint_pairs <- scalar("
      SELECT COUNT(*)
      FROM ps_joint_counts
    ")

    cat("\n--- OBSERVED DRUG-EVENT PAIRS ---\n")
    cat("Observed combinations:", joint_pairs, "\n")

    # --------------------------------------------------------
    # 10. Construct the 2x2 contingency tables
    # --------------------------------------------------------

    execute(paste0("

      CREATE TEMP TABLE ps_contingency AS

      SELECT

        j.ingredient_label,

        j.reaction_pt,

        j.a,

        d.drug_cases - j.a AS b,

        r.event_cases - j.a AS c,

        ", N, " -
          d.drug_cases -
          r.event_cases +
          j.a AS d,

        ", N, " AS n,

        d.drug_cases,

        r.event_cases

      FROM ps_joint_counts j

      INNER JOIN pv_ps_drug_margins d

        ON j.ingredient_label =
           d.ingredient_label

      INNER JOIN pv_ps_event_margins r

        ON j.reaction_pt =
           r.reaction_pt

    "))

    # --------------------------------------------------------
    # 11. Validate all contingency tables
    # --------------------------------------------------------

    contingency_validation <- query("

      SELECT

        COUNT(*) AS evaluated_pairs,

        COUNT(*) FILTER (
          WHERE a < 0 OR b < 0 OR c < 0 OR d < 0
        ) AS negative_cells,

        COUNT(*) FILTER (
          WHERE a + b + c + d <> n
        ) AS incorrect_total,

        COUNT(*) FILTER (
          WHERE a + b <> drug_cases
        ) AS incorrect_drug_margin,

        COUNT(*) FILTER (
          WHERE a + c <> event_cases
        ) AS incorrect_event_margin,

        COUNT(*) FILTER (
          WHERE a < 1
        ) AS invalid_observed_joint_counts,

        COUNT(*) FILTER (
          WHERE a IS NULL
             OR b IS NULL
             OR c IS NULL
             OR d IS NULL
             OR n IS NULL
        ) AS missing_cells

      FROM ps_contingency

    ")

    cat("\n--- CONTINGENCY TABLE VALIDATION ---\n")
    print(contingency_validation, row.names = FALSE)

    stopifnot(

      contingency_validation$evaluated_pairs ==
        joint_pairs,

      all(
        as.numeric(
          contingency_validation[1, -1]
        ) == 0
      )

    )

    # Each event association must contribute once
    # because each PS case has exactly one PS label.

    total_joint <- scalar("
      SELECT SUM(a)
      FROM ps_joint_counts
    ")

    total_events <- scalar("
      SELECT COUNT(*)
      FROM ps_events
    ")

    stopifnot(total_joint == total_events)

    # Reconcile every event margin independently.

    event_margin_errors <- scalar("

      WITH observed AS (

        SELECT

          reaction_pt,

          SUM(a) AS joint_cases

        FROM ps_joint_counts

        GROUP BY reaction_pt

      )

      SELECT COUNT(*)

      FROM pv_ps_event_margins e

      FULL OUTER JOIN observed j

        ON e.reaction_pt = j.reaction_pt

      WHERE e.event_cases
        IS DISTINCT FROM j.joint_cases

    ")

    stopifnot(event_margin_errors == 0)

    # --------------------------------------------------------
    # 12. Calculate real ROR, PRR and confidence intervals
    # --------------------------------------------------------

    execute(paste0(

      "CREATE TABLE pv_ps_disproportionality AS ",

      metrics_sql(
        "SELECT * FROM ps_contingency"
      )

    ))

    # --------------------------------------------------------
    # 13. Screening result summary
    # --------------------------------------------------------

    screening_summary <- query("

      SELECT

        screening_status,

        COUNT(*) AS drug_event_pairs,

        COUNT(DISTINCT ingredient_label)
          AS distinct_drug_labels,

        COUNT(DISTINCT reaction_pt)
          AS distinct_reaction_labels,

        SUM(a) AS joint_case_associations,

        ROUND(

          COUNT(*) * 100.0 /

          (
            SELECT COUNT(*)
            FROM pv_ps_disproportionality
          ),

          4

        ) AS percent_observed_pairs

      FROM pv_ps_disproportionality

      GROUP BY screening_status

      ORDER BY drug_event_pairs DESC

    ")

    cat("\n--- PRIMARY SCREENING RESULTS ---\n")
    print(screening_summary, row.names = FALSE)

    # --------------------------------------------------------
    # 14. Overall screening metrics
    # --------------------------------------------------------

    overall <- query("

      SELECT

        COUNT(*) AS observed_pairs,

        COUNT(*) FILTER (
          WHERE NOT has_zero_cell
        ) AS estimable_pairs,

        COUNT(*) FILTER (
          WHERE has_zero_cell
        ) AS zero_cell_pairs,

        COUNT(*) FILTER (
          WHERE a >= 3 AND NOT has_zero_cell
        ) AS eligible_for_automated_screening,

        COUNT(*) FILTER (
          WHERE ror_flag
        ) AS ror_flagged_pairs,

        COUNT(*) FILTER (
          WHERE prr_flag
        ) AS prr_flagged_pairs,

        COUNT(*) FILTER (
          WHERE ror_flag AND prr_flag
        ) AS both_criteria_pairs,

        COUNT(*) FILTER (
          WHERE ror_flag OR prr_flag
        ) AS either_criterion_pairs,

        COUNT(DISTINCT ingredient_label) FILTER (
          WHERE ror_flag AND prr_flag
        ) AS drugs_with_both_criteria,

        COUNT(DISTINCT reaction_pt) FILTER (
          WHERE ror_flag AND prr_flag
        ) AS reactions_with_both_criteria

      FROM pv_ps_disproportionality

    ")

    cat("\n--- OVERALL DISPROPORTIONALITY RESULTS ---\n")
    print(overall, row.names = FALSE)

    # --------------------------------------------------------
    # 15. Validate all statistical results
    # --------------------------------------------------------

    validation <- query("

      SELECT

        COUNT(*) FILTER (
          WHERE a < 1
             OR b < 0
             OR c < 0
             OR d < 0
        ) AS invalid_cells,

        COUNT(*) FILTER (
          WHERE a+b+c+d <> n
             OR a+b <> drug_cases
             OR a+c <> event_cases
        ) AS incorrect_margins,

        COUNT(*) FILTER (

          WHERE NOT has_zero_cell

            AND (

              ror IS NULL
              OR prr IS NULL
              OR chisq_yates IS NULL
              OR ror_lower95 IS NULL
              OR ror_upper95 IS NULL

              OR NOT isfinite(ror)
              OR NOT isfinite(prr)
              OR NOT isfinite(chisq_yates)
              OR NOT isfinite(ror_lower95)
              OR NOT isfinite(ror_upper95)

              OR ror <= 0
              OR prr <= 0
              OR chisq_yates < 0

            )

        ) AS invalid_statistical_estimates,

        COUNT(*) FILTER (

          WHERE NOT has_zero_cell

            AND (

              ror_lower95 <= 0
              OR ror_lower95 > ror
              OR ror_upper95 < ror

            )

        ) AS invalid_confidence_intervals,

        COUNT(*) FILTER (

          WHERE has_zero_cell

            AND (

              ror IS NOT NULL
              OR prr IS NOT NULL
              OR chisq_yates IS NOT NULL
              OR ror_lower95 IS NOT NULL
              OR ror_upper95 IS NOT NULL
              OR ror_flag IS NOT NULL
              OR prr_flag IS NOT NULL

            )

        ) AS zero_cell_policy_violations,

        COUNT(*) FILTER (

          WHERE a < 3

            AND (

              COALESCE(ror_flag, FALSE)
              OR COALESCE(prr_flag, FALSE)

            )

        ) AS minimum_count_violations,

        COUNT(*) FILTER (

          WHERE NOT has_zero_cell

            AND ror_flag IS DISTINCT FROM

              (a >= 3 AND ror_lower95 > 1)

        ) AS incorrect_ror_flags,

        COUNT(*) FILTER (

          WHERE NOT has_zero_cell

            AND prr_flag IS DISTINCT FROM

              (
                a >= 3
                AND prr >= 2
                AND chisq_yates >= 4
              )

        ) AS incorrect_prr_flags,

        COUNT(*) FILTER (
          WHERE reaction_pt = 'NO ADVERSE EVENT'
        ) AS prohibited_target_terms

      FROM pv_ps_disproportionality

    ")

    validation$duplicate_pair_keys <- scalar("

      SELECT COUNT(*)

      FROM (

        SELECT
          ingredient_label,
          reaction_pt

        FROM pv_ps_disproportionality

        GROUP BY ALL

        HAVING COUNT(*) > 1

      ) t

    ")

    validation$event_margin_errors <-
      event_margin_errors

    validation$pair_count_difference <-
      scalar("
        SELECT COUNT(*)
        FROM pv_ps_disproportionality
      ") - joint_pairs

    cat("\n--- STATISTICAL VALIDATION ---\n")
    print(validation, row.names = FALSE)

    stopifnot(
      all(
        as.numeric(unlist(
          validation,
          use.names = FALSE
        )) == 0
      )
    )

    # --------------------------------------------------------
    # 16. Independent checks against original standardized data
    # --------------------------------------------------------

    # Deterministic sample of up to three combinations
    # from each observed screening category.
    #
    # Recalculate a,b,c,d directly from source tables,
    # then compare DuckDB metrics against base R.

    sample_pairs <- query("

      SELECT * EXCLUDE (sample_rank)

      FROM (

        SELECT

          *,

          ROW_NUMBER() OVER (

            PARTITION BY screening_status

            ORDER BY
              a DESC,
              ingredient_label,
              reaction_pt

          ) AS sample_rank

        FROM pv_ps_disproportionality

      ) t

      WHERE sample_rank <= 3

      ORDER BY
        screening_status,
        sample_rank

    ")

    stopifnot(nrow(sample_pairs) > 0)

    independent_checks <- do.call(

      rbind,

      lapply(

        seq_len(nrow(sample_pairs)),

        function(i) {

          row <- sample_pairs[i, , drop = FALSE]

          drug <- as.character(
            DBI::dbQuoteString(
              con, row$ingredient_label
            )
          )

          event <- as.character(
            DBI::dbQuoteString(
              con, row$reaction_pt
            )
          )

          direct <- query(paste0("

            WITH target_drug AS (

              SELECT DISTINCT caseid

              FROM standardized_drug

              WHERE role_std = 'PS'

                AND ingredient_status =
                    'REPORTED_LABEL'

                AND prod_ai_std = ", drug, "

            ),

            target_event AS (

              SELECT DISTINCT caseid

              FROM standardized_reac

              WHERE reaction_pt = ", event, "

            )

            SELECT

              COUNT(*) FILTER (

                WHERE x.caseid IS NOT NULL
                  AND y.caseid IS NOT NULL

              ) AS a,

              COUNT(*) FILTER (

                WHERE x.caseid IS NOT NULL
                  AND y.caseid IS NULL

              ) AS b,

              COUNT(*) FILTER (

                WHERE x.caseid IS NULL
                  AND y.caseid IS NOT NULL

              ) AS c,

              COUNT(*) FILTER (

                WHERE x.caseid IS NULL
                  AND y.caseid IS NULL

              ) AS d

            FROM pv_case_eligibility p

            LEFT JOIN target_drug x

              ON p.caseid = x.caseid

            LEFT JOIN target_event y

              ON p.caseid = y.caseid

            WHERE p.eligible_ps

          "))

          cell_names <- c("a", "b", "c", "d")

          cell_match <- all(

            vapply(

              cell_names,

              function(field) {

                same_number(
                  row[[field]],
                  direct[[field]]
                )

              },

              logical(1)

            )

          )

          ref <- r_reference(
            direct$a,
            direct$b,
            direct$c,
            direct$d
          )

          metric_match <-
            compare_metrics(row, ref)

          data.frame(

            ingredient_label =
              row$ingredient_label,

            reaction_pt =
              row$reaction_pt,

            screening_status =
              row$screening_status,

            a = as.numeric(direct$a),
            b = as.numeric(direct$b),
            c = as.numeric(direct$c),
            d = as.numeric(direct$d),

            Direct_Cell_Match =
              cell_match,

            Independent_R_Metric_Match =
              metric_match,

            Passed =
              cell_match && metric_match

          )

        }

      )

    )

    cat("\n--- INDEPENDENT REAL-DATA CHECKS ---\n")
    print(independent_checks, row.names = FALSE)

    stopifnot(all(independent_checks$Passed))

    # --------------------------------------------------------
    # 17. Prioritized screening output
    # --------------------------------------------------------

    # Exploratory display prioritization.
    # Sorting by joint report count does not establish
    # clinical importance or comparative drug risk.

    top_sdr <- query("

      SELECT

        ingredient_label,
        reaction_pt,

        a, b, c, d, n,

        drug_cases,
        event_cases,

        ror,
        ror_lower95,
        ror_upper95,

        prr,
        chisq_yates,

        screening_status

      FROM pv_ps_disproportionality

      WHERE screening_status = 'BOTH_CRITERIA'

      ORDER BY

        a DESC,

        ror_lower95 DESC,

        ingredient_label,

        reaction_pt

      LIMIT 100

    ")

    cat("\n--- TOP 30 SDR CANDIDATES BY JOINT COUNT ---\n")

    print(

      head(

        top_sdr[, c(
          "ingredient_label",
          "reaction_pt",
          "a",
          "ror",
          "ror_lower95",
          "ror_upper95",
          "prr"
        )],

        30

      ),

      row.names = FALSE

    )

    # --------------------------------------------------------
    # 18. Additional result diagnostics
    # --------------------------------------------------------

    diagnostics <- query("

      SELECT

        COUNT(*) FILTER (
          WHERE a = 1
        ) AS one_report_pairs,

        COUNT(*) FILTER (
          WHERE a = 2
        ) AS two_report_pairs,

        COUNT(*) FILTER (
          WHERE a >= 3
        ) AS at_least_three_reports,

        COUNT(*) FILTER (
          WHERE b = 0
        ) AS zero_b_pairs,

        COUNT(*) FILTER (
          WHERE c = 0
        ) AS zero_c_pairs,

        COUNT(*) FILTER (
          WHERE d = 0
        ) AS zero_d_pairs,

        MAX(a) AS maximum_joint_reports

      FROM pv_ps_disproportionality

    ")

    cat("\n--- SPARSE AND ZERO-CELL DIAGNOSTICS ---\n")
    print(diagnostics, row.names = FALSE)

    # --------------------------------------------------------
    # 19. Save audit metadata
    # --------------------------------------------------------

    metadata <- data.frame(

      Period = "2026Q3",

      Cohort = "PS",

      Protocol_Version = "1.0",

      Protocol_MD5 = protocol_md5,

      Analysis_UTC = format(
        Sys.time(),
        tz = "UTC",
        usetz = TRUE
      ),

      Population_Cases = N,

      Drug_Labels = drug_labels,

      Target_PT_Labels = event_labels,

      Potential_Pairs =
        drug_labels * event_labels,

      Observed_Pairs = joint_pairs,

      Unobserved_Pairs =
        drug_labels * event_labels -
        joint_pairs,

      Minimum_Joint_Count = 3,

      SQL_Formula_Tests =
        nrow(formula_tests),

      Independent_Real_Data_Checks =
        nrow(independent_checks),

      All_Independent_Checks_Passed =
        all(independent_checks$Passed),

      Zero_Cell_Policy =
        "No automatic effect estimate or flag",

      Target_Excluded =
        "NO ADVERSE EVENT",

      R_Version = R.version.string,

      DuckDB_Version =
        query("SELECT version() AS v")$v[1],

      stringsAsFactors = FALSE

    )

    # Record the accepted input database provenance.
    metadata$Input_Provenance_Mode <- provenance_mode
    metadata$Input_Raw_MD5 <- current_md5[1]
    metadata$Input_Clean_MD5 <- current_md5[2]
    metadata$Input_Analysis_MD5 <- current_md5[3]

    # Verify the duplicate statistic agrees before removing it.
    stopifnot(same_number(metadata$Observed_Pairs, overall$observed_pairs))

    # Remove redundant columns before combining metadata.
    # DuckDB treats column identifiers as case-insensitive.

    overall_for_metadata <- overall[
      , !tolower(names(overall)) %in%
        tolower(names(metadata)),
      drop = FALSE
    ]

    metadata <- cbind(
      metadata,
      overall_for_metadata,
      diagnostics
    )

    # Validate case-insensitive column uniqueness.

    stopifnot(
      anyDuplicated(tolower(names(metadata))) == 0L
    )

    cat("\n--- METADATA SCHEMA VALIDATION ---\n")
    cat("Metadata columns:", ncol(metadata), "\n")
    cat("Duplicate column names: 0\n")
    cat("Metadata schema: PASS\n")

    audit_tables <- list(

      pv_ps_screening_summary =
        screening_summary,

      pv_ps_validation =
        validation,

      pv_ps_independent_checks =
        independent_checks,

      pv_ps_formula_tests =
        formula_tests,

      pv_ps_top_sdr =
        top_sdr,

      pv_ps_run_metadata =
        metadata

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
    # 20. Final integrity checks
    # --------------------------------------------------------

    stopifnot(

      scalar("
        SELECT COUNT(*)
        FROM standardized_demo
      ") == 421401,

      scalar("
        SELECT COUNT(*)
        FROM standardized_drug
      ") == 1582966,

      scalar("
        SELECT COUNT(*)
        FROM standardized_reac
      ") == 1362195,

      scalar("
        SELECT COUNT(*)
        FROM pv_case_drug
      ") == 638056,

      scalar("
        SELECT COUNT(*)
        FROM pv_case_reaction
      ") == 1339973,

      sum(
        as.numeric(
          screening_summary$drug_event_pairs
        )
      ) == joint_pairs,

      overall$estimable_pairs +
        overall$zero_cell_pairs == joint_pairs,

      identical(
        md5_before,
        unname(tools::md5sum(protected))
      ),

      identical(
        protocol_md5,
        unname(tools::md5sum(protocol_path))
      )

    )

    # --------------------------------------------------------
    # 21. Commit analysis results
    # --------------------------------------------------------

    DBI::dbCommit(con)

    transaction_active <- FALSE

    # --------------------------------------------------------
    # 22. Export aggregate results
    # --------------------------------------------------------

    # No CASEID or PRIMARYID values are exported.
    # COPY streams the full result without loading all
    # drug-event combinations into R memory.

    for (i in seq_along(targets)) {

      name <- targets[i]

      path <- as.character(

        DBI::dbQuoteString(
          con,
          output_paths[i]
        )

      )

      execute(paste0(

        "COPY (SELECT * FROM ",

        name,

        ") TO ",

        path,

        " (FORMAT CSV, HEADER TRUE)"

      ))

    }

    DBI::dbDisconnect(
      con,
      shutdown = TRUE
    )

    con <- NULL

    stopifnot(

      all(file.exists(output_paths)),

      identical(
        md5_before,
        unname(tools::md5sum(protected))
      )

    )

    elapsed <- as.numeric(

      difftime(
        Sys.time(),
        started,
        units = "secs"
      )

    )

    # --------------------------------------------------------
    # 23. Final summary
    # --------------------------------------------------------

    cat("\n============================================================\n")
    cat("FDA PRIMARY DISPROPORTIONALITY ANALYSIS SUMMARY\n")
    cat("============================================================\n")

    cat("Period: 2026Q3\n")
    cat("Protocol version: 1.0\n")
    cat("Protocol integrity: PASS\n")
    cat("Primary cohort:", N, "\n")

    cat("Drug labels:", drug_labels, "\n")
    cat("Target PT labels:", event_labels, "\n")

    cat(
      "Potential combinations:",
      drug_labels * event_labels,
      "\n"
    )

    cat(
      "Observed combinations:",
      joint_pairs, "\n"
    )

    cat(
      "Unobserved combinations:",
      drug_labels * event_labels - joint_pairs,
      "\n"
    )

    cat(
      "Estimable pairs:",
      as.numeric(overall$estimable_pairs),
      "\n"
    )

    cat(
      "Zero-cell review pairs:",
      as.numeric(overall$zero_cell_pairs),
      "\n"
    )

    cat(
      "Pairs eligible for automated screening:",
      as.numeric(
        overall$eligible_for_automated_screening
      ),
      "\n"
    )

    cat(
      "ROR flagged pairs:",
      as.numeric(overall$ror_flagged_pairs),
      "\n"
    )

    cat(
      "PRR flagged pairs:",
      as.numeric(overall$prr_flagged_pairs),
      "\n"
    )

    cat(
      "Both criteria:",
      as.numeric(overall$both_criteria_pairs),
      "\n"
    )

    cat(
      "Either criterion:",
      as.numeric(overall$either_criterion_pairs),
      "\n"
    )

    cat(
      "Drug labels meeting both criteria:",
      as.numeric(overall$drugs_with_both_criteria),
      "\n"
    )

    cat(
      "PT labels meeting both criteria:",
      as.numeric(
        overall$reactions_with_both_criteria
      ),
      "\n"
    )

    cat(
      "SQL formula tests:",
      sum(formula_tests$SQL_R_Match),
      "/",
      nrow(formula_tests),
      "\n"
    )

    cat(
      "Independent real-data checks:",
      sum(independent_checks$Passed),
      "/",
      nrow(independent_checks),
      "\n"
    )

    cat(
      "Statistical validation checks:",
      ncol(validation),
      "\n"
    )

    cat(
      "Exported CSV files:",
      length(output_paths),
      "\n"
    )

    cat(
      "Full results CSV size (MiB):",

      round(

        file.info(

          file.path(
            output_dir,
            "pv_ps_disproportionality_2026Q3.csv"
          )

        )$size / 1024^2,

        2

      ),

      "\n"
    )

    cat(
      "Execution time (seconds):",
      round(elapsed, 2),
      "\n"
    )

    cat("Contingency table validation: PASS\n")
    cat("Event margin reconciliation: PASS\n")
    cat("Independent R metric validation: PASS\n")
    cat("Raw and clean database integrity: PASS\n")
    cat("Primary ROR calculated: YES\n")
    cat("Primary PRR calculated: YES\n")
    cat("Sensitivity analysis performed: NO\n")
    cat("Clinical causality established: NO\n")
    cat("Clinical safety signals validated: NO\n")
    cat("GitHub changes: NONE\n")

    cat("\nSTAGE 10 COMPLETED\n")

  }

  run_disproportionality()

})
