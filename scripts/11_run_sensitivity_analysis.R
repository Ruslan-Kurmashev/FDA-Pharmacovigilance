# FDA Pharmacovigilance Data Analytics
# Stage 11: Sensitivity Analysis (Protocol 1.0; implementation revision 11.2)
# Author: Ruslan Kurmashev
# The verified Stage 10 database is attached READ_ONLY.
# Full sensitivity results live in a separate DuckDB database.
local({
  run_sensitivity <- function() {
    started <- Sys.time()
    project <- normalizePath(getwd(), winslash = "/")
    stopifnot(basename(project) == "FDA-Pharmacovigilance",
              requireNamespace("DBI", quietly = TRUE),
              requireNamespace("duckdb", quietly = TRUE))
    protected <- file.path(project, c(
      "database/fda_2026q3.duckdb",
      "database/fda_2026q3_clean.duckdb",
      "database/fda_2026q3_analysis.duckdb",
      "docs/statistical_analysis_protocol_2026Q3.md"))
    expected_md5 <- c("37f79e82afb2e56f1658a576053717c5",
                      "ef9226e959b9c5e44c810675e8181d6a",
                      "6bc39a3f296a58668b1931b273b22887",
                      "f497602f2ef84c2721dcb5816bff93da")
    stopifnot(all(file.exists(protected)),
              !any(file.exists(paste0(protected[1:3], ".wal"))),
              identical(unname(tools::md5sum(protected)), expected_md5))
    final_db <- file.path(project, "database/fda_2026q3_sensitivity.duckdb")
    output_dir <- file.path(project, "output")
    exports <- c("pv_sensitivity_cohort_summary", "pv_sensitivity_screening_summary",
                 "pv_sensitivity_comparison_summary", "pv_sensitivity_transition_summary",
                 "pv_sensitivity_flag_transitions", "pv_sensitivity_primary_stability",
                 "pv_sensitivity_stability_summary", "pv_sensitivity_validation",
                 "pv_sensitivity_independent_checks", "pv_sensitivity_formula_tests",
                 "pv_sensitivity_run_metadata")
    final_csv <- file.path(output_dir, paste0(exports, "_2026Q3.csv"))
    stopifnot(dir.exists(output_dir), !any(file.exists(c(final_db, paste0(final_db,".wal"), final_csv))))
    temp_db <- tempfile("stage11_", tmpdir = dirname(final_db), fileext = ".duckdb")
    temp_dir <- tempfile("stage11_exports_", tmpdir = output_dir)
    stopifnot(dir.create(temp_dir))
    con <- NULL
    transaction_active <- FALSE
    published <- character()
    completed <- FALSE
    on.exit({
      if (!is.null(con)) {
        if (transaction_active) try(DBI::dbRollback(con), silent = TRUE)
        try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
      }
      unlink(c(temp_db, paste0(temp_db, ".wal")))
      unlink(temp_dir, recursive = TRUE)
      if (!completed && length(published)) unlink(published)
    }, add = TRUE)
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = temp_db)
    execute <- function(sql) invisible(DBI::dbExecute(con, sql))
    query <- function(sql) DBI::dbGetQuery(con, sql)
    scalar <- function(sql) as.numeric(query(sql)[[1]][1])
    quote <- function(x) as.character(DBI::dbQuoteString(con, x))
    execute("SET threads = 2")
    execute(paste0("ATTACH ", quote(protected[3]), " AS base_src (READ_ONLY)"))
    cat("\n--- STAGE 11 SOURCE INTEGRITY ---\n")
    cat("Implementation revision: 11.2 (direct CTAS)\n")
    cat("Stage 10 database: READ ONLY\nProtocol and source MD5: PASS\n")
    stopifnot(scalar("SELECT COUNT(*) FROM base_src.main.pv_ps_disproportionality") == 335326,
              scalar("SELECT COUNT(*) FROM base_src.main.pv_ps_disproportionality WHERE ror_flag AND prr_flag") == 47896,
              scalar("SELECT COUNT(*) FROM base_src.main.pv_ps_disproportionality WHERE ror_flag") == 51859,
              scalar("SELECT COUNT(*) FROM base_src.main.pv_ps_disproportionality WHERE n <> 421330 OR n IS NULL") == 0)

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


    # Four prespecified sensitivity scenarios. Primary PS results are reused.
    scenarios <- data.frame(
      cohort = c("PS_MATCHED", "PS_SS", "PS_EXCLUDE_NO_AE_ONLY", "PS_SS_EXCLUDE_NO_AE_ONLY"),
      expected_n = c(421329, 421329, 420959, 420958),
      role_set = c("PS", "PS_SS", "PS", "PS_SS"),
      eligibility = c("eligible_ps_ss", "eligible_ps_ss", "eligible_ps", "eligible_ps_ss"),
      exclude_no_ae = c(FALSE, FALSE, TRUE, TRUE), stringsAsFactors = FALSE)
    validation_rows <- list()
    independent_rows <- list()
    cohort_rows <- list()
    add_checks <- function(cohort, checks) {
      stopifnot(!anyNA(checks))
      validation_rows[[length(validation_rows) + 1L]] <<- data.frame(
        cohort = cohort, check_name = names(checks), violations = as.numeric(checks),
        passed = as.numeric(checks) == 0)
      if (any(checks != 0)) {
        print(tail(validation_rows, 1))
        stop("Sensitivity validation failed: ", cohort)
      }
    }
    DBI::dbBegin(con)
    transaction_active <- TRUE
    # Revision 11.2: create each scenario directly with CTAS.
    # Avoid inserting into an empty table derived from a constant cohort label.
    # No statistical formula or protocol definition is changed.
    column_sql <- function(table, alias = NULL, exclude = character()) {
      fields <- query(paste("DESCRIBE", table))$column_name
      fields <- fields[!fields %in% exclude]
      stopifnot(length(fields) > 0L, anyDuplicated(tolower(fields)) == 0L)
      fields <- as.character(DBI::dbQuoteIdentifier(con, fields))
      if (!is.null(alias)) fields <- paste0(alias, ".", fields)
      paste(fields, collapse = ", ")
    }
    # Reconcile both directions, separately reporting missing and extra rows.
    reconcile <- function(expected_sql, saved_sql, description) {
      diff <- query(paste0("WITH expected AS (", expected_sql,
        "), persisted AS (", saved_sql,
        "), missing_rows AS (SELECT * FROM expected EXCEPT ALL SELECT * FROM persisted),",
        " extra_rows AS (SELECT * FROM persisted EXCEPT ALL SELECT * FROM expected)",
        " SELECT (SELECT COUNT(*) FROM expected) AS expected_rows,",
        " (SELECT COUNT(*) FROM persisted) AS saved_rows,",
        " (SELECT COUNT(*) FROM missing_rows) AS missing_rows,",
        " (SELECT COUNT(*) FROM extra_rows) AS extra_rows"))
      if (diff$expected_rows != diff$saved_rows || diff$missing_rows != 0 || diff$extra_rows != 0) {
        cat("\n--- PERSISTENCE DIAGNOSTIC: ", description, " ---\n", sep="")
        print(diff, row.names=FALSE)
      }
      as.numeric(diff$missing_rows) + as.numeric(diff$extra_rows) +
        abs(as.numeric(diff$expected_rows) - as.numeric(diff$saved_rows))
    }
    scenario_tables <- data.frame(
      metrics = paste0("s11_work_metrics_", seq_len(nrow(scenarios))),
      drug = paste0("s11_work_drug_", seq_len(nrow(scenarios))),
      event = paste0("s11_work_event_", seq_len(nrow(scenarios))),
      stringsAsFactors=FALSE)
    persist_cohort <- function(target, source, cohort_label) {
      value_cols <- column_sql(source, alias="m")
      projected <- paste0("SELECT CAST(", cohort_label,
        " AS VARCHAR) AS cohort, ", value_cols, " FROM ", source, " m")
      execute(paste0("CREATE TABLE ", target, " AS ", projected))
      # No cohort filter is needed: the table contains only this scenario.
      label_errors <- scalar(paste0("SELECT COUNT(*) FROM ",target,
        " WHERE cohort IS DISTINCT FROM ",cohort_label))
      cat("\n--- PERSISTED SCENARIO TABLE: ",target," ---\n",sep="")
      print(query(paste0("SELECT cohort, COUNT(*) AS persisted_rows FROM ",target," GROUP BY cohort")),row.names=FALSE)
      diff <- reconcile(projected, paste0("SELECT * FROM ",target),target)
      diff + label_errors
    }
    union_sql <- function(tables, fields="*") {
      paste(paste0("SELECT ",fields," FROM ",tables),collapse=" UNION ALL ")
    }
    combine_tables <- function(target, parts) {
      fields <- column_sql(parts[1])
      # All scenario tables originate from the same formulas and schema.
      stopifnot(all(vapply(parts,function(t) identical(column_sql(t),fields),logical(1))))
      combined <- union_sql(parts,fields)
      execute(paste0("CREATE TABLE ",target," AS ",combined))
      # Check full contents, plus total row count, without relying on a filtered view.
      add_checks(target,c(combined_content_difference=reconcile(combined,
        paste0("SELECT ",fields," FROM ",target),target)))
    }
    # Exercise the revised storage path on small typed data before real scenarios.
    execute("CREATE TEMP TABLE s11_smoke_source AS SELECT * FROM (VALUES
      (1, 2.5::DOUBLE, TRUE), (2, NULL::DOUBLE, NULL::BOOLEAN),
      (3, 0.125::DOUBLE, FALSE)) t(pair_id, estimate, flag)")
    smoke_a <- persist_cohort("s11_smoke_a", "s11_smoke_source", quote("SMOKE_A"))
    smoke_b <- persist_cohort("s11_smoke_b", "s11_smoke_source", quote("SMOKE_B"))
    add_checks("STORAGE_SMOKE_TEST",c(direct_ctas_a=smoke_a,direct_ctas_b=smoke_b))
    combine_tables("s11_smoke_union",c("s11_smoke_a","s11_smoke_b"))
    add_checks("STORAGE_SMOKE_TEST",c(
      union_count_difference=abs(scalar("SELECT COUNT(*) FROM s11_smoke_union")-6),
      a_count_difference=abs(scalar("SELECT COUNT(*) FROM s11_smoke_union WHERE cohort='SMOKE_A'")-3),
      b_count_difference=abs(scalar("SELECT COUNT(*) FROM s11_smoke_union WHERE cohort='SMOKE_B'")-3),
      null_preservation_difference=abs(scalar("SELECT COUNT(*) FROM s11_smoke_union WHERE estimate IS NULL AND flag IS NULL")-2)))
    for (t in c("s11_smoke_union","s11_smoke_a","s11_smoke_b","s11_smoke_source")) execute(paste("DROP TABLE",t))
    cat("\nStorage smoke test: PASS\n")
    for (i in seq_len(nrow(scenarios))) {
      s <- scenarios[i, ]
      name <- s$cohort
      label <- quote(name)
      role_filter <- if (s$role_set == "PS") "has_ps" else "(has_ps OR has_ss)"
      direct_role <- if (s$role_set == "PS") "role_std = 'PS'" else "role_std IN ('PS','SS')"
      cohort_filter <- s$eligibility
      if (s$exclude_no_ae) cohort_filter <- paste0(cohort_filter,
        " AND NOT (no_adverse_event_pt_present AND n_pt_labels = 1)")
      execute(paste0("CREATE TEMP TABLE sens_population AS SELECT caseid
                     FROM base_src.main.pv_case_safety WHERE ", cohort_filter))
      N <- scalar("SELECT COUNT(*) FROM sens_population")
      stopifnot(N == s$expected_n)
      execute(paste0("CREATE TEMP TABLE sens_drugs AS
                     SELECT d.caseid,d.ingredient_label FROM base_src.main.pv_case_drug d
                     JOIN sens_population p USING(caseid) WHERE ", role_filter))
      execute("CREATE TEMP TABLE sens_events AS
               SELECT r.caseid,r.reaction_pt FROM base_src.main.pv_case_reaction r
               JOIN sens_population p USING(caseid) WHERE r.reaction_pt <> 'NO ADVERSE EVENT'")
      execute("CREATE TEMP TABLE sens_dm AS SELECT ingredient_label, COUNT(*) AS drug_cases
               FROM sens_drugs GROUP BY ingredient_label")
      execute("CREATE TEMP TABLE sens_em AS SELECT reaction_pt, COUNT(*) AS event_cases
               FROM sens_events GROUP BY reaction_pt")
      execute("CREATE TEMP TABLE sens_joint AS SELECT d.ingredient_label,r.reaction_pt,COUNT(*) AS a
               FROM sens_drugs d JOIN sens_events r USING(caseid) GROUP BY ALL")
      execute(paste0("CREATE TEMP TABLE sens_cells AS
                     SELECT j.ingredient_label,j.reaction_pt,j.a,
                     dm.drug_cases-j.a AS b,em.event_cases-j.a AS c,",
                     N,"-dm.drug_cases-em.event_cases+j.a AS d,",N," AS n,
                     dm.drug_cases,em.event_cases
                     FROM sens_joint j JOIN sens_dm dm USING(ingredient_label)
                     JOIN sens_em em USING(reaction_pt)"))
      # Validate case memberships and joint count independently from case-level degrees.
      source_checks <- c(
        duplicate_population = scalar("SELECT COUNT(*)-COUNT(DISTINCT caseid) FROM sens_population"),
        missing_drug_or_invalid_degree = scalar(paste0("SELECT COUNT(*) FROM (
          SELECT p.caseid,COUNT(d.ingredient_label) AS k FROM sens_population p
          LEFT JOIN sens_drugs d USING(caseid) GROUP BY p.caseid
          HAVING ", if (s$role_set == "PS") "k <> 1" else "k < 1", ") t")),
        duplicate_case_drug = scalar("SELECT COUNT(*) FROM (SELECT caseid,ingredient_label FROM sens_drugs GROUP BY ALL HAVING COUNT(*)>1) t"),
        duplicate_case_event = scalar("SELECT COUNT(*) FROM (SELECT caseid,reaction_pt FROM sens_events GROUP BY ALL HAVING COUNT(*)>1) t"),
        null_membership_keys = scalar("SELECT (SELECT COUNT(*) FROM sens_drugs WHERE caseid IS NULL OR ingredient_label IS NULL) +
          (SELECT COUNT(*) FROM sens_events WHERE caseid IS NULL OR reaction_pt IS NULL)"),
        joint_degree_balance = scalar("WITH d AS (SELECT caseid,COUNT(*) AS k FROM sens_drugs GROUP BY caseid),
          e AS (SELECT caseid,COUNT(*) AS k FROM sens_events GROUP BY caseid)
          SELECT ABS((SELECT COALESCE(SUM(a),0) FROM sens_joint) -
          (SELECT COALESCE(SUM(CAST(d.k AS HUGEINT)*e.k),0) FROM d JOIN e USING(caseid)))"),
        drug_margin_balance = scalar("SELECT ABS((SELECT SUM(drug_cases) FROM sens_dm)-(SELECT COUNT(*) FROM sens_drugs))"),
        event_margin_balance = scalar("SELECT ABS((SELECT SUM(event_cases) FROM sens_em)-(SELECT COUNT(*) FROM sens_events))"),
        invalid_cells = scalar(paste0("SELECT COUNT(*) FROM sens_cells WHERE a<1 OR b<0 OR c<0 OR d<0
          OR a+b+c+d<>n OR n<>",N," OR a+b<>drug_cases OR a+c<>event_cases
          OR a IS NULL OR b IS NULL OR c IS NULL OR d IS NULL")),
        joint_pair_count_difference = scalar("SELECT ABS((SELECT COUNT(*) FROM sens_joint)-(SELECT COUNT(*) FROM sens_cells))"))
      add_checks(name, source_checks)
      execute(paste0("CREATE TEMP TABLE sens_metrics AS ",metrics_sql("SELECT * FROM sens_cells")))
      result_checks <- query("SELECT
        COUNT(*) FILTER (WHERE NOT has_zero_cell AND (ror IS NULL OR prr IS NULL OR chisq_yates IS NULL
          OR ror_lower95 IS NULL OR ror_upper95 IS NULL OR NOT isfinite(ror) OR NOT isfinite(prr)
          OR NOT isfinite(chisq_yates) OR NOT isfinite(ror_lower95) OR NOT isfinite(ror_upper95)
          OR ror<=0 OR prr<=0 OR chisq_yates<0 OR ror_lower95<=0 OR ror_lower95>ror OR ror_upper95<ror)) AS invalid_estimates,
        COUNT(*) FILTER (WHERE has_zero_cell AND (ror IS NOT NULL OR prr IS NOT NULL OR chisq_yates IS NOT NULL
          OR ror_lower95 IS NOT NULL OR ror_upper95 IS NOT NULL OR ror_flag IS NOT NULL OR prr_flag IS NOT NULL)) AS zero_cell_violation,
        COUNT(*) FILTER (WHERE NOT has_zero_cell AND ror_flag IS DISTINCT FROM (a>=3 AND ror_lower95>1)) AS ror_flag_violation,
        COUNT(*) FILTER (WHERE NOT has_zero_cell AND prr_flag IS DISTINCT FROM (a>=3 AND prr>=2 AND chisq_yates>=4)) AS prr_flag_violation,
        COUNT(*) FILTER (WHERE reaction_pt='NO ADVERSE EVENT') AS excluded_target_violation,
        COUNT(*) FILTER (WHERE screening_status IS DISTINCT FROM CASE WHEN has_zero_cell THEN 'REVIEW_ZERO_CELL'
          WHEN a<3 THEN 'BELOW_MINIMUM_COUNT' WHEN ror_flag AND prr_flag THEN 'BOTH_CRITERIA'
          WHEN ror_flag THEN 'ROR_ONLY' WHEN prr_flag THEN 'PRR_ONLY' ELSE 'NO_FLAG' END) AS status_violation
        FROM sens_metrics")
      add_checks(name, c(unlist(result_checks),
        duplicate_pair_keys = scalar("SELECT COUNT(*) FROM (SELECT ingredient_label,reaction_pt FROM sens_metrics GROUP BY ALL HAVING COUNT(*)>1) t")))
      # Independent checks against standardized source tables; two per category.
      sample_pairs <- query("SELECT * EXCLUDE(rn) FROM (
        SELECT *,ROW_NUMBER() OVER(PARTITION BY screening_status ORDER BY a DESC,ingredient_label,reaction_pt) rn
        FROM sens_metrics) t WHERE rn<=2 ORDER BY screening_status,rn")
      stopifnot(nrow(sample_pairs)>0)
      independent <- do.call(rbind,lapply(seq_len(nrow(sample_pairs)),function(j) {
        row <- sample_pairs[j,,drop=FALSE]
        direct <- query(paste0("WITH x AS (SELECT DISTINCT caseid FROM base_src.main.standardized_drug
          WHERE ",direct_role," AND ingredient_status='REPORTED_LABEL' AND prod_ai_std=",quote(row$ingredient_label),"),
          y AS (SELECT DISTINCT caseid FROM base_src.main.standardized_reac WHERE reaction_pt=",quote(row$reaction_pt),")
          SELECT COUNT(*) FILTER(WHERE x.caseid IS NOT NULL AND y.caseid IS NOT NULL) AS a,
          COUNT(*) FILTER(WHERE x.caseid IS NOT NULL AND y.caseid IS NULL) AS b,
          COUNT(*) FILTER(WHERE x.caseid IS NULL AND y.caseid IS NOT NULL) AS c,
          COUNT(*) FILTER(WHERE x.caseid IS NULL AND y.caseid IS NULL) AS d
          FROM base_src.main.pv_case_safety p LEFT JOIN x ON p.caseid=x.caseid
          LEFT JOIN y ON p.caseid=y.caseid WHERE p.",cohort_filter))
        cell_match <- all(vapply(c("a","b","c","d"),function(f) same_number(row[[f]],direct[[f]]),logical(1)))
        ref <- r_reference(direct$a,direct$b,direct$c,direct$d)
        metric_match <- compare_metrics(row,ref)
        data.frame(cohort=name,ingredient_label=row$ingredient_label,reaction_pt=row$reaction_pt,
          screening_status=row$screening_status,a=as.numeric(direct$a),b=as.numeric(direct$b),
          c=as.numeric(direct$c),d=as.numeric(direct$d),direct_cell_match=cell_match,
          independent_r_metric_match=metric_match,passed=cell_match&&metric_match)
      }))
      stopifnot(all(independent$passed))
      independent_rows[[i]] <- independent
      add_checks(name, c(
        persisted_metrics_difference = persist_cohort(scenario_tables$metrics[i], "sens_metrics", label),
        persisted_drug_margins_difference = persist_cohort(scenario_tables$drug[i], "sens_dm", label),
        persisted_event_margins_difference = persist_cohort(scenario_tables$event[i], "sens_em", label)))
      cat("Persisted cohort and margins: PASS\n")
      cohort_rows[[i]] <- data.frame(cohort=name,population_cases=N,role_set=s$role_set,
        drug_labels=scalar("SELECT COUNT(*) FROM sens_dm"),target_pt_labels=scalar("SELECT COUNT(*) FROM sens_em"),
        case_drug_associations=scalar("SELECT COUNT(*) FROM sens_drugs"),case_pt_associations=scalar("SELECT COUNT(*) FROM sens_events"),
        observed_pairs=scalar("SELECT COUNT(*) FROM sens_metrics"),both_criteria_pairs=scalar("SELECT COUNT(*) FROM sens_metrics WHERE ror_flag AND prr_flag"))
      expected_pairs <- c(335326,638213,335326,638213)
      expected_both <- c(47895,185932,47898,185912)
      add_checks(name,c(previous_pair_count_difference=abs(cohort_rows[[i]]$observed_pairs-expected_pairs[i]),
        previous_both_count_difference=abs(cohort_rows[[i]]$both_criteria_pairs-expected_both[i])))
      cat("\n--- COHORT COMPLETED ---\n")
      print(cohort_rows[[i]],row.names=FALSE)
      cat("Independent checks:",nrow(independent),"PASS\n")
      for (t in c("sens_metrics","sens_cells","sens_joint","sens_dm","sens_em","sens_events","sens_drugs","sens_population")) execute(paste("DROP TABLE",t))
    }
    combine_tables("pv_sensitivity_results", scenario_tables$metrics)
    combine_tables("pv_sensitivity_drug_margins", scenario_tables$drug)
    combine_tables("pv_sensitivity_event_margins", scenario_tables$event)
    # Validate filtered cohorts against the original physical scenario tables.
    for (i in seq_len(nrow(scenarios))) {
      label <- quote(scenarios$cohort[i])
      for (kind in c("metrics","drug","event")) {
        target <- switch(kind,metrics="pv_sensitivity_results",
          drug="pv_sensitivity_drug_margins",event="pv_sensitivity_event_margins")
        part <- scenario_tables[[kind]][i]
        fields <- column_sql(part)
        add_checks(scenarios$cohort[i],setNames(reconcile(
          paste0("SELECT ",fields," FROM ",part),
          paste0("SELECT ",fields," FROM ",target," WHERE cohort=",label),
          paste(target,scenarios$cohort[i])),paste0("combined_",kind,"_difference")))
      }
    }
    for (t in unlist(scenario_tables,use.names=FALSE)) execute(paste("DROP TABLE",t))
    cohort_summary <- do.call(rbind,cohort_rows)
    cohort_summary <- rbind(data.frame(cohort="PS",population_cases=421330,role_set="PS",drug_labels=2808,
      target_pt_labels=12592,case_drug_associations=421330,case_pt_associations=1333048,
      observed_pairs=335326,both_criteria_pairs=47896),cohort_summary)
    # Materialize the comparison dataset with a direct UNION ALL CTAS.
    # Only comparison fields are copied; full metrics remain in their own databases.
    comparison_fields <- paste(c("ingredient_label", "reaction_pt", "a", "n", "ror", "prr",
      "ror_lower95", "ror_flag", "prr_flag", "screening_status"), collapse = ", ")
    cat("\n--- PERSISTED SENSITIVITY COHORTS ---\n")
    print(query("SELECT cohort, COUNT(*) AS observed_pairs,
      COUNT(*) FILTER(WHERE ror_flag AND prr_flag) AS both_criteria_pairs
      FROM pv_sensitivity_results GROUP BY cohort ORDER BY cohort"), row.names = FALSE)
    add_checks("PERSISTED_SENSITIVITY", c(
      unexpected_cohort_rows = scalar(paste0("SELECT COUNT(*) FROM pv_sensitivity_results WHERE cohort IS NULL OR cohort NOT IN (",
        paste(vapply(scenarios$cohort, quote, character(1)), collapse = ","), ")")),
      total_row_difference = abs(scalar("SELECT COUNT(*) FROM pv_sensitivity_results") -
        sum(cohort_summary$observed_pairs[cohort_summary$cohort != "PS"]))))
    execute(paste0("CREATE TEMP TABLE all_scenarios AS SELECT CAST('PS' AS VARCHAR) AS cohort, ",
      comparison_fields, " FROM base_src.main.pv_ps_disproportionality UNION ALL SELECT cohort, ",
      comparison_fields, " FROM pv_sensitivity_results"))
    cat("\n--- MATERIALIZED COMPARISON COHORTS ---\n")
    print(query("SELECT cohort, COUNT(*) AS observed_pairs,
      COUNT(*) FILTER(WHERE ror_flag AND prr_flag) AS both_criteria_pairs
      FROM all_scenarios GROUP BY cohort ORDER BY cohort"), row.names = FALSE)
    add_checks("COMPARISON_DATASET", c(
      total_row_difference = abs(scalar("SELECT COUNT(*) FROM all_scenarios") - sum(cohort_summary$observed_pairs)),
      duplicate_cohort_pair = scalar("SELECT COUNT(*) FROM (SELECT cohort, ingredient_label, reaction_pt FROM all_scenarios GROUP BY ALL HAVING COUNT(*) > 1) t")))
    execute("CREATE TABLE pv_sensitivity_screening_summary AS SELECT cohort,screening_status,COUNT(*) AS observed_pairs,
      SUM(a) AS joint_case_associations,COUNT(DISTINCT ingredient_label) AS drug_labels,
      COUNT(DISTINCT reaction_pt) AS pt_labels FROM all_scenarios GROUP BY ALL")
    # Check persisted rows and cohort counts before comparisons.
    for (i in seq_len(nrow(cohort_summary))) {
      s <- cohort_summary[i,]; label <- quote(s$cohort)
      add_checks(s$cohort,c(saved_pair_count=abs(scalar(paste0("SELECT COUNT(*) FROM all_scenarios WHERE cohort=",label))-s$observed_pairs),
        saved_both_count=abs(scalar(paste0("SELECT COUNT(*) FROM all_scenarios WHERE cohort=",label," AND ror_flag AND prr_flag"))-s$both_criteria_pairs),
        wrong_denominator=scalar(paste0("SELECT COUNT(*) FROM all_scenarios WHERE cohort=",label," AND (n IS NULL OR n<>",s$population_cases,")"))))
    }
    # Compare union of flagged pairs, not all theoretical combinations.
    comparisons <- data.frame(from_cohort=c("PS","PS_MATCHED","PS","PS_SS","PS"),
      to_cohort=c("PS_MATCHED","PS_SS","PS_EXCLUDE_NO_AE_ONLY","PS_SS_EXCLUDE_NO_AE_ONLY","PS_SS_EXCLUDE_NO_AE_ONLY"))
    comparison_rows <- list()
    transition_tables <- paste0("s11_work_transition_",seq_len(nrow(comparisons)))
    for (i in seq_len(nrow(comparisons))) {
      from <- comparisons$from_cohort[i]; to <- comparisons$to_cohort[i]
      from_q <- quote(from); to_q <- quote(to)
      statement <- paste0("WITH x AS (SELECT * FROM all_scenarios WHERE cohort=",from_q,"),
        y AS (SELECT * FROM all_scenarios WHERE cohort=",to_q,"),
        flagged_keys AS (SELECT ingredient_label,reaction_pt FROM x WHERE screening_status='BOTH_CRITERIA'
          UNION SELECT ingredient_label,reaction_pt FROM y WHERE screening_status='BOTH_CRITERIA')
        SELECT ",from_q," AS from_cohort,",to_q," AS to_cohort,k.ingredient_label,k.reaction_pt,
        COALESCE(x.screening_status,'NOT_OBSERVED') AS from_status,COALESCE(y.screening_status,'NOT_OBSERVED') AS to_status,
        COALESCE(x.screening_status='BOTH_CRITERIA',FALSE) AS from_flag,
        COALESCE(y.screening_status='BOTH_CRITERIA',FALSE) AS to_flag,
        CASE WHEN from_flag AND to_flag THEN 'RETAINED' WHEN from_flag THEN 'LOST' ELSE 'GAINED' END AS transition,
        x.a AS from_joint,y.a AS to_joint,x.ror AS from_ror,y.ror AS to_ror,
        x.prr AS from_prr,y.prr AS to_prr,x.ror_lower95 AS from_ror_lower95,y.ror_lower95 AS to_ror_lower95,
        y.ror/NULLIF(x.ror,0) AS ror_ratio,y.prr/NULLIF(x.prr,0) AS prr_ratio
        FROM flagged_keys k LEFT JOIN x USING(ingredient_label,reaction_pt) LEFT JOIN y USING(ingredient_label,reaction_pt)")
      transition_table <- transition_tables[i]
      execute(paste0("CREATE TABLE ",transition_table," AS ",statement))
      add_checks(paste(from,to,sep="_TO_"),c(transition_label_errors=scalar(paste0(
        "SELECT COUNT(*) FROM ",transition_table," WHERE from_cohort IS DISTINCT FROM ",from_q,
        " OR to_cohort IS DISTINCT FROM ",to_q))))
      m <- query(paste0("SELECT COUNT(*) AS union_pairs,COUNT(*) FILTER(WHERE transition='RETAINED') AS retained,
        COUNT(*) FILTER(WHERE transition='LOST') AS lost,COUNT(*) FILTER(WHERE transition='GAINED') AS gained,
        COUNT(*) FILTER(WHERE transition='LOST' AND to_status='REVIEW_ZERO_CELL') AS lost_to_zero_cell,
        COUNT(*) FILTER(WHERE transition='LOST' AND to_status='NOT_OBSERVED') AS lost_to_not_observed,
        MEDIAN(ror_ratio) FILTER(WHERE transition='RETAINED') AS median_ror_ratio_retained,
        MEDIAN(prr_ratio) FILTER(WHERE transition='RETAINED') AS median_prr_ratio_retained
        FROM ",transition_table))
      from_count <- cohort_summary$both_criteria_pairs[cohort_summary$cohort==from]
      to_count <- cohort_summary$both_criteria_pairs[cohort_summary$cohort==to]
      add_checks(paste(from,to,sep="_TO_"),c(from_balance=abs(as.numeric(m$retained+m$lost)-from_count),
        to_balance=abs(as.numeric(m$retained+m$gained)-to_count),union_balance=abs(as.numeric(m$retained+m$lost+m$gained-m$union_pairs))))
      comparison_rows[[i]] <- cbind(data.frame(from_cohort=from,to_cohort=to,from_flagged=from_count,to_flagged=to_count),m,
        retention_percent=100*as.numeric(m$retained)/from_count,jaccard=as.numeric(m$retained)/as.numeric(m$union_pairs))
    }
    combine_tables("pv_sensitivity_flag_transitions",transition_tables)
    for (t in transition_tables) execute(paste("DROP TABLE",t))
    comparison_summary <- do.call(rbind,comparison_rows)
    execute("CREATE TABLE pv_sensitivity_transition_summary AS SELECT from_cohort,to_cohort,transition,from_status,to_status,
      COUNT(*) AS pair_count FROM pv_sensitivity_flag_transitions GROUP BY ALL")
    # Every primary BOTH_CRITERIA pair, with the status in each sensitivity scenario.
    execute("CREATE TABLE pv_sensitivity_primary_stability AS WITH primary_flags AS (
      SELECT ingredient_label,reaction_pt,a,ror,prr FROM all_scenarios WHERE cohort='PS' AND screening_status='BOTH_CRITERIA'),
      s AS (SELECT k.ingredient_label,k.reaction_pt,
      MAX(r.screening_status) FILTER(WHERE r.cohort='PS_MATCHED') AS ps_matched,
      MAX(r.screening_status) FILTER(WHERE r.cohort='PS_SS') AS ps_ss,
      MAX(r.screening_status) FILTER(WHERE r.cohort='PS_EXCLUDE_NO_AE_ONLY') AS ps_exclude_no_ae_only,
      MAX(r.screening_status) FILTER(WHERE r.cohort='PS_SS_EXCLUDE_NO_AE_ONLY') AS ps_ss_exclude_no_ae_only,
      COUNT(*) FILTER(WHERE r.screening_status='BOTH_CRITERIA') AS scenarios_retained
      FROM primary_flags k LEFT JOIN pv_sensitivity_results r USING(ingredient_label,reaction_pt)
      GROUP BY k.ingredient_label,k.reaction_pt)
      SELECT k.*,COALESCE(s.ps_matched,'NOT_OBSERVED') AS ps_matched_status,
      COALESCE(s.ps_ss,'NOT_OBSERVED') AS ps_ss_status,
      COALESCE(s.ps_exclude_no_ae_only,'NOT_OBSERVED') AS ps_exclude_no_ae_only_status,
      COALESCE(s.ps_ss_exclude_no_ae_only,'NOT_OBSERVED') AS ps_ss_exclude_no_ae_only_status,
      s.scenarios_retained, s.scenarios_retained=4 AS retained_all_four
      FROM primary_flags k JOIN s USING(ingredient_label,reaction_pt)")
    execute("CREATE TABLE pv_sensitivity_stability_summary AS SELECT scenarios_retained,COUNT(*) AS primary_flagged_pairs,
      100.0*COUNT(*)/47896 AS percent_primary_flagged FROM pv_sensitivity_primary_stability GROUP BY ALL ORDER BY scenarios_retained DESC")
    add_checks("PRIMARY_STABILITY",c(primary_count=abs(scalar("SELECT COUNT(*) FROM pv_sensitivity_primary_stability")-47896),
      duplicate_primary_keys=scalar("SELECT COUNT(*) FROM (SELECT ingredient_label,reaction_pt FROM pv_sensitivity_primary_stability GROUP BY ALL HAVING COUNT(*)>1)t"),
      invalid_retention_count=scalar("SELECT COUNT(*) FROM pv_sensitivity_primary_stability WHERE scenarios_retained<0 OR scenarios_retained>4"),
      transition_key_duplicates=scalar("SELECT COUNT(*) FROM (SELECT from_cohort,to_cohort,ingredient_label,reaction_pt FROM pv_sensitivity_flag_transitions GROUP BY ALL HAVING COUNT(*)>1)t")))
    validation <- do.call(rbind,validation_rows)
    independent_checks <- do.call(rbind,independent_rows)
    audit <- list(pv_sensitivity_cohort_summary=cohort_summary,
      pv_sensitivity_comparison_summary=comparison_summary,pv_sensitivity_validation=validation,
      pv_sensitivity_independent_checks=independent_checks,pv_sensitivity_formula_tests=formula_tests,
      pv_sensitivity_run_metadata=data.frame(period="2026Q3",protocol_version="1.0",protocol_md5=expected_md5[4],
        raw_md5=expected_md5[1],clean_md5=expected_md5[2],stage10_md5=expected_md5[3],
        run_utc=format(Sys.time(),tz="UTC",usetz=TRUE),R_version=R.version.string,
        duckdb_version=query("SELECT version() AS v")$v[1],
        primary_recalculated=FALSE,scenario_count=4,comparison_count=5,
        implementation_revision="11.2 direct scenario CTAS and explicit UNION ALL; no result INSERT",
        zero_cell_policy="No estimates or flags",interpretation="Exploratory reporting patterns; not clinical validation"))
    for (t in names(audit)) {
      stopifnot(anyDuplicated(tolower(names(audit[[t]])))==0L)
      DBI::dbWriteTable(con,t,audit[[t]],overwrite=FALSE,row.names=FALSE)
    }
    cat("\n--- SENSITIVITY COHORT SUMMARY ---\n"); print(cohort_summary,row.names=FALSE)
    cat("\n--- SCREENING STATUS BY COHORT ---\n"); print(query("SELECT * FROM pv_sensitivity_screening_summary ORDER BY cohort,screening_status"),row.names=FALSE)
    cat("\n--- SDR COMPARISON SUMMARY ---\n"); print(comparison_summary,row.names=FALSE)
    stability <- query("SELECT * FROM pv_sensitivity_stability_summary ORDER BY scenarios_retained DESC")
    cat("\n--- PRIMARY SDR STABILITY ---\n"); print(stability,row.names=FALSE)
    stopifnot(all(validation$passed),all(independent_checks$passed),all(formula_tests$SQL_R_Match),
              identical(unname(tools::md5sum(protected)),expected_md5))
    DBI::dbCommit(con)
    transaction_active <- FALSE
    # Export to private staging paths, verify row counts, then publish.
    staged_csv <- file.path(temp_dir,basename(final_csv))
    for (i in seq_along(exports)) {
      t <- exports[i]
      execute(paste0("COPY (SELECT * FROM ",t,") TO ",quote(staged_csv[i])," (FORMAT CSV, HEADER TRUE)"))
      stopifnot(scalar(paste0("SELECT COUNT(*) FROM read_csv(",quote(staged_csv[i]),",header=true,all_varchar=true)"))==scalar(paste("SELECT COUNT(*) FROM",t)))
    }
    # The full four-scenario results and margins remain in the database;
    # only aggregate reports and drug-PT transitions are exported as CSV.
    execute("DROP TABLE all_scenarios")
    execute("DETACH base_src")
    DBI::dbDisconnect(con,shutdown=TRUE); con <- NULL
    stopifnot(identical(unname(tools::md5sum(protected)),expected_md5),
              !any(file.exists(paste0(protected[1:3],".wal"))),
              !file.exists(paste0(temp_db,".wal")),
              !any(file.exists(c(final_db,final_csv))))
    for (i in seq_along(final_csv)) {
      stopifnot(file.rename(staged_csv[i],final_csv[i]))
      published <- c(published,final_csv[i])
    }
    stopifnot(file.rename(temp_db,final_db))
    published <- c(published,final_db)
    stopifnot(all(file.exists(published)))
    completed <- TRUE
    cat("\n============================================================\n")
    cat("FDA SENSITIVITY ANALYSIS SUMMARY\n")
    cat("============================================================\n")
    cat("Sensitivity scenarios:",nrow(scenarios),"\n")
    cat("Comparisons:",nrow(comparisons),"\n")
    cat("Primary BOTH_CRITERIA pairs: 47896\n")
    cat("Primary pairs retained in all four sensitivity scenarios:",sum(as.numeric(stability$primary_flagged_pairs[stability$scenarios_retained==4])),"\n")
    cat("SQL formula tests:",sum(formula_tests$SQL_R_Match),"/",nrow(formula_tests),"\n")
    cat("Validation checks:",sum(validation$passed),"/",nrow(validation),"\n")
    cat("Independent real-data checks:",sum(independent_checks$passed),"/",nrow(independent_checks),"\n")
    cat("CSV exports:",length(exports),"\n")
    cat("Sensitivity database:",final_db,"\n")
    cat("Sensitivity database MD5:",unname(tools::md5sum(final_db)),"\n")
    cat("Execution time (seconds):",round(as.numeric(difftime(Sys.time(),started,units="secs")),2),"\n")
    cat("Primary analysis recalculated: NO\nSource databases and protocol unchanged: YES\n")
    cat("Clinical safety signals validated: NO\nGitHub changes: NONE\n")
    cat("\nSTAGE 11 COMPLETED\n")
  }
  run_sensitivity()
})
