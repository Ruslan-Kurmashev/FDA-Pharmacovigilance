# FDA Pharmacovigilance Data Analytics
# Stage 12: Statistical validation and reproducibility audit
# Author: Ruslan Kurmashev
# Protocol 1.0; read-only input databases, independent full-cohort audit.
local({
  run_validation <- function() {
    started <- Sys.time()
    project <- normalizePath(getwd(), winslash = "/")
    stopifnot(basename(project) == "FDA-Pharmacovigilance",
      requireNamespace("DBI", quietly = TRUE), requireNamespace("duckdb", quietly = TRUE))
    db <- file.path(project, "database", c("fda_2026q3.duckdb", "fda_2026q3_clean.duckdb",
      "fda_2026q3_analysis.duckdb", "fda_2026q3_sensitivity.duckdb"))
    protocol <- file.path(project,"docs/statistical_analysis_protocol_2026Q3.md")
    protected <- c(db,protocol)
    expected_md5 <- c("37f79e82afb2e56f1658a576053717c5", "ef9226e959b9c5e44c810675e8181d6a",
      "6bc39a3f296a58668b1931b273b22887", "0438258957a5e96e8f2e86a4ed0cfb86",
      "f497602f2ef84c2721dcb5816bff93da")
    stopifnot(all(file.exists(protected)), !any(file.exists(paste0(db,".wal"))),
      identical(unname(tools::md5sum(protected)),expected_md5))
    output <- file.path(project,"output")
    reports <- c("pv_reproducibility_checks", "pv_reproducibility_csv_checks",
      "pv_reproducibility_cohort_checks", "pv_reproducibility_comparison_checks",
      "pv_reproducibility_manifest", "pv_reproducibility_environment")
    final <- file.path(output,paste0(reports,"_2026Q3.csv"))
    stopifnot(dir.exists(output), !any(file.exists(final)))
    con <- DBI::dbConnect(duckdb::duckdb(),dbdir=":memory:")
    stage_dir <- tempfile("stage12_",tmpdir=output)
    published <- character(); completed <- FALSE
    on.exit({
      if (!is.null(con)) try(DBI::dbDisconnect(con,shutdown=TRUE),silent=TRUE)
      unlink(stage_dir,recursive=TRUE)
      if (!completed && length(published)) unlink(published)
    },add=TRUE)
    stopifnot(dir.create(stage_dir))
    q <- function(sql) DBI::dbGetQuery(con,sql)
    ex <- function(sql) invisible(DBI::dbExecute(con,sql))
    scalar <- function(sql) as.numeric(q(sql)[[1]][1])
    lit <- function(x) as.character(DBI::dbQuoteString(con,x))
    ident <- function(x) as.character(DBI::dbQuoteIdentifier(con,x))
    ex("SET threads=2")
    ex(paste0("ATTACH ",lit(db[3])," AS base_src (READ_ONLY)"))
    ex(paste0("ATTACH ",lit(db[4])," AS sens_src (READ_ONLY)"))
    cat("\n--- STAGE 12 SOURCE INTEGRITY ---\nAll four database checksums and protocol: PASS\nAttached databases: READ ONLY\n")
    checks <- list()
    check <- function(scope,name,violations) {
      stopifnot(length(violations)==1L,is.finite(violations),violations>=0)
      checks[[length(checks)+1L]] <<- data.frame(scope=scope,check_name=name,
        violations=as.numeric(violations),passed=violations==0)
      if (violations!=0) stop(scope,": ",name,"; violations = ",violations)
    }
    # Full multiset comparison, not merely a row-count comparison.
    difference <- function(x,y) {
      q(paste0("WITH x AS (",x,"), y AS (",y,"), m AS (SELECT * FROM x EXCEPT ALL SELECT * FROM y),",
        " e AS (SELECT * FROM y EXCEPT ALL SELECT * FROM x)",
        " SELECT (SELECT COUNT(*) FROM x) AS expected_rows,(SELECT COUNT(*) FROM y) AS actual_rows,",
        " (SELECT COUNT(*) FROM m) AS missing_rows,(SELECT COUNT(*) FROM e) AS extra_rows"))
    }
    diff_count <- function(x,y) {
      z <- difference(x,y); as.numeric(z$missing_rows)+as.numeric(z$extra_rows)
    }
    primary <- "base_src.main.pv_ps_disproportionality"
    sens <- "sens_src.main.pv_sensitivity_results"
    primary_exports <- c("pv_ps_drug_margins","pv_ps_event_margins","pv_ps_disproportionality",
      "pv_ps_screening_summary","pv_ps_validation","pv_ps_independent_checks","pv_ps_formula_tests",
      "pv_ps_top_sdr","pv_ps_run_metadata")
    sensitivity_exports <- c("pv_sensitivity_cohort_summary","pv_sensitivity_screening_summary",
      "pv_sensitivity_comparison_summary","pv_sensitivity_transition_summary","pv_sensitivity_flag_transitions",
      "pv_sensitivity_primary_stability","pv_sensitivity_stability_summary","pv_sensitivity_validation",
      "pv_sensitivity_independent_checks","pv_sensitivity_formula_tests","pv_sensitivity_run_metadata")
    export_names <- c(primary_exports,sensitivity_exports)
    csv_paths <- file.path(output,paste0(export_names,"_2026Q3.csv"))
    stopifnot(all(file.exists(csv_paths)))
    csv_md5_before <- unname(tools::md5sum(csv_paths))
    stopifnot(!anyNA(csv_md5_before))
    cat("\n--- DATABASE / CSV CONTENT AUDIT ---\n")
    csv_rows <- lapply(seq_along(export_names),function(i) {
      tab <- paste0(if(i<=length(primary_exports)) "base_src.main." else "sens_src.main.",export_names[i])
      schema <- q(paste("DESCRIBE",tab))
      src <- paste0("read_csv(",lit(csv_paths[i]),", header=true, all_varchar=true)")
      cols <- names(q(paste0("SELECT * FROM ",src," LIMIT 0")))
      stopifnot(identical(cols,schema$column_name))
      fields <- ident(schema$column_name)
      projection <- paste0("CAST(",fields," AS ",schema$column_type,") AS ",fields,collapse=", ")
      z <- difference(paste("SELECT * FROM",tab),paste("SELECT",projection,"FROM",src))
      v <- as.numeric(z$missing_rows)+as.numeric(z$extra_rows)
      check("CSV",export_names[i],v)
      cat(export_names[i],":",as.numeric(z$actual_rows),"rows; PASS\n")
      data.frame(table_name=export_names[i],database_rows=as.numeric(z$expected_rows),
        csv_rows=as.numeric(z$actual_rows),missing_rows=as.numeric(z$missing_rows),
        extra_rows=as.numeric(z$extra_rows),passed=v==0)
    })
    csv_report <- do.call(rbind,csv_rows)
    # Audit previous validation reports as persisted, not as fresh independent tests.
    v10 <- q("SELECT * FROM base_src.main.pv_ps_validation")
    v11 <- q("SELECT * FROM sens_src.main.pv_sensitivity_validation")
    stopifnot(nrow(v10)==1L,ncol(v10)==12L,nrow(v11)==154L)
    check("PRIOR_AUDIT","stage10_validation",sum(vapply(v10,function(x) sum(is.na(x)|as.numeric(x)!=0),numeric(1))))
    check("PRIOR_AUDIT","stage11_validation",sum(is.na(v11$passed)|!v11$passed|v11$violations!=0))
    for (spec in list(c("base_src.main.pv_ps_formula_tests","SQL_R_Match","9"),
                      c("sens_src.main.pv_sensitivity_formula_tests","SQL_R_Match","9"),
                      c("base_src.main.pv_ps_independent_checks","Passed","15"),
                      c("sens_src.main.pv_sensitivity_independent_checks","passed","40"))) {
      x <- q(paste("SELECT * FROM",spec[1])); stopifnot(nrow(x)==as.integer(spec[3]))
      check("PRIOR_AUDIT",spec[1],sum(is.na(x[[spec[2]]])|!x[[spec[2]]]))
    }
    # Independent reconstruction from standardized source rows (not pv_case_drug / pv_case_reaction).
    scenarios <- data.frame(cohort=c("PS","PS_MATCHED","PS_SS","PS_EXCLUDE_NO_AE_ONLY","PS_SS_EXCLUDE_NO_AE_ONLY"),
      n=c(421330,421329,421329,420959,420958),
      eligibility=c("eligible_ps","eligible_ps_ss","eligible_ps_ss","eligible_ps","eligible_ps_ss"),
      include_ss=c(FALSE,FALSE,TRUE,FALSE,TRUE),exclude_no_ae=c(FALSE,FALSE,FALSE,TRUE,TRUE),
      observed=c(335326,335326,638213,335326,638213),both=c(47896,47895,185932,47898,185912),
      stringsAsFactors=FALSE)
    all_saved <- function(name) {
      if(name=="PS") paste("SELECT * FROM",primary) else
        paste0("SELECT * EXCLUDE(cohort) FROM ",sens," WHERE cohort=",lit(name))
    }
    # Numerical checks use relative/absolute tolerance for floating-point arithmetic.
    # Counts, flags, status labels and keys are compared exactly.
    tolerance <- 1e-8
    numeric_mismatches <- function(x,y) {
      x <- as.numeric(x); y <- as.numeric(y)
      stopifnot(length(x)==length(y))
      ok <- is.na(x)&is.na(y)
      j <- which(!is.na(x)&!is.na(y)&is.finite(x)&is.finite(y))
      ok[j] <- abs(x[j]-y[j]) <= tolerance*pmax(1,abs(x[j]),abs(y[j]))
      sum(!ok)
    }
    exact_mismatches <- function(x,y) {
      stopifnot(length(x)==length(y))
      sum(xor(is.na(x),is.na(y))) + sum(x!=y,na.rm=TRUE)
    }
    # Collision-free pair keys, including labels containing separators.
    pair_key <- function(drug,pt) {
      stopifnot(!anyNA(drug),!anyNA(pt))
      paste0(nchar(drug,type="bytes"),":",drug,pt)
    }
    saved_sets <- list(); cohort_reports <- list()
    for(i in seq_len(nrow(scenarios))) {
      s <- scenarios[i,]; name <- s$cohort
      cat("\n--- FULL INDEPENDENT COHORT AUDIT: ",name," ---\n",sep="")
      # Reconstruct the no-event exclusion from the standardized PT records.
      filter <- paste0("e.",s$eligibility)
      if(s$exclude_no_ae) filter <- paste0(filter," AND NOT EXISTS (SELECT 1 FROM no_ae_only z WHERE z.caseid=e.caseid)")
      ex("CREATE TEMP TABLE no_ae_only AS SELECT caseid FROM base_src.main.standardized_reac GROUP BY caseid HAVING COUNT(DISTINCT reaction_pt)=1 AND MIN(reaction_pt)='NO ADVERSE EVENT'")
      ex(paste0("CREATE TEMP TABLE audit_pop AS SELECT e.caseid FROM base_src.main.pv_case_eligibility e WHERE ",filter))
      N <- scalar("SELECT COUNT(*) FROM audit_pop")
      check(name,"population_count",abs(N-s$n))
      check(name,"population_duplicates",scalar("SELECT COUNT(*)-COUNT(DISTINCT caseid) FROM audit_pop"))
      role <- if(s$include_ss) "d.role_std IN ('PS','SS')" else "d.role_std='PS'"
      ex(paste0("CREATE TEMP TABLE audit_drug AS SELECT DISTINCT d.caseid,d.prod_ai_std AS ingredient_label FROM base_src.main.standardized_drug d JOIN audit_pop p USING(caseid) WHERE ",role," AND d.ingredient_status='REPORTED_LABEL' AND d.prod_ai_std IS NOT NULL"))
      ex("CREATE TEMP TABLE audit_event AS SELECT DISTINCT r.caseid,r.reaction_pt FROM base_src.main.standardized_reac r JOIN audit_pop p USING(caseid) WHERE r.reaction_pt IS NOT NULL AND r.reaction_pt<>'NO ADVERSE EVENT'")
      check(name,"missing_exposure",scalar("SELECT COUNT(*) FROM audit_pop p WHERE NOT EXISTS (SELECT 1 FROM audit_drug d WHERE d.caseid=p.caseid)"))
      ex("CREATE TEMP TABLE audit_dm AS SELECT ingredient_label,COUNT(*) AS drug_cases FROM audit_drug GROUP BY ingredient_label")
      ex("CREATE TEMP TABLE audit_em AS SELECT reaction_pt,COUNT(*) AS event_cases FROM audit_event GROUP BY reaction_pt")
      dm <- if(name=="PS") "SELECT * FROM base_src.main.pv_ps_drug_margins" else paste0("SELECT * EXCLUDE(cohort) FROM sens_src.main.pv_sensitivity_drug_margins WHERE cohort=",lit(name))
      em <- if(name=="PS") "SELECT * FROM base_src.main.pv_ps_event_margins" else paste0("SELECT * EXCLUDE(cohort) FROM sens_src.main.pv_sensitivity_event_margins WHERE cohort=",lit(name))
      check(name,"drug_margins_full_content",diff_count("SELECT ingredient_label,drug_cases FROM audit_dm",paste0("SELECT ingredient_label,drug_cases FROM (",dm,") t")))
      check(name,"event_margins_full_content",diff_count("SELECT reaction_pt,event_cases FROM audit_em",paste0("SELECT reaction_pt,event_cases FROM (",em,") t")))
      ex(paste0("CREATE TEMP TABLE audit_cells AS WITH joint AS (SELECT d.ingredient_label,r.reaction_pt,COUNT(*) AS a FROM audit_drug d JOIN audit_event r USING(caseid) GROUP BY ALL) SELECT j.ingredient_label,j.reaction_pt,j.a,dm.drug_cases-j.a AS b,em.event_cases-j.a AS c,",N,"-dm.drug_cases-em.event_cases+j.a AS d,",N," AS n,dm.drug_cases,em.event_cases FROM joint j JOIN audit_dm dm USING(ingredient_label) JOIN audit_em em USING(reaction_pt)"))
      fields <- "ingredient_label,reaction_pt,a,b,c,d,n,drug_cases,event_cases"
      ss <- all_saved(name)
      check(name,"all_contingency_cells",diff_count(paste("SELECT",fields,"FROM audit_cells"),paste0("SELECT ",fields," FROM (",ss,") t")))
      check(name,"observed_count",abs(scalar("SELECT COUNT(*) FROM audit_cells")-s$observed))
      # All stored metrics are independently recalculated in base R in vectorized form.
      x <- q(ss)
      a <- as.numeric(x$a); b <- as.numeric(x$b); c <- as.numeric(x$c); d <- as.numeric(x$d); n <- as.numeric(x$n)
      check(name,"invalid_cells",sum(!is.finite(a)|!is.finite(b)|!is.finite(c)|!is.finite(d)|a<1|b<0|c<0|d<0|a+b+c+d!=n|n!=N))
      zero <- a==0|b==0|c==0|d==0; j <- which(!zero)
      ror <- se <- lo <- hi <- prr <- chi <- rep(NA_real_,length(a))
      ror[j] <- (a[j]/b[j])/(c[j]/d[j]); se[j] <- sqrt(1/a[j]+1/b[j]+1/c[j]+1/d[j])
      lo[j] <- exp(log(ror[j])-1.96*se[j]); hi[j] <- exp(log(ror[j])+1.96*se[j])
      prr[j] <- (a[j]/(a[j]+b[j]))/(c[j]/(c[j]+d[j]))
      # Independent expected-cell form of Yates' corrected Pearson statistic.
      ea <- (a[j]+b[j])*(a[j]+c[j])/n[j]; eb <- (a[j]+b[j])*(b[j]+d[j])/n[j]
      ec <- (c[j]+d[j])*(a[j]+c[j])/n[j]; ed <- (c[j]+d[j])*(b[j]+d[j])/n[j]
      chi[j] <- pmax(abs(a[j]-ea)-0.5,0)^2/ea + pmax(abs(b[j]-eb)-0.5,0)^2/eb +
        pmax(abs(c[j]-ec)-0.5,0)^2/ec + pmax(abs(d[j]-ed)-0.5,0)^2/ed
      rf <- pf <- rep(NA,length(a)); rf[j] <- a[j]>=3 & lo[j]>1; pf[j] <- a[j]>=3 & prr[j]>=2 & chi[j]>=4
      status <- rep("REVIEW_ZERO_CELL",length(a)); status[j] <- ifelse(a[j]<3,"BELOW_MINIMUM_COUNT",ifelse(rf[j]&pf[j],"BOTH_CRITERIA",ifelse(rf[j],"ROR_ONLY",ifelse(pf[j],"PRR_ONLY","NO_FLAG"))))
      for(f in names(list(ror=ror,se_log_ror=se,ror_lower95=lo,ror_upper95=hi,prr=prr,chisq_yates=chi))) {
        ref <- switch(f,ror=ror,se_log_ror=se,ror_lower95=lo,ror_upper95=hi,prr=prr,chisq_yates=chi)
        check(name,paste0("all_",f),numeric_mismatches(x[[f]],ref))
      }
      check(name,"zero_cell_flags",exact_mismatches(x$has_zero_cell,zero))
      # At machine-precision threshold boundaries, compare stored flags to protocol applied to stored metrics.
      # Independently calculated metrics must already pass the numerical tolerance above.
      boundary_ror <- !zero & abs(lo-1)<=1e-12
      boundary_prr <- !zero & (abs(prr-2)<=1e-12|abs(chi-4)<=1e-12)
      check(name,"independent_ror_flags_outside_rounding_boundary",exact_mismatches(x$ror_flag[!boundary_ror],rf[!boundary_ror]))
      check(name,"independent_prr_flags_outside_rounding_boundary",exact_mismatches(x$prr_flag[!boundary_prr],pf[!boundary_prr]))
      stored_rf <- stored_pf <- rep(NA,length(a)); stored_rf[j] <- a[j]>=3 & x$ror_lower95[j]>1; stored_pf[j] <- a[j]>=3 & x$prr[j]>=2 & x$chisq_yates[j]>=4
      stored_status <- rep("REVIEW_ZERO_CELL",length(a)); stored_status[j] <- ifelse(a[j]<3,"BELOW_MINIMUM_COUNT",ifelse(stored_rf[j]&stored_pf[j],"BOTH_CRITERIA",ifelse(stored_rf[j],"ROR_ONLY",ifelse(stored_pf[j],"PRR_ONLY","NO_FLAG"))))
      check(name,"all_ror_flags_protocol",exact_mismatches(x$ror_flag,stored_rf))
      check(name,"all_prr_flags_protocol",exact_mismatches(x$prr_flag,stored_pf))
      check(name,"all_screening_status",exact_mismatches(x$screening_status,stored_status))
      k <- pair_key(x$ingredient_label,x$reaction_pt); check(name,"duplicate_pair_keys",anyDuplicated(k))
      flagged <- x$screening_status=="BOTH_CRITERIA"; check(name,"both_count",abs(sum(flagged)-s$both))
      saved_sets[[name]] <- list(keys=k,status=x$screening_status,flag_keys=k[flagged],ror=x$ror,prr=x$prr,lo=x$ror_lower95,a=a)
      cohort_reports[[i]] <- data.frame(cohort=name,population_cases=N,observed_pairs=length(a),both_criteria_pairs=sum(flagged),
        zero_cell_pairs=sum(zero),ror_rounding_boundary_rows=sum(boundary_ror),prr_rounding_boundary_rows=sum(boundary_prr),passed=TRUE)
      print(cohort_reports[[i]],row.names=FALSE)
      for(t in c("audit_cells","audit_dm","audit_em","audit_drug","audit_event","audit_pop","no_ae_only")) ex(paste("DROP TABLE",t))
      rm(x,a,b,c,d,n,ror,se,lo,hi,prr,chi,ea,eb,ec,ed,rf,pf,status,stored_rf,stored_pf,stored_status,k,flagged)
      invisible(gc())
    }
    cohort_report <- do.call(rbind,cohort_reports)
    # Independent set-based comparison and per-pair transition verification in R.
    comparison <- q("SELECT * FROM sens_src.main.pv_sensitivity_comparison_summary")
    expected_from <- c("PS","PS_MATCHED","PS","PS_SS","PS")
    expected_to <- c("PS_MATCHED","PS_SS","PS_EXCLUDE_NO_AE_ONLY","PS_SS_EXCLUDE_NO_AE_ONLY","PS_SS_EXCLUDE_NO_AE_ONLY")
    stopifnot(nrow(comparison)==5L,setequal(paste(comparison$from_cohort,comparison$to_cohort),paste(expected_from,expected_to)))
    comparison_rows <- list()
    cat("\n--- INDEPENDENT SDR SET COMPARISONS ---\n")
    for(i in seq_len(nrow(comparison))) {
      s <- comparison[i,]; f <- saved_sets[[s$from_cohort]]; t <- saved_sets[[s$to_cohort]]
      kept <- intersect(f$flag_keys,t$flag_keys); lost <- setdiff(f$flag_keys,t$flag_keys); gained <- setdiff(t$flag_keys,f$flag_keys)
      union_keys <- union(f$flag_keys,t$flag_keys)
      scope <- paste(s$from_cohort,s$to_cohort,sep="_TO_")
      tr <- q(paste0("SELECT * FROM sens_src.main.pv_sensitivity_flag_transitions WHERE from_cohort=",lit(s$from_cohort)," AND to_cohort=",lit(s$to_cohort)))
      tk <- pair_key(tr$ingredient_label,tr$reaction_pt)
      check(scope,"transition_duplicates",anyDuplicated(tk))
      check(scope,"transition_keys",length(setdiff(tk,union_keys))+length(setdiff(union_keys,tk)))
      expected_transition <- ifelse(tk %in% kept,"RETAINED",ifelse(tk %in% lost,"LOST","GAINED"))
      check(scope,"transition_labels",exact_mismatches(tr$transition,expected_transition))
      fi <- match(tk,f$keys); ti <- match(tk,t$keys)
      fs <- f$status[fi]; ts <- t$status[ti]; fs[is.na(fi)] <- "NOT_OBSERVED"; ts[is.na(ti)] <- "NOT_OBSERVED"
      check(scope,"from_status",exact_mismatches(tr$from_status,fs)); check(scope,"to_status",exact_mismatches(tr$to_status,ts))
      check(scope,"from_flag",exact_mismatches(tr$from_flag,fs=="BOTH_CRITERIA")); check(scope,"to_flag",exact_mismatches(tr$to_flag,ts=="BOTH_CRITERIA"))
      check(scope,"from_joint",exact_mismatches(as.numeric(tr$from_joint),f$a[fi])); check(scope,"to_joint",exact_mismatches(as.numeric(tr$to_joint),t$a[ti]))
      check(scope,"from_ror",numeric_mismatches(tr$from_ror,f$ror[fi])); check(scope,"to_ror",numeric_mismatches(tr$to_ror,t$ror[ti]))
      check(scope,"from_prr",numeric_mismatches(tr$from_prr,f$prr[fi])); check(scope,"to_prr",numeric_mismatches(tr$to_prr,t$prr[ti]))
      check(scope,"from_ror_lower95",numeric_mismatches(tr$from_ror_lower95,f$lo[fi])); check(scope,"to_ror_lower95",numeric_mismatches(tr$to_ror_lower95,t$lo[ti]))
      rr <- t$ror[ti]/f$ror[fi]; pp <- t$prr[ti]/f$prr[fi]
      check(scope,"ror_ratios",numeric_mismatches(tr$ror_ratio,rr)); check(scope,"prr_ratios",numeric_mismatches(tr$prr_ratio,pp))
      counts <- c(from_flagged=length(f$flag_keys),to_flagged=length(t$flag_keys),union_pairs=length(union_keys),retained=length(kept),lost=length(lost),gained=length(gained),lost_to_zero_cell=sum(expected_transition=="LOST"&ts=="REVIEW_ZERO_CELL"),lost_to_not_observed=sum(expected_transition=="LOST"&ts=="NOT_OBSERVED"))
      for(field in names(counts)) check(scope,field,abs(as.numeric(s[[field]])-counts[[field]]))
      retention <- 100*length(kept)/length(f$flag_keys); jac <- length(kept)/length(union_keys)
      check(scope,"retention_percent",numeric_mismatches(s$retention_percent,retention)); check(scope,"jaccard",numeric_mismatches(s$jaccard,jac))
      check(scope,"median_ror_ratio",numeric_mismatches(s$median_ror_ratio_retained,median(rr[expected_transition=="RETAINED"])))
      check(scope,"median_prr_ratio",numeric_mismatches(s$median_prr_ratio_retained,median(pp[expected_transition=="RETAINED"])))
      comparison_rows[[i]] <- data.frame(from_cohort=s$from_cohort,to_cohort=s$to_cohort,retained=length(kept),lost=length(lost),gained=length(gained),retention_percent=retention,jaccard=jac,passed=TRUE)
      cat(scope,": PASS\n")
    }
    comparison_report <- do.call(rbind,comparison_rows)
    st <- q("SELECT * FROM sens_src.main.pv_sensitivity_primary_stability")
    k <- pair_key(st$ingredient_label,st$reaction_pt); p <- saved_sets$PS
    check("STABILITY","duplicate_primary_keys",anyDuplicated(k))
    check("STABILITY","primary_flag_keys",length(setdiff(k,p$flag_keys))+length(setdiff(p$flag_keys,k)))
    pi <- match(k,p$keys)
    check("STABILITY","primary_joint",exact_mismatches(as.numeric(st$a),p$a[pi]))
    check("STABILITY","primary_ror",numeric_mismatches(st$ror,p$ror[pi]))
    check("STABILITY","primary_prr",numeric_mismatches(st$prr,p$prr[pi]))
    retained <- integer(length(k))
    for(name in scenarios$cohort[-1]) {
      t <- saved_sets[[name]]; idx <- match(k,t$keys); label <- t$status[idx]; label[is.na(idx)] <- "NOT_OBSERVED"
      check("STABILITY",paste0(name,"_status"),exact_mismatches(st[[paste0(tolower(name),"_status")]],label))
      retained <- retained+as.integer(k %in% t$flag_keys)
    }
    check("STABILITY","per_pair_retention",exact_mismatches(as.numeric(st$scenarios_retained),retained))
    check("STABILITY","retained_all_four",exact_mismatches(st$retained_all_four,retained==4))
    check("STABILITY","expected_retained_all_four",abs(sum(retained==4)-45876))
    freq <- tabulate(retained+1L,nbins=5L); stopifnot(identical(freq,c(0L,9L,1989L,22L,45876L)))
    summary <- q("SELECT * FROM sens_src.main.pv_sensitivity_stability_summary")
    stopifnot(nrow(summary)==sum(freq>0),setequal(as.integer(summary$scenarios_retained),which(freq>0)-1L))
    check("STABILITY","summary_counts",exact_mismatches(as.numeric(summary$primary_flagged_pairs),as.numeric(freq[as.integer(summary$scenarios_retained)+1L])))
    check("STABILITY","summary_percent",numeric_mismatches(summary$percent_primary_flagged,100*freq[as.integer(summary$scenarios_retained)+1L]/length(k)))
    cat("\n--- PRIMARY STABILITY AUDIT ---\nRetained in all four: ",sum(retained==4)," / ",length(k),"\n",sep="")
    # Preserve the script and file-level provenance for a later clean rebuild.
    duck_version <- q("SELECT version() AS v")$v[1]
    DBI::dbDisconnect(con,shutdown=TRUE); con <- NULL
    stopifnot(identical(unname(tools::md5sum(protected)),expected_md5),
      identical(unname(tools::md5sum(csv_paths)),csv_md5_before),!any(file.exists(paste0(db,".wal"))))
    check("INTEGRITY","protected_inputs_unchanged",0)
    check("INTEGRITY","existing_csv_exports_unchanged",0)
    script_paths <- list.files(file.path(project,"scripts"),pattern="\\.R$",full.names=TRUE)
    manifest_paths <- unique(c(protected,csv_paths,script_paths,list.files(file.path(project,"data/raw"),recursive=TRUE,full.names=TRUE),
      file.path(output,c("pv_protocol_provenance_2026Q3.csv","pv_recovery_validation_2026Q3.csv","pv_recovery_provenance_2026Q3.csv"))))
    manifest_paths <- manifest_paths[file.exists(manifest_paths)&!dir.exists(manifest_paths)]
    manifest_paths <- sort(normalizePath(manifest_paths,winslash="/",mustWork=TRUE))
    manifest <- data.frame(file=substring(manifest_paths,nchar(project)+2),bytes=file.info(manifest_paths)$size,md5=unname(tools::md5sum(manifest_paths)),stringsAsFactors=FALSE)
    stopifnot(!anyNA(manifest$md5))
    environment <- data.frame(period="2026Q3",protocol_version="1.0",audit_utc=format(Sys.time(),tz="UTC",usetz=TRUE),
      R_version=R.version.string,DBI_version=as.character(utils::packageVersion("DBI")),duckdb_R_version=as.character(utils::packageVersion("duckdb")),duckdb_engine_version=duck_version,
      platform=R.version$platform,numeric_tolerance=tolerance,flag_boundary_tolerance=1e-12,
      independent_cell_reconstruction=TRUE,independent_full_metric_recalculation=TRUE,clean_rebuild_performed=FALSE,clinical_validation=FALSE)
    validation <- do.call(rbind,checks)
    stopifnot(all(validation$passed))
    artifacts <- list(validation,csv_report,cohort_report,comparison_report,manifest,environment)
    staged <- file.path(stage_dir,basename(final))
    for(i in seq_along(artifacts)) write.csv(artifacts[[i]],staged[i],row.names=FALSE,na="")
    stopifnot(!any(file.exists(final)))
    for(i in seq_along(final)) { stopifnot(file.rename(staged[i],final[i])); published <- c(published,final[i]) }
    completed <- TRUE
    cat("\n============================================================\nFDA STATISTICAL VALIDATION AND REPRODUCIBILITY SUMMARY\n============================================================\n")
    cat("Scenarios fully audited:",nrow(cohort_report),"\n")
    cat("Observed pair-scenario rows audited:",sum(cohort_report$observed_pairs),"\n")
    cat("CSV content checks:",sum(csv_report$passed),"/",nrow(csv_report),"\n")
    cat("Independent set comparisons:",nrow(comparison_report),"\n")
    cat("Primary pairs retained across all four:",sum(retained==4),"\n")
    cat("Audit checks:",sum(validation$passed),"/",nrow(validation),"\n")
    cat("Files in manifest:",nrow(manifest),"\n")
    cat("New audit CSV files:",length(final),"\n")
    cat("Execution time (seconds):",round(as.numeric(difftime(Sys.time(),started,units="secs")),2),"\n")
    cat("Source databases and protocol unchanged: YES\nFull clean-room rebuild performed: NO\nClinical safety signals validated: NO\nGitHub changes: NONE\n")
    cat("\nSTAGE 12 COMPLETED\n")
  }
  run_validation()
})
