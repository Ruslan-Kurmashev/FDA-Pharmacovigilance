# FDA FAERS 2026Q3 | Stage 13: read-only Shiny dashboard
# Author: Ruslan Kurmashev | Statistical protocol 1.0
# UI revision 13.1: single-table layout, readable headings, log axis, precise Jaccard.
# Run from the project root: shiny::runApp("dashboard", host="127.0.0.1")

local({
  packages <- c("shiny", "DT", "DBI", "duckdb")
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly=TRUE)]
  if(length(missing)) stop("Missing packages: ", paste(missing, collapse=", "))
  library(shiny)
  candidates <- unique(normalizePath(c(getwd(), file.path(getwd(), "..")), winslash="/", mustWork=TRUE))
  candidates <- candidates[file.exists(file.path(candidates, "database/fda_2026q3_analysis.duckdb")) &
                             file.exists(file.path(candidates, "database/fda_2026q3_sensitivity.duckdb"))]
  if(length(candidates)!=1L) stop("Open the FDA-Pharmacovigilance project and run dashboard/app.R.")
  root <- candidates[1]
  db <- file.path(root, "database", c("fda_2026q3.duckdb", "fda_2026q3_clean.duckdb",
                                      "fda_2026q3_analysis.duckdb", "fda_2026q3_sensitivity.duckdb"))
  protocol <- file.path(root, "docs/statistical_analysis_protocol_2026Q3.md")
  protected <- c(db, protocol)
  expected <- c("37f79e82afb2e56f1658a576053717c5", "ef9226e959b9c5e44c810675e8181d6a",
                "6bc39a3f296a58668b1931b273b22887", "0438258957a5e96e8f2e86a4ed0cfb86",
                "f497602f2ef84c2721dcb5816bff93da")
  verify_files <- function() {
    stopifnot(all(file.exists(protected)), !any(file.exists(paste0(db, ".wal"))),
              identical(unname(tools::md5sum(protected)), expected))
  }
  verify_files()
  report <- function(name) read.csv(file.path(root, "output", paste0(name, "_2026Q3.csv")),
                                    stringsAsFactors=FALSE, check.names=FALSE)
  audit <- report("pv_reproducibility_checks")
  csv_audit <- report("pv_reproducibility_csv_checks")
  cohort_audit <- report("pv_reproducibility_cohort_checks")
  manifest <- report("pv_reproducibility_manifest")
  environment <- report("pv_reproducibility_environment")
  stopifnot(nrow(audit)==297L, all(audit$passed), all(audit$violations==0),
            nrow(csv_audit)==20L, all(csv_audit$passed), nrow(cohort_audit)==5L,
            all(cohort_audit$passed), sum(cohort_audit$observed_pairs)==2282404,
            nrow(manifest)==44L)
  # The manifest covers prior-stage artifacts, not the audit report itself.
  manifest_idx <- match(substring(protected, nchar(root)+2L), manifest$file)
  stopifnot(!anyNA(manifest_idx), identical(as.character(manifest$md5[manifest_idx]), expected))
  scenarios <- c("PS", "PS_MATCHED", "PS_SS", "PS_EXCLUDE_NO_AE_ONLY", "PS_SS_EXCLUDE_NO_AE_ONLY")
  short <- c("PS", "PS matched", "PS + SS", "PS excl. no-event only", "PS + SS excl. no-event only")
  status_choices <- c("All observed pairs"="ALL", "Both criteria"="BOTH_CRITERIA", "ROR only"="ROR_ONLY",
                      "PRR only"="PRR_ONLY", "Neither criterion"="NO_FLAG",
                      "Below minimum count"="BELOW_MINIMUM_COUNT", "Zero-cell review"="REVIEW_ZERO_CELL")
  cols <- c("ingredient_label", "reaction_pt", "a", "b", "c", "d", "n", "drug_cases", "event_cases",
            "ror", "ror_lower95", "ror_upper95", "prr", "chisq_yates", "screening_status")
  fmt <- function(x) format(as.numeric(x), big.mark=",", scientific=FALSE, trim=TRUE)
  card <- function(title, ...) div(class="panel-box", h4(title), ...)
  kpi <- function(label, id) column(3, div(class="kpi", div(class="kpi-label", label), textOutput(id)))
  warning_text <- "Exploratory reporting patterns, not confirmed adverse reactions. No incidence, comparative clinical risk or causal inference."
  css <- "body{background:#f3f6fa;color:#14263b;font-family:Arial,sans-serif;} .navbar-default{background:#142c45;border:0;border-radius:0;} .navbar-default .navbar-brand,.navbar-default .navbar-nav>li>a{color:#eaf1f8!important;} .navbar-default .navbar-nav>.active>a{background:#284967!important;color:white!important;} .panel-box,.kpi{background:white;border:1px solid #dfe6ee;border-radius:8px;padding:18px;margin:12px 0;} .panel-box h4{font-weight:600;margin-top:0;} .kpi-label{font-size:13px;color:#51667d;min-height:36px;} .kpi .shiny-text-output{font-size:29px;font-weight:700;color:#173b5b;} .app-note{background:#fff8e8;border-left:4px solid #af7828;padding:12px 16px;margin:14px 0;font-size:13px;} .muted{color:#53677b;font-size:13px;} .app-head{margin:10px 0 16px;} .app-head h2{font-weight:700;margin-bottom:4px;} .well{background:#fff;border-color:#dfe6ee;} .dataTables_wrapper{overflow-x:auto;width:100%;} .dataTables_wrapper table.dataTable{width:100%!important;margin-left:0!important;margin-right:0!important;} .dataTables_wrapper table.dataTable th{white-space:nowrap;vertical-align:bottom;} .dataTables_wrapper table.dataTable td{vertical-align:top;} .protocol-body{max-width:1000px;line-height:1.55;overflow-wrap:anywhere;} .protocol-body table{width:100%;border-collapse:collapse;} .protocol-body th,.protocol-body td{padding:7px;border:1px solid #dfe6ee;} .protocol-body h1{font-size:24px;} .protocol-body h2{font-size:19px;} .btn-primary{background:#285e85;border-color:#285e85;} .foot{font-size:12px;color:#53677b;margin:20px 0;} pre{white-space:pre-wrap;word-break:normal;}"
  protocol_view <- if (requireNamespace("markdown", quietly=TRUE)) {
    div(class="protocol-body", shiny::includeMarkdown(protocol))
  } else {
    div(p(class="muted", "Install the optional markdown package to display the formatted protocol."),
        tags$pre(paste(readLines(protocol,warn=FALSE),collapse="\n")))
  }
  header <- function(title, subtitle) div(class="app-head", h2(title), p(class="muted", subtitle))
  ui <- navbarPage(
    title="FAERS | Safety Analytics", id="navigation", collapsible=TRUE,
    header=tagList(tags$head(tags$meta(name="viewport",content="width=device-width, initial-scale=1"),tags$style(HTML(css))),
                   div(class="app-note", warning_text)),
    tabPanel("Overview", header("Post-marketing safety surveillance", "FDA FAERS quarterly extract | 2026 Q3 | Independent portfolio project"),
      fluidRow(kpi("Retained case identifiers", "k_clean"),kpi("Primary suspect cohort", "k_ps"),
               kpi("Primary pairs meeting both criteria", "k_sdr"),kpi("Retained across all four sensitivity scenarios", "k_stable")),
      fluidRow(column(7,card("Screening results by analytical scenario",plotOutput("screen_plot",height="340px"))),
               column(5,card("Recorded seriousness outcomes",plotOutput("outcome_plot",height="340px"),
                 p(class="muted","OUTC categories overlap. Absence of an outcome code does not establish non-seriousness.")))),
      card("Analytical cohorts", DT::DTOutput("cohort_table")),
      card("Outcome reporting coverage", DT::DTOutput("outcome_coverage")),
      div(class="foot", "Data source: FDA FAERS public quarterly data. Not affiliated with or endorsed by FDA.")),
    tabPanel("Signal Explorer", header("Signal explorer", "Explore observed ingredient-label / PT-label combinations; unobserved combinations are not screened."),
      sidebarLayout(sidebarPanel(width=3,
        selectInput("cohort", "Analytical scenario", choices=setNames(scenarios,short), selected="PS"),
        selectizeInput("drug", "Reported ingredient label", choices=NULL, options=list(placeholder="All ingredients", maxOptions=100)),
        selectizeInput("event", "Reported PT label", choices=NULL, options=list(placeholder="All PT labels", maxOptions=100)),
        selectInput("status", "Screening status", choices=status_choices, selected="BOTH_CRITERIA"),
        numericInput("min_a","Minimum joint reports (a)",3,min=1,max=421330,step=1),
        checkboxInput("stable_only","Only primary SDR retained in all four sensitivity scenarios",FALSE),
        checkboxInput("metric_filter","Apply minimum effect estimates",FALSE),
        numericInput("min_ror","Minimum ROR",1,min=0,step=.1),
        numericInput("min_prr","Minimum PRR",1,min=0,step=.1),
        selectInput("sort","Sort by",choices=c("Joint report count"="a","ROR"="ror","Lower ROR 95% CI"="ror_lower95","PRR"="prr")),
        actionButton("apply","Apply filters",class="btn-primary"),
        tags$hr(),downloadButton("download","Export all matching rows"),
        p(class="muted","Export uses applied filters, not subsequent unsubmitted changes. Import label columns as text in spreadsheet software.")),
        mainPanel(width=9,card("Matching combinations",textOutput("match_count"),
          p(class="muted","The table shows up to 1,000 matches in the applied sort order; the CSV contains all matching rows. Use filters to explore other matches."),
          DT::DTOutput("explorer"))))),
    tabPanel("Pair Analysis",header("Drug–event pair analysis","Compare one reported ingredient label and one PT label across all five scenarios."),
      fluidRow(column(6,selectizeInput("pair_drug","Reported ingredient label",choices=NULL,options=list(maxOptions=100))),
               column(6,selectizeInput("pair_event","Reported PT label",choices=NULL,options=list(maxOptions=100)))),
      card("ROR with 95% log-Wald confidence intervals",plotOutput("forest",height="340px"),
        p(class="muted","Logarithmic axis; vertical line at ROR = 1. Zero-cell and unobserved pairs have no plotted estimate.")),
      card("Contingency cells and estimates",DT::DTOutput("pair_table"),
        p(class="muted","NOT_OBSERVED means the pair has no joint observations in that scenario. A missing estimate is not a zero estimate.")),
      fluidRow(column(5,card("Primary suspect 2 × 2 table",tableOutput("cells"))),
               column(7,card("Interpretation",textOutput("pair_note"),
                 p("a = target drug and PT; b = target drug without PT; c = PT without target drug in the analyzed role set; d = neither. Drug absence is role-specific, not confirmed non-exposure."))))),
    tabPanel("Sensitivity",header("Sensitivity analysis","Five prespecified comparisons; retention is a property of the screening procedure."),
      fluidRow(column(7,card("Flag transitions",plotOutput("transition_plot",height="370px"), p(class="muted","1: PS; 2: PS matched; 3: PS + SS; 4: PS excluding no-event-only reports; 5: PS + SS excluding no-event-only reports."))),
               column(5,card("Primary flag stability",plotOutput("stability_plot",height="370px")))),
      card("Set comparisons",DT::DTOutput("comparison_table"),p(class="muted","Retention = retained / original flagged pairs. Jaccard = intersection / union. ROR and PRR ratios describe retained pairs only.")),
      card("Screening category distribution",DT::DTOutput("screening_table"))),
    tabPanel("Data Quality",header("Statistical validation and reproducibility","Stage 12 audit evidence; no new clinical validation is claimed."),
      fluidRow(kpi("Audit checks passed", "k_audit"),kpi("CSV content checks", "k_csv"),
               kpi("Pair–scenario rows audited", "k_rows"),kpi("Manifest files", "k_manifest")),
      card("Independent cohort audit",DT::DTOutput("quality_cohorts")),
      card("CSV versus database audit",DT::DTOutput("quality_csv")),
      card("Detailed validation register",DT::DTOutput("quality_checks")),
      card("Environment",DT::DTOutput("quality_env")),
      card("Stage 12 file manifest",DT::DTOutput("quality_manifest"))),
    tabPanel("Methodology",header("Statistical analysis protocol 1.0","Frozen before real-data ROR / PRR calculations; after descriptive exploration."),
      card("Screening definitions",p("Reporting odds ratio: ROR = (a × d) / (b × c)."),
        p("ROR flag: a ≥ 3 and lower 95% confidence limit > 1."),
        p("PRR flag: a ≥ 3, PRR ≥ 2 and Yates-corrected chi-square ≥ 4."),
        p("Zero-cell tables receive REVIEW_ZERO_CELL with no automated estimates or flags. NO ADVERSE EVENT is not a target PT; the primary denominator retains those reports."),
        p("Observed combinations only. Ingredient labels and PT labels are normalized reported strings, not independently dictionary-verified concepts.")),
      card("Scope and limitations",tags$ul(tags$li("Single quarterly reporting extract, not a population cohort or incidence study."),
        tags$li("Spontaneous reporting biases, confounding by indication, co-medication and residual duplicate reports."),
        tags$li("No population exposure denominator; no causal or comparative clinical risk inference."),
        tags$li("Exploratory screening without multiplicity-controlled confirmatory inference."),
        tags$li("Independent computational audit completed; clean-room rebuild and clinical validation not performed."))),
      card("Full statistical protocol",protocol_view),
      div(class="foot","Author: Ruslan Kurmashev | Independent scientific and professional portfolio project."))
  )

  server <- function(input, output, session) {
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir=":memory:")
    closed <- FALSE
    session$onSessionEnded(function(){
      if(!closed) { DBI::dbDisconnect(con,shutdown=TRUE); closed <<- TRUE }
      tryCatch({verify_files();cat("Stage 13 protected files unchanged: PASS\n")},
               error=function(e) warning("Stage 13 integrity recheck failed: ",conditionMessage(e)))
    })
    q <- function(sql) {
      z <- DBI::dbGetQuery(con, sql)
      for(nm in names(z)) if(inherits(z[[nm]],"integer64")) z[[nm]] <- as.numeric(z[[nm]])
      z
    }
    lit <- function(x) as.character(DBI::dbQuoteString(con,x))
    ex <- function(sql) invisible(DBI::dbExecute(con,sql))
    scalar <- function(sql) as.numeric(q(sql)[[1]][1])
    ex("SET threads=2")
    ex(paste0("ATTACH ",lit(db[3])," AS base_src (READ_ONLY)"))
    ex(paste0("ATTACH ",lit(db[4])," AS sens_src (READ_ONLY)"))
    primary <- "base_src.main.pv_ps_disproportionality"
    sens <- "sens_src.main.pv_sensitivity_results"
    stability <- "sens_src.main.pv_sensitivity_primary_stability"
    coh <- q("SELECT * FROM sens_src.main.pv_sensitivity_cohort_summary")
    coh <- coh[match(scenarios,coh$cohort),,drop=FALSE]
    stopifnot(identical(as.character(coh$cohort),scenarios),sum(coh$observed_pairs)==2282404,
              coh$both_criteria_pairs[1]==47896)
    screen <- q("SELECT * FROM sens_src.main.pv_sensitivity_screening_summary ORDER BY cohort,screening_status")
    comparison <- q("SELECT * FROM sens_src.main.pv_sensitivity_comparison_summary")
    st <- q("SELECT * FROM sens_src.main.pv_sensitivity_stability_summary ORDER BY scenarios_retained DESC")
    stopifnot(sum(st$primary_flagged_pairs)==47896,sum(st$primary_flagged_pairs[st$scenarios_retained==4])==45876)
    outcomes <- q("SELECT outcome_code,outcome_label,outcome_cases,percent_all_cohort_cases FROM base_src.main.pv_outcome_code_frequency WHERE cohort='ALL_CLEAN' ORDER BY outcome_cases DESC")
    coverage <- q("SELECT COUNT(*) AS retained_cases, COUNT(*) FILTER(WHERE has_reported_serious_outcome) AS with_reported_outcome, COUNT(*) FILTER(WHERE NOT has_reported_serious_outcome) AS without_outcome_code FROM base_src.main.pv_case_safety")
    stopifnot(coverage$retained_cases==421401,coverage$with_reported_outcome==220001,
              coverage$without_outcome_code==201400,nrow(outcomes)==7L)
    drugs <- q("SELECT DISTINCT ingredient_label FROM sens_src.main.pv_sensitivity_drug_margins ORDER BY ingredient_label")$ingredient_label
    events <- q("SELECT DISTINCT reaction_pt FROM sens_src.main.pv_sensitivity_event_margins ORDER BY reaction_pt")$reaction_pt
    stopifnot(length(drugs)==5013L,length(events)==12592L)
    updateSelectizeInput(session,"drug",choices=c("All ingredients"="",setNames(drugs,drugs)),selected="",server=TRUE)
    updateSelectizeInput(session,"event",choices=c("All PT labels"="",setNames(events,events)),selected="",server=TRUE)
    updateSelectizeInput(session,"pair_drug",choices=drugs,selected="DUPILUMAB",server=TRUE)
    updateSelectizeInput(session,"pair_event",choices=events,selected="PRURITUS",server=TRUE)
    # Verify both result schemas and a known pair before announcing readiness.
    stopifnot(all(cols %in% names(q(paste0("SELECT * FROM ",primary," LIMIT 0")))),
              all(c("cohort",cols) %in% names(q(paste0("SELECT * FROM ",sens," LIMIT 0")))))
    sentinel <- q(paste0("SELECT a,ror FROM ",primary," WHERE ingredient_label='DUPILUMAB' AND reaction_pt='PRURITUS'"))
    stopifnot(nrow(sentinel)==1L,sentinel$a==7613,abs(sentinel$ror-11.406596)<1e-5)
    cat("\n--- STAGE 13 DASHBOARD READY ---\nUI revision: 13.1\nProtected database and protocol MD5: PASS\nStage 12 audit register: 297/297 PASS\nAttached analysis and sensitivity databases: READ ONLY\nCohort and sentinel checks: PASS\nManual UI and download checks: PENDING\n")

    # Single HTML table (no split scrolling header) prevents header/body drift.
    # The containing wrapper handles horizontal scrolling for wide tables.
    display_labels <- c(
      cohort="Scenario", population_cases="Cases", role_set="Role set",
      drug_labels="Ingredient labels", target_pt_labels="Target PT labels",
      case_drug_associations="Case–drug associations", case_pt_associations="Case–PT associations",
      observed_pairs="Observed pairs", both_criteria_pairs="Both criteria",
      retained_cases="Retained cases", with_reported_outcome="With outcome code",
      without_outcome_code="Without outcome code", ingredient_label="Ingredient label",
      reaction_pt="Reported PT", n="Cohort N", a="a", b="b", c="c", d="d",
      drug_cases="Drug cases", event_cases="PT cases", ror="ROR",
      ror_lower95="ROR 95% CI lower", ror_upper95="ROR 95% CI upper",
      prr="PRR", chisq_yates="Chi-square (Yates)", screening_status="Screening status",
      from_cohort="From scenario", to_cohort="To scenario", from_flagged="Initial flags",
      to_flagged="Comparison flags", union_pairs="Union", retained="Retained", lost="Lost",
      gained="Gained", lost_to_zero_cell="Lost to zero cell", lost_to_not_observed="Lost to unobserved",
      median_ror_ratio_retained="Median ROR ratio (retained)",
      median_prr_ratio_retained="Median PRR ratio (retained)",
      retention_percent="Retention (%)", jaccard="Jaccard index",
      joint_case_associations="Joint case associations", pt_labels="PT labels",
      zero_cell_pairs="Zero-cell pairs", ror_rounding_boundary_rows="ROR boundary rows",
      prr_rounding_boundary_rows="PRR boundary rows", passed="Passed", table_name="Table",
      database_rows="Database rows", csv_rows="CSV rows", missing_rows="Missing rows",
      extra_rows="Extra rows", scope="Scope", check_name="Check", violations="Violations",
      percent_primary_flagged="Primary flagged pairs (%)", file="File", md5="MD5"
    )
    table_widget <- function(x, digits=3, page=10) {
      labels <- unname(display_labels[names(x)])
      unknown <- is.na(labels)
      labels[unknown] <- gsub("_", " ", names(x)[unknown], fixed=TRUE)
      w <- DT::datatable(x,rownames=FALSE,escape=TRUE,selection="none",
        colnames=labels,width="100%",class="stripe hover compact",
        options=list(pageLength=page,scrollX=FALSE,autoWidth=FALSE,order=list(),lengthMenu=c(10,25,50,100)))
      decimal <- which(names(x) %in% c("ror","ror_lower95","ror_upper95","prr","chisq_yates",
        "percent_all_cohort_cases","percent_primary_flagged"))
      precise <- which(names(x) %in% c("jaccard","median_ror_ratio_retained","median_prr_ratio_retained"))
      percentage <- which(names(x)=="retention_percent")
      if(length(decimal)) w <- DT::formatRound(w,decimal,digits)
      if(length(precise)) w <- DT::formatRound(w,precise,6)
      if(length(percentage)) w <- DT::formatRound(w,percentage,5)
      w
    }
    output$k_clean <- renderText(fmt(coverage$retained_cases))
    output$k_ps <- renderText(fmt(coh$population_cases[1]))
    output$k_sdr <- renderText(fmt(coh$both_criteria_pairs[1]))
    output$k_stable <- renderText(paste0(fmt(sum(st$primary_flagged_pairs[st$scenarios_retained==4]))," (95.78%)"))
    output$k_audit <- renderText(paste0(sum(audit$passed)," / ",nrow(audit)))
    output$k_csv <- renderText(paste0(sum(csv_audit$passed)," / ",nrow(csv_audit)))
    output$k_rows <- renderText(fmt(sum(cohort_audit$observed_pairs)))
    output$k_manifest <- renderText(fmt(nrow(manifest)))
    output$cohort_table <- DT::renderDT(table_widget(coh),server=TRUE)
    output$outcome_coverage <- DT::renderDT(table_widget(coverage),server=TRUE)
    output$screen_plot <- renderPlot({
      par(mar=c(4,13,1,1)); z <- rev(as.numeric(coh$both_criteria_pairs)); y <- barplot(z,horiz=TRUE,names.arg=rev(short),las=1,col="#477ca8",border=NA,xlim=c(0,max(z)*1.23),xlab="Pairs meeting both criteria",cex.names=.78)
      text(z,y,labels=fmt(z),pos=4,cex=.8)
    },res=110)
    output$outcome_plot <- renderPlot({
      par(mar=c(4,13,1,1)); z <- rev(as.numeric(outcomes$outcome_cases)); labels <- rev(as.character(outcomes$outcome_label)); labels <- sub("Other serious medical event","Other serious event",labels,fixed=TRUE)
      y <- barplot(z,horiz=TRUE,names.arg=labels,las=1,col="#548477",border=NA,xlim=c(0,max(z)*1.25),xlab="Reports with outcome code",cex.names=.78); text(z,y,labels=fmt(z),pos=4,cex=.75)
    },res=110)

    # Only whitelisted SQL identifiers and quoted input values enter queries.
    source_sql <- function(cohort) {
      stopifnot(length(cohort)==1L,cohort %in% scenarios)
      fields <- paste(cols,collapse=", ")
      if(cohort=="PS") paste0("SELECT ",lit(cohort)," AS cohort, ",fields," FROM ",primary) else
        paste0("SELECT cohort, ",fields," FROM ",sens," WHERE cohort=",lit(cohort))
    }
    blank <- function(x) is.null(x)||length(x)==0L||identical(x,"")
    applied <- eventReactive(input$apply,{
      req(input$cohort,input$status,input$sort)
      validate(need(input$cohort %in% scenarios,"Invalid scenario."),need(input$status %in% unname(status_choices),"Invalid status."),
               need(input$sort %in% c("a","ror","ror_lower95","prr"),"Invalid sort."),
               need(length(input$min_a)==1L && is.finite(input$min_a) && input$min_a>=1 && input$min_a<=421330 && input$min_a==floor(input$min_a),"Enter a whole joint-report count between 1 and 421,330."))
      where <- paste0("t.a >= ",sprintf("%.0f",input$min_a))
      if(!blank(input$drug)) { validate(need(input$drug %in% drugs,"Unknown ingredient.")); where <- c(where,paste0("t.ingredient_label=",lit(input$drug))) }
      if(!blank(input$event)) { validate(need(input$event %in% events,"Unknown PT.")); where <- c(where,paste0("t.reaction_pt=",lit(input$event))) }
      if(input$status!="ALL") where <- c(where,paste0("t.screening_status=",lit(input$status)))
      if(isTRUE(input$stable_only)) where <- c(where,paste0("EXISTS (SELECT 1 FROM ",stability," s WHERE s.ingredient_label=t.ingredient_label AND s.reaction_pt=t.reaction_pt AND s.retained_all_four)"))
      if(isTRUE(input$metric_filter)) {
        validate(need(length(input$min_ror)==1L && is.finite(input$min_ror) && input$min_ror>=0,"Enter a nonnegative ROR."),need(length(input$min_prr)==1L && is.finite(input$min_prr) && input$min_prr>=0,"Enter a nonnegative PRR."))
        where <- c(where,paste0("t.ror >= ",lit(as.character(input$min_ror)),"::DOUBLE"),paste0("t.prr >= ",lit(as.character(input$min_prr)),"::DOUBLE"))
      }
      sql <- paste0("SELECT t.* FROM (",source_sql(input$cohort),") t WHERE ",paste(where,collapse=" AND "))
      list(sql=sql,order=paste0(" ORDER BY ",input$sort," DESC NULLS LAST, ingredient_label, reaction_pt"),cohort=input$cohort)
    },ignoreNULL=FALSE)
    matching <- reactive({x <- applied();scalar(paste0("SELECT COUNT(*) FROM (",x$sql,") matches"))})
    output$match_count <- renderText({x <- applied();paste(fmt(matching()),"matching observed pairs | Applied scenario:",x$cohort)})
    output$explorer <- DT::renderDT({x<-applied();table_widget(q(paste0(x$sql,x$order," LIMIT 1000")))},server=TRUE)
    output$download <- downloadHandler(filename=function() paste0("FAERS_2026Q3_",applied()$cohort,"_filtered.csv"),
      contentType="text/csv",content=function(file){x<-applied();ex(paste0("COPY (",x$sql,x$order,") TO ",lit(normalizePath(file,winslash="/",mustWork=FALSE))," (FORMAT CSV, HEADER TRUE)"))})

    pair <- reactive({
      req(input$pair_drug,input$pair_event)
      validate(need(input$pair_drug %in% drugs && input$pair_event %in% events,"Choose valid reported labels."))
      filter <- paste0(" WHERE ingredient_label=",lit(input$pair_drug)," AND reaction_pt=",lit(input$pair_event))
      statements <- vapply(scenarios,function(s) paste0("SELECT * FROM (",source_sql(s),") z",filter),character(1))
      observed <- q(paste(statements,collapse=" UNION ALL "))
      stopifnot(anyDuplicated(observed$cohort)==0L)
      z <- observed[match(scenarios,observed$cohort),,drop=FALSE]
      z$cohort <- scenarios
      z$n <- coh$population_cases
      z$ingredient_label <- input$pair_drug; z$reaction_pt <- input$pair_event
      z$screening_status[is.na(z$screening_status)] <- "NOT_OBSERVED"
      rownames(z)<-NULL; z
    })
    output$pair_table <- DT::renderDT({z<-pair();table_widget(z[,c("cohort","n","a","b","c","d","ror","ror_lower95","ror_upper95","prr","chisq_yates","screening_status")],page=10)},server=TRUE)
    output$cells <- renderTable({z<-pair()[1,];validate(need(z$screening_status!="NOT_OBSERVED","Pair not observed in the primary cohort."));data.frame(Role=c("Target PS ingredient","Other PS ingredient"),`Target PT`=c(z$a,z$c),`Without target PT`=c(z$b,z$d),check.names=FALSE)},digits=0,rownames=FALSE)
    output$pair_note <- renderText({z<-pair();paste0(input$pair_drug," / ",input$pair_event,": ",sum(z$screening_status=="BOTH_CRITERIA")," of five scenarios meet both criteria. Primary screening status: ",z$screening_status[1],". This is not a clinically validated safety signal.")})
    output$forest <- renderPlot({
      z<-pair(); keep<-is.finite(z$ror)&is.finite(z$ror_lower95)&is.finite(z$ror_upper95)&z$ror_lower95>0
      validate(need(any(keep),"No estimable ROR for this pair in the five scenarios."))
      lim <- range(c(1,z$ror_lower95[keep],z$ror_upper95[keep]))
      # Enclose every confidence interval within labeled logarithmic ticks.
      powers <- seq(floor(log10(lim[1]))-1,ceiling(log10(lim[2]))+1)
      grid <- sort(unique(as.vector(outer(10^powers,c(1,2,5)))))
      grid <- grid[is.finite(grid) & grid>0]
      bounds <- c(max(grid[grid<=lim[1]]),min(grid[grid>=lim[2]]))
      if(bounds[1]==bounds[2]) bounds <- bounds*c(.5,2)
      ticks <- grid[grid>=bounds[1] & grid<=bounds[2]]
      if(length(ticks)>12) {
        ticks <- sort(unique(c(bounds,1,10^seq(ceiling(log10(bounds[1])),floor(log10(bounds[2]))))))
        if(length(ticks)>12) ticks <- sort(unique(c(bounds,1,ticks[seq(1,length(ticks),by=ceiling(length(ticks)/10))])))
      }
      labels <- vapply(ticks,function(t) format(t,scientific=(t<.001 || t>=1e5),trim=TRUE,digits=4),character(1))
      par(mar=c(4.5,15,2,1)); plot(NA,xlim=bounds,ylim=c(.5,5.5),log="x",xaxt="n",yaxt="n",xlab="Reporting odds ratio (95% CI)",ylab="",bty="n")
      axis(1,at=ticks,labels=labels,cex.axis=.85)
      axis(2,at=5:1,labels=short,las=1,cex.axis=.82);abline(v=1,lty=2,col="#78899a")
      y<-5:1; segments(z$ror_lower95[keep],y[keep],z$ror_upper95[keep],y[keep],lwd=2,col="#285e85");points(z$ror[keep],y[keep],pch=15,cex=1.2,col="#285e85")
    },res=110)
    output$comparison_table <- DT::renderDT(table_widget(comparison),server=TRUE)
    output$screening_table <- DT::renderDT(table_widget(screen),server=TRUE)
    output$transition_plot <- renderPlot({
      labels <- paste(match(comparison$from_cohort,scenarios),"→",match(comparison$to_cohort,scenarios))
      m <- t(as.matrix(comparison[,c("retained","lost","gained")])); storage.mode(m)<-"double"
      par(mar=c(5,4,3,1));barplot(m,beside=FALSE,names.arg=labels,col=c("#548477","#aa7061","#477ca8"),border=NA,ylab="Pairs in flagged union",xlab="Comparison (scenario numbers)",ylim=c(0,max(colSums(m))*1.18));legend("top",legend=c("Retained","Lost","Gained"),fill=c("#548477","#aa7061","#477ca8"),bty="n",horiz=TRUE,cex=.8)
    },res=110)
    output$stability_plot <- renderPlot({
      counts<-numeric(5);counts[as.integer(st$scenarios_retained)+1L]<-as.numeric(st$primary_flagged_pairs)
      par(mar=c(5,5,2,1));y<-barplot(counts,names.arg=0:4,col=c(rep("#aebac7",4),"#548477"),border=NA,ylim=c(0,max(counts)*1.15),xlab="Additional scenarios retaining primary flag",ylab="Primary flagged pairs");text(y,counts,labels=fmt(counts),pos=3,cex=.8)
    },res=110)
    output$quality_cohorts <- DT::renderDT(table_widget(cohort_audit),server=TRUE)
    output$quality_csv <- DT::renderDT(table_widget(csv_audit),server=TRUE)
    output$quality_checks <- DT::renderDT(table_widget(audit),server=TRUE)
    output$quality_env <- DT::renderDT(table_widget(environment),server=TRUE)
    output$quality_manifest <- DT::renderDT(table_widget(manifest),server=TRUE)
  }
  shinyApp(ui=ui,server=server)
})
