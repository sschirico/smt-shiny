# Step 4: Compare models (saved runs)

compare_ui <- function() {
  tabsetPanel(
    id = fns("compare_tabs"),
    tabPanel("Saved runs",
      box(width = 12, title = "Saved runs",
        uiOutput(fns("cmp_empty")),
        tableOutput(fns("cmp_table")),
        dl_btn("dl_cmp"),
        p(class = "note", "Group: runs with the same letter used the same data and likelihood (same sample size, trim, observation model, sample-size weighting, and plus group, tail cut or robust options). AIC and the difference in AIC (dAIC) are only meaningful within a group, and dAIC is measured from the best run in the group. For runs in different groups, compare the SPR instead."),
        fluidRow(
          column(4, uiOutput(fns("cmp_remove_ui"))),
          column(2, br(), actionButton(fns("cmp_remove"), "Remove run")),
          column(2, br(), actionButton(fns("cmp_clear"), "Clear table"))),
        p(class = "note", "The run currently shown cannot be removed. Up to 6 runs are kept."))),
    tabPanel("SPR comparison",
      box(width = 12, title = "Choose runs to show",
        uiOutput(fns("cmp_pick_ui")),
        checkboxInput(fns("cmp_ci"), "Show 95% interval", FALSE),
        checkboxInput(fns("cmp_ref"), "Show reference lines", TRUE)),
      fluidRow(
        box(width = 6, title = "SPR for the selected runs", plot_dl("cmp_spr", 340)),
        box(width = 6, title = "Selectivity for the selected runs", plot_dl("cmp_sel", 340)))),
    tabPanel("Combine runs",
      uiOutput(fns("ens_empty")),
      box(width = 12, title = "Combine runs into one estimate",
        p("Combines the runs you pick into one SPR estimate with a single interval. The interval includes the spread between the runs as well as the uncertainty within each run. Only runs that converged are offered."),
        uiOutput(fns("ens_pick_ui")),
        radioButtons(fns("ens_w"), "Weights", inline = TRUE,
          choices = c("Equal weights (default)" = "equal", "Akaike (AIC) weights, as a check" = "aic")),
        uiOutput(fns("ens_w_note")),
        actionButton(fns("ens_run"), "Combine selected runs"),
        p(class = "note", "Equal weights treat the runs as assumptions the data cannot decide between (for example a dome, Linf or CVL). AIC weights let the data decide, and are only valid for runs with the same data and likelihood (the same Group letter in Saved runs). With large samples one run can take almost all the weight, which is then close to choosing a single model.")),
      uiOutput(fns("ens_out")))
  )
}

compare_server <- function(input, output, session, rv, r) {

  run_names <- reactive(vapply(rv$runs, function(x) x$name, character(1)))

  fits_list <- function(keep = NULL) {
    fl <- lapply(rv$runs, function(x) x$fit)
    names(fl) <- run_names()
    if (!is.null(keep)) fl <- fl[names(fl) %in% keep]
    fl
  }

  output$cmp_empty <- renderUI({
    step_empty(rv, "Run the model first. Each run is saved here.")
  })

  cmp_df <- reactive({
    shiny::req(length(rv$runs) > 0)
    fs <- fits_summary(fits_list(), spr = r$mt())
    fsp <- grep("^Fspr", names(fs), value = TRUE)
    fsp_ratio <- grep("^F_Fspr", names(fs), value = TRUE)
    fsp <- setdiff(fsp, fsp_ratio)

    # runs that used the same data and likelihood share a group letter
    keys <- vapply(rv$runs, run_group_key, character(1))
    grp <- match(keys, unique(keys))
    aic <- fs$AIC
    daic <- rep(NA_real_, length(aic))
    for (g in unique(grp)) {
      ix <- which(grp == g)
      if (length(ix) > 1) daic[ix] <- round(aic[ix] - min(aic[ix], na.rm = TRUE), 1)
    }
    data.frame(
      Run = paste0(fs$run, ifelse(seq_len(nrow(fs)) == rv$cur, " (shown)", "")),
      `What changed` = vapply(rv$runs, function(x) x$changed, character(1)),
      Convergence = fs$conv,
      `Last-year SPR (95% interval)` = sprintf("%.2f (%.2f to %.2f)", fs$SPR, fs$lwr, fs$upr),
      `F/M` = fs$FM,
      Fspr = fs[[fsp]],
      `F/Fspr` = fs[[fsp_ratio]],
      Group = LETTERS[grp],
      AIC = aic,
      dAIC = ifelse(is.na(daic), "", format(daic)),
      check.names = FALSE, stringsAsFactors = FALSE)
  })
  output$cmp_table <- renderTable(cmp_df(), digits = 3)
  csv_dl(output, "dl_cmp", cmp_df, "saved_runs")

  output$cmp_remove_ui <- renderUI({
    nm <- run_names()
    ch <- nm[-rv$cur]
    selectInput(fns("cmp_which"), "Remove which run?", choices = if (length(ch)) ch else "None")
  })

  observeEvent(input$cmp_remove, {
    nm <- run_names()
    k <- match(input$cmp_which, nm)
    if (is.na(k)) return()
    if (k == rv$cur) {
      showNotification("The run currently shown cannot be removed.", type = "warning"); return()
    }
    cur_name <- nm[rv$cur]
    rv$runs <- rv$runs[-k]
    rv$cur <- match(cur_name, run_names())
  })

  observeEvent(input$cmp_clear, {
    rv$runs <- list()
    rv$cur <- 0
  })

  output$cmp_pick_ui <- renderUI({
    nm <- run_names()
    shiny::req(length(nm) > 0)
    checkboxGroupInput(fns("cmp_runs"), "Runs", choices = nm, selected = nm, inline = TRUE)
  })

  rplot("cmp_spr", {
    shiny::req(length(rv$runs) > 0, length(input$cmp_runs) > 0)
    plot_spr(fits_list(input$cmp_runs), ci = isTRUE(input$cmp_ci), reflines = isTRUE(input$cmp_ref),
             ref_levels = c(r$mt() / 100, 0.2, 0.1))
  })

  rplot("cmp_sel", {
    shiny::req(length(rv$runs) > 0, length(input$cmp_runs) > 0)
    plot_compare_sel(fits_list(input$cmp_runs))
  })

  # ---- Combine runs (ensemble) ----
  output$ens_empty <- renderUI(step_empty(rv, "Run the model first. Each run is saved in Saved runs, and you can combine two or more of them here."))

  # names of the runs that converged
  ok_names <- reactive({
    shiny::req(length(rv$runs) > 0)
    fs <- tryCatch(fits_summary(fits_list(), spr = r$mt()), error = function(e) NULL)
    if (is.null(fs)) return(character(0))
    run_names()[fs$conv == "ok"]
  })

  output$ens_pick_ui <- renderUI({
    shiny::req(length(rv$runs) > 0)
    nm <- ok_names()
    if (length(nm) < length(rv$runs))
      note <- p(class = "note", paste0("Not offered because they did not converge: ",
                paste(setdiff(run_names(), nm), collapse = ", "), "."))
    else note <- NULL
    keep <- isolate(input$ens_runs)
    tagList(
      checkboxGroupInput(fns("ens_runs"), "Runs to combine", choices = nm,
                         selected = if (is.null(keep)) nm else intersect(keep, nm), inline = TRUE),
      note)
  })

  # the weights note: AIC weights need runs from one group
  same_group <- reactive({
    sel <- input$ens_runs
    if (length(sel) < 2) return(TRUE)
    ks <- vapply(rv$runs[match(sel, run_names())], run_group_key, character(1))
    length(unique(ks)) == 1
  })
  output$ens_w_note <- renderUI({
    if (identical(input$ens_w, "aic") && !same_group())
      div(class = "warnbox", "The runs you picked did not use the same data and likelihood (see Group in Saved runs), so AIC weights are not valid. Pick runs from one group, or use equal weights.")
  })

  observeEvent(input$ens_run, {
    if (!exists("ensemble_flicc", mode = "function")) {
      showNotification("This needs a newer FLicc package that includes ensemble_flicc(). Update FLicc from GitHub.", type = "error", duration = 12)
      return()
    }
    sel <- input$ens_runs
    if (length(sel) < 2) {
      showNotification("Pick at least two runs to combine.", type = "warning"); return()
    }
    w <- input$ens_w %||% "equal"
    if (identical(w, "aic") && !same_group()) {
      showNotification("AIC weights need runs with the same data and likelihood. Pick runs from one group, or use equal weights.", type = "warning", duration = 10)
      return()
    }
    ens <- tryCatch(ensemble_flicc(fits_list(sel), weights = w), error = function(e) e)
    if (inherits(ens, "error")) {
      showNotification(paste("The runs could not be combined:", conditionMessage(ens)), type = "error", duration = 12)
      return()
    }
    rv$ens <- list(ens = ens, weights = w, runs = sel)
  })

  ens_members <- reactive({
    e <- rv$ens; shiny::req(e)
    m <- as.data.frame(e$ens$members)
    keep <- c(name = "Run", weight = "Weight", AIC = "AIC", dAIC = "dAIC",
              SPR_last = "Last-year SPR", se_log_last = "SE of log SPR")
    if (!identical(e$weights, "aic")) keep <- keep[!(names(keep) %in% c("AIC", "dAIC"))]
    keep <- keep[names(keep) %in% names(m)]
    out <- m[, names(keep), drop = FALSE]
    names(out) <- unname(keep)
    out
  })
  ens_years <- reactive({
    e <- rv$ens; shiny::req(e)
    t <- as.data.frame(e$ens$table)
    keep <- c(year = "Year", spr = "SPR", lwr = "Lower 95%", upr = "Upper 95%",
              sd_within = "Spread within runs (SD)", sd_between = "Spread between runs (SD)")
    keep <- keep[names(keep) %in% names(t)]
    out <- t[, names(keep), drop = FALSE]
    names(out) <- unname(keep)
    out
  })

  output$ens_out <- renderUI({
    e <- rv$ens
    if (is.null(e)) return(NULL)
    m <- as.data.frame(e$ens$members)
    t <- as.data.frame(e$ens$table)
    msg <- NULL
    if (identical(e$weights, "aic") && "weight" %in% names(m) && max(m$weight, na.rm = TRUE) > 0.9)
      msg <- div(class = "warnbox", paste0(m$name[which.max(m$weight)], " takes ",
        round(100 * max(m$weight, na.rm = TRUE)), "% of the weight, so this is close to choosing one run rather than combining several. Use it as a check, and rely on equal weights for the combined estimate."))
    else if (all(c("sd_within", "sd_between") %in% names(t)) && isTRUE(tail(t$sd_between, 1) > tail(t$sd_within, 1)))
      msg <- div(class = "infobox", "The runs disagree more than each run is uncertain. In the last year the choice of assumptions matters more than the noise in the data.")
    tagList(
      msg,
      box(width = 12, title = "Combined SPR",
        p(class = "note", paste0("Combined from: ", paste(e$runs, collapse = ", "), ". Weights: ",
          if (identical(e$weights, "aic")) "AIC" else "equal", ".")),
        plot_dl("ens_plot", 380),
        p(class = "note", "Each run is shown with its interval, and the combined estimate with its wider interval.")),
      fluidRow(
        box(width = 6, title = "Runs and weights", tableOutput(fns("ens_members")), dl_btn("dl_ens_members")),
        box(width = 6, title = "Combined SPR by year", tableOutput(fns("ens_table")), dl_btn("dl_ens_table"))))
  })

  rplot("ens_plot", {
    e <- rv$ens; shiny::req(e)
    shiny::validate(shiny::need(exists("plot_ensemble_flicc", mode = "function"), "This needs a newer FLicc package that includes plot_ensemble_flicc()."))
    plot_ensemble_flicc(e$ens)
  })
  output$ens_members <- renderTable(ens_members(), digits = 3)
  output$ens_table <- renderTable({ d <- ens_years(); d$Year <- as.character(d$Year); d }, digits = 3)
  csv_dl(output, "dl_ens_members", ens_members, "combined_runs_weights")
  csv_dl(output, "dl_ens_table", ens_years, "combined_runs_spr")
}
