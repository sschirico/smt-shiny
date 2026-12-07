# Download results: the settings and outputs of one saved run, as a zip file.
# Compare models, Test assumptions and the other saved runs are not included.

export_ui <- function() {
  tagList(
    uiOutput(fns("ex_empty")),
    box(width = 12, title = "Download the results of one model",
      p("Choose a saved run and download its settings, model results, management results and indicators in one zip file."),
      uiOutput(fns("ex_run_ui")),
      div(class = "infobox",
        tags$strong("The zip file holds, for the run chosen:"),
        tags$ul(
          tags$li("1_settings: the data, life-history, fishery and model settings used."),
          tags$li("2_model_results: fitted compared with observed length compositions, selectivity, SPR by year, convergence checks and residuals (tables and figures)."),
          tags$li("3_management: reference points, F relative to the target, and the equilibrium, biomass and contour figures."),
          tags$li("4_indicators: status by year and the length indicators (tables and figures)."),
          tags$li("README.txt: what the files are, and anything that could not be produced.")),
        "Management and Indicators use the target SPR and steepness currently set in Management."),
      uiOutput(fns("ex_button")))
  )
}

# Settings of a run as a two-column table
export_settings <- function(run, gears, tg, steep) {
  s <- run$snap
  chr <- function(x) paste(as.character(unlist(x)), collapse = ", ")
  rows <- list(
    data.frame(Setting = "Run name", Value = run$name),
    data.frame(Setting = c("Linf (cm)", "k (per year)", "M (per year)", "L50 (cm)",
                           "a (weight-length)", "b (weight-length)"),
               Value = as.character(s$lh)),
    data.frame(Setting = c("Natural mortality model", "Observation model", "Sample-size weighting",
                           "Growth model", "Growth variability (CVL)", "Year-to-year variation in F",
                           "Catch shares given in"),
               Value = c(chr(s$mm), chr(s$obs), chr(s$dm), chr(s$pop), chr(s$cvl), chr(s$sigmaF), chr(s$units))),
    data.frame(Setting = paste0("Selectivity shape: ", gears), Value = as.character(s$sel)),
    data.frame(Setting = paste0("Catch share (%): ", gears), Value = as.character(s$share)),
    data.frame(Setting = c("Target SPR (%), Management and Indicators", "Steepness, Management"),
               Value = as.character(c(tg, steep))))
  if (!is.null(s$trim))
    rows[[length(rows) + 1]] <- data.frame(Setting = "Trimmed lengths (Lmin, Lmax, cm)",
                                           Value = chr(lapply(s$trim, function(x) if (is.null(x)) "none" else x)))
  if (!is.null(s$ess))
    rows[[length(rows) + 1]] <- data.frame(Setting = "Effective sample sizes", Value = chr(s$ess))
  if (length(s$extra))
    rows[[length(rows) + 1]] <- data.frame(Setting = "Extra options",
                                           Value = paste(names(s$extra), vapply(s$extra, chr, ""), sep = " = ", collapse = "; "))
  do.call(rbind, rows)
}

# Fitted selectivity values by gear
export_selectivity <- function(fit) {
  sp <- selpars_flicc(fit)
  do.call(rbind, lapply(names(sp), function(g) {
    p <- sp[[g]]
    nm <- dimnames(p)$params
    v <- as.numeric(p)
    data.frame(Gear = g, Parameter = nm, Meaning = unname(sel_meaning[nm]),
               Value = round(v, ifelse(nm == "h", 2, 1)), stringsAsFactors = FALSE)
  }))
}

# Write every output of one run into `dir`. Anything that fails is listed in the README.
export_files <- function(run, dir, tg, steep, step = function() NULL) {
  fit <- run$fit
  a <- run$args
  gears <- names(a$lfd)
  tag <- gsub("[^A-Za-z0-9]+", "_", run$name)
  notes <- character(0)
  path <- function(sub, name) {
    d <- file.path(dir, sub)
    dir.create(d, showWarnings = FALSE, recursive = TRUE)
    file.path(d, paste0(tag, "_", name))
  }
  tab <- function(what, sub, name, expr) {
    step()
    err <- tryCatch({
      utils::write.csv(as.data.frame(expr), path(sub, paste0(name, ".csv")), row.names = FALSE)
      NULL
    }, error = function(e) conditionMessage(e))
    if (!is.null(err)) notes <<- c(notes, paste0(what, ": ", err))
  }
  fig <- function(what, sub, name, expr, h = 5.5) {
    step()
    f <- path(sub, paste0(name, ".png"))
    grDevices::png(f, width = 9, height = h, units = "in", res = 200)
    err <- tryCatch({
      v <- withVisible(expr)
      if (v$visible) print(v$value)
      NULL
    }, error = function(e) conditionMessage(e))
    grDevices::dev.off()
    if (!is.null(err)) { unlink(f); notes <<- c(notes, paste0(what, ": ", err)) }
  }

  # 1 settings
  tab("Settings", "1_settings", "settings", export_settings(run, gears, tg, steep))

  # 2 model results
  tab("SPR by year", "2_model_results", "SPR_by_year", spr_df(fit))
  tab("Selectivity values", "2_model_results", "selectivity", export_selectivity(fit))
  tab("Convergence checks", "2_model_results", "convergence", {
    cv <- flicc_convergence(fit)
    data.frame(Check = cv$check, Value = as.character(cv$value),
               Passed = ifelse(is.na(cv$passed), "", ifelse(cv$passed, "yes", "no")))
  })
  res <- tryCatch(resid_flicc(fit, type = "osa"), error = function(e) NULL)
  tab("Residuals", "2_model_results", "residuals", if (is.null(res)) stop("residuals not available") else res)
  fig("Fit by gear", "2_model_results", "fit_by_gear", plot_len(fit, year = NULL, by_gear = TRUE), h = 9)
  fig("Fit, gears pooled", "2_model_results", "fit_gears_pooled", plot_len(fit, year = NULL, by_gear = FALSE), h = 9)
  fig("Selectivity", "2_model_results", "selectivity", plot_sel(fit))
  fig("SPR by year", "2_model_results", "SPR_by_year", plot_spr(fit, ci = TRUE, reflines = TRUE, ref_levels = c(tg / 100, 0.2, 0.1)))
  fig("Residual bubble plot", "2_model_results", "residuals_bubble", {
    if (is.null(res)) stop("residuals not available")
    if (length(unique(res$year)) < 3) stop("needs 3 or more years of data")
    plot_resid_bubble(res, fit = fit, cohorts = TRUE)
  })
  fig("Residuals by length", "2_model_results", "residuals_by_length", {
    if (is.null(res)) stop("residuals not available")
    plot_resid_len(res, year = NULL, by_gear = TRUE, pool_years = FALSE)
  }, h = 9)

  # 3 management
  eq <- tryCatch(eqstklen(fit, s = steep, spr.tgt = tg), error = function(e) NULL)
  tab("Reference points", "3_management", "reference_points", {
    if (is.null(eq)) stop("reference points could not be computed")
    rp <- attr(eq, "refpts")
    v <- as.numeric(rp)
    names(v) <- dimnames(rp)$params
    data.frame(Target_SPR_percent = tg, Steepness = steep,
               Fcur = v[["Fcur"]], Fspr = v[["Fspr"]], `Fcur/Fspr` = v[["Fcur"]] / v[["Fspr"]],
               Ycur = v[["Ycur"]], SSBcur = v[["SSBcur"]], SPRcur = v[["SPRcur"]], SPR0 = v[["SPR0"]],
               check.names = FALSE)
  })
  tab("Management summary", "3_management", "management_summary", {
    fc <- as.numeric(fcur_flicc(fit))[1]
    fs <- as.numeric(fspr_flicc(fit, spr = tg, input = "F"))[1]
    data.frame(Measure = c("Current fishing mortality (per year)", "Current SPR", "Target SPR (%)",
                           paste0("F giving SPR ", tg, "% (F*)"), "Current F / F*"),
               Value = c(fc, as.numeric(sprcur_flicc(fit))[1], tg, fs, fc / fs))
  })
  fig("Equilibrium curves", "3_management", "equilibrium_curves", {
    if (is.null(eq)) stop("reference points could not be computed")
    plot_eqcurves(eq, reflines = c(tg / 100, 0.2, 0.1), s = steep)
  })
  fig("Biomass status", "3_management", "biomass_status",
      plot_LBAdvice(flicc2FLStockR(fit, spr.btgt = tg / 100, s = steep)))
  fig("Relative biomass", "3_management", "biomass_relative",
      plot_LBAdvice(flicc2FLStockR(fit, spr.btgt = tg / 100, s = steep, rel = TRUE), panels = 1))
  fig("Contour plot", "3_management", "contour_whole_fleet", {
    cf <- contour_flicc(fit, gear = NULL, view = "fleet")
    plot_contour_flicc(cf, gear = NULL, s = NULL, ref = c(tg, 20))
  })

  # 4 indicators
  tab("Status by year", "4_indicators", "status_by_year", status_df(fit, tg))
  fig("Status zones", "4_indicators", "status_zones", plot_lbfao(fit, spr.tgt = tg))
  tab("Large-fish indicators", "4_indicators", "LBI_large_fish", as.data.frame(LBIspr(fit, spr = tg, thresh = 0.75)))
  fig("Large-fish indicators", "4_indicators", "LBI_large_fish", plot_LBIspr(fit, spr = tg, thresh = 0.75))
  lb <- tryCatch({
    cbg <- setNames(as.numeric(a$catch_by_gear), gears)
    do.call(lbi_flicc, list(a$lfd, a$stk@lhpar, pool = FALSE, catch_by_gear = cbg))
  }, error = function(e) NULL)
  tab("Length indicators", "4_indicators", "length_indicators", if (is.null(lb)) stop("not available") else lb$values)
  fig("Length indicators", "4_indicators", "length_indicators", {
    if (is.null(lb)) stop("not available")
    plot_lbi(lb)
  })

  readme <- c(
    paste0("FLicc results for the run: ", run$name),
    paste0("Created: ", format(Sys.time(), "%Y-%m-%d %H:%M")),
    "",
    "1_settings: the settings used for this run.",
    "2_model_results: model estimates, convergence checks and residuals.",
    "3_management: reference points and status.",
    paste0("4_indicators: status by year and length indicators. Management and Indicators use a target SPR of ",
           tg, "% and a steepness of ", steep, "."),
    "Compare models, Test assumptions and the other saved runs are not included.",
    "")
  if (length(notes)) readme <- c(readme, "These outputs could not be produced:", paste0("- ", notes))
  else readme <- c(readme, "All outputs were produced.")
  writeLines(readme, file.path(dir, "README.txt"))
  invisible(notes)
}

zip_folder <- function(dir, zipfile) {
  files <- list.files(dir, recursive = TRUE)
  if (requireNamespace("zip", quietly = TRUE)) {
    zip::zipr(zipfile, files, root = dir)
  } else {
    owd <- setwd(dir)
    on.exit(setwd(owd))
    utils::zip(zipfile, files, flags = "-r9Xq")
  }
  invisible(zipfile)
}

export_server <- function(input, output, session, rv, r) {

  run_names <- reactive(vapply(rv$runs, function(x) x$name, character(1)))

  output$ex_empty <- renderUI(step_empty(rv))

  output$ex_run_ui <- renderUI({
    nm <- run_names()
    shiny::req(length(nm) > 0)
    sel <- isolate(input$ex_run)
    selectInput(fns("ex_run"), "Run to download", choices = nm,
                selected = if (!is.null(sel) && sel %in% nm) sel else nm[max(1, rv$cur)], width = "320px")
  })

  output$ex_button <- renderUI({
    shiny::req(length(rv$runs) > 0)
    downloadButton(fns("dl_zip"), "Download zip file", class = "btn-primary")
  })

  output$dl_zip <- downloadHandler(
    filename = function() {
      paste0("FLicc_", gsub("[^A-Za-z0-9]+", "_", input$ex_run %||% "run"), "_", format(Sys.Date(), "%Y%m%d"), ".zip")
    },
    content = function(file) {
      k <- match(input$ex_run, run_names())
      if (is.na(k)) stop("Choose a run first.")
      run <- rv$runs[[k]]
      tg <- r$mt()
      st <- r$steep()
      dir <- tempfile("flicc_export_")
      dir.create(dir)
      on.exit(unlink(dir, recursive = TRUE), add = TRUE)
      total <- 23
      withProgress(message = "Preparing the zip file. This can take a minute.", value = 0, {
        export_files(run, dir, tg, st, step = function() incProgress(1 / total))
      })
      zip_folder(dir, file)
    },
    contentType = "application/zip")
}
