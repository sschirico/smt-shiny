# Run model, saved runs, run selector, status, checklist.

run_server <- function(input, output, session, rv, r) {

  run_names <- reactive(vapply(rv$runs, function(x) x$name, character(1)))

  observeEvent(input$step, {
    if (identical(input$step, "explore")) rv$explored <- TRUE
  })

  # ---- left panel ----
  output$save_mode_ui <- renderUI({
    shiny::req(length(rv$runs) > 0)
    radioButtons(fns("save_mode"), NULL,
      choices = c("Save as new run" = "new", "Replace last run" = "replace"))
  })

  output$checklist <- renderUI({
    lh <- r$lh()
    sh <- r$shares()
    item <- function(state, text) {
      mark <- switch(state, ok = "✓", todo = "✗", "○")
      col <- switch(state, ok = "#2e8b57", todo = "#c77700", "#888888")
      tags$div(style = "font-size:13px; margin:3px 0;",
               tags$span(style = paste0("color:", col, "; font-weight:700; margin-right:8px;"), mark), text)
    }
    tot <- round(sum(sh, na.rm = TRUE), 1)
    tagList(
      item(if (!is.null(rv$long)) "ok" else "todo", "Data loaded *"),
      item(if (!anyNA(lh) && all(lh > 0)) "ok" else "todo", "Life history entered *"),
      item(if (length(sh) && !anyNA(sh) && abs(sum(sh) - 100) < 0.05) "ok" else "todo",
           if (length(sh) && abs(sum(sh, na.rm = TRUE) - 100) >= 0.05) paste0("Gears: shares total ", tot, "% *")
           else "Gears and catch shares *"),
      item(if (isTRUE(rv$explored)) "ok" else "opt", "Explore your data (optional)"),
      item("opt", "Adjust data or settings if needed (optional)")
    )
  })

  output$run_help <- renderText({
    rd <- r$ready()
    if (!rd$ok) return(paste0("To run: ", paste(rd$missing, collapse = ", "), "."))
    if (!length(rv$runs)) return("Model not run yet.")
    if (!identical(r$snap(), rv$runs[[length(rv$runs)]]$snap)) return("Out of date: settings changed since the last run.")
    "Model up to date."
  })

  output$saved_line <- renderText(paste0("Saved runs: ", length(rv$runs), " of 6."))

  # ---- top of the page ----
  output$run_selector <- renderUI({
    nm <- run_names()
    shiny::req(length(nm) > 0)
    div(style = "display:flex; align-items:center; gap:8px;",
        tags$strong("Showing:"),
        div(style = "width:200px; margin-bottom:-15px;",
            selectInput(fns("cur_run"), NULL, choices = nm, selected = nm[isolate(rv$cur)])))
  })

  observeEvent(input$cur_run, {
    k <- match(input$cur_run, run_names())
    if (!is.na(k)) rv$cur <- k
  })

  output$status_pill <- renderUI({
    txt <- if (is.null(rv$long)) "No data loaded"
      else if (!length(rv$runs)) "Model not run yet"
      else if (!identical(r$snap(), rv$runs[[length(rv$runs)]]$snap)) "Model out of date"
      else if (rv$cur < length(rv$runs)) "Viewing an earlier run"
      else "Model up to date"
    stale <- identical(txt, "Model out of date")
    chip <- function(label, warn) tags$span(
      style = paste0("padding:4px 12px; border-radius:12px; font-size:13px; font-weight:600; border:1px solid ",
        if (warn) "#f5a623; background:#fff4e0; color:#7a4b00;" else "#9cc3dc; background:#eef6fb; color:#1f5f87;"), label)
    tagList(chip(txt, stale),
            if (stale && isTRUE(rv$applied)) tagList(" ", chip("Change applied. Re-run model.", TRUE)))
  })

  # Setup page: pick a saved run to load its settings into Setup
  output$setup_from <- renderUI({
    nm <- run_names()
    shiny::req(length(nm) > 0)
    sel <- isolate(rv$loaded_run)
    selectInput(fns("load_from"), "Load settings from", choices = nm,
                selected = if (!is.null(sel) && sel %in% nm) sel else nm[length(nm)])
  })

  output$setup_edited <- renderUI({
    shiny::req(length(rv$runs) > 0)
    k <- match(rv$loaded_run %||% "", run_names())
    if (is.na(k)) k <- length(rv$runs)
    from <- rv$runs[[k]]$name
    edited <- !identical(r$snap(), rv$runs[[k]]$snap)
    div(style = "margin-top:25px; font-weight:600;",
        if (edited) paste("Setup has been edited since", from) else paste("Setup matches", from))
  })

  observeEvent(input$load_from, {
    nm <- run_names()
    k <- match(input$load_from, nm)
    if (is.na(k) || identical(input$load_from, rv$loaded_run)) return()
    s <- rv$runs[[k]]$snap
    ids <- c("lh_linf", "lh_k", "lh_M", "lh_L50", "lh_a", "lh_b")
    for (i in 1:6) updateNumericInput(session, ids[i], value = s$lh[i])
    updateRadioButtons(session, "mm", selected = s$mm)
    updateSelectInput(session, "obs", selected = s$obs)
    updateSelectInput(session, "dm_theta", selected = s$dm)
    updateSelectInput(session, "pop", selected = s$pop)
    updateNumericInput(session, "cvl", value = s$cvl)
    updateNumericInput(session, "sigmaF", value = s$sigmaF)
    updateSelectInput(session, "units", selected = s$units)
    rv$ess_applied <- s$ess
    if (!is.null(s$ess)) for (i in seq_along(s$ess)) updateNumericInput(session, paste0("ess_", i), value = s$ess[[i]])
    rv$trim <- s$trim
    rv$extra <- s$extra
    for (i in seq_along(s$sel)) {
      updateSelectInput(session, paste0("sel_", i), selected = s$sel[i])
      updateNumericInput(session, paste0("share_", i), value = s$share[i])
    }
    rv$loaded_run <- input$load_from
  })

  # ---- Run model ----
  observeEvent(input$run, {
    rd <- r$ready()
    if (!rd$ok) {
      showNotification(paste0("To run: ", paste(rd$missing, collapse = ", "), "."), type = "warning")
      return()
    }
    replace <- identical(input$save_mode, "replace") && length(rv$runs) > 0
    if (!replace && length(rv$runs) >= 6) {
      showNotification("Table full. Remove a run in Compare models, or choose Replace last run.", type = "warning")
      return()
    }

    lfd <- r$lfd_model()
    stk <- r$stklen_model()
    sh <- r$shares() / 100
    settings <- list(CVL = input$cvl, pop_model = input$pop, obs_model = input$obs,
                     dm_theta = input$dm_theta, sigmaF = input$sigmaF, catch_units = input$units)
    if (length(rv$extra)) settings <- modifyList(settings, rv$extra)
    snap <- r$snap()

    fit <- NULL
    withProgress(message = "Fitting the model. This can take a minute.", value = 0.5, {
      fit <- tryCatch(
        suppressWarnings(fiticc(lfd, stk, sel_fun = r$sel(), catch_by_gear = sh,
                                settings = settings, n_restart = 5, verbose = FALSE)),
        error = function(e) e)
    })
    if (inherits(fit, "error")) {
      showNotification(paste("The model could not be fitted:", conditionMessage(fit),
        "Try simpler selectivity shapes, or check the sample sizes."), type = "error", duration = 15)
      return()
    }

    runs <- rv$runs
    typed <- trimws(input$run_name %||% "")
    if (replace) {
      idx <- length(runs)
      others <- vapply(runs[-idx], function(x) x$name, character(1))
      name <- if (nzchar(typed)) unique_name(typed, others) else runs[[idx]]$name
      prev <- if (idx > 1) runs[[idx - 1]]$snap else NULL
    } else {
      idx <- length(runs) + 1
      others <- vapply(runs, function(x) x$name, character(1))
      name <- unique_name(if (nzchar(typed)) typed else paste("Run", idx), others)
      prev <- if (length(runs)) runs[[length(runs)]]$snap else NULL
    }
    # args are kept so that what-if tests can refit with the same inputs
    args <- list(lfd = lfd, stk = stk, sel_fun = r$sel(), catch_by_gear = sh, settings = settings)
    runs[[idx]] <- list(name = name, fit = fit, snap = snap, args = args, changed = diff_text(prev, snap))
    rv$miss <- NULL
    rv$runs <- runs
    rv$cur <- idx
    rv$applied <- FALSE
    rv$loaded_run <- name
    updateTextInput(session, "run_name", value = "")
    updateRadioButtons(session, "save_mode", selected = "new")

    # Say that the run is complete, and take users to the results
    tier <- tryCatch({
      cv <- flicc_convergence(fit)
      tolower(as.character(cv$value[cv$check == "Overall"])[1])
    }, error = function(e) NA_character_)
    msg <- if (identical(tier, "ok")) {
      paste0("Run complete: ", name, ". The model converged. Results are shown in 3 Model results.")
    } else if (identical(tier, "warning")) {
      paste0("Run complete: ", name, ". The model nearly converged, so treat the results with care. ",
             "See Check the fit in 3 Model results.")
    } else if (identical(tier, "fail")) {
      paste0("Run complete: ", name, ", but the model did not converge. Some figures cannot be drawn. ",
             "See Check the fit in 3 Model results for what to try.")
    } else paste0("Run complete: ", name, ". Results are shown in 3 Model results.")
    showNotification(msg, type = if (identical(tier, "ok") || is.na(tier)) "message" else "warning", duration = 12)
    updateTabsetPanel(session, "step", selected = "results")
  })
}
