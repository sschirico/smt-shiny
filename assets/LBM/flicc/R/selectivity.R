# Step 5: Selectivity (advanced): Compare functions, Explore selectivity values

shape_labels <- c(logistic = "S-shaped (logistic)", dsnormal = "Dome-shaped",
                  normal = "Symmetric dome", binormal = "Two size modes",
                  bidsnormal = "Two size modes, second one a dome")

selectivity_ui <- function() {
  tabsetPanel(
    id = fns("sel_tabs"),
    tabPanel("Compare functions",
      uiOutput(fns("sc_empty")),
      box(width = 12, title = "Compare selectivity functions",
        p("Optional. Refit the model with different selectivity shapes and compare the fitted curves and the resulting SPR. Choose one gear to see how much its shape matters while the others stay as they are. Choose All gears to give every gear the same shape at once."),
        fluidRow(
          column(4, uiOutput(fns("sc_gear_ui"))),
          column(8, checkboxGroupInput(fns("sc_shapes"), "Shapes to try",
            choices = setNames(names(shape_labels), shape_labels),
            selected = c("logistic", "dsnormal", "normal")))),
        checkboxInput(fns("sc_dome"), "Dome-strength check (suggested, one gear only)", TRUE),
        p(class = "note", "Refits the gear as a dome at several fixed strengths, from no dome to a strong dome, to show how far SPR moves."),
        textInput(fns("sc_rsd"), "Dome levels (as a share of Linf)", value = "1000, 0.85, 0.7, 0.55, 0.4"),
        p(class = "note", "Leave as is unless you have a reason. 1000 means no dome."),
        actionButton(fns("sc_run"), "Run comparison"),
        p(class = "note", "Refits the model once per ticked shape, plus about 5 fits for the dome-strength check. This can take several minutes."),
        uiOutput(fns("sc_msg"))),
      uiOutput(fns("sc_out"))),
    tabPanel("Explore selectivity values",
      box(width = 12, title = "What do these values mean?",
        p("Draws a selectivity curve for the values you enter, over the lengths of the gear chosen and with reference lengths (maturity, Linf). It does not change the model."),
        fluidRow(
          column(4, uiOutput(fns("sv_gear_ui"))),
          column(4, selectInput(fns("sv_shape"), "Shape", choices = setNames(names(shape_labels), shape_labels)))),
        uiOutput(fns("sv_pars_ui")),
        plot_dl("sv_plot", 340),
        p(class = "note", "A very large right-hand spread (1000) gives a flat right side, with no dome. Smaller values give a stronger dome.")))
  )
}

# Parameters of each shape, as multiples of Linf (lengths) or plain numbers
sv_defaults <- function(shape, linf) {
  x <- function(v) round(v * linf, 1)
  switch(shape,
    logistic   = list(SL50 = x(0.5), SL95 = x(0.6)),
    dsnormal   = list(mode = x(0.6), lsd = x(0.07), rsd = 1000),
    normal     = list(mode = x(0.6), sd = x(0.1)),
    binormal   = list(mode1 = x(0.2), sd1 = x(0.03), mode2 = x(0.6), sd2 = x(0.1), h = 0.3),
    bidsnormal = list(mode1 = x(0.2), sd1 = x(0.03), mode2 = x(0.6), lsd2 = x(0.1), rsd2 = 1000, h = 0.3))
}

selectivity_server <- function(input, output, session, rv, r) {

  output$sc_empty <- renderUI({
    step_empty(rv)
  })

  output$sc_gear_ui <- renderUI({
    selectInput(fns("sc_gear"), "Gear", choices = c("All gears (same shape for each)" = "__all__", setNames(r$gears(), r$gears())))
  })

  observeEvent(input$sc_run, {
    if (!length(rv$runs)) { showNotification("Run the main model first.", type = "warning"); return() }
    run <- rv$runs[[rv$cur]]
    a <- run$args
    gears <- names(a$lfd)
    tgt <- input$sc_gear %||% "__all__"
    sel0 <- a$sel_fun
    specs <- list()
    for (sh in input$sc_shapes) {
      sf <- sel0
      if (identical(tgt, "__all__")) sf[] <- sh else sf[match(tgt, gears)] <- sh
      if (!identical(sf, sel0)) specs[[shape_labels[[sh]]]] <- list(sel_fun = sf)
    }
    res <- list(main = run$fit, fits = list(), errs = character(0), run = run$name)
    if (length(specs)) res <- do_tests(run, specs, "Refitting with other shapes.")
    ds <- NULL; ds_err <- NULL
    if (isTRUE(input$sc_dome)) {
      if (identical(tgt, "__all__")) {
        ds_err <- "The dome-strength check needs one gear. Choose a gear."
      } else {
        vals <- suppressWarnings(as.numeric(strsplit(trimws(input$sc_rsd), "[,; ]+")[[1]]))
        if (!length(vals) || anyNA(vals)) {
          ds_err <- "Enter the dome levels as numbers, for example 1000, 0.85, 0.7."
        } else {
          linf <- as.numeric(run$fit$stklen@lhpar["linf"])
          rsd <- ifelse(vals >= 5, vals, round(vals * linf, 1))
          withProgress(message = "Dome-strength check.", value = 0.5, {
            ds <- tryCatch(suppressWarnings(dome_sens_flicc(run$fit, gear = tgt, rsd = rsd)),
                           error = function(e) { ds_err <<- conditionMessage(e); NULL })
          })
        }
      }
    }
    res$ds <- ds; res$ds_err <- ds_err; res$gear <- tgt
    rv$tests$sel <- res
  })

  output$sc_msg <- renderUI({
    t <- rv$tests$sel
    if (is.null(t)) return(NULL)
    msgs <- c(if (length(t$errs)) paste0(names(t$errs), " could not be fitted. Try a simpler shape."), t$ds_err)
    if (!length(msgs)) return(NULL)
    div(class = "warnbox", tags$ul(lapply(msgs, tags$li)))
  })

  output$sc_out <- renderUI({
    t <- rv$tests$sel
    shiny::req(t)
    g <- gear_label(t$gear)
    tagList(
      uiOutput(fns("sc_plain")),
      box(width = 12, title = paste0("Fitted selectivity for ", g, ", one colour per shape (main model included)"),
          plot_dl("sc_plot", 340)),
      box(width = 12, title = paste0("Comparison of shapes for ", g), tableOutput(fns("sc_table")), dl_btn("dl_sc"),
          p(class = "note", "All shapes use the same data, so AIC can be compared here.")),
      if (!is.null(t$ds)) tagList(
        box(width = 12, title = paste0("Dome-strength check for ", g), tableOutput(fns("sc_ds_table")), dl_btn("dl_sc_ds")),
        box(width = 6, title = paste0("AIC and SPR across dome levels: ", g), plot_dl("sc_ds_sel", 280)),
        box(width = 6, title = paste0("SPR trajectories with 95% intervals: ", g), plot_dl("sc_ds_spr", 280))),
      box(width = 12, title = paste0("Apply to the main model: ", g),
        p("Gear: ", tags$strong(if (identical(t$gear, "__all__")) "All gears (same shape for each)" else g)),
        selectInput(fns("sc_apply_shape"), "Use this shape", choices = setNames(names(shape_labels), shape_labels), width = "300px"),
        actionButton(fns("sc_apply"), paste0("Apply selected function to Setup (", g, ")")),
        textOutput(fns("sc_apply_msg")))
    )
  })

  output$sc_plain <- renderUI({
    t <- rv$tests$sel
    if (is.null(t$ds)) return(NULL)
    sp <- t$ds$table$SPR_last
    div(class = "infobox", sprintf("SPR for the last year ranges from %.3f to %.3f depending on how strongly large fish are assumed to be missed. If the data cannot tell these apart, report the range.", min(sp), max(sp)))
  })

  rplot("sc_plot", {
    t <- rv$tests$sel; shiny::req(t)
    fits <- c(list(`Main model` = t$main), t$fits)
    add_subtitle(plot_compare_sel(fits, gear = if (identical(t$gear, "__all__")) NULL else t$gear),
                 paste("Gear:", gear_label(t$gear)))
  })

  output$sc_table <- renderTable({
    t <- rv$tests$sel; shiny::req(t)
    summ_table(c(list(`Main model` = t$main), t$fits), spr = r$mt())
  }, digits = 3)

  csv_dl(output, "dl_sc", function() {
    t <- rv$tests$sel; shiny::req(t)
    summ_table(c(list(`Main model` = t$main), t$fits), spr = r$mt())
  }, function() paste0(run_tag(rv), "_selectivity_shapes"))

  sc_ds_df <- function() {
    t <- rv$tests$sel; shiny::req(t$ds)
    d <- t$ds$table
    data.frame(Scenario = d$scenario, `Right-hand spread` = d$rsd, AIC = d$AIC, dAIC = d$dAIC,
               `Last-year SPR` = d$SPR_last, Fspr = d$Fspr, check.names = FALSE)
  }
  output$sc_ds_table <- renderTable(sc_ds_df(), digits = 3)
  csv_dl(output, "dl_sc_ds", sc_ds_df, function() paste0(run_tag(rv), "_dome_strength_check"))
  rplot("sc_ds_sel", { t <- rv$tests$sel; shiny::req(t$ds); add_subtitle(plot_dome_sens(t$ds), paste("Gear:", gear_label(t$gear))) })
  rplot("sc_ds_spr", { t <- rv$tests$sel; shiny::req(t$ds); add_subtitle(plot_dome_sens(t$ds, "spr", ci = TRUE), paste("Gear:", gear_label(t$gear))) })

  observeEvent(input$sc_apply, {
    t <- rv$tests$sel; shiny::req(t)
    gears <- r$gears()
    tg <- if (identical(t$gear, "__all__")) seq_along(gears) else match(t$gear, gears)
    for (i in tg) updateSelectInput(session, paste0("sel_", i), selected = input$sc_apply_shape)
    g <- gear_label(t$gear)
    output$sc_apply_msg <- renderText(paste0("Change applied (", g, "). Re-run model."))
    note_applied(rv)
  })

  # ---- Explore selectivity values ----
  output$sv_gear_ui <- renderUI(selectInput(fns("sv_gear"), "Gear", choices = r$gears()))

  output$sv_pars_ui <- renderUI({
    shape <- input$sv_shape %||% "logistic"
    linf <- r$lh()[["linf"]]
    if (is.na(linf)) linf <- 50
    d <- sv_defaults(shape, linf)
    fluidRow(lapply(names(d), function(n)
      column(2, numericInput(fns(paste0("sv_", n)), n, value = d[[n]]))))
  })

  rplot("sv_plot", {
    shape <- input$sv_shape %||% "logistic"
    linf <- r$lh()[["linf"]]; if (is.na(linf)) linf <- 50
    nm <- names(sv_defaults(shape, linf))
    pars <- lapply(nm, function(n) input[[paste0("sv_", n)]])
    shiny::req(!any(vapply(pars, is.null, logical(1))), !any(vapply(pars, function(v) is.na(v), logical(1))))
    names(pars) <- nm
    ref <- c(L50 = r$lh()[["L50"]], Linf = linf)
    lfd <- if (!is.null(rv$long) && !is.null(input$sv_gear)) r$lfd()[[input$sv_gear]] else NULL
    add_subtitle(plot_selfun(shape, pars, lfd = lfd, ref = ref[!is.na(ref)]),
                 paste("Gear:", input$sv_gear %||% "none"))
  })
}
