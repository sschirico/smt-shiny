# Step 2: Explore data

explore_ui <- function() {
  tabsetPanel(
    id = fns("explore_tabs"),

    tabPanel("Length Data",
      box(width = 12, title = "Are the length distributions consistent?",
        plot_dl("plot_rel", 460),
        p(class = "note", "Each year is scaled to its highest bar, so the shapes can be compared whatever the sample size."))),

    tabPanel("Sample size",
      box(width = 12, title = "Samples by gear and year",
        uiOutput(fns("data_warn")),
        plot_dl("plot_n", 360),
        p(class = "note", "Number of fish and number of length bins with fish, for each gear and year."),
        dl_btn("dl_samples")),
      box(width = 12, title = "Effective sample size",
        p("By default the model uses your raw counts. To change this, enter an effective sample size for each gear and press Apply. Each year of that gear is rescaled to this total and the proportions are kept. Your data file is not changed."),
        p(class = "note", "Suggested: with the default settings (Dirichlet-multinomial, saturating weighting), keep the raw counts or use at least 500 per gear-year. With the multinomial model, or Dirichlet-multinomial with fixed weighting, about 150 to 200 per gear-year."),
        uiOutput(fns("ess_inputs")),
        uiOutput(fns("ess_warn")),
        actionButton(fns("ess_apply"), "Apply to model data"),
        actionButton(fns("ess_reset"), "Use raw counts"),
        textOutput(fns("ess_status")))),

    tabPanel("Largest fish",
      box(width = 12, title = "Largest fish compared with Linf",
        p("Try other Linf values here to see how the shares change. This does not change the value used in the model."),
        numericInput(fns("linf_test"), "Linf to test (cm)", value = NA, min = 0, width = "200px"),
        uiOutput(fns("linf_warn")),
        tableOutput(fns("largest_table")),
        dl_btn("dl_largest"),
        p(class = "note", "Share of the sampled fish near or beyond Linf, by gear.")),
      box(width = 12, title = "Trim the lengths shown",
        p("Set a smallest and a largest length to look at a subset of the data."),
        textOutput(fns("len_range")),
        fluidRow(
          column(3, numericInput(fns("Lmin"), "Remove bins below Lmin (cm)", value = NA, min = 0)),
          column(3, numericInput(fns("Lmax"), "Remove bins starting at or above Lmax (cm)", value = NA, min = 0))),
        p(class = "note", "Leave a box blank to keep all lengths on that side."),
        uiOutput(fns("trim_info")),
        plot_dl("plot_trim", 360),
        actionButton(fns("trim_apply"), "Apply to model data"),
        actionButton(fns("trim_reset"), "Use all lengths"),
        textOutput(fns("trim_status")),
        p(class = "note", "Applying trims the data used by the model. SPR then refers to fish from Lmin upward. The model needs a re-run."))),

    tabPanel("Growth",
      box(width = 12, title = "Growth of the growth-type groups",
        checkboxInput(fns("gr_comp"), "Show the unfished length composition of each group", FALSE),
        plot_dl("plot_growth", 380),
        p(class = "note", "One growth curve per growth-type group, from the Linf, k and growth variability you entered, with the largest fish observed for each gear. Fish above the largest group cannot be produced by the model.")),
      box(width = 12, title = "Cohort tracks over the length compositions",
        checkboxInput(fns("gr_band"), "Show +/- 2 SD bands", TRUE),
        plot_dl("plot_growth_lfd", 420),
        p(class = "note", "Each track follows a year class from year to year. The spacing between tracks is the annual growth."))),

    tabPanel("Catch curves",
      box(width = 12, title = "Empirical catch curve",
        uiOutput(fns("cc_gear_ui")),
        plot_dl("plot_cc", 380),
        p(class = "note", "Log of the number of fish at each length, by year."))),

    tabPanel("Data gaps test",
      box(width = 12, title = "Remove some samples and refit",
        p("Blank out the samples of chosen gear-years and compare the SPR trajectory with the full data. The model bridges gaps using neighbouring years, so intervals widen where data are missing. This tab does not look for missing data: the Sample size tab does that."),
        uiOutput(fns("miss_rows")),
        actionButton(fns("miss_add"), "Add another"),
        actionButton(fns("miss_del"), "Remove last row"),
        tags$div(style = "margin-top:10px;", actionButton(fns("miss_run"), "Run data gaps test")),
        p(class = "note", "Each row removes the years you type for one gear, or for all gears. Fits the model with gaps and compares it with the main fit, so run the main model first."),
        uiOutput(fns("miss_msg"))),
      uiOutput(fns("miss_out")))
  )
}

explore_server <- function(input, output, session, rv, r) {

  need_data <- function() shiny::validate(shiny::need(!is.null(rv$long), "Load data in Setup first."))

  # ---- Length Data ----
  rplot("plot_rel", { need_data(); plot_lfd(r$lfd(), type = "relmax") })

  # ---- Sample size ----
  output$data_warn <- renderUI({
    need_data()
    w <- data_warnings(r$lfd())
    if (!length(w)) return(NULL)
    div(class = "warnbox", tags$strong("Check the samples. "), "You can still run the model.",
        tags$ul(lapply(w, tags$li)))
  })
  # the sample-size plot shows one reference level, so only when every gear has the same value
  ess_for_plot <- function(e) if (is.null(e) || length(unique(e)) != 1) NULL else unname(e[1])
  rplot("plot_n", { need_data(); plot_lfdn(r$lfd(), ess = ess_for_plot(rv$ess_applied)) })

  # one box per gear, in data order
  output$ess_inputs <- renderUI({
    g <- r$gears()
    shiny::validate(shiny::need(length(g) > 0, "Load data in Setup first."))
    fluidRow(lapply(seq_along(g), function(i)
      column(3, numericInput(fns(paste0("ess_", i)), paste0(g[i], ": effective sample size"),
                             value = isolate(input[[paste0("ess_", i)]]) %||% 500, min = 10, step = 50))))
  })
  outputOptions(output, "ess_inputs", suspendWhenHidden = FALSE)

  ess_typed <- reactive({
    g <- r$gears()
    setNames(vapply(seq_along(g), function(i) as.numeric(input[[paste0("ess_", i)]] %||% NA_real_), numeric(1)), g)
  })

  output$ess_warn <- renderUI({
    v <- ess_typed()
    if (!length(v) || anyNA(v)) return(NULL)
    if ((identical(input$obs, "mn") || identical(input$dm_theta, "fixed")) && any(v > 200))
      div(class = "warnbox", "With the multinomial model or fixed weighting, 150 to 200 per gear-year is suggested.")
    else if (identical(input$obs, "dm") && !identical(input$dm_theta, "fixed") && any(v < 500))
      div(class = "warnbox", "With the default settings, raw counts or at least 500 per gear-year are suggested.")
  })
  observeEvent(input$ess_apply, {
    v <- ess_typed()
    if (!length(v) || anyNA(v) || any(v <= 0)) {
      showNotification("Enter a sample size above 0 for every gear.", type = "warning"); return()
    }
    rv$ess_applied <- v
    note_applied(rv)
  })
  observeEvent(input$ess_reset, { rv$ess_applied <- NULL; note_applied(rv) })
  output$ess_status <- renderText({
    e <- rv$ess_applied
    if (is.null(e)) "The model uses the raw counts."
    else paste0("The model uses an effective sample size of ", paste0(names(e), " ", e, collapse = ", "), " per year.")
  })

  csv_dl(output, "dl_samples", function() sample_table(r$lfd()), "samples_by_gear_year")

  # ---- Largest fish ----
  observeEvent(input$lh_linf, updateNumericInput(session, "linf_test", value = input$lh_linf))

  output$largest_table <- renderTable({
    need_data()
    shiny::req(input$linf_test)
    largest_fish_table(r$lfd(), input$linf_test)
  })

  csv_dl(output, "dl_largest", function() largest_fish_table(r$lfd(), input$linf_test), "largest_fish")

  output$linf_warn <- renderUI({
    need_data()
    shiny::req(input$linf_test)
    tb <- largest_fish_table(r$lfd(), input$linf_test)
    hi <- tb[tb[["% at or above Linf"]] > 1, ]
    if (!nrow(hi)) return(NULL)
    div(class = "warnbox", tags$ul(lapply(seq_len(nrow(hi)), function(i)
      tags$li(paste0(hi$Gear[i], ": ", hi[["% at or above Linf"]][i],
                     "% of fish are at or above Linf (more than 1%). Re-check Linf, trim extreme lengths, or try a tail cut in Test assumptions.")))))
  })

  output$len_range <- renderText({
    need_data()
    lr <- length_range(r$lfd())
    paste0("Lengths in your data: bins start from ", lr$min, " cm to ", lr$max, " cm (bin width ", lr$step, " cm). Bins are named by their lower edge.")
  })

  trimmed <- reactive({
    need_data()
    lmin <- if (is.finite(input$Lmin %||% NA)) input$Lmin else NULL
    lmax <- if (is.finite(input$Lmax %||% NA)) input$Lmax else NULL
    shiny::validate(shiny::need(!is.null(lmin) || !is.null(lmax), "Enter Lmin, Lmax or both to see the trimmed data."))
    shiny::validate(shiny::need((is.null(lmin) || lmin >= 0) && (is.null(lmax) || lmax >= 0), "Lmin and Lmax cannot be negative."))
    shiny::validate(shiny::need(is.null(lmin) || is.null(lmax) || lmin < lmax, "Lmin must be smaller than Lmax."))
    lfd_trim(r$lfd(), Lmin = lmin, Lmax = lmax, verbose = FALSE)
  })
  rplot("plot_trim", {
    tr <- trimmed()
    plot_lfd(tr)
  })
  output$trim_info <- renderUI({
    tr <- tryCatch(trimmed(), error = function(e) NULL)
    rm <- if (!is.null(tr)) attr(tr, "removed") else NULL
    if (is.null(rm)) return(NULL)
    div(class = "infobox", "Fish removed: ",
        paste0(rm$gear, " ", round(100 * rm$share, 1), "%", collapse = ", "), ".")
  })
  observeEvent(input$trim_apply, {
    lmin <- if (is.finite(input$Lmin %||% NA)) input$Lmin else NULL
    lmax <- if (is.finite(input$Lmax %||% NA)) input$Lmax else NULL
    if (is.null(lmin) && is.null(lmax)) {
      showNotification("Enter Lmin, Lmax or both first.", type = "warning"); return()
    }
    if ((!is.null(lmin) && lmin < 0) || (!is.null(lmax) && lmax < 0)) {
      showNotification("Lmin and Lmax cannot be negative.", type = "warning"); return()
    }
    if (!is.null(lmin) && !is.null(lmax) && lmin >= lmax) {
      showNotification("Lmin must be smaller than Lmax.", type = "warning"); return()
    }
    ok <- tryCatch({ lfd_trim(r$lfd(), Lmin = lmin, Lmax = lmax, verbose = FALSE); TRUE },
                   error = function(e) { showNotification(conditionMessage(e), type = "error"); FALSE })
    if (ok) { rv$trim <- list(Lmin = lmin, Lmax = lmax); note_applied(rv) }
  })
  observeEvent(input$trim_reset, { rv$trim <- NULL; note_applied(rv) })
  output$trim_status <- renderText({
    tr <- rv$trim
    if (is.null(tr)) return("The model uses all lengths.")
    paste0("The model uses lengths from ", tr$Lmin %||% "the smallest", " to ", tr$Lmax %||% "the largest", " cm.")
  })

  # ---- Growth ----
  rplot("plot_growth", {
    need_data()
    plot_growth(r$lhpar(), CVL = input$cvl, lfd = r$lfd(), composition = isTRUE(input$gr_comp))
  })
  # calculated once and reused, so ticking the band box does not recalculate
  gp_tracks <- reactive({
    need_data()
    withProgress(message = "Calculating cohort tracks. This can take a moment.", value = 0.5, {
      growth_phase_flicc(r$lhpar(), lfd = r$lfd(), CVL = input$cvl)
    })
  })
  rplot("plot_growth_lfd", {
    plot_growth_lfd(gp_tracks(), band = isTRUE(input$gr_band))
  })

  # ---- Catch curves ----
  output$cc_gear_ui <- renderUI({
    selectInput(fns("cc_gear"), "Gear", choices = r$gears(), width = "260px")
  })
  rplot("plot_cc", {
    need_data()
    shiny::req(input$cc_gear)
    plot_zlcc(r$lfd()[[input$cc_gear]], r$lhpar())
  })

  # ---- Data gaps test ----
  miss_n <- reactiveVal(1)
  observeEvent(input$miss_add, if (miss_n() < 6) miss_n(miss_n() + 1))
  observeEvent(input$miss_del, if (miss_n() > 1) miss_n(miss_n() - 1))

  output$miss_rows <- renderUI({
    n <- miss_n()
    g <- r$gears()
    lapply(seq_len(n), function(i) {
      gid <- paste0("miss_gear_", i); yid <- paste0("miss_years_", i)
      fluidRow(
        column(4, selectInput(fns(gid), if (i == 1) "Gear" else NULL,
          choices = c("All gears" = "__all__", setNames(g, g)),
          selected = isolate(input[[gid]]))),
        column(5, textInput(fns(yid), if (i == 1) "Years to remove" else NULL,
          value = isolate(input[[yid]]) %||% (if (i == 1) "2016, 2017" else ""))))
    })
  })

  observeEvent(input$miss_run, {
    if (!length(rv$runs)) {
      showNotification("Run the main model first.", type = "warning"); return()
    }
    run <- rv$runs[[rv$cur]]
    a <- run$args
    lfd2 <- a$lfd
    removed <- character(0)
    for (i in seq_len(miss_n())) {
      yrs <- suppressWarnings(as.numeric(strsplit(trimws(input[[paste0("miss_years_", i)]] %||% ""), "[,; ]+")[[1]]))
      yrs <- yrs[!is.na(yrs)]
      if (!length(yrs)) next
      gsel <- input[[paste0("miss_gear_", i)]] %||% "__all__"
      gs <- if (identical(gsel, "__all__")) names(lfd2) else gsel
      for (g in gs) {
        use <- as.character(yrs)[as.character(yrs) %in% dimnames(lfd2[[g]])$year]
        if (length(use)) {
          q <- lfd2[[g]]
          q[, use] <- 0
          lfd2[[g]] <- q
          removed <- c(removed, paste0(g, ": ", paste(use, collapse = ", ")))
        }
      }
    }
    if (!length(removed)) {
      showNotification("No samples to remove. Check the gears and years (they must be in the data).", type = "warning"); return()
    }
    fit2 <- NULL
    withProgress(message = "Refitting with gaps.", value = 0.5, {
      fit2 <- tryCatch(
        suppressWarnings(fiticc(lfd2, a$stk, sel_fun = a$sel_fun, catch_by_gear = a$catch_by_gear,
                                settings = a$settings, n_restart = 5, verbose = FALSE)),
        error = function(e) e)
    })
    if (inherits(fit2, "error")) {
      showNotification(paste("The test could not be fitted:", conditionMessage(fit2)), type = "error", duration = 12)
      return()
    }
    rv$miss <- list(fit = fit2, lfd = lfd2, run = run$name, removed = removed)
  })

  output$miss_msg <- renderUI({
    if (!length(rv$runs)) div(class = "infobox", "Run the main model first.")
  })

  output$miss_out <- renderUI({
    shiny::req(rv$miss)
    tagList(
      div(class = "infobox", "Removed: ", paste(rv$miss$removed, collapse = "; "), "."),
      box(width = 6, title = "Samples left after removal", plot_dl("plot_miss_n", 280)),
      box(width = 6, title = "SPR with and without the gaps", plot_dl("plot_miss_spr", 280)))
  })
  rplot("plot_miss_n", plot_lfdn(rv$miss$lfd))
  rplot("plot_miss_spr", {
    shiny::req(rv$miss, length(rv$runs) > 0)
    plot_spr(list(main = rv$runs[[rv$cur]]$fit, gaps = rv$miss$fit), ci = TRUE)
  })
}
