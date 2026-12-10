# Step 6: Test assumptions (advanced). Each tab refits the model under other assumptions.
# A test never changes the main model unless you press Apply, then run the model.

# Table and plot shown under every test
test_results_ui <- function(id) {
  tagList(
    uiOutput(fns(paste0(id, "_msg"))),
    box(width = 12, title = "Change from the main model", status = "warning",
        tableOutput(fns(paste0(id, "_table"))), dl_btn(paste0(id, "_dl")), uiOutput(fns(paste0(id, "_note")))),
    box(width = 12, title = "SPR: main model vs each test", status = "warning",
        plot_dl(paste0(id, "_plot"), 340))
  )
}

test_ui <- function() {
  tabsetPanel(
    id = fns("test_tabs"),
    tabPanel("Natural mortality",
      uiOutput(fns("t_empty")),
      box(width = 12, title = "Models to compare",
        p("The same data fitted with different natural mortality assumptions. Each model gets a convergence check, because some can fail to fit with some data."),
        checkboxGroupInput(fns("t_mm_pick"), NULL, inline = TRUE,
          choices = c("Constant" = "constant", "Inverse" = "inverse", "Lorenzen" = "Lorenzen", "Gislason" = "Gislason"),
          selected = c("constant", "inverse", "Lorenzen", "Gislason")),
        actionButton(fns("t_mm_run"), "Run comparison"),
        textOutput(fns("t_mm_note")),
        fluidRow(column(4, selectInput(fns("t_mm_apply_to"), "Use this model in Setup", choices = c("constant", "inverse", "Lorenzen", "Gislason"))),
                 column(4, br(), actionButton(fns("t_mm_apply"), "Apply to Setup")))),
      test_results_ui("t_mm")),

    tabPanel("CVL and tail options",
      box(width = 12, title = "Growth variability and ways to limit the largest fish",
        p("Tick the options to test. Each is compared with your main model."),
        textInput(fns("t_cvl_vals"), "CVL values to try (blank for none)", value = "0.07, 0.10, 0.13"),
        checkboxInput(fns("t_plus_on"), "Plus group: pool the longest lengths into one bin", TRUE),
        numericInput(fns("t_plus"), "Plus group starts at (cm)", value = NA, width = "220px"),
        checkboxInput(fns("t_rob_on"), "Robust likelihood: limit the cost of a few unexpected fish", TRUE),
        numericInput(fns("t_rob"), "Robustness (a small number, e.g. 0.001)", value = 0.001, width = "220px"),
        checkboxInput(fns("t_tail_on"), "Tail cut: ignore the longest lengths", TRUE),
        numericInput(fns("t_tail"), "Tail cut at (cm)", value = NA, width = "220px"),
        p(class = "note", "Blank length boxes start at 85% of Linf."),
        actionButton(fns("t_cvl_run"), "Run tests"),
        p(class = "note", "Refits the model once per ticked option and CVL value."),
        fluidRow(column(4, selectInput(fns("t_cvl_apply_to"), "Apply this test to Setup",
                   choices = c("Plus group" = "plus", "Robust likelihood" = "rob", "Tail cut" = "tail", "Clear these options" = "clear"))),
                 column(4, br(), actionButton(fns("t_cvl_apply"), "Apply to Setup")))),
      test_results_ui("t_cvl")),

    tabPanel("F over time",
      box(width = 12, title = "Fishing mortality over time",
        p("Fishing mortality is allowed to drift from year to year. Small values give a smooth line, large values follow each year's data."),
        checkboxInput(fns("t_f_re"), "Random effects (slow, about 10 seconds)", FALSE),
        textInput(fns("t_f_vals"), "Fixed values to try", value = "0.05, 0.1, 0.6, 1"),
        p(class = "note", "The default, 0.3, is the main model."),
        actionButton(fns("t_f_run"), "Run comparison"),
        fluidRow(column(4, numericInput(fns("t_f_apply_to"), "Use this fixed value in Setup", value = 0.3, min = 0.01, step = 0.05)),
                 column(4, br(), actionButton(fns("t_f_apply"), "Apply to Setup")))),
      test_results_ui("t_f")),

    tabPanel("Priors",
      box(width = 12, title = "Let the data adjust Linf and M/k",
        p("Normally these are fixed at your inputs. Here each can move, within limits set by a prior. A standard deviation of 0.05 allows about +/-10% at 95%. Fill in one box, or both. A blank box keeps that value fixed."),
        fluidRow(column(3, numericInput(fns("t_linf_sd"), "Linf prior SD", value = 0.05, min = 0, step = 0.01)),
                 column(3, numericInput(fns("t_mk_sd"), "M/k prior SD", value = 0.1, min = 0, step = 0.01))),
        actionButton(fns("t_pri_run"), "Estimate with priors"),
        fluidRow(column(4, br(), actionButton(fns("t_pri_apply"), "Apply to Setup")))),
      box(width = 12, title = "Estimates", tableOutput(fns("t_pri_est")), dl_btn("dl_t_pri_est")),
      test_results_ui("t_pri")),

    tabPanel("Model type",
      box(width = 12, title = "Growth and observation model options",
        p("Compare how the growth approximation (gtg or gamma) and the way sample counts are treated (multinomial, Dirichlet-multinomial, negative binomial) change the answer."),
        checkboxGroupInput(fns("t_mod_pick"), NULL,
          choices = c("gtg + multinomial" = "gtg|mn", "gtg + Dirichlet-multinomial (recommended)" = "gtg|dm",
                      "gtg + negative binomial" = "gtg|nb", "gamma + negative binomial (slower)" = "gamma|nb"),
          selected = c("gtg|mn", "gtg|dm", "gtg|nb")),
        actionButton(fns("t_mod_run"), "Run comparison"),
        fluidRow(column(4, selectInput(fns("t_mod_apply_to"), "Use this option in Setup",
                   choices = c("gtg + multinomial" = "gtg|mn", "gtg + Dirichlet-multinomial" = "gtg|dm",
                               "gtg + negative binomial" = "gtg|nb", "gamma + negative binomial" = "gamma|nb"))),
                 column(4, br(), actionButton(fns("t_mod_apply"), "Apply to Setup")))),
      test_results_ui("t_mod")),

    tabPanel("Combine gears",
      box(width = 12, title = "What if the gears were one fleet?",
        p("Joins the length data of all gears into one composition, with each gear weighted, and fits it as a single fleet. The result is compared with the main model, which keeps the gears separate. This shows how much the answer depends on treating the gears separately."),
        uiOutput(fns("t_cg_gate")),
        radioButtons(fns("t_cg_w"), "Weight each gear by", inline = TRUE,
          choices = c("Catch share (from Setup)" = "catch", "Share of fish measured" = "measured")),
        p(class = "note", "Catch share is the usual choice. Share of fish measured lets the gear with the most samples count most, which can understate the other gears. Use it to see how large that effect is."),
        checkboxGroupInput(fns("t_cg_sel"), "Selectivity shapes to try for the merged fleet", inline = TRUE,
          choices = c("S-shaped (logistic)" = "logistic", "Two size modes" = "binormal",
                      "Two size modes, second one a dome" = "bidsnormal", "Two size modes, second one flat" = "bidsnormal_flat"),
          selected = c("logistic", "binormal", "bidsnormal", "bidsnormal_flat")),
        actionButton(fns("t_cg_run"), "Run comparison"),
        textOutput(fns("t_cg_weights")), dl_btn("dl_t_cg_weights", "Download weights (CSV)"),
        div(class = "warnbox", tags$strong("Read before using the result. "),
          tags$ul(
            tags$li("The merged fleet uses the life-history values and model settings of the run shown. Check how those choices affect it."),
            tags$li("Pooling assumes each gear's sample represents its catch. Where the catch shares are known, the main model is preferable because it keeps the selectivity of each gear."),
            tags$li("With one fleet, the shape chosen for the large-fish mode decides how much of the decline is read as fishing, so SPR can differ a lot between shapes."),
            tags$li("AIC is not shown: the merged data differ from the main model's data, so the values cannot be compared.")))),
      fluidRow(
        box(width = 6, title = "Merged length composition", status = "warning", plot_dl("t_cg_comp", 320),
            p(class = "note", "Two humps often mean two gears catching different sizes of fish.")),
        box(width = 6, title = "Fitted selectivity of the merged fleet", status = "warning", plot_dl("t_cg_sel_plot", 320))),
      test_results_ui("t_cg"))
  )
}

test_server <- function(input, output, session, rv, r) {

  output$t_empty <- renderUI({
    step_empty(rv)
  })

  need_run <- function() {
    if (!length(rv$runs)) { showNotification("Run the main model first.", type = "warning"); FALSE } else TRUE
  }

  # Fill the shared table / plot / message outputs of one test
  wire <- function(id, aic, note = NULL) {
    output[[paste0(id, "_msg")]] <- renderUI({
      t <- rv$tests[[id]]
      if (is.null(t) || !length(t$errs)) return(NULL)
      div(class = "warnbox", tags$ul(lapply(names(t$errs), function(n) tags$li(paste0(n, " could not be fitted: ", t$errs[[n]])))))
    })
    output[[paste0(id, "_table")]] <- renderTable({
      t <- rv$tests[[id]]; shiny::req(t)
      summ_table(c(list(`Main model` = t$main), t$fits), spr = r$mt(), aic = aic)
    }, digits = 3)
    csv_dl(output, paste0(id, "_dl"), function() {
      t <- rv$tests[[id]]; shiny::req(t)
      summ_table(c(list(`Main model` = t$main), t$fits), spr = r$mt(), aic = aic)
    }, function() paste0(run_tag(rv), "_", id))
    output[[paste0(id, "_note")]] <- renderUI({
      if (!aic) p(class = "note", "AIC is left out on purpose: these options change the data or the likelihood, so compare the SPR instead.")
      else if (!is.null(note)) p(class = "note", note)
    })
    rplot(paste0(id, "_plot"), {
      t <- rv$tests[[id]]; shiny::req(t)
      plot_spr(c(list(`Main model` = t$main), t$fits), ci = TRUE, ref_levels = c(r$mt() / 100, 0.2, 0.1))
    })
  }
  wire("t_mm", TRUE, "All natural mortality models use the same data and likelihood, so AIC can be compared.")
  wire("t_cvl", FALSE)
  wire("t_f", TRUE, "The fixed values and the random-effects option use the same data, so AIC can be compared.")
  wire("t_pri", FALSE)
  wire("t_mod", FALSE)
  wire("t_cg", FALSE)

  parse_nums <- function(txt) {
    v <- suppressWarnings(as.numeric(strsplit(trimws(txt %||% ""), "[,; ]+")[[1]]))
    v[!is.na(v)]
  }

  # ---- Natural mortality ----
  observeEvent(input$t_mm_run, {
    if (!need_run()) return()
    run <- rv$runs[[rv$cur]]
    main_m <- run$snap$mm
    pick <- setdiff(input$t_mm_pick, main_m)
    specs <- lapply(setNames(pick, pick), function(m)
      list(stk = stocklen(run$args$lfd, run$args$stk@lhpar, m_model = m)))
    t <- do_tests(run, specs, "Refitting with other natural mortality models.")
    names(t$fits) <- names(t$fits)
    rv$tests$t_mm <- t
  })
  output$t_mm_note <- renderText({
    if (!length(rv$runs)) return("")
    n <- length(setdiff(input$t_mm_pick, rv$runs[[rv$cur]]$snap$mm))
    if (n == 0) "No new fits needed. The selected model was fitted by the main run."
    else paste0(n, if (n == 1) " new fit to run." else " new fits to run.")
  })
  observeEvent(input$t_mm_apply, {
    updateRadioButtons(session, "mm", selected = input$t_mm_apply_to)
    note_applied(rv)
  })

  # ---- CVL and tail options ----
  observeEvent(input$t_cvl_run, {
    if (!need_run()) return()
    run <- rv$runs[[rv$cur]]
    linf <- as.numeric(run$fit$stklen@lhpar["linf"])
    def <- round(0.85 * linf, 1)
    specs <- list()
    for (v in parse_nums(input$t_cvl_vals)) specs[[paste0("CVL ", v)]] <- list(settings = list(CVL = v))
    if (isTRUE(input$t_plus_on)) {
      L <- if (is.finite(input$t_plus %||% NA)) input$t_plus else def
      specs[[paste0("Plus group at ", L, " cm")]] <- list(settings = list(Lplus = L))
    }
    if (isTRUE(input$t_rob_on)) {
      e <- if (is.finite(input$t_rob %||% NA)) input$t_rob else 0.001
      specs[[paste0("Robust likelihood (", e, ")")]] <- list(settings = list(rob_eps = e))
    }
    if (isTRUE(input$t_tail_on)) {
      L <- if (is.finite(input$t_tail %||% NA)) input$t_tail else def
      specs[[paste0("Tail cut at ", L, " cm")]] <- list(settings = list(tail_cut = L))
    }
    if (!length(specs)) { showNotification("Tick at least one option or enter CVL values.", type = "warning"); return() }
    rv$tests$t_cvl <- do_tests(run, specs, "Refitting.")
  })
  observeEvent(input$t_cvl_apply, {
    t <- rv$tests$t_cvl
    if (is.null(t)) { showNotification("Run the tests first.", type = "warning"); return() }
    key <- input$t_cvl_apply_to
    ex <- rv$extra
    if (key == "clear") { rv$extra <- NULL; note_applied(rv); return() }
    nm <- names(t$fits)
    hit <- switch(key, plus = grep("^Plus group", nm), rob = grep("^Robust", nm), tail = grep("^Tail cut", nm))
    if (!length(hit)) { showNotification("That option was not part of the last test.", type = "warning"); return() }
    s <- t$fits[[nm[hit[1]]]]$settings
    ex <- modifyList(if (is.null(ex)) list() else ex,
                     switch(key, plus = list(Lplus = s$Lplus), rob = list(rob_eps = s$rob_eps), tail = list(tail_cut = s$tail_cut)))
    rv$extra <- ex
    note_applied(rv)
  })

  # ---- F over time ----
  observeEvent(input$t_f_run, {
    if (!need_run()) return()
    run <- rv$runs[[rv$cur]]
    specs <- list()
    if (isTRUE(input$t_f_re)) specs[["Random effects"]] <- list(settings = list(sigmaF = NULL, F_re = TRUE))
    for (v in parse_nums(input$t_f_vals)) specs[[paste0("Fixed ", v)]] <- list(settings = list(sigmaF = v))
    if (!length(specs)) { showNotification("Tick random effects or enter fixed values.", type = "warning"); return() }
    rv$tests$t_f <- do_tests(run, specs, "Refitting with other F variation.")
  })
  observeEvent(input$t_f_apply, {
    v <- input$t_f_apply_to
    if (!is.null(v) && !is.na(v) && v > 0) { updateNumericInput(session, "sigmaF", value = v); note_applied(rv) }
  })

  # ---- Priors ----
  observeEvent(input$t_pri_run, {
    if (!need_run()) return()
    run <- rv$runs[[rv$cur]]
    s <- list()
    if (is.finite(input$t_linf_sd %||% NA) && input$t_linf_sd > 0) s$linf.sd <- input$t_linf_sd
    if (is.finite(input$t_mk_sd %||% NA) && input$t_mk_sd > 0) s$Mk.sd <- input$t_mk_sd
    if (!length(s)) { showNotification("Fill in at least one prior SD.", type = "warning"); return() }
    rv$tests$t_pri <- do_tests(run, list(`Estimated with priors` = list(settings = s)), "Estimating with priors.")
    rv$tests$t_pri$sd <- s
  })
  pri_est_df <- function() {
    t <- rv$tests$t_pri; shiny::req(t, length(t$fits) > 0)
    f <- t$fits[[1]]
    lm <- t$main$report$lhpar; le <- f$report$lhpar
    data.frame(Parameter = c("Linf (cm)", "M/k"),
               `Your input` = c(as.numeric(lm["linf"]), as.numeric(lm["M"]) / as.numeric(lm["k"])),
               Estimated = c(as.numeric(le["linf"]), as.numeric(le["M"]) / as.numeric(le["k"])),
               check.names = FALSE)
  }
  output$t_pri_est <- renderTable(pri_est_df(), digits = 3)
  csv_dl(output, "dl_t_pri_est", pri_est_df, function() paste0(run_tag(rv), "_priors_estimates"))
  observeEvent(input$t_pri_apply, {
    t <- rv$tests$t_pri
    if (is.null(t)) { showNotification("Run the test first.", type = "warning"); return() }
    ex <- if (is.null(rv$extra)) list() else rv$extra
    rv$extra <- modifyList(ex, t$sd)
    note_applied(rv)
  })

  # ---- Model type ----
  observeEvent(input$t_mod_run, {
    if (!need_run()) return()
    run <- rv$runs[[rv$cur]]
    pick <- input$t_mod_pick
    if (!length(pick)) { showNotification("Tick at least one option.", type = "warning"); return() }
    lab <- c("gtg|mn" = "gtg + multinomial", "gtg|dm" = "gtg + Dirichlet-multinomial",
             "gtg|nb" = "gtg + negative binomial", "gamma|nb" = "gamma + negative binomial")
    specs <- lapply(setNames(pick, lab[pick]), function(p) {
      parts <- strsplit(p, "|", fixed = TRUE)[[1]]
      list(settings = list(pop_model = parts[1], obs_model = parts[2]))
    })
    rv$tests$t_mod <- do_tests(run, specs, "Refitting with other model types.")
  })
  observeEvent(input$t_mod_apply, {
    parts <- strsplit(input$t_mod_apply_to, "|", fixed = TRUE)[[1]]
    updateSelectInput(session, "pop", selected = parts[1])
    updateSelectInput(session, "obs", selected = parts[2])
    note_applied(rv)
  })

  # ---- Combine gears ----
  output$t_cg_gate <- renderUI({
    if (is.null(rv$long) || !length(rv$runs)) return(step_empty(rv))
    if (length(rv$runs[[rv$cur]]$args$sel_fun) < 2)
      div(class = "infobox", "This tool needs two or more gears. The run shown has only one.")
  })

  observeEvent(input$t_cg_run, {
    if (!need_run()) return()
    run <- rv$runs[[rv$cur]]
    lfd <- run$args$lfd
    g <- names(lfd)
    if (length(g) < 2) {
      showNotification("This tool needs two or more gears.", type = "warning"); return()
    }
    if (!exists("combine_lfd", mode = "function")) {
      showNotification("This needs a newer FLicc package that includes combine_lfd(). Update FLicc from GitHub.", type = "error", duration = 12)
      return()
    }
    pick <- input$t_cg_sel
    if (!length(pick)) { showNotification("Tick at least one selectivity shape.", type = "warning"); return() }

    # weights: catch share of the main run, or share of the fish measured
    w <- if (identical(input$t_cg_w, "measured")) {
      n <- vapply(g, function(x) sum(lfd[[x]]@.Data, na.rm = TRUE), numeric(1))
      as.numeric(n / sum(n))
    } else as.numeric(run$args$catch_by_gear)
    lhpar <- run$args$stk@lhpar

    cargs <- list(lfd, catch_by_gear = w, lhpar = lhpar, ess.n = 500)
    if ("catch_units" %in% names(formals(combine_lfd)) && !is.null(run$args$settings$catch_units))
      cargs$catch_units <- run$args$settings$catch_units
    lfd_fleet <- tryCatch(do.call(combine_lfd, cargs), error = function(e) e)
    if (inherits(lfd_fleet, "error")) {
      showNotification(paste("The gears could not be combined:", conditionMessage(lfd_fleet)), type = "error", duration = 12)
      return()
    }
    stk_fleet <- stocklen(lfd_fleet, lhpar, m_model = run$snap$mm)
    # the merged composition is rescaled to a fixed sample size, so the precision is fixed too
    settings <- modifyList(run$args$settings, list(obs_model = "dm", dm_theta = "fixed"))
    funs <- c(logistic = "logistic", binormal = "binormal", bidsnormal = "bidsnormal", bidsnormal_flat = "bidsnormal")
    labs <- c(logistic = "Merged fleet: S-shaped", binormal = "Merged fleet: two size modes",
              bidsnormal = "Merged fleet: second mode a dome", bidsnormal_flat = "Merged fleet: second mode flat")
    fits <- list(); errs <- character(0)
    withProgress(message = "Fitting the merged fleet.", value = 0, {
      for (p in pick) {
        fa <- list(lfd_fleet, stk_fleet, sel_fun = funs[[p]], catch_by_gear = 1,
                   settings = settings, n_restart = 5, verbose = FALSE)
        if (identical(p, "bidsnormal_flat"))
          fa$sel_fixed <- setNames(list(list(rsd2 = 1000)), names(lfd_fleet)[1])
        res <- tryCatch(suppressWarnings(do.call(fiticc, fa)), error = function(e) e)
        incProgress(1 / length(pick))
        if (inherits(res, "error")) errs[labs[[p]]] <- conditionMessage(res) else fits[[labs[[p]]]] <- res
      }
    })
    rv$tests$t_cg <- list(main = run$fit, run = run$name, fits = fits, errs = errs,
                          lfd_fleet = lfd_fleet,
                          weights = setNames(round(100 * w, 1), g),
                          by = if (identical(input$t_cg_w, "measured")) "share of fish measured" else "catch share")
  })

  output$t_cg_weights <- renderText({
    t <- rv$tests$t_cg
    if (is.null(t)) return("")
    paste0("Weights used (", t$by, "): ", paste0(names(t$weights), " ", t$weights, "%", collapse = ", "), ".")
  })
  csv_dl(output, "dl_t_cg_weights", function() {
    t <- rv$tests$t_cg; shiny::req(t)
    data.frame(Gear = names(t$weights), Weight_percent = as.numeric(t$weights), Weighted_by = t$by)
  }, function() paste0(run_tag(rv), "_merged_fleet_weights"))
  rplot("t_cg_comp", {
    t <- rv$tests$t_cg
    shiny::validate(shiny::need(!is.null(t), "Run the comparison to see the merged composition."))
    plot_lfd(t$lfd_fleet)
  })
  rplot("t_cg_sel_plot", {
    t <- rv$tests$t_cg
    shiny::validate(shiny::need(!is.null(t) && length(t$fits) > 0, "Run the comparison to see the fitted selectivity."))
    plot_compare_sel(t$fits)
  })
}
