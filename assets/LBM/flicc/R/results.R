# Step 3: Model results (Model estimates, Check the fit)

results_ui <- function() {
  tagList(
    uiOutput(fns("res_empty")),
    tabsetPanel(
      id = fns("results_tabs"),
      tabPanel("Model estimates",
        box(width = 12, title = "Fitted vs observed length composition",
          fluidRow(
            column(3, radioButtons(fns("res_by"), "Show", c("By gear" = "gear", "All gears pooled" = "all"))),
            column(5, uiOutput(fns("res_years_ui")))
          ),
          plot_dl("plot_len_fit", 460),
          p(class = "note", "The line is the model and the bars are the data.")),
        fluidRow(
          box(width = 6, title = "Selectivity by gear",
            plot_dl("plot_sel_fit", 300),
            p(class = "note", "Share of fish caught at each length."),
            tableOutput(fns("sel_table")),
            dl_btn("dl_sel")),
          box(width = 6, title = "Spawning potential ratio (SPR) by year",
            checkboxInput(fns("spr_ref"), "Show reference lines (target from Setup, 20% and 10%)", TRUE),
            checkboxInput(fns("spr_ci"), "Show 95% interval", TRUE),
            plot_dl("plot_spr_fit", 340),
            p(class = "note", "Spawning output per recruit at each year's fishing level, relative to the unfished stock."),
            dl_btn("dl_spr"))
        )
      ),
      tabPanel("Check the fit",
        box(width = 12, title = "Model convergence",
          uiOutput(fns("conv_banner")),
          uiOutput(fns("conv_table")),
          p(class = "note", "Green: ok. Orange: warning, the model nearly converged; treat the results with care. Red: fail; do not use the results."),
          dl_btn("dl_conv")),
        box(width = 12, title = "Residuals by length and year (3 or more years)",
          checkboxInput(fns("res_coh"), "Show year-class growth tracks", TRUE),
          plot_dl("plot_res_bubble", 360),
          p(class = "note", "One-step-ahead (OSA) residuals. Blue: more fish than expected. Red: fewer.")),
        box(width = 12, title = "Residuals by length, by year and gear",
          fluidRow(
            column(5, uiOutput(fns("res_len_years_ui"))),
            column(3, checkboxInput(fns("res_pool"), "Pool selected years", FALSE))),
          plot_dl("plot_res_len", 420),
          p(class = "note", "Bars above zero: more fish than expected at that length. Pool selected years sums the residuals of the years chosen above."),
          dl_btn("dl_resid"))
      )
    )
  )
}

results_server <- function(input, output, session, rv, r) {

  output$res_empty <- renderUI({
    e <- step_empty(rv)
    if (!is.null(e)) return(e)
    tier <- tryCatch({
      cv <- flicc_convergence(r$fit())
      tolower(as.character(cv$value[cv$check == "Overall"])[1])
    }, error = function(e) NA_character_)
    if (identical(tier, "fail"))
      div(class = "warnbox", tags$strong("This model did not converge. "),
          "Some figures cannot be drawn, and the results should not be used. Open Check the fit for the checks that failed and what to try.")
  })

  output$res_years_ui <- renderUI({
    fit <- r$fit()
    yrs <- tryCatch(dimnames(fit$report$obslen[[1]])$year, error = function(e) NULL)
    shiny::req(yrs)
    selectInput(fns("res_years"), "Years", choices = yrs, selected = utils::tail(yrs, 4), multiple = TRUE)
  })

  rplot("plot_len_fit", {
    fit <- r$fit()
    yrs <- if (length(input$res_years)) as.numeric(input$res_years) else NULL
    plot_len(fit, year = yrs, by_gear = identical(input$res_by, "gear"))
  })

  rplot("plot_sel_fit", plot_sel(r$fit()))

  sel_df <- reactive({
    fit <- r$fit()
    tryCatch({
      sp <- selpars_flicc(fit)
      do.call(rbind, lapply(names(sp), function(g) {
        p <- sp[[g]]
        nm <- dimnames(p)$params
        v <- as.numeric(p)
        data.frame(Gear = g, Parameter = nm, Meaning = unname(sel_meaning[nm]),
                   Value = round(v, ifelse(nm == "h", 2, 1)), stringsAsFactors = FALSE)
      }))
    }, error = function(e) data.frame(Note = "Fitted selectivity values are not available."))
  })
  output$sel_table <- renderTable(sel_df())
  csv_dl(output, "dl_sel", sel_df, function() paste0(run_tag(rv), "_selectivity"))
  csv_dl(output, "dl_spr", function() spr_df(r$fit()), function() paste0(run_tag(rv), "_SPR_by_year"))

  rplot("plot_spr_fit", {
    fit <- r$fit()
    tg <- (input$target %||% 40) / 100
    plot_spr(fit, ci = isTRUE(input$spr_ci), reflines = isTRUE(input$spr_ref),
             ref_levels = c(tg, 0.2, 0.1))
  })

  conv <- reactive({
    fit <- r$fit()
    flicc_convergence(fit)
  })

  overall_tier <- function(cv) tolower(as.character(cv$value[cv$check == "Overall"])[1])

  # colour, icon and background for ok / warning / fail
  tier_style <- function(t) {
    if (identical(t, "ok")) list(col = "#1c6b3d", bg = "#eaf6ee", ic = "\u2714")
    else if (identical(t, "warning")) list(col = "#b36b00", bg = "#fff4e0", ic = "\u26A0")
    else list(col = "#b3261e", bg = "#fdecea", ic = "\u2716")
  }

  output$conv_banner <- renderUI({
    cv <- conv()
    tier <- overall_tier(cv)
    st <- tier_style(tier)
    msg <- if (identical(tier, "ok")) "Overall: ok. The model converged."
           else if (identical(tier, "warning")) "Overall: warning. The model nearly converged. Treat the results with care."
           else "Overall: fail. The model did not converge. Do not use these results."
    div(style = paste0("border:1px solid ", st$col, "; background:", st$bg, "; color:", st$col,
                       "; font-weight:700; padding:10px 12px; border-radius:3px; margin:8px 0; font-size:15px;"),
        paste(st$ic, msg))
  })

  # checks that failed are red (fail) or orange (warning); the Overall row takes the colour of the overall result
  output$conv_table <- renderUI({
    cv <- conv()
    tier <- overall_tier(cv)
    rows <- lapply(seq_len(nrow(cv)), function(i) {
      chk <- as.character(cv$check[i]); val <- as.character(cv$value[i]); pas <- cv$passed[i]
      st <- if (identical(chk, "Overall")) tier_style(tier)
            else if (is.na(pas)) NULL
            else if (isTRUE(pas)) tier_style("ok")
            else tier_style(if (identical(tier, "fail")) "fail" else "warning")
      sty <- if (is.null(st)) "" else paste0("color:", st$col, "; font-weight:700;")
      tags$tr(
        tags$td(style = sty, if (!is.null(st)) paste(st$ic, chk) else chk),
        tags$td(style = sty, val),
        tags$td(style = sty, if (is.na(pas)) "" else if (isTRUE(pas)) "yes" else "no"))
    })
    tags$table(class = "table table-condensed", style = "width:auto; min-width:420px;",
      tags$thead(tags$tr(tags$th("Check"), tags$th("Value"), tags$th("Passed"))),
      tags$tbody(rows))
  })
  csv_dl(output, "dl_conv", function() {
    cv <- conv()
    data.frame(Check = cv$check, Value = as.character(cv$value),
               Passed = ifelse(is.na(cv$passed), "", ifelse(cv$passed, "yes", "no")))
  }, function() paste0(run_tag(rv), "_convergence"))

  # ---- residuals (OSA only) ----
  resid_osa <- reactive({
    fit <- r$fit()
    resid_flicc(fit, type = "osa")
  })

  rplot("plot_res_bubble", {
    fit <- r$fit()
    res <- resid_osa()
    nyr <- length(unique(res$year))
    shiny::validate(shiny::need(nyr >= 3, "The bubble plot needs 3 or more years of data."))
    plot_resid_bubble(res, fit = fit, cohorts = isTRUE(input$res_coh))
  })

  csv_dl(output, "dl_resid", function() resid_osa(), function() paste0(run_tag(rv), "_residuals"))

  output$res_len_years_ui <- renderUI({
    res <- resid_osa()
    yrs <- sort(unique(as.character(res$year)))
    selectInput(fns("res_len_years"), "Years", choices = yrs, selected = utils::tail(yrs, 3), multiple = TRUE)
  })

  rplot("plot_res_len", {
    res <- resid_osa()
    yrs <- if (length(input$res_len_years)) as.numeric(input$res_len_years) else NULL
    plot_resid_len(res, year = yrs, by_gear = TRUE, pool_years = isTRUE(input$res_pool))
  })
}
