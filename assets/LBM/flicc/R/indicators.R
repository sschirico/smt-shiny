# Step 8: Indicators (status zones, length indicators)

indicators_ui <- function() {
  tabsetPanel(
    id = fns("ind_tabs"),
    tabPanel("Status zones",
      uiOutput(fns("in_empty")),
      box(width = 12, title = "Are fishing levels sustainable?",
        tags$div(style = "display:flex; flex-wrap:wrap; border-radius:3px; overflow:hidden;",
          tags$div(style = "flex:2 1 200px; padding:12px 14px; background:#f5a623; color:#222;",
                   tags$strong("Overfished"), tags$br(), "SPR divided by target below 0.8"),
          tags$div(style = "flex:1 1 160px; padding:12px 14px; background:#1874cd; color:#fff;",
                   tags$strong("Sustainably fished"), tags$br(), "0.8 to 1.2"),
          tags$div(style = "flex:1 1 160px; padding:12px 14px; background:#1874cd; color:#fff; border-left:2px dashed #fff;",
                   tags$strong("Underfished"), tags$br(), "above 1.2")),
        fluidRow(
          column(4, uiOutput(fns("in_status"))),
          column(4, uiOutput(fns("in_ratio"))),
          column(4, uiOutput(fns("in_target"))))),
      box(width = 12, title = "Status over time",
        plot_dl("in_lbfao", 320),
        p(class = "note", "SPR divided by the target in each year, shaded by the status zones above."),
        dl_btn("dl_status"))),
    tabPanel("Length indicators",
      box(width = 12, title = "Large-fish indicator",
        p("The proportion of large fish in the catch compared with what is expected at the target SPR. Below 1 means fewer large fish than expected."),
        numericInput(fns("lbi_thresh"), "LBI threshold", value = 0.75, min = 0.1, max = 1, step = 0.05, width = "200px"),
        p(class = "note", "This is the default value (0.75) and it can be changed. It sets what counts as a large fish."),
        plot_dl("in_lbispr", 340),
        dl_btn("dl_lbispr")),
      box(width = 12, title = "Observed and expected length composition",
        fluidRow(
          column(3, uiOutput(fns("in_gear_ui"))),
          column(3, uiOutput(fns("in_year_ui")))),
        p(class = "note", "Choose one gear and one year, one gear across all years, or all gears for one year."),
        plot_dl("in_lbip", "auto")),
      box(width = 12, title = "Length indicators from the data alone",
        p("Indicators of the size structure of the catch, each compared with a reference level. They need only Linf, L50 and M/k from Setup, not the fitted model."),
        fluidRow(
          column(4, selectInput(fns("lbe_type"), "Plot",
            choices = c("Traffic lights" = "light", "Trend over time" = "trend", "Relative to reference years" = "relative"))),
          column(5, uiOutput(fns("lbe_ref_ui"))),
          column(3, br(), checkboxInput(fns("lbe_pool"), "Also show the gears pooled", FALSE))),
        plot_dl("in_lbe", 460),
        dl_btn("dl_lbe", "Download indicator values (CSV)"),
        p(class = "note", "Traffic lights: green at or above the reference level, orange between the limit and the reference level, red below the limit. Read each gear against its own history: an indicator can describe what the gear catches as much as the state of the stock. Trends are more dependable than the colours.")))
  )
}

indicators_server <- function(input, output, session, rv, r) {

  output$in_empty <- renderUI({
    step_empty(rv)
  })

  ratio <- reactive(as.numeric(sprcur_flicc(r$fit()))[1] / (r$mt() / 100))

  output$in_ratio <- renderUI(stat_box("SPR divided by target", round(ratio(), 2)))
  output$in_status <- renderUI({
    x <- ratio()
    stat_box("Current status", if (x < 0.8) "Overfished" else if (x <= 1.2) "Sustainably fished" else "Underfished")
  })
  output$in_target <- renderUI(stat_box("Target SPR (set in Management)", paste0(r$mt(), "%")))

  rplot("in_lbfao", plot_lbfao(r$fit(), spr.tgt = r$mt()))
  csv_dl(output, "dl_status", function() status_df(r$fit(), r$mt()),
         function() paste0(run_tag(rv), "_status_by_year"))

  # ---- length indicators ----
  output$in_gear_ui <- renderUI({
    selectInput(fns("in_gear"), "Gear", choices = c("All gears" = "__all__", setNames(r$gears(), r$gears())))
  })
  output$in_year_ui <- renderUI({
    fit <- r$fit()
    yrs <- tryCatch(dimnames(fit$report$obslen[[1]])$year, error = function(e) NULL)
    shiny::req(yrs)
    selectInput(fns("in_year"), "Year", choices = c("All years" = "__all__", setNames(rev(yrs), rev(yrs))),
                selected = yrs[length(yrs)])
  })

  thresh <- reactive({
    v <- input$lbi_thresh
    if (is.null(v) || is.na(v) || v <= 0 || v > 1) 0.75 else v
  })

  # all gears in the time series
  rplot("in_lbispr", {
    plot_LBIspr(r$fit(), spr = r$mt(), thresh = thresh())
  })
  csv_dl(output, "dl_lbispr", function() as.data.frame(LBIspr(r$fit(), spr = r$mt(), thresh = thresh())),
         function() paste0(run_tag(rv), "_LBI_large_fish"))

  # one gear / all gears, one year / all years: years in rows, gears in columns
  lbip_dims <- reactive({
    shiny::req(input$in_gear, input$in_year)
    ng <- if (identical(input$in_gear, "__all__")) length(r$gears()) else 1
    ny <- if (identical(input$in_year, "__all__")) {
      length(dimnames(r$fit()$report$obslen[[1]])$year)
    } else 1
    c(ng, ny)
  })
  rplot("in_lbip", {
    shiny::req(input$in_gear, input$in_year)
    gear <- if (identical(input$in_gear, "__all__")) NULL else input$in_gear
    year <- if (identical(input$in_year, "__all__")) NULL else as.numeric(input$in_year)
    plot_LBIp(r$fit(), year = year, gear = gear, spr = r$mt(), thresh = thresh())
  }, height = function() {
    d <- tryCatch(lbip_dims(), error = function(e) c(1, 1))
    max(300, min(3000, 200 * d[2] + 100))
  }, dl_height = function() {
    d <- tryCatch(lbip_dims(), error = function(e) c(1, 1))
    max(300, min(3000, 200 * d[2] + 100))
  })

  # ---- empirical length indicators (lbi_flicc), computed for the run shown ----
  fit_years <- reactive({
    yrs <- tryCatch(as.numeric(dimnames(r$fit()$report$obslen[[1]])$year), error = function(e) NULL)
    shiny::req(yrs)
    yrs
  })

  output$lbe_ref_ui <- renderUI({
    if (!identical(input$lbe_type, "relative")) return(NULL)
    yrs <- fit_years()
    fluidRow(
      column(6, numericInput(fns("lbe_from"), "Reference years from", value = yrs[1], min = min(yrs), max = max(yrs))),
      column(6, numericInput(fns("lbe_to"), "to", value = yrs[min(3, length(yrs))], min = min(yrs), max = max(yrs))))
  })

  lbe <- reactive({
    shiny::req(length(rv$runs) > 0)
    a <- rv$runs[[rv$cur]]$args
    cbg <- setNames(as.numeric(a$catch_by_gear), names(a$lfd))
    pool <- isTRUE(input$lbe_pool)
    args <- list(a$lfd, a$stk@lhpar, pool = pool, catch_by_gear = cbg)
    if (pool && identical(a$settings$catch_units, "numbers")) args$catch_units <- "numbers"
    if (identical(input$lbe_type, "relative")) {
      shiny::req(input$lbe_from, input$lbe_to)
      shiny::validate(shiny::need(input$lbe_from <= input$lbe_to, "The first reference year must not be after the last."))
      args$ref_years <- seq(input$lbe_from, input$lbe_to)
    }
    do.call(lbi_flicc, args)
  })

  rplot("in_lbe", {
    lb <- lbe()
    typ <- input$lbe_type %||% "light"
    if (identical(typ, "light")) plot_lbi(lb) else plot_lbi(lb, type = typ)
  })

  csv_dl(output, "dl_lbe", function() lbe()$values, function() paste0(run_tag(rv), "_length_indicators"))
}
