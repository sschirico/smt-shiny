# Step 1: Setup (Data, Life history, Fishery, Model options)

setup_ui <- function() {
  tagList(
    fluidRow(column(4, uiOutput(fns("setup_from"))), column(8, uiOutput(fns("setup_edited")))),
    uiOutput(fns("species_ui")),
    tabsetPanel(
      id = fns("setup_tabs"),
      tabPanel("Data",
        box(width = 12, title = "Length-frequency data",
          checkboxInput(fns("use_example"), "Use example data (alfonsino)", value = FALSE),
          fileInput(fns("file"), "Upload length-frequency data (.csv) *", accept = ".csv"),
          textOutput(fns("data_label")),
          uiOutput(fns("data_preview")),
          uiOutput(fns("unit_warning")),
          div(class = "formatbox", tags$strong("Notes about data format"), tags$br(),
              "Your file needs to include bin length (cm), sample year, gear, and fish count (number per bin): ",
              "columns ", tags$code("len"), ", ", tags$code("year"), ", ", tags$code("gear"), ", ", tags$code("count"), ". ",
              "FLOSS exports and wide tables are also read. A file with several species needs a ",
              tags$code("species"), " column: the app then asks which species to use. ",
              "See FLicc \u203a Information \u203a Workflow for details.")
        )
      ),
      tabPanel("Life history",
        box(width = 12, title = "Load life-history values from a file (optional)",
          fileInput(fns("lh_file"), "Upload life-history file (.csv)", accept = ".csv"),
          textOutput(fns("lh_label")),
          div(class = "formatbox", tags$strong("Notes about the life-history file"), tags$br(),
              "The file holds linf, k, M, L50, a and b, as written by FLOSS (lhpar.csv for one species, or lhpars.csv for several). A file with several species needs a ",
              tags$code("species"), " column: the app then asks which species to use. ",
              "The values fill the boxes below, and any of them can still be changed by hand.")
        ),
        box(width = 12, title = "Biological parameters",
          p(class = "note", "Fields marked * are required. Load them from a file above, type them in, or tick Use example data (alfonsino) on the Data tab to fill in the alfonsino values."),
          fluidRow(
            column(2, numericInput(fns("lh_linf"), "Linf (cm) *", value = NA, min = 0)),
            column(2, numericInput(fns("lh_k"), "k (per year) *", value = NA, min = 0)),
            column(2, numericInput(fns("lh_M"), "M (per year) *", value = NA, min = 0)),
            column(2, numericInput(fns("lh_L50"), "L50 (cm) *", value = NA, min = 0)),
            column(2, numericInput(fns("lh_a"), "a (weight-length) *", value = NA, min = 0)),
            column(2, numericInput(fns("lh_b"), "b (weight-length) *", value = NA, min = 0))
          ),
          uiOutput(fns("lh_warn"))
        ),
        box(width = 12, title = "Natural mortality model",
          radioButtons(fns("mm"), NULL, inline = TRUE,
            choices = c("Constant" = "constant", "Inverse" = "inverse",
                        "Lorenzen" = "Lorenzen", "Gislason" = "Gislason"))
        ),
        fluidRow(
          box(width = 4, title = "Natural mortality at length", plot_dl("plot_m", 260)),
          box(width = 4, title = "Maturity at length", plot_dl("plot_mat", 260)),
          box(width = 4, title = "Weight at length", plot_dl("plot_lw", 260))
        )
      ),
      tabPanel("Fishery",
        box(width = 12, title = "Fishery (by gear)",
          p(class = "note", "One row per gear in your file. Fields marked * are required."),
          p(class = "note", tags$strong("Selectivity shape: "),
            "S-shaped is the default and the most common. If you know a gear misses large fish, choose a dome now. Otherwise, explore other shapes in the Selectivity step after the model has run."),
          p(class = "note", tags$strong("% catch: "),
            "use catch or landings data, not the number of fish measured. Shares should add up to 100%."),
          uiOutput(fns("gear_rows")),
          uiOutput(fns("gear_total"))
        ),
        box(width = 12, title = "Management target",
          numericInput(fns("target"), "Target SPR (%)", value = 40, min = 1, max = 100, width = "160px"),
          actionButton(fns("target_reset"), "Reset to 40%"),
          p(class = "note", "40% is the standard starting point. This is the starting value: the Management step begins with it and has its own copy to explore. It does not affect the model fit, so no re-run is needed.")
        )
      ),
      tabPanel("Model options",
        box(width = 12, title = "Model options",
          p(class = "note", tags$strong("Optional, advanced model tuning. "),
            "Not needed for a first run: the defaults suit most data sets. Change a setting only if you have a reason, and change one at a time. The effective sample size is set in Explore data."),
          fluidRow(
            column(4, selectInput(fns("obs"), "Observation model",
              choices = c("Dirichlet-multinomial" = "dm", "Multinomial" = "mn", "Negative binomial" = "nb"))),
            column(4, selectInput(fns("dm_theta"), "Sample-size weighting",
              choices = c("Saturating (default)" = "saturating", "Fixed" = "fixed", "Linear" = "linear"))),
            column(4, selectInput(fns("pop"), "Growth model",
              choices = c("Growth groups (gtg)" = "gtg", "Gamma (slower)" = "gamma")))
          ),
          fluidRow(
            column(4, numericInput(fns("cvl"), "Growth variability, CVL", value = 0.1, min = 0.01, step = 0.01)),
            column(4, numericInput(fns("sigmaF"), "Year-to-year variation in F", value = 0.3, min = 0.01, step = 0.05)),
            column(4, selectInput(fns("units"), "Catch shares in",
              choices = c("Weight" = "weight", "Numbers" = "numbers")))
          )
        )
      )
    )
  )
}

setup_server <- function(input, output, session, rv, r) {

  # ---- life history ----
  output$lh_warn <- renderUI({
    if (all(is.na(r$lh()))) return(NULL)
    w <- lh_warnings(r$lh())
    if (!length(w)) return(NULL)
    div(class = "warnbox", tags$strong("Check these values. "), "You can still run the model.",
        tags$ul(lapply(w, tags$li)))
  })
  rplot("plot_m", { require_data(rv); plot_m(r$stklen()) })
  rplot("plot_mat", { require_data(rv); plot_mat(r$stklen()) })
  rplot("plot_lw", { require_data(rv); plot_lw(r$stklen()) })

  # ---- fishery: one row per gear in the file ----
  output$gear_rows <- renderUI({
    g <- r$gears()
    shiny::validate(shiny::need(length(g) > 0, "Load data first (Data tab)."))
    ex <- identical(rv$source, "example")
    # example data: trawl 95%, gillnet 5%. Other data: blank.
    defs <- if (ex) ifelse(g == "Trawl", 95, ifelse(g == "Gillnet", 5, NA_real_)) else rep(NA_real_, length(g))
    lapply(seq_along(g), function(i) {
      fluidRow(
        column(6, selectInput(fns(paste0("sel_", i)), paste0(g[i], " *  selectivity shape"),
          choices = c("S-shaped (logistic)" = "logistic", "Dome-shaped" = "dsnormal",
                      "Symmetric dome" = "normal", "Two size modes" = "binormal",
                      "Two size modes, second one a dome" = "bidsnormal"),
          selected = "logistic")),
        column(3, numericInput(fns(paste0("share_", i)), "% catch", value = defs[i], min = 0, max = 100))
      )
    })
  })
  # keep the gear inputs alive even when the Fishery tab is not open
  outputOptions(output, "gear_rows", suspendWhenHidden = FALSE)

  output$gear_total <- renderUI({
    sh <- r$shares()
    if (!length(sh)) return(NULL)
    tot <- round(sum(sh, na.rm = TRUE), 1)
    ok <- abs(tot - 100) < 0.05
    tags$p(style = paste0("font-weight:600; color:", if (ok) "#1c6b3d" else "#7a4b00"),
           paste0("Total catch share: ", tot, "%", if (!ok) " (should be 100%)"))
  })

  observeEvent(input$target_reset, updateNumericInput(session, "target", value = 40))
}
