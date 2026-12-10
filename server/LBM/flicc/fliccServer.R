## FLicc in the Stock Monitoring Tool: server module.
## Started in app.R with callModule(fliccModule, "fliccModule").
##
## Inside the module, input$x, output$x and update...(session, "x") refer to the
## module's own ids, so the step servers in assets/LBM/flicc/R/ work unchanged.

fliccModule <- function(input, output, session) {

  # rv holds the shared state (data, saved runs, which run is shown)
  rv <- reactiveValues(long = NULL, source = "none", file_name = "",
                       runs = list(), cur = 0,
                       ess_applied = NULL, trim = NULL, miss = NULL, mt_edited = FALSE,
                       tests = list(), extra = NULL, loaded_run = NULL,
                       ens = NULL, fleet = NULL, applied = FALSE, reset_n = 0)

  # r holds the reactive objects (lfd, life history, snapshot, ...) used by several steps
  r <- make_reactives(input, rv)

  guide_server(input, output, session, rv, r)
  data_server(input, output, session, rv, r)
  setup_server(input, output, session, rv, r)
  run_server(input, output, session, rv, r)
  explore_server(input, output, session, rv, r)
  results_server(input, output, session, rv, r)
  compare_server(input, output, session, rv, r)
  management_server(input, output, session, rv, r)
  indicators_server(input, output, session, rv, r)
  selectivity_server(input, output, session, rv, r)
  test_server(input, output, session, rv, r)
  export_server(input, output, session, rv, r)
  flicc_nav_server(input, output, session, rv, r)
}

## Step panel: one link per step. The current step is highlighted, steps that
## need a model run are greyed until there is one (they can still be opened),
## and a tick marks steps that are done.
flicc_nav_server <- function(input, output, session, rv, r) {
  steps <- flicc_steps

  output$step_nav <- renderUI({
    cur <- input$step %||% "setup"
    has_run <- length(rv$runs) > 0
    done <- c(setup = isTRUE(r$ready()$ok), explore = isTRUE(rv$explored), results = has_run)
    tags$nav(class = "flicc-nav", `aria-label` = "FLicc steps",
      lapply(seq_len(nrow(steps)), function(i) {
        v <- steps$value[i]
        cls <- paste("flicc-nav-item",
                     if (identical(v, cur)) "is-current",
                     if (steps$needs_run[i] && !has_run) "is-locked")
        actionLink(fns(paste0("nav_", v)), class = cls,
          tags$span(class = "flicc-nav-num", steps$num[i]),
          tags$span(class = "flicc-nav-label", steps$label[i],
                    if (steps$required[i]) tags$span(class = "flicc-req", " *")),
          if (isTRUE(done[v])) tags$span(class = "flicc-nav-done", `aria-label` = "done", "✓"))
      }))
  })

  lapply(steps$value, function(v) {
    observeEvent(input[[paste0("nav_", v)]], {
      updateTabsetPanel(session, "step", selected = v)
    })
  })
}
