## FLicc in the Stock Monitoring Tool: the two pages listed under
## Length-based methods > FLicc in the left menu.
##
##   tabFLiccIntro(id): Information page (what FLicc is, links, templates, workflow, guide)
##   tabFLicc(id):      Tool page (step panel with the Run block on the left, the steps on the right)
##
## The step pages themselves are built by the functions in assets/LBM/flicc/R/
## (setup_ui(), explore_ui(), ...). All ids use fns(), which adds the module
## prefix; id must therefore be "fliccModule" (FLICC_MODULE_ID).

flicc_head <- function() {
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "flicc/marine.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "flicc/flicc.css"))
}

tabFLiccIntro <- function(id = FLICC_MODULE_ID) {
  stopifnot(identical(id, FLICC_MODULE_ID))
  tabItem("fliccIntro",
    flicc_head(),
    div(class = "flicc-app", guide_ui()))
}

## Run block: run name, checklist, Run model, Start over (was the left sidebar
## of the stand-alone app)
flicc_run_block <- function() {
  div(class = "flicc-run",
    h4("Run the model"),
    p(class = "flicc-small", "* required. All other steps are optional."),
    textInput(fns("run_name"), "Name this run", placeholder = "Run 1 (e.g. Lorenzen M)"),
    uiOutput(fns("save_mode_ui")),
    div(class = "flicc-label", "Before you run"),
    uiOutput(fns("checklist")),
    actionButton(fns("run"), "Run model", class = "btn-primary flicc-run-btn", width = "100%"),
    p(class = "flicc-help", textOutput(fns("run_help"), inline = TRUE)),
    p(class = "flicc-small", textOutput(fns("saved_line"), inline = TRUE)),
    actionButton(fns("start_over"), "Start over", class = "flicc-over-btn", width = "100%"))
}

tabFLicc <- function(id = FLICC_MODULE_ID) {
  stopifnot(identical(id, FLICC_MODULE_ID))
  step_tab <- function(value, ui) {
    st <- flicc_steps[flicc_steps$value == value, ]
    tabPanel(title = value, value = value,
      h3(class = "flicc-step-title", trimws(paste(st$num, st$label, if (st$required) "*" else ""))),
      ui)
  }
  tabItem("fliccWidget",
    flicc_head(),
    div(class = "flicc-app",
      div(class = "flicc-top",
        h3(class = "flicc-title", "FLicc: integrated length-interval catch curves"),
        div(class = "flicc-top-right",
          uiOutput(fns("run_selector")),
          uiOutput(fns("status_pill")))),
      div(class = "flicc-layout",
        div(class = "flicc-panel",
          div(class = "flicc-steps",
            h4("Steps"),
            uiOutput(fns("step_nav"))),
          flicc_run_block()),
        div(class = "flicc-main",
          tabsetPanel(id = fns("step"), type = "hidden", selected = "setup",
            step_tab("setup", setup_ui()),
            step_tab("explore", explore_ui()),
            step_tab("results", results_ui()),
            step_tab("compare", compare_ui()),
            step_tab("selectivity", selectivity_ui()),
            step_tab("test", test_ui()),
            step_tab("management", management_ui()),
            step_tab("indicators", indicators_ui()),
            step_tab("export", export_ui()))))))
}
