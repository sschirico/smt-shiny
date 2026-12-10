# Loading data: the alfonsino example, uploaded length-frequency and life-history files,
# species choice, and "Start over". Ticking "Use example data" fills in the alfonsino
# life-history values and catch shares; files exported from FLOSS are read as before.

data_server <- function(input, output, session, rv, r) {

  lh_example <- c(55.7, 0.08, 0.162, 31.1859, 4.721956e-06, 3.146168)
  lh_ids <- c("lh_linf", "lh_k", "lh_M", "lh_L50", "lh_a", "lh_b")

  # Put the data-dependent settings back to their starting values. With `example`, the
  # alfonsino life-history values are filled in. Otherwise life-history values are kept
  # (they come from their own file or are typed in), unless `clear_lh` blanks them.
  reset_settings <- function(example = FALSE, clear_lh = FALSE) {
    if (example) {
      for (i in 1:6) updateNumericInput(session, lh_ids[i], value = lh_example[i])
      updateNumericInput(session, "linf_test", value = lh_example[1])
    } else if (clear_lh) {
      for (i in 1:6) updateNumericInput(session, lh_ids[i], value = NA_real_)
      updateNumericInput(session, "linf_test", value = NA_real_)
    }
    updateRadioButtons(session, "mm", selected = "constant")
    updateSelectInput(session, "obs", selected = "dm")
    updateSelectInput(session, "dm_theta", selected = "saturating")
    updateSelectInput(session, "pop", selected = "gtg")
    updateNumericInput(session, "cvl", value = 0.1)
    updateNumericInput(session, "sigmaF", value = 0.3)
    updateSelectInput(session, "units", selected = "weight")
    updateNumericInput(session, "target", value = 40)
    updateTextInput(session, "run_name", value = "")
    rv$runs <- list()
    rv$cur <- 0
    rv$explored <- FALSE
    rv$ess_applied <- NULL
    rv$trim <- NULL
    rv$miss <- NULL
    rv$tests <- list()
    rv$ens <- NULL
    rv$fleet <- NULL
    rv$extra <- NULL
    rv$loaded_run <- NULL
    for (i in 1:10) updateNumericInput(session, paste0("ess_", i), value = 500)
    updateNumericInput(session, "Lmin", value = NA)
    updateNumericInput(session, "Lmax", value = NA)
  }

  # The example tick box: ticking loads the alfonsino data, life-history values and catch
  # shares; unticking only matters if the example is in use
  observeEvent(input$use_example, {
    if (isTRUE(input$use_example)) {
      rv$long <- example_long()
      rv$source <- "example"
      rv$file_name <- ""
      rv$lfd_path <- NULL; rv$lfd_name <- NULL; rv$sp_lfd <- NULL
      rv$lh_path <- NULL; rv$lh_name <- NULL; rv$sp_lh <- NULL; rv$lh_loaded <- NULL
      reset_settings(example = TRUE)
    } else if (identical(rv$source, "example")) {
      rv$long <- NULL
      rv$source <- "none"
      reset_settings(clear_lh = TRUE)
    }
  }, ignoreInit = TRUE)

  # Species chosen in the selector (NULL until one is chosen)
  chosen_species <- function() {
    s <- input$species
    if (is.null(s) || !nzchar(s)) NULL else s
  }

  # Load the length-frequency file. A file with several species waits for a choice.
  load_lfd <- function(notify = TRUE) {
    path <- rv$lfd_path
    if (is.null(path)) return(invisible())
    sp <- rv$sp_lfd
    pick <- NULL
    if (length(sp) > 1) {
      pick <- chosen_species()
      if (is.null(pick) || !(pick %in% sp)) {
        rv$long <- NULL
        rv$source <- "none"
        return(invisible())
      }
    }
    res <- read_upload(path, pick)
    if (!res$ok) {
      rv$long <- NULL
      rv$source <- "none"
      showNotification(res$msg, type = "error", duration = 12)
      return(invisible())
    }
    was_example <- identical(rv$source, "example")
    rv$long <- res$df
    if (notify && length(res$notes))
      showNotification(paste(res$notes, collapse = "\n"), type = "message", duration = 20)
    rv$source <- "upload"
    rv$file_name <- rv$lfd_name
    updateCheckboxInput(session, "use_example", value = FALSE)
    reset_settings(clear_lh = was_example)
  }

  # Load the life-history file into the six boxes. They can be edited afterwards.
  load_lh <- function(notify = TRUE) {
    path <- rv$lh_path
    if (is.null(path)) return(invisible())
    sp <- rv$sp_lh
    pick <- NULL
    if (length(sp) > 1) {
      pick <- chosen_species()
      if (is.null(pick) || !(pick %in% sp)) return(invisible())
    }
    res <- read_lh_upload(path, pick)
    if (!res$ok) {
      showNotification(res$msg, type = "error", duration = 12)
      return(invisible())
    }
    for (i in 1:6) updateNumericInput(session, lh_ids[i], value = unname(res$values[i]))
    rv$lh_loaded <- rv$lh_name
    msg <- c(paste0("Life-history values loaded from ", rv$lh_name, ". You can still change any value."),
             res$notes)
    if (notify) showNotification(paste(msg, collapse = "\n"), type = "message", duration = 20)
  }

  observeEvent(input$file, {
    rv$lfd_path <- input$file$datapath
    rv$lfd_name <- input$file$name
    rv$sp_lfd <- file_species(rv$lfd_path)
    load_lfd()
  })

  observeEvent(input$lh_file, {
    rv$lh_path <- input$lh_file$datapath
    rv$lh_name <- input$lh_file$name
    rv$sp_lh <- file_species(rv$lh_path)
    load_lh()
  })

  # Choosing (or changing) the species loads both files again for that species
  observeEvent(input$species, {
    if (is.null(chosen_species())) return()
    load_lfd(notify = FALSE)
    load_lh(notify = FALSE)
  }, ignoreInit = TRUE)

  # The selector appears when a file holds more than one species
  output$species_ui <- renderUI({
    pool <- sort(unique(c(if (length(rv$sp_lfd) > 1) rv$sp_lfd,
                          if (length(rv$sp_lh) > 1) rv$sp_lh)))
    if (!length(pool)) return(NULL)
    sel <- isolate(input$species)
    div(class = "infobox",
        tags$strong("More than one species in the file. "),
        "Choose the species to use: only its data are loaded.",
        selectInput(fns("species"), NULL, choices = c("Choose a species" = "", pool),
                    selected = if (!is.null(sel) && sel %in% pool) sel else "", width = "300px"))
  })

  # The two upload boxes are redrawn after Start over, which empties the file names they show
  output$file_ui <- renderUI({
    rv$reset_n
    fileInput(fns("file"), "Upload length-frequency data (.csv) *", accept = ".csv")
  })
  output$lh_file_ui <- renderUI({
    rv$reset_n
    fileInput(fns("lh_file"), "Upload life-history file (.csv)", accept = ".csv")
  })

  # Start over asks first, then takes the app back to how it opens: no data, blank life
  # history, default settings, no saved runs, and Setup > Data on screen
  observeEvent(input$start_over, {
    showModal(modalDialog(
      title = "Start over?",
      "This empties the data, the life-history values, the catch shares, all settings and every saved run. Anything not yet downloaded is lost.",
      footer = tagList(modalButton("Cancel"),
                       actionButton(fns("start_over_ok"), "Yes, start over", class = "btn-primary")),
      easyClose = TRUE))
  })

  observeEvent(input$start_over_ok, {
    removeModal()
    rv$long <- NULL
    rv$source <- "none"
    rv$file_name <- ""
    rv$lfd_path <- NULL
    rv$lfd_name <- NULL
    rv$sp_lfd <- NULL
    rv$lh_path <- NULL
    rv$lh_name <- NULL
    rv$sp_lh <- NULL
    rv$lh_loaded <- NULL
    rv$applied <- FALSE
    rv$reset_n <- (rv$reset_n %||% 0) + 1
    updateCheckboxInput(session, "use_example", value = FALSE)
    reset_settings(clear_lh = TRUE)
    # inputs on later steps go back to their starting values
    updateNumericInput(session, "mtarget", value = 40)
    updateNumericInput(session, "steep", value = 0.7)
    updateNumericInput(session, "lbi_thresh", value = 0.75)
    updateCheckboxGroupInput(session, "sc_shapes", selected = c("logistic", "dsnormal", "normal"))
    updateCheckboxInput(session, "sc_dome", value = TRUE)
    updateTextInput(session, "sc_rsd", value = "1000, 0.85, 0.7, 0.55, 0.4")
    updateTextInput(session, "t_cvl_vals", value = "0.07, 0.10, 0.13")
    updateTextInput(session, "t_f_vals", value = "0.05, 0.1, 0.6, 1")
    updateCheckboxInput(session, "t_f_re", value = FALSE)
    for (id in c("t_plus_on", "t_rob_on", "t_tail_on")) updateCheckboxInput(session, id, value = TRUE)
    updateNumericInput(session, "t_plus", value = NA)
    updateNumericInput(session, "t_tail", value = NA)
    updateNumericInput(session, "t_rob", value = 0.001)
    updateNumericInput(session, "t_linf_sd", value = 0.05)
    updateNumericInput(session, "t_mk_sd", value = 0.1)
    updateTabsetPanel(session, "setup_tabs", selected = "Data")
    updateTabsetPanel(session, "step", selected = "setup")
    showNotification("Everything has been cleared.", type = "message", duration = 5)
  })

  # Templates and example files (also copied by fliccapp_templates())
  template_file <- function(name) {
    f <- file.path(FLICC_ASSETS, "templates", name)
    f[nzchar(f) & file.exists(f)][1]
  }
  # Download id = source file in templates/, name offered to the user
  dl_files <- list(
    dl_template    = c("FLicc_lfd_template.csv",   "FLicc_lfd_template.csv"),
    dl_lh_template = c("FLicc_lhpar_template.csv", "FLicc_lhpar_template.csv"),
    dl_example     = c("FLOSS_example_lfd.csv",    "Lutjanus_bohar_lfd.csv"),
    dl_lh_example  = c("FLOSS_example_lhpar.csv",  "Lutjanus_bohar_lhpar.csv"))
  for (id in names(dl_files)) local({
    i <- id; src <- dl_files[[id]][1]; out <- dl_files[[id]][2]
    output[[i]] <- downloadHandler(filename = out, content = function(file) file.copy(template_file(src), file))
  })

  # Example buttons appear only when the example file is in the templates folder
  example_button <- function(id, label) {
    if (is.na(template_file(dl_files[[id]][1]))) NULL else downloadButton(fns(id), label, class = "btn-sm")
  }
  output$dl_example_ui    <- renderUI(example_button("dl_example", "Lutjanus_bohar_lfd"))
  output$dl_lh_example_ui <- renderUI(example_button("dl_lh_example", "Lutjanus_bohar_lhpar"))

  output$data_label <- renderText({
    paste("Using:", switch(rv$source, upload = rv$file_name, example = "alfonsino example data", "no data"))
  })

  output$lh_label <- renderText({
    if (is.null(rv$lh_loaded)) "" else paste("Life-history values loaded from:", rv$lh_loaded)
  })

  # Lengths far beyond Linf usually mean the file is in millimetres under a header the reader
  # does not recognise (len_mm is converted automatically)
  output$unit_warning <- renderUI({
    shiny::req(rv$long)
    linf <- input$lh_linf
    shiny::req(!is.null(linf), is.finite(linf), linf > 0)
    len <- suppressWarnings(as.numeric(as.character(rv$long$len[rv$long$data > 0])))
    mx <- suppressWarnings(max(len, na.rm = TRUE))
    shiny::req(is.finite(mx))
    if (mx > 3 * linf)
      div(class = "warnbox", tags$strong("Check the length units. "),
          paste0("The largest length in the data is ", mx, " cm, more than three times Linf (", linf,
                 " cm). If the lengths are in millimetres, name the column len_mm so the app converts them, ",
                 "or divide them by 10 before uploading."))
  })

  output$data_preview <- renderUI({
    shiny::req(rv$long)
    div(class = "infobox", tags$strong("Preview. "), preview_text(rv$long))
  })
}
