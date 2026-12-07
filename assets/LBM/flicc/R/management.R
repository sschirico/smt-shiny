# Step 7: Management (reference points, status, contour plots)

management_ui <- function() {
  tabsetPanel(
    id = fns("mgmt_tabs"),
    tabPanel("Reference points and status",
      uiOutput(fns("mg_empty")),
      box(width = 12, title = "Target and steepness",
        p("These two values apply to everything on this step and on Indicators. No re-run is needed."),
        fluidRow(
          column(3, numericInput(fns("mtarget"), "Target SPR (%)", value = 40, min = 1, max = 100)),
          column(3, br(), actionLink(fns("mt_reset"), textOutput(fns("mt_reset_label"), inline = TRUE))),
          column(3, numericInput(fns("steep"), "Steepness (s)", value = 0.7, min = 0.2, max = 1, step = 0.05))),
        p(class = "note", "The target starts at the Setup value. Changing it here does not change Setup."),
        p(class = "note", "Steepness: default 0.7. 1 means recruitment does not depend on the stock size; lower values mean it falls faster.")),
      fluidRow(
        column(3, uiOutput(fns("mg_f"))), column(3, uiOutput(fns("mg_spr"))),
        column(3, uiOutput(fns("mg_fstar"))), column(3, uiOutput(fns("mg_ratio")))),
      div(style = "margin:-4px 0 10px 0;", dl_btn("dl_mg_summary", "Download these numbers (CSV)")),
      box(width = 12, title = "Equilibrium reference points",
        tableOutput(fns("mg_table")),
        dl_btn("dl_mg_ref"),
        p(class = "note", "Fcur/Fspr is the same ratio as F/F*. Yield and biomass values depend on steepness; SPR and F/F* do not.")),
      box(width = 12, title = "Equilibrium yield, biomass and SPR against F",
        plot_dl("mg_eq", 420),
        p(class = "note", "What the stock would settle at in the long run if it were fished at each level of F. A guide to direction and scale, not a forecast.")),
      fluidRow(
        box(width = 6, title = "Status as relative biomass", plot_dl("mg_bio", 320)),
        box(width = 6, title = "Relative to the target (1 = at target)", plot_dl("mg_bio_rel", 320),
            p(class = "note", "Corrects the depletion for steepness.")))
    ),
    tabPanel("Contour plots",
      box(width = 12, title = "Yield and SPR over F and selectivity",
        fluidRow(
          column(4, selectInput(fns("ct_view"), "View",
            choices = c("Whole fleet" = "fleet", "Share of F between gears" = "share", "One gear's own F" = "gear"))),
          column(3, uiOutput(fns("ct_gear_ui"))),
          column(4, br(), checkboxInput(fns("ct_loss"), "Include loss of recruitment (uses the steepness set on the previous tab)", FALSE))),
        plot_dl("mg_contour", 480),
        p(class = "note", "The point marks the current state. These are equilibrium results, a guide to direction and scale, not a forecast."))
    )
  )
}

management_server <- function(input, output, session, rv, r) {

  # The management target follows the Setup target until it is edited here
  observeEvent(input$target, {
    if (!isTRUE(rv$mt_edited) && !is.null(input$target) && !is.na(input$target))
      updateNumericInput(session, "mtarget", value = input$target)
  })
  observeEvent(input$mtarget, {
    if (!is.null(input$mtarget) && !is.na(input$mtarget) && !is.null(input$target) && !is.na(input$target))
      rv$mt_edited <- !isTRUE(all.equal(input$mtarget, input$target))
  })
  observeEvent(input$mt_reset, updateNumericInput(session, "mtarget", value = input$target))
  output$mt_reset_label <- renderText(paste0("Reset to Setup value (", input$target, "%)"))

  output$mg_empty <- renderUI({
    step_empty(rv)
  })

  # one equilibrium object for the run shown
  eqstk <- reactive({
    fit <- r$fit()
    tryCatch(eqstklen(fit, s = r$steep(), spr.tgt = r$mt()),
             error = function(e) { shiny::validate(shiny::need(FALSE, paste("Could not compute reference points:", conditionMessage(e)))) })
  })

  fstar <- reactive(as.numeric(fspr_flicc(r$fit(), spr = r$mt(), input = "F"))[1])

  output$mg_f <- renderUI({ stat_box("Current fishing mortality (per year)", signif(as.numeric(fcur_flicc(r$fit()))[1], 3)) })
  output$mg_spr <- renderUI({ stat_box("Current SPR", round(as.numeric(sprcur_flicc(r$fit()))[1], 3)) })
  output$mg_fstar <- renderUI({ stat_box(paste0("F that would give SPR ", r$mt(), "% (F*)"), signif(fstar(), 3)) })
  output$mg_ratio <- renderUI({
    stat_box("Current F divided by F* (above 1: fishing harder than the target)",
             round(as.numeric(fcur_flicc(r$fit()))[1] / fstar(), 2))
  })

  ref_df <- reactive({
    rp <- attr(eqstk(), "refpts")
    v <- as.numeric(rp)
    names(v) <- dimnames(rp)$params
    data.frame(Fcur = v[["Fcur"]], Fspr = v[["Fspr"]], `Fcur/Fspr` = v[["Fcur"]] / v[["Fspr"]],
               Ycur = v[["Ycur"]], SSBcur = v[["SSBcur"]], SPRcur = v[["SPRcur"]], SPR0 = v[["SPR0"]],
               check.names = FALSE)
  })
  output$mg_table <- renderTable(ref_df(), digits = 3)
  csv_dl(output, "dl_mg_ref", function() cbind(Target_SPR_percent = r$mt(), Steepness = r$steep(), ref_df()),
         function() paste0(run_tag(rv), "_reference_points"))
  csv_dl(output, "dl_mg_summary", function() {
    fc <- as.numeric(fcur_flicc(r$fit()))[1]
    data.frame(Measure = c("Current fishing mortality (per year)", "Current SPR",
                           "Target SPR (%)", paste0("F giving SPR ", r$mt(), "% (F*)"), "Current F / F*"),
               Value = c(fc, as.numeric(sprcur_flicc(r$fit()))[1], r$mt(), fstar(), fc / fstar()))
  }, function() paste0(run_tag(rv), "_management_summary"))

  rplot("mg_eq", plot_eqcurves(eqstk(), reflines = c(r$mt() / 100, 0.2, 0.1), s = r$steep()))

  rplot("mg_bio", {
    fit <- r$fit()
    stk <- tryCatch(flicc2FLStockR(fit, spr.btgt = r$mt() / 100, s = r$steep()),
                    error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e))))
    plot_LBAdvice(stk)
  })
  rplot("mg_bio_rel", {
    fit <- r$fit()
    stk <- tryCatch(flicc2FLStockR(fit, spr.btgt = r$mt() / 100, s = r$steep(), rel = TRUE),
                    error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e))))
    plot_LBAdvice(stk, panels = 1)
  })

  # ---- contour plots ----
  output$ct_gear_ui <- renderUI({
    if (!identical(input$ct_view, "gear")) return(NULL)
    selectInput(fns("ct_gear"), "Gear", choices = r$gears())
  })
  rplot("mg_contour", {
    fit <- r$fit()
    view <- input$ct_view %||% "fleet"
    gear <- if (identical(view, "gear")) input$ct_gear else NULL
    if (identical(view, "gear")) shiny::req(gear)
    cf <- contour_flicc(fit, gear = gear, view = view)
    plot_contour_flicc(cf, gear = gear, s = if (isTRUE(input$ct_loss)) r$steep() else NULL,
                       ref = c(r$mt(), 20))
  })
}
