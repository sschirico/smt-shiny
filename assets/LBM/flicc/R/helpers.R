# Small helper functions used across the app.

# In the Stock Monitoring Tool (SMT), FLicc runs as one Shiny module with the id
# "fliccModule" (see app.R: tabFLicc("fliccModule") and callModule(fliccModule, "fliccModule")).
# fns() adds that module prefix to every input and output id built by the app.
FLICC_MODULE_ID <- "fliccModule"
fns <- shiny::NS(FLICC_MODULE_ID)

# Folder of the FLicc files in the SMT (templates, guide text)
FLICC_ASSETS <- "assets/LBM/flicc"

# The steps of the Tool page, in order (value = tab value, needs_run = needs a model run)
flicc_steps <- data.frame(
  value = c("setup", "explore", "results", "compare", "selectivity", "test", "management", "indicators", "export"),
  label = c("Setup", "Explore data", "Model results", "Compare models", "Selectivity (advanced)",
            "Test assumptions (advanced)", "Management", "Indicators", "Download results"),
  num = c("1", "2", "3", "4", "5", "6", "7", "8", ""),
  required = c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE),
  needs_run = c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE),
  stringsAsFactors = FALSE)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# ---- data -----------------------------------------------------------------

# Example data: splendid alfonsino, shipped with FLicc, as a long table
example_long <- function() {
  e <- new.env()
  data("alfonsino", package = "FLicc", envir = e)
  df <- as.data.frame(e$lfd_alfonsino)
  df <- df[, c("len", "year", "qname", "data")]
  df$qname <- as.character(df$qname)
  df
}

# Species found in a csv file (empty if there is no species column)
file_species <- function(path) {
  x <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
                error = function(e) NULL)
  if (is.null(x)) return(character(0))
  j <- match("species", tolower(names(x)))
  if (is.na(j)) return(character(0))
  sort(unique(as.character(x[[j]])))
}

# Run a FLicc reader on a file: returns list(ok, value, notes) or list(ok = FALSE, msg).
# Messages from the reader are kept as notes so the app can show them.
call_reader <- function(fun, path, species = NULL, ...) {
  notes <- character(0)
  args <- c(list(path), list(...))
  if (!is.null(species)) args$species <- species
  out <- tryCatch(
    withCallingHandlers(
      do.call(fun, args),
      message = function(m) {
        notes <<- c(notes, trimws(conditionMessage(m)))
        invokeRestart("muffleMessage")
      }),
    error = function(e) e)
  if (inherits(out, "error")) return(list(ok = FALSE, msg = conditionMessage(out)))
  list(ok = TRUE, value = out, notes = notes)
}

# Read an uploaded length-frequency file with FLicc::lfd_flicc() and return
# list(ok, df, notes) or list(ok = FALSE, msg). `species` is needed only when
# the file holds more than one species.
read_upload <- function(path, species = NULL) {
  res <- call_reader(FLicc::lfd_flicc, path, species = species, verbose = FALSE)
  if (!res$ok) return(res)
  df <- as.data.frame(res$value)[, c("len", "year", "qname", "data")]
  df$qname <- as.character(df$qname)
  list(ok = TRUE, df = df, notes = res$notes)
}

# Read a life-history file with FLicc::lhpar_flicc() and return
# list(ok, values, notes) or list(ok = FALSE, msg). `values` is a named numeric
# vector in the order linf, k, M, L50, a, b.
read_lh_upload <- function(path, species = NULL) {
  res <- call_reader(FLicc::lhpar_flicc, path, species = species)
  if (!res$ok) return(res)
  x <- res$value
  v <- tryCatch({
    if (inherits(x, "FLPar")) {
      d <- as.data.frame(x)
      d <- d[!duplicated(as.character(d$params)), ]
      stats::setNames(as.numeric(d$data), as.character(d$params))
    } else if (is.data.frame(x)) {
      unlist(x[1, , drop = FALSE])
    } else unlist(x)
  }, error = function(e) NULL)
  if (is.null(v) || is.null(names(v)))
    return(list(ok = FALSE, msg = "The life-history file was read but its values could not be recognised."))
  want <- c(linf = "linf", k = "k", M = "m", L50 = "l50", a = "a", b = "b")
  out <- vapply(want, function(w) {
    j <- match(w, tolower(names(v)))
    if (is.na(j)) NA_real_ else suppressWarnings(as.numeric(v[[j]]))
  }, numeric(1))
  if (anyNA(out))
    return(list(ok = FALSE, msg = paste0("The life-history file is missing: ",
                                         paste(names(out)[is.na(out)], collapse = ", "), ".")))
  list(ok = TRUE, values = out, notes = res$notes)
}

preview_text <- function(df) {
  g <- sort(unique(df$qname))
  paste0(length(g), " gear", if (length(g) != 1) "s", " (", paste(g, collapse = ", "), ") | ",
         min(df$year), " to ", max(df$year), " | lengths ", min(df$len), " to ", max(df$len),
         " cm | ", format(round(sum(df$data)), big.mark = ","), " fish measured")
}

# Long table -> FLQuants (one element per gear)
build_lfd <- function(df) {
  wide <- lfd_long_to_wide(df)
  FLQuantLen(wide, unit = "cm", midL = FALSE)
}

# ---- sanity checks (do not block a run) -----------------------------------

lh_warnings <- function(lh) {
  # lh: named numeric c(linf, k, M, L50, a, b)
  w <- character(0)
  if (any(is.na(lh)) || any(lh[c("linf", "k", "M", "L50", "a")] <= 0))
    w <- c(w, "Linf, k, M, L50 and a must be positive numbers.")
  if (!anyNA(lh[c("linf", "L50")]) && lh["L50"] >= lh["linf"])
    w <- c(w, "L50 should be below Linf.")
  if (!is.na(lh["b"]) && (lh["b"] < 2 || lh["b"] > 4))
    w <- c(w, "b (weight-length) is usually about 2 to 4. Check the value and its units.")
  w
}

# ---- runs ------------------------------------------------------------------

unique_name <- function(name, others) {
  if (!(name %in% others)) return(name)
  k <- 2
  while (paste0(name, " (", k, ")") %in% others) k <- k + 1
  paste0(name, " (", k, ")")
}

# Which settings differ between two snapshots (shown in "What changed")
diff_text <- function(prev, now) {
  if (is.null(prev)) return("First run")
  out <- character(0)
  if (!identical(prev$mm, now$mm)) out <- c(out, paste("M model:", now$mm))
  if (!identical(prev$obs, now$obs)) out <- c(out, paste("Observation model:", now$obs))
  if (!identical(prev$dm, now$dm)) out <- c(out, paste("Sample-size weighting:", now$dm))
  if (!identical(prev$pop, now$pop)) out <- c(out, paste("Growth model:", now$pop))
  if (!identical(prev$cvl, now$cvl)) out <- c(out, paste("CVL:", now$cvl))
  if (!identical(prev$sigmaF, now$sigmaF)) out <- c(out, paste("F variation:", now$sigmaF))
  if (!identical(prev$units, now$units)) out <- c(out, paste("Catch shares in:", now$units))
  if (!identical(prev$ess, now$ess)) out <- c(out, ess_text(now$ess))
  if (!identical(prev$trim, now$trim)) out <- c(out, "Trimmed lengths")
  if (!identical(prev$extra, now$extra)) out <- c(out, "Extra options (plus group, robust, tail cut, priors)")
  if (!identical(prev$sel, now$sel)) out <- c(out, "Selectivity shape")
  if (!identical(prev$share, now$share)) out <- c(out, "Catch shares")
  if (!identical(prev$lh, now$lh)) out <- c(out, "Life-history values")
  if (length(out)) paste(out, collapse = "; ") else "No settings changed"
}

# Runs with the same key used the same data and likelihood, so their AIC can be compared
run_group_key <- function(x) {
  ex <- x$snap$extra
  ex <- ex[intersect(names(ex), c("Lplus", "tail_cut", "rob_eps"))]
  paste(deparse(x$snap$ess), deparse(x$snap$trim), x$snap$obs, x$snap$dm, deparse(ex), sep = "|")
}

# ---- shared reactive objects ----------------------------------------------

make_reactives <- function(input, rv) {
  r <- list()

  r$lfd <- reactive({ shiny::req(rv$long); build_lfd(rv$long) })

  r$gears <- reactive({
    # gears in the order they appear in the data (the order the model uses)
    if (is.null(rv$long)) character(0) else names(r$lfd())
  })

  r$lh <- reactive({
    c(linf = input$lh_linf %||% NA_real_, k = input$lh_k %||% NA_real_,
      M = input$lh_M %||% NA_real_, L50 = input$lh_L50 %||% NA_real_,
      a = input$lh_a %||% NA_real_, b = input$lh_b %||% NA_real_)
  })

  r$lhpar <- reactive({
    lh <- r$lh()
    shiny::validate(shiny::need(!anyNA(lh) && all(lh > 0), "Enter the life-history values in Setup first."))
    FLPar(linf = lh[["linf"]], k = lh[["k"]], M = lh[["M"]],
          L50 = lh[["L50"]], a = lh[["a"]], b = lh[["b"]])
  })

  # Data as the model sees it: trimmed and/or rescaled to an effective sample size
  r$lfd_model <- reactive({
    lfd <- r$lfd()
    tr <- rv$trim
    if (!is.null(tr)) lfd <- lfd_trim(lfd, Lmin = tr$Lmin, Lmax = tr$Lmax, verbose = FALSE)
    if (!is.null(rv$ess_applied)) lfd <- apply_ess(lfd, rv$ess_applied)
    lfd
  })

  # Life-history plots use the full data; the model uses the data it is given
  r$stklen <- reactive({
    stocklen(r$lfd(), r$lhpar(), m_model = input$mm %||% "constant")
  })
  r$stklen_model <- reactive({
    stocklen(r$lfd_model(), r$lhpar(), m_model = input$mm %||% "constant")
  })

  r$shares <- reactive({
    n <- length(r$gears())
    vapply(seq_len(n), function(i) as.numeric(input[[paste0("share_", i)]] %||% NA_real_), numeric(1))
  })

  r$sel <- reactive({
    n <- length(r$gears())
    vapply(seq_len(n), function(i) as.character(input[[paste0("sel_", i)]] %||% "logistic"), character(1))
  })

  # Everything that needs a re-run if it changes
  r$snap <- reactive({
    list(lh = unname(r$lh()), mm = input$mm, obs = input$obs, dm = input$dm_theta,
         pop = input$pop, cvl = input$cvl, sigmaF = input$sigmaF, units = input$units,
         sel = r$sel(), share = r$shares(), ess = rv$ess_applied, trim = rv$trim, extra = rv$extra)
  })

  # Can the model be run? (and what is missing)
  r$ready <- reactive({
    miss <- character(0)
    if (is.null(rv$long)) miss <- c(miss, "load data (Setup > Data)")
    lh <- r$lh()
    if (anyNA(lh) || any(lh <= 0)) miss <- c(miss, "enter the life-history values (Setup > Life history)")
    sh <- r$shares()
    if (length(sh) == 0 || anyNA(sh) || abs(sum(sh) - 100) > 0.05)
      miss <- c(miss, "enter catch shares that total 100% (Setup > Fishery)")
    list(ok = length(miss) == 0, missing = miss)
  })

  # Management target SPR (%) and steepness, shared by Management and Indicators
  r$mt <- reactive({
    v <- input$mtarget
    if (is.null(v) || is.na(v) || v <= 0 || v > 100) 40 else v
  })
  r$steep <- reactive({
    v <- input$steep
    if (is.null(v) || is.na(v) || v < 0.2 || v > 1) 0.7 else v
  })

  r$fit <- reactive({
    shiny::req(length(rv$runs) > 0, rv$cur > 0)
    rv$runs[[rv$cur]]$fit
  })

  r
}

# Message shown by plots that need data
require_data <- function(rv) shiny::validate(shiny::need(!is.null(rv$long), "Load data in Setup first."))

# Box shown at the top of a step before there is anything to show
step_empty <- function(rv, run_text = "Run the model first, using the Run model button in the left panel.") {
  if (is.null(rv$long)) div(class = "infobox", "Load data in Setup first.")
  else if (!length(rv$runs)) div(class = "infobox", run_text)
}

# ---- data checks (Explore data) ---------------------------------------------

# Number of fish and number of occupied length bins, per gear and year
sample_table <- function(lfd) {
  do.call(rbind, lapply(names(lfd), function(g) {
    q <- lfd[[g]]
    data.frame(gear = g,
               year = as.numeric(dimnames(q)$year),
               n = apply(q@.Data, 2, sum, na.rm = TRUE),
               bins = apply(q@.Data, 2, function(v) sum(v > 0, na.rm = TRUE)),
               stringsAsFactors = FALSE)
  }))
}

# Warnings shown only when triggered (they never block a run)
data_warnings <- function(lfd) {
  tb <- sample_table(lfd)
  w <- character(0)
  low <- tb[tb$n > 0 & (tb$n < 50 | tb$bins < 10), ]
  for (i in seq_len(nrow(low)))
    w <- c(w, paste0(low$gear[i], " has ", round(low$n[i]), " fish in ", low$year[i],
                     " in ", low$bins[i], " length bins (fewer than 50 fish or 10 bins)."))
  empty <- tb[tb$n == 0, ]
  for (g in unique(empty$gear))
    w <- c(w, paste0(g, " has no samples in ", paste(empty$year[empty$gear == g], collapse = ", "), "."))
  w
}

# Share of fish near or beyond Linf, by gear
largest_fish_table <- function(lfd, linf) {
  do.call(rbind, lapply(names(lfd), function(g) {
    q <- lfd[[g]]
    L <- as.numeric(dimnames(q)$len)
    tot <- apply(q@.Data, 1, sum, na.rm = TRUE)
    n <- sum(tot)
    data.frame(Gear = g,
               `Largest fish (cm)` = if (n > 0) max(L[tot > 0]) else NA,
               `% at or above 90% of Linf` = round(100 * sum(tot[L >= 0.9 * linf]) / max(n, 1), 1),
               `% at or above Linf` = round(100 * sum(tot[L >= linf]) / max(n, 1), 1),
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
}

# A simple number box
stat_box <- function(label, value) {
  div(class = "statbox", div(class = "lab", label), div(class = "val", value))
}

# ---- refits for the what-if tests -------------------------------------------

# Refit a saved run with some changes: settings (a named list that is merged into
# the run's settings), a different stock object, or different selectivity shapes.
# Returns the fit, or an error object (so one failure does not stop the others).
refit_one <- function(a, settings = list(), stk = NULL, sel_fun = NULL) {
  s <- modifyList(a$settings, settings)
  tryCatch(
    suppressWarnings(fiticc(a$lfd, if (is.null(stk)) a$stk else stk,
                            sel_fun = if (is.null(sel_fun)) a$sel_fun else sel_fun,
                            catch_by_gear = a$catch_by_gear, settings = s,
                            n_restart = 5, verbose = FALSE)),
    error = function(e) e)
}

# Run several refits, with a progress bar. specs: named list of list(settings, stk, sel_fun)
do_tests <- function(run, specs, label = "Refitting.") {
  fits <- list(); errs <- character(0)
  n <- length(specs)
  withProgress(message = label, value = 0, {
    for (nm in names(specs)) {
      sp <- specs[[nm]]
      res <- refit_one(run$args, settings = if (is.null(sp$settings)) list() else sp$settings,
                       stk = sp$stk, sel_fun = sp$sel_fun)
      incProgress(1 / n)
      if (inherits(res, "error")) errs[nm] <- conditionMessage(res) else fits[[nm]] <- res
    }
  })
  list(main = run$fit, run = run$name, fits = fits, errs = errs)
}

# Summary table of a list of fits: convergence, SPR with interval, change from the first fit
summ_table <- function(fits, spr = 40, aic = TRUE) {
  fs <- fits_summary(fits, spr = spr)
  out <- data.frame(Run = fs$run, Convergence = fs$conv,
                    `Last-year SPR (95% interval)` = sprintf("%.3f (%.3f to %.3f)", fs$SPR, fs$lwr, fs$upr),
                    `Change from main` = round(fs$SPR - fs$SPR[1], 3),
                    check.names = FALSE, stringsAsFactors = FALSE)
  if (aic) {
    out$AIC <- fs$AIC
    out$dAIC <- round(fs$AIC - min(fs$AIC, na.rm = TRUE), 1)
  }
  out
}

# Plain-language meaning of the fitted selectivity parameters
sel_meaning <- c(
  SL50 = "Length (cm) at which 50% of the fish that meet the gear are retained",
  SL95 = "Length (cm) at which 95% are retained",
  mode = "Best-caught length (cm)",
  lsd = "Spread on the small-fish side of the mode (cm)",
  rsd = "Spread on the large-fish side of the mode (cm). A very large value means no dome",
  sd = "Spread around the mode (cm)",
  mode1 = "Best-caught length of the first size mode (cm)",
  sd1 = "Spread of the first size mode (cm)",
  mode2 = "Best-caught length of the second size mode (cm)",
  sd2 = "Spread of the second size mode (cm)",
  lsd2 = "Spread of the second mode, small-fish side (cm)",
  rsd2 = "Spread of the second mode, large-fish side (cm)",
  h = "Height of the second mode relative to the first (no unit)")

# Smallest and largest length bin (lower edges) and bin width in the data
length_range <- function(lfd) {
  L <- sort(unique(unlist(lapply(lfd, function(q) as.numeric(dimnames(q)$len)))))
  list(min = min(L), max = max(L), step = if (length(L) > 1) diff(L)[1] else NA)
}

# ---- effective sample size, per gear ------------------------------------------

# ess: named numeric vector, one value per gear. Each gear is rescaled on its own.
apply_ess <- function(lfd, ess) {
  out <- lfd
  for (g in names(lfd)) {
    v <- if (g %in% names(ess)) ess[[g]] else NA_real_
    if (is.finite(v)) out[[g]] <- lfdess(lfd, ess.g = v)[[g]]
  }
  out
}

ess_text <- function(e) {
  if (is.null(e)) "Sample size: raw counts"
  else paste0("Sample size: ", paste0(names(e), " ", e, collapse = ", "))
}

# ---- CSV downloads ---------------------------------------------------------------

dl_btn <- function(id, label = "Download CSV") downloadButton(fns(id), label, class = "btn-sm")


# ---- PNG downloads for plots -----------------------------------------------------
# plot_dl() goes in the UI in place of plotOutput(): the plot plus a Download PNG button.
# rplot() goes in the server in place of output$id <- renderPlot(): it draws the plot
# and also makes the PNG file (300 dpi) with the name FLicc_<item>_<run>_<date>.png.

.plot_h <- new.env()

plot_dl <- function(id, height = 340) {
  h <- if (is.numeric(height)) height else 480
  assign(id, h, envir = .plot_h)
  tagList(
    plotOutput(fns(id), height = height),
    div(style = "text-align:right; margin-top:2px;",
        downloadButton(fns(paste0("dlp_", id)), "Download PNG", class = "btn-sm")))
}

# Show a short message in place of a red error when a plot cannot be drawn. Messages that
# the app raises on purpose (validate, req) pass through unchanged. Plots are drawn once on
# a null device first, because plot errors often appear only when the plot is printed.
plot_guard <- function(expr) {
  tryCatch({
    v <- withVisible(expr)
    if (inherits(v$value, c("gg", "ggplot", "patchwork"))) {
      grDevices::pdf(NULL)
      on.exit(grDevices::dev.off(), add = TRUE)
      print(v$value)
    }
    if (v$visible) v$value else invisible(v$value)
  }, error = function(e) {
    if (inherits(e, "shiny.silent.error")) stop(e)
    shiny::validate(shiny::need(FALSE, paste0(
      "This plot cannot be drawn: ", sub("[.]?$", ".", conditionMessage(e)),
      " If the model did not converge (3 Model results, Check the fit), or the data look wrong ",
      "(for example lengths in millimetres, see Explore data, Largest fish), correct that first.")))
  })
}

rplot <- function(id, expr, ..., dl_height = NULL) {
  q <- substitute(expr)
  env <- parent.frame()
  session <- shiny::getDefaultReactiveDomain()
  session$output[[paste0("dlp_", id)]] <- shiny::downloadHandler(
    filename = function() {
      rv <- get0("rv", envir = env)
      tag <- if (is.null(rv)) "norun" else run_tag(rv)
      paste0("FLicc_", id, "_", tag, "_", format(Sys.Date(), "%Y%m%d"), ".png")
    },
    content = function(file) {
      h_px <- if (!is.null(dl_height)) tryCatch(dl_height(), error = function(e) 480)
              else get0(id, envir = .plot_h, ifnotfound = 400)
      h_in <- min(14, max(3, 9 * h_px / 720))
      grDevices::png(file, width = 9, height = h_in, units = "in", res = 300)
      on.exit(grDevices::dev.off(), add = TRUE)
      ok <- tryCatch({
        v <- withVisible(eval(q, env))
        if (v$visible) print(v$value)
        TRUE
      }, error = function(e) FALSE)
      if (!ok) {
        graphics::plot.new()
        graphics::text(0.5, 0.5, "No plot available. Run the step first.")
      }
    })
  session$output[[id]] <- shiny::renderPlot(bquote(plot_guard(.(q))), ..., env = env, quoted = TRUE)
  invisible(NULL)
}

# Short tag of the run shown, for file names
run_tag <- function(rv) {
  if (length(rv$runs) && rv$cur > 0) gsub("[^A-Za-z0-9]+", "_", rv$runs[[rv$cur]]$name) else "norun"
}

# Make a download handler. data_fn returns a table; stem is text or a function returning text.
csv_dl <- function(output, id, data_fn, stem) {
  output[[id]] <- downloadHandler(
    filename = function() {
      st <- if (is.function(stem)) stem() else stem
      paste0("FLicc_", st, "_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      d <- tryCatch(data_fn(), error = function(e) NULL)
      if (is.null(d) || NROW(d) == 0) d <- data.frame(Note = "No data available for this output.")
      utils::write.csv(as.data.frame(d), file, row.names = FALSE)
    })
}

# SPR by year (with the interval if the package gives one)
spr_df <- function(fit) {
  spr <- as.numeric(fit$report$spr)
  yrs <- tryCatch(as.numeric(fit$tmb_data$year_names), error = function(e) NULL)
  if (is.null(yrs) || length(yrs) != length(spr)) yrs <- seq_along(spr)
  d <- data.frame(year = yrs, SPR = spr)
  ci <- tryCatch(as.data.frame(spr_ci_flicc(fit)), error = function(e) NULL)
  if (!is.null(ci) && nrow(ci) == nrow(d)) {
    new <- setdiff(names(ci), names(d))
    if (length(new)) d <- cbind(d, ci[new])
  }
  d
}

# SPR divided by the target, with the status zone, by year
status_df <- function(fit, target) {
  d <- spr_df(fit)[, c("year", "SPR")]
  d[["SPR / target"]] <- d$SPR / (target / 100)
  d$Status <- ifelse(d[["SPR / target"]] < 0.8, "Overfished",
                     ifelse(d[["SPR / target"]] <= 1.2, "Sustainably fished", "Underfished"))
  d
}

# Said whenever a button changes Setup: a short pop-up now, and a chip beside the status pill
# until the model is run again
note_applied <- function(rv) {
  rv$applied <- TRUE
  showNotification("Change applied. Re-run model.", type = "message", duration = 6)
}

# Gear name for titles; "__all__" is the value of the All gears choice
gear_label <- function(g) if (is.null(g) || identical(g, "__all__")) "All gears" else g

# Add a subtitle when the plot is a ggplot; other plots are returned unchanged
add_subtitle <- function(p, txt) if (inherits(p, "ggplot")) p + ggplot2::labs(subtitle = txt) else p
