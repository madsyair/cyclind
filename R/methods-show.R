# show() and summary() methods.

describe_filter <- function(f) f@label

#' Print and summarise cyclind objects
#'
#' @param object A cyclind object.
#' @param ... Unused.
#' @return `show()` returns `object` invisibly; `summary()` returns a list of
#'   the main results invisibly after printing them.
#' @name show-methods
#' @examples
#' cli_spec()
#' sim <- simulate_cycles(seed = 1)
#' meta <- data.frame(name = colnames(sim)[-1], rationale = "early_stage")
#' res <- cli_build(cli_candidates(sim, "reference", meta = meta))
#' summary(res)
NULL

#' @rdname show-methods
#' @export
setMethod("show", "CycleFilter", function(object) {
  slots <- setdiff(slotNames(object), "label")
  vals <- vapply(slots, function(s) {
    v <- slot(object, s)
    if (is.na(v)) "default" else format(v)
  }, character(1))
  cat("<", class(object), "> ", object@label, "\n", sep = "")
  if (length(slots) > 0L) {
    cat(paste0("  ", slots, ": ", vals, collapse = "\n"), "\n", sep = "")
  }
  invisible(object)
})

#' @rdname show-methods
#' @export
setMethod("show", "Dater", function(object) {
  cat("<", class(object), "> ", object@label, "\n", sep = "")
  for (s in c("window", "min_phase", "min_cycle", "end_exclusion")) {
    v <- slot(object, s)
    cat("  ", s, ": ", if (is.na(v)) "default" else v, "\n", sep = "")
  }
  cat("  phase_rule: ", dater_phase_rule(object), "\n", sep = "")
  invisible(object)
})

#' @rdname show-methods
#' @export
setMethod("show", "Aggregator", function(object) {
  cat("<", class(object), "> ", object@label, "\n", sep = "")
  cat("  min_coverage: ", object@min_coverage, "\n", sep = "")
  invisible(object)
})

#' @rdname show-methods
#' @export
setMethod("show", "CliSpec", function(object) {
  cat("<CliSpec> ", if (object@freq == 12) "monthly" else "quarterly",
      " composite leading indicator\n", sep = "")
  form <- spec_form(object)
  if (form_kind(form) != "level") {
    cat("  form:        ", sub("^form: ", "", form_step(form, object@freq)),
        " (experimental)\n",
        sep = "")
  }
  cat("  filter:      ", object@filter@label, "\n", sep = "")
  cat("  dating:      ", object@dater@label, "\n", sep = "")
  cat("  aggregation: ", object@aggregator@label, "\n", sep = "")
  if (identical(spec_amplitude(object), "sd")) {
    cat("  amplitude:   standard deviation of the reference cycle\n")
  }
  if (isTRUE(object@seasonal_adjust)) {
    hol <- if (methods::.hasSlot(object, "holidays")) object@holidays else
      list()
    cat("  seasonal:    X-13ARIMA-SEATS",
        if (length(hol) > 0L) {
          paste0(" with holiday regressors (",
                 paste(vapply(hol, function(h) h@name, ""),
                       collapse = ", "), ")")
        }, "\n", sep = "")
  }
  outl <- spec_outliers(object)
  if (!is(outl, "RobustOutliers") || !identical(object@transform, "auto")) {
    cat("  transform:   ", object@transform, "\n", sep = "")
    cat("  outliers:    ", outl@label, "\n", sep = "")
  }
  end <- spec_extension(object)@label
  if (methods::.hasSlot(outl, "forecast") && !identical(outl@forecast, 0)) {
    end <- "forecasts of the outlier treatment"
  }
  cat("  end:         ", end, "\n", sep = "")
  if (identical(spec_matching(object), "maximum")) {
    cat("  matching:    largest turning point in the window\n")
  }
  cat(classifier_lines(spec_classifier(object), object), sep = "")
  if (is.finite(spec_max_lead(object))) {
    cat("  max lead:    at most ", spec_max_lead(object),
        " periods (median and peak; lagging: same lag)\n", sep = "")
  }
  if (methods::.hasSlot(object, "lag_shift") && isTRUE(object@lag_shift)) {
    cat("  lag-shift:   components aligned on the shortest median lead\n")
  }
  sel <- spec_selector(object)
  if (is(sel, "BackwardSelection") && selection_stop(sel) == "full") {
    cat("  loop:        full elimination down to ", object@min_components,
        " components, best passing composite kept\n", sep = "")
  } else if (is(sel, "BackwardSelection")) {
    cat("  loop:        at most ", object@max_iter, " iterations, at least ",
        object@min_components, " components\n", sep = "")
  } else {
    cat("  selection:   ", sel@label, ", at least ", object@min_components,
        " components\n", sep = "")
  }
  invisible(object)
})

setGeneric("classifier_lines", function(classifier, spec) {
  standardGeneric("classifier_lines")
})

setMethod("classifier_lines", "Classifier", function(classifier, spec) {
  paste0("  leading if:  ", classifier@label, "\n")
})

setMethod("classifier_lines", "CyclindClassifier", function(classifier, spec) {
  unit <- if (spec@freq == 12) "months" else "quarters"
  paste0("  leading if:  cross-correlation lead >= ", spec@min_lead, " ", unit,
         ", median lead >= ", spec@min_median_lead,
         ", leads >= ", spec@min_consistency * 100, "% of turning points,\n",
         "               missed and extra <= ", spec@max_missed * 100,
         "% and ", spec@max_extra * 100, "%, concordance and Granger ",
         "causality significant at ", spec@alpha, "\n")
})

setMethod("classifier_lines", "OecdClassifier", function(classifier, spec) {
  paste0("  leading if:  median lead at turning points >= ",
         classifier@coincident, " months (OECD rule)\n",
         "               coincident within +/- ", classifier@coincident,
         ", lagging <= -", classifier@coincident, ", >= ",
         classifier@min_matched, " matched\n",
         if (oecd_conformity(classifier)) {
           paste0("               and cyclical conformity: positive ",
                  "cross-correlation,\n",
                  "               missed and extra <= ",
                  spec@max_missed * 100, "% and ", spec@max_extra * 100,
                  "%, concordance significant at ", spec@alpha, "\n")
         },
         peak_lead_line(classifier))
})

# Line of the peak-lead check of an OECD classifier (empty without it).
peak_lead_line <- function(classifier) {
  if (!oecd_peak_lead(classifier)) return("")
  paste0("  composite:   also cross-correlation peak lead >= ",
         classifier@coincident, " months\n")
}

setMethod("classifier_lines", "OecdDocumentClassifier",
          function(classifier, spec) {
  paste0("  leading if:  median lead at turning points >= ",
         classifier@coincident, " months (OECD documents)\n",
         "               coincident within +/- ", classifier@coincident,
         ", lagging <= -", classifier@coincident, ", >= ",
         classifier@min_matched, " matched\n",
         "               and cross-correlation peak within ",
         classifier@ccf_tolerance, " months of the median lead\n",
         peak_lead_line(classifier))
})

#' @rdname show-methods
#' @export
setMethod("show", "CandidateSet", function(object) {
  tm <- stats::time(object@data)
  f <- stats::frequency(object@data)
  cat("<CandidateSet> reference '", object@reference, "' and ",
      length(candidate_names(object)), " candidate(s), ",
      period_label(tm[1], f), " to ", period_label(tm[length(tm)], f), "\n",
      sep = "")
  m <- object@meta
  m$rationale[is.na(m$rationale)] <- "(none)"
  cols <- c("name", "rationale")
  for (col in c("type", "frequency")) {
    if (col %in% names(m) && any(!is.na(m[[col]]))) {
      m[[col]][is.na(m[[col]])] <- ""
      cols <- c(cols, col)
    }
  }
  print(m[, cols], row.names = FALSE)
  al <- alignment_of(object)
  al <- al[al$method != "none", , drop = FALSE]
  if (nrow(al) > 0L) {
    cat("  converted:\n")
    cat(sprintf("    %s: %s\n", al$name, al$method), sep = "")
  }
  if (length(object@vintages) > 0L) {
    cat("  vintages: ", length(object@vintages), "\n", sep = "")
  }
  invisible(object)
})

#' @rdname show-methods
#' @export
setMethod("show", "CycleSeries", function(object) {
  span <- non_na_span(object@cycle)
  f <- stats::frequency(object@cycle)
  tm <- stats::time(object@cycle)
  cat("<CycleSeries> '", object@name, "', ", period_label(tm[span[1]], f),
      " to ", period_label(tm[span[2]], f), "\n", sep = "")
  cat(paste0("  - ", object@steps, collapse = "\n"), "\n", sep = "")
  ol <- series_outliers(object)
  if (nrow(ol) > 0L) {
    cat("  outliers: ", sum(ol$removed), " replaced",
        if (any(ol$removed)) {
          paste0(" (", paste(ol$type[ol$removed], ol$period[ol$removed],
                             collapse = ", "), ")")
        },
        if (any(!ol$removed)) {
          paste0("; detected and kept: ",
                 paste(ol$type[!ol$removed], ol$period[!ol$removed],
                       collapse = ", "))
        }, "\n", sep = "")
  }
  notes <- series_notes(object)
  if (length(notes) > 0L) {
    cat(paste0("  ! ", notes, collapse = "\n"), "\n", sep = "")
  }
  invisible(object)
})

#' @rdname show-methods
#' @export
setMethod("show", "TurningPoints", function(object) {
  cat("<TurningPoints> '", object@name, "': ", sum(object@type == "peak"),
      " peak(s), ", sum(object@type == "trough"), " trough(s)\n", sep = "")
  if (length(object@index) > 0L) {
    df <- as.data.frame(object)
    print(df[, c("period", "type")], row.names = FALSE)
  }
  invisible(object)
})

#' @rdname show-methods
#' @export
setMethod("show", "LeadAssessment", function(object) {
  tab <- object@table
  counts <- table(factor(tab$class, c("leading", "coincident", "lagging",
                                      "rejected")))
  cat("<LeadAssessment> ", paste(names(counts), counts, sep = ": ",
                                 collapse = ", "), "\n", sep = "")
  declared <- sign_sources(tab) == "meta"
  unknown <- sign_sources(tab) == "none"
  out <- data.frame(
    name = paste0(tab$name, ifelse(tab$inverted, "*", ""),
                  ifelse(declared, "^", ""), ifelse(unknown, "?", "")),
    class = tab$class,
    lead = tab$ccf_lag, median = tab$median_lead,
    led = round(tab$pct_led, 2),
    missed = paste0(tab$missed, "/", tab$n_ref),
    extra = tab$extra, conc = round(tab$concordance, 2),
    granger_p = signif(tab$granger_p, 2),
    stringsAsFactors = FALSE
  )
  print(out, row.names = FALSE)
  cat("lead: cross-correlation lead; median: median lead at turning points;\n",
      "led: share of reference turning points led; conc: concordance\n",
      if (any(tab$inverted)) "* inverted (counter-cyclical)\n",
      if (any(declared)) "^ direction declared in `meta$sign`\n",
      if (any(unknown)) "? direction not readable from the data\n",
      sep = "")
  invisible(object)
})

#' @rdname show-methods
#' @export
setMethod("show", "CompositeIndex", function(object) {
  span <- non_na_span(object@index)
  f <- stats::frequency(object@index)
  tm <- stats::time(object@index)
  cat("<CompositeIndex> ", object@aggregator@label, ", ",
      length(object@components), " component(s), ",
      period_label(tm[span[1]], f), " to ", period_label(tm[span[2]], f),
      "\n", sep = "")
  w <- round(object@weights, 3)
  sh <- if (methods::.hasSlot(object, "shifts")) object@shifts else
    numeric(0)
  lab <- if (length(sh) > 0L) {
    sprintf(" (shift %s)", sh[names(w)])
  } else {
    ""
  }
  cat(paste0("  ", names(w), ": ", w, lab, collapse = "\n"), "\n", sep = "")
  invisible(object)
})

#' @rdname show-methods
#' @export
setMethod("show", "CliValidation", function(object) {
  tp <- object@turning_points
  pr <- object@probability
  cat("<CliValidation> ", if (object@passed) "PASSED" else "FAILED", "\n",
      sep = "")
  if (!object@passed) {
    cat("  failed criteria: ", paste(object@failed, collapse = ", "), "\n",
        sep = "")
  }
  coincident <- validation_role(object) == "coincident"
  if (coincident) {
    cat("  timing (coincident index): cross-correlation lag ",
        fmt_num(tp$ccf_lag, 0), ", median lead at turning points ",
        fmt_num(tp$median_lead, 1), "\n", sep = "")
  } else {
    cat("  lead: cross-correlation ", fmt_num(tp$ccf_lag, 0), ", median at ",
        "turning points ", fmt_num(tp$median_lead, 1), " (",
        fmt_num(100 * tp$pct_led, 0), "% of turning points led)\n", sep = "")
  }
  cat("  turning points: ", tp$missed, " missed, ", tp$extra, " extra of ",
      tp$n_ref, "; concordance ", fmt_num(tp$concordance), "\n", sep = "")
  n_fc <- if ("n_forecasts" %in% names(pr)) {
    sprintf(" (%d out-of-sample forecasts)", as.integer(pr$n_forecasts))
  } else {
    ""
  }
  cat("  horizon ", pr$horizon, n_fc, ": QPS ", fmt_num(pr$qps, 3),
      ", AUC ", fmt_num(pr$auc, 3), ",\n    Pesaran-Timmermann p ",
      fmt_num(pr$pt_p, 3), "\n", sep = "")
  if (is(object@quality, "CliQuality")) {
    cat("  quality verdict: ", object@quality@verdict, " (see cli_quality())\n",
        sep = "")
  }
  oos <- object@out_of_sample
  if (nrow(oos) > 0L) {
    cat("  selection bias (", if (coincident) "timing" else "lead",
        " in sample vs after cut-off):\n", sep = "")
    cols <- c("cutoff", "n_components", "median_lead_in", "median_lead_out",
              "n_tp_out", "lead_gap")
    # rows without a composite say why (objects before 0.1.4 have no note)
    if ("note" %in% names(oos) && any(nzchar(oos$note))) {
      cols <- c(cols, "note")
    }
    print(oos[, cols], row.names = FALSE)
  }
  invisible(object)
})

#' @rdname show-methods
#' @export
setMethod("show", "CliResult", function(object) {
  cat("<CliResult>\n")
  a <- object@assessment@table
  cat("  candidates: ", nrow(a), " (", sum(a$class == "leading"),
      " leading)\n", sep = "")
  rep <- outlier_report(object)
  cat("  outliers: ", sum(rep$n_removed), " replaced in ",
      sum(rep$n_removed > 0L), " series",
      if (any(nzchar(rep$note))) {
        sprintf("; %d series with warnings", sum(nzchar(rep$note)))
      }, "; see outlier_report()\n", sep = "")
  ex <- excluded_series(object)
  if (nrow(ex) > 0L) {
    cat("  excluded (failed seasonal adjustment or too short): ",
        paste(ex$name, collapse = ", "), "; see excluded_series()\n",
        sep = "")
  }
  if (is.null(object@composite)) {
    cat("  no composite: no candidate qualified as leading\n")
  } else {
    cat("  composite: ", paste(object@composite@components, collapse = ", "),
        "\n", sep = "")
    v <- object@validation
    cat("  validation: ", if (v@passed) "passed" else "failed", ", lead ",
        fmt_num(v@turning_points$ccf_lag, 0), " (cross-correlation), ",
        fmt_num(v@turning_points$median_lead, 1), " (median at turning ",
        "points)\n", sep = "")
    cat("  quality verdict: ", cli_quality(object)@verdict, "\n", sep = "")
  }
  cat("  selection loop: ", nrow(object@audit), " step(s); see audit_log()\n",
      sep = "")
  show_decision_count(object)
  invisible(object)
})

# One line on the expert decisions of a result (nothing when there are none).
show_decision_count <- function(object) {
  lg <- expert_log(object)
  if (nrow(lg) > 0L) {
    cat("  expert decisions: ", nrow(lg), " (",
        paste(unique(lg$step), collapse = ", "), "); see expert_log()\n",
        sep = "")
  }
  invisible(lg)
}

# The log of expert decisions in summary() (nothing when there are none).
show_decision_log <- function(object) {
  lg <- expert_log(object)
  if (nrow(lg) > 0L) {
    cat("\nExpert decisions:\n")
    print(lg[, c("step", "object", "decision", "status", "reason", "who")],
          row.names = FALSE)
  }
  invisible(lg)
}

#' @rdname show-methods
#' @export
setMethod("summary", "CliResult", function(object, ...) {
  cat("== Composite leading indicator ==\n\n")
  show(object@spec)
  cat("\n")
  show(object@assessment)
  cat("\n")
  if (!is.null(object@composite)) {
    show(object@composite)
    cat("\n")
    show(object@validation)
    cat("\n")
    show(cli_quality(object))
    oos <- object@validation@out_of_sample
    if (nrow(oos) > 0L && isTRUE(stats::median(oos$lead_gap, na.rm = TRUE) >
                                 object@spec@min_lead)) {
      cat("\nWarning: the in-sample lead exceeds the lead after the cut-off",
          "dates by more than", object@spec@min_lead, "periods (median);",
          "it is likely a selection effect.\n")
    }
  }
  lg <- show_decision_log(object)
  out <- list(assessment = object@assessment@table,
              validation = object@validation, audit = object@audit)
  if (nrow(lg) > 0L) out$decisions <- lg
  invisible(out)
})

#' @rdname show-methods
#' @export
setMethod("summary", "LeadAssessment", function(object, ...) {
  show(object)
  invisible(object@table)
})
