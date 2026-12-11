#' Date the turning points of all cycles
#'
#' @param cycles Named list of [CycleSeries-class] from [cli_cycles()].
#' @param spec A [CliSpec-class].
#' @return A named list of [TurningPoints-class].
#' @examples
#' sim <- simulate_cycles(seed = 1)
#' meta <- data.frame(name = colnames(sim)[-1], rationale = "early_stage")
#' spec <- cli_spec(freq = 12)
#' cyc <- cli_cycles(cli_candidates(sim, "reference", meta = meta), spec)
#' tps <- cli_turning_points(cyc, spec)
#' as.data.frame(tps$reference)
#' @export
cli_turning_points <- function(cycles, spec) {
  lapply(cycles, function(cs) {
    date_turning_points(spec@dater, cs@normalised, name = cs@name)
  })
}

# ---- turning-point matching ------------------------------------------------

# Pair reference and candidate turning points of the same type, in time
# order, when the candidate turns at most `window[2]` periods before and
# `window[1]` periods after the reference. Leads are positive when the
# candidate turns first. Of several candidate turning points in the window,
# `matching = "nearest"` takes the closest in time (as CIF, Vraná 2020,
# does) and
# `"maximum"` the most pronounced (highest peak, deepest trough of the
# candidate series), the closest among equals (butir 6).
match_turning_points <- function(ref, cand, window, end_exclusion,
                                 matching = "nearest") {
  cval <- as.numeric(cand@series)[cand@index]
  cspan <- non_na_span(cand@series)
  rspan <- non_na_span(ref@series)
  ok_ref <- ref@index >= cspan[1] + end_exclusion &
    ref@index <= cspan[2] - end_exclusion
  ok_cand <- cand@index >= rspan[1] + end_exclusion &
    cand@index <= rspan[2] - end_exclusion
  r_idx <- ref@index[ok_ref]
  r_typ <- ref@type[ok_ref]
  c_idx <- cand@index[ok_cand]
  c_typ <- cand@type[ok_cand]
  c_val <- cval[ok_cand]
  used <- logical(length(c_idx))
  last <- -Inf
  pairs <- data.frame(ref_index = r_idx, type = r_typ,
                      cand_index = rep(NA_integer_, length(r_idx)),
                      lead = rep(NA_real_, length(r_idx)))
  for (k in seq_along(r_idx)) {
    lead <- r_idx[k] - c_idx
    ok <- !used & c_typ == r_typ[k] & c_idx > last &
      lead <= window[2] & lead >= -window[1]
    if (any(ok)) {
      best <- pick_turning_point(which(ok), lead, c_val, r_typ[k], matching)
      used[best] <- TRUE
      last <- c_idx[best]
      pairs$cand_index[k] <- c_idx[best]
      pairs$lead[k] <- lead[best]
    }
  }
  list(pairs = pairs, n_extra = sum(!used))
}

# Stop when the reference cycle has no turning point: no lead, concordance
# or probability of contraction can be measured against it. A reference
# with fewer turning points than a classifier needs is not stopped here;
# the classifier rejects every candidate and records why ("matched").
check_reference_turning_points <- function(ref_tp) {
  n <- length(ref_tp@index)
  if (n > 0L) return(invisible(ref_tp))
  cyclind_abort(sprintf(paste(
    "The reference series '%s' has %d turning points, so no lead can be",
    "measured against it. Use a longer sample with complete cycles, another",
    "cycle form (for example level_form() instead of growth_form()) or a",
    "dater with shorter phases."
  ), ref_tp@name, n), "cyclind_error_reference_turning_points")
}

# Index of the candidate turning point paired with a reference one.
pick_turning_point <- function(ok, lead, value, type, matching) {
  if (identical(matching, "maximum")) {
    v <- if (type == "peak") value[ok] else -value[ok]
    ok <- ok[v >= max(v) - sqrt(.Machine$double.eps)]
  }
  ok[which.min(abs(lead[ok]))]
}

# Matching rule of a specification (objects saved before 0.2.0 have
# none and match the nearest turning point).
spec_matching <- function(spec) {
  if (methods::.hasSlot(spec, "matching") && length(spec@matching) == 1L) {
    spec@matching
  } else {
    "nearest"
  }
}

# ---- statistics --------------------------------------------------------------

# Smallest overlap of a correlation: two years of data.
min_overlap <- function(freq) as.integer(2L * freq)

cross_correlation <- function(cand, ref, lag_max, min_obs = 24L,
                              peak_max = lag_max) {
  lags <- -lag_max:lag_max
  r <- vapply(lags, function(k) {
    a <- shift_vec(cand, k)
    ok <- !is.na(a) & !is.na(ref)
    if (sum(ok) < min_obs) return(NA_real_)
    if (stats::sd(a[ok]) == 0 || stats::sd(ref[ok]) == 0) return(NA_real_)
    stats::cor(a[ok], ref[ok])
  }, numeric(1))
  if (all(is.na(r))) {
    return(list(lag = NA_real_, r = NA_real_, lags = lags, all = r))
  }
  # the peak of the correlation itself, since series are oriented before,
  # searched within half a reference cycle so that the same peak one cycle
  # earlier cannot be taken for it (F-05, Proposition 5)
  inside <- abs(lags) <= peak_max & !is.na(r)
  if (!any(inside)) {
    return(list(lag = NA_real_, r = NA_real_, lags = lags, all = r))
  }
  best <- which(inside)[which.max(r[inside])]
  list(lag = lags[best], r = r[best], lags = lags, all = r)
}

# Sign of a series (F-05): the sign of the strongest cross-correlation with
# the reference at lags |k| <= k_max. With k_max a quarter of the reference
# cycle, the opposite-phase peak of a regular cycle lies outside the window.
orient_sign <- function(r, lags, k_max) {
  inside <- abs(lags) <= k_max & !is.na(r)
  if (!any(inside)) return(NA_real_)
  ri <- r[inside]
  s <- sign(ri[which.max(abs(ri))])
  if (s == 0) NA_real_ else s
}

# Mean distance between consecutive turning points of the same type: the
# average length of the reference cycle in periods (NA when there are not
# two peaks or two troughs).
reference_period <- function(tp) {
  d <- c(diff(tp@index[tp@type == "peak"]),
         diff(tp@index[tp@type == "trough"]))
  if (length(d) == 0L) NA_real_ else mean(d)
}

# Largest lag at which the sign is read: a quarter of the reference cycle
# (at least 1), and the whole cross-correlation range when the cycle cannot
# be measured. A wider window would let the opposite-phase peak in.
sign_lag_max <- function(ref_tp, spec) {
  p <- reference_period(ref_tp)
  if (is.na(p)) return(spec@ccf_lag_max)
  min(spec@ccf_lag_max, max(1, floor(p / 4)))
}

# Largest lag at which the lead of the cross-correlation is read: half the
# reference cycle, since the same phase recurs one cycle later.
peak_lag_max <- function(ref_tp, spec) {
  p <- reference_period(ref_tp)
  if (is.na(p)) return(spec@ccf_lag_max)
  min(spec@ccf_lag_max, max(1, floor(p / 2)))
}

# One-sided test that the slope of y on x is positive, with a Bartlett HAC
# variance of fixed bandwidth b n (b = 0.3) and the fixed-b null distribution
# of Kiefer and Vogelsang (2005) (F-06).
hac_fixed_b_p <- function(y, x, b = 0.3) {
  n <- length(y)
  if (n < 10L || stats::var(x) == 0 || stats::var(y) == 0) return(NA_real_)
  xm <- cbind(1, x)
  fit <- stats::lm.fit(xm, y)
  u <- xm * fit$residuals
  m <- b * n
  s <- crossprod(u)
  for (l in seq_len(min(ceiling(m) - 1L, n - 1L))) {
    g <- crossprod(u[(l + 1L):n, , drop = FALSE],
                   u[1:(n - l), , drop = FALSE])
    s <- s + (1 - l / m) * (g + t(g))
  }
  bread <- solve(crossprod(xm))
  v <- bread %*% s %*% bread
  beta <- fit$coefficients[[2]]
  if (!(v[2, 2] > 0)) {
    # an exact fit: y is a linear function of x
    if (max(abs(fit$residuals)) < 1e-12 && beta != 0) {
      return(fixed_b_p(sign(beta) * Inf))
    }
    return(NA_real_)
  }
  fixed_b_p(beta / sqrt(v[2, 2]))
}

# Upper-tail probability of the fixed-b t statistic (b = 0.3), from the
# table simulated by data-raw/fixed_b_table.R; symmetric, and capped at the
# smallest tabulated probability.
fixed_b_p <- function(t) {
  tab <- fixed_b_null
  if (is.na(t)) return(NA_real_)
  a <- abs(t)
  up <- if (a >= max(tab$t)) {
    min(tab$upper)
  } else {
    stats::approx(c(0, tab$t), c(0.5, tab$upper), a)$y
  }
  if (t >= 0) up else 1 - up
}

#' Concordance index of two cycles
#'
#' Harding and Pagan (2002) concordance: the share of periods in which the
#' two series are in the same phase, compared with its value under
#' independence, and a one-sided test of no synchronisation. The test is the
#' regression of Harding and Pagan (2006) with a Bartlett HAC variance of
#' fixed bandwidth (30 percent of the sample) and the fixed-b critical values
#' of Kiefer and Vogelsang (2005), which keep the size close to nominal for
#' phases lasting years, where the usual Newey-West bandwidth rejects far too
#' often. In simulations of independent cycles over 30 years it rejects
#' about 6 to 10 percent at the 5 percent level (Newey-West: 11 to 19
#' percent); with about 120 observations and phases of two years, about 11
#' percent. When `shift` is chosen from the same data (for instance the
#' median lead), it is more liberal still (11 to 18 percent). See
#' `inst/calibration/test-size.csv`.
#'
#' @param x,y [TurningPoints-class] objects of the same frequency and length.
#' @param shift Periods by which `x` is moved forward before comparing (use
#'   the lead of `x`).
#' @return A list with `index`, `expected` (value under independence) and
#'   `p_value` (one-sided: more concordant than under independence; reported
#'   down to 1e-4, the end of the fixed-b table).
#' @references
#' Harding, D. and Pagan, A. (2006). Synchronization of cycles. *Journal of
#' Econometrics*, 132(1), 59--79.
#'
#' Kiefer, N. M. and Vogelsang, T. J. (2005). A new asymptotic theory for
#' heteroskedasticity-autocorrelation robust tests. *Econometric Theory*,
#' 21(6), 1130--1164.
#' @examples
#' t <- 1:240
#' a <- ts(sin(2 * pi * t / 48), frequency = 12)
#' b <- ts(sin(2 * pi * (t - 6) / 48), frequency = 12)
#' concordance(date_turning_points(bry_boschan(), a),
#'             date_turning_points(bry_boschan(), b), shift = 6)
#' @export
concordance <- function(x, y, shift = 0) {
  sx <- shift_vec(as.numeric(cycle_states(x)), as.integer(round(shift)))
  sy <- as.numeric(cycle_states(y))
  if (length(sx) != length(sy)) {
    cyclind_abort("`x` and `y` must have the same length.",
                  "cyclind_error_argument")
  }
  ok <- !is.na(sx) & !is.na(sy)
  if (sum(ok) < 10L) {
    return(list(index = NA_real_, expected = NA_real_, p_value = NA_real_))
  }
  sx <- sx[ok]
  sy <- sy[ok]
  index <- mean(sx * sy + (1 - sx) * (1 - sy))
  mx <- mean(sx)
  my <- mean(sy)
  list(index = index, expected = mx * my + (1 - mx) * (1 - my),
       p_value = hac_fixed_b_p(sy, sx))
}

lag_matrix <- function(x, lags) {
  if (lags == 0L) return(matrix(numeric(0), nrow = length(x), ncol = 0))
  vapply(seq_len(lags), function(l) shift_vec(x, l), numeric(length(x)))
}

# Toda-Yamamoto test that `cand` Granger-causes `ref`; lag order by AIC.
toda_yamamoto_p <- function(cand, ref, max_lag, dmax) {
  ok <- !is.na(cand) & !is.na(ref)
  cand <- cand[ok]
  ref <- ref[ok]
  n <- length(ref)
  if (n < 4L * (max_lag + dmax) + 10L) return(NA_real_)
  fit_rss <- function(p, extra, restrict) {
    total <- p + extra
    ylag <- lag_matrix(ref, total)
    xlag <- lag_matrix(cand, total)
    if (restrict) xlag <- xlag[, seq_len(total) > p, drop = FALSE]
    rows <- (max_lag + dmax + 1L):n
    xm <- cbind(1, ylag[rows, , drop = FALSE], xlag[rows, , drop = FALSE])
    fit <- stats::lm.fit(xm, ref[rows])
    list(rss = sum(fit$residuals^2), k = ncol(xm), n = length(rows))
  }
  aic <- vapply(seq_len(max_lag), function(p) {
    f <- fit_rss(p, 0L, FALSE)
    f$n * log(f$rss / f$n) + 2 * f$k
  }, numeric(1))
  p <- which.min(aic)
  u <- fit_rss(p, dmax, FALSE)
  r <- fit_rss(p, dmax, TRUE)
  if (!(u$rss > 0)) return(NA_real_)
  fstat <- ((r$rss - u$rss) / p) / (u$rss / (u$n - u$k))
  stats::pf(fstat, p, u$n - u$k, lower.tail = FALSE)
}

# Name the candidates whose cross-correlation or Granger test could not be
# computed, instead of letting them fall silently into "rejected".
warn_short_tests <- function(tab, spec) {
  no_ccf <- tab$name[is.na(tab$ccf_r)]
  if (length(no_ccf) > 0L) {
    cyclind_warn(sprintf(paste("No cross-correlation for %s: at least %d",
                               "overlapping observations of a varying series",
                               "are needed."),
                         paste(no_ccf, collapse = ", "),
                         min_overlap(spec@freq)),
                 "cyclind_warning_short_series")
  }
  no_gr <- tab$name[is.na(tab$granger_p) & !is.na(tab$ccf_r)]
  if (length(no_gr) > 0L) {
    need <- 4L * (spec@granger_max_lag + spec@granger_dmax) + 10L
    cyclind_warn(sprintf(paste("No Granger test for %s: at least %d",
                               "observations are needed."),
                         paste(no_gr, collapse = ", "), need),
                 "cyclind_warning_short_series")
  }
  invisible(NULL)
}

# ---- one candidate --------------------------------------------------------

assess_pair <- function(ref_cs, ref_tp, cand_cs, cand_tp, spec) {
  e <- resolve_dater(spec@dater, spec@freq)$end_exclusion
  m <- match_turning_points(ref_tp, cand_tp, spec@lead_window, e,
                            spec_matching(spec))
  pairs <- m$pairs
  leads <- pairs$lead[!is.na(pairs$lead)]
  n_ref <- nrow(pairs)
  med <- if (length(leads) > 0L) stats::median(leads) else NA_real_
  ccf <- cross_correlation(as.numeric(cand_cs@normalised),
                           as.numeric(ref_cs@normalised), spec@ccf_lag_max,
                           min_overlap(spec@freq),
                           peak_max = peak_lag_max(ref_tp, spec))
  shift <- if (!is.na(med)) med else if (!is.na(ccf$lag)) ccf$lag else 0
  conc <- concordance(cand_tp, ref_tp, shift = shift)
  row <- data.frame(
    name = cand_cs@name,
    n_ref = n_ref,
    n_matched = length(leads),
    missed = n_ref - length(leads),
    extra = m$n_extra,
    median_lead = med,
    mean_lead = if (length(leads) > 0L) mean(leads) else NA_real_,
    sd_lead = if (length(leads) > 1L) stats::sd(leads) else NA_real_,
    pct_led = if (n_ref > 0L) sum(leads > 0) / n_ref else NA_real_,
    ccf_lag = ccf$lag,
    ccf_r = ccf$r,
    concordance = conc$index,
    concordance_expected = conc$expected,
    concordance_p = conc$p_value,
    granger_p = toda_yamamoto_p(as.numeric(cand_cs@normalised),
                                as.numeric(ref_cs@normalised),
                                spec@granger_max_lag, spec@granger_dmax),
    stringsAsFactors = FALSE
  )
  list(row = row, pairs = pairs)
}

# Classifier of a specification (specifications saved before 0.1.3 have
# none and use the package rule).
spec_classifier <- function(spec) {
  if (methods::.hasSlot(spec, "classifier")) spec@classifier else
    cyclind_classifier()
}

# Criteria of a leading series; returns a named logical vector.
leading_checks <- function(row, spec) {
  leading_criteria(spec_classifier(spec), row, spec)
}

classify_row <- function(row, spec) {
  bound_lead(classify_candidate(spec_classifier(spec), row, spec), row, spec)
}

# Upper bound on the lead of a leading candidate and on the lag of a
# lagging one (`max_lead` of the specification), applied after any
# classifier: the median lead or the lead of the cross-correlation peak
# beyond it rejects the candidate.
bound_lead <- function(out, row, spec) {
  bound <- spec_max_lead(spec)
  if (!is.finite(bound) || !out$class %in% c("leading", "lagging")) {
    return(out)
  }
  leads <- c(row$median_lead, row$ccf_lag)
  sgn <- if (out$class == "leading") 1 else -1
  if (any(sgn * leads > bound + 1e-8, na.rm = TRUE)) {
    return(list(class = "rejected", reasons = "lead beyond max_lead"))
  }
  out
}

#' @rdname Classifier-class
setMethod("leading_criteria", "CyclindClassifier", function(classifier, row,
                                                            spec) {
  conc_ok <- isTRUE(row$concordance_p < spec@alpha) &&
    isTRUE(row$concordance > row$concordance_expected)
  share <- function(k) if (row$n_ref > 0L) k / row$n_ref else Inf
  c(
    matched = row$n_matched >= 3L,
    ccf = isTRUE(row$ccf_lag >= spec@min_lead) && isTRUE(row$ccf_r > 0),
    lead = isTRUE(row$median_lead >= spec@min_median_lead),
    consistency = isTRUE(row$pct_led >= spec@min_consistency),
    missed = share(row$missed) <= spec@max_missed,
    extra = share(row$extra) <= spec@max_extra,
    concordance = conc_ok,
    granger = isTRUE(row$granger_p < spec@alpha)
  )
})

#' @rdname Classifier-class
setMethod("classify_candidate", "CyclindClassifier", function(classifier, row,
                                                              spec) {
  chk <- leading_criteria(classifier, row, spec)
  base_ok <- chk[["matched"]] && chk[["missed"]] && chk[["extra"]] &&
    chk[["concordance"]]
  cls <- if (all(chk)) {
    "leading"
  } else if (base_ok && isTRUE(abs(row$ccf_lag) <= spec@coincident_band)) {
    "coincident"
  } else if (base_ok && isTRUE(row$ccf_lag <= -spec@min_lead)) {
    "lagging"
  } else {
    "rejected"
  }
  reasons <- if (cls == "leading") {
    ""
  } else {
    paste(names(chk)[!chk], collapse = ", ")
  }
  list(class = cls, reasons = reasons)
})

# OECD thresholds in periods of the data.
oecd_band <- function(classifier, spec) {
  c(coincident = classifier@coincident, long = classifier@long) *
    spec@freq / 12
}

# OECD criteria of cyclical conformity and missing or extra cycles
# (Gyomai and Guidetti 2012, p. 8); none for classifiers without them.
conformity_checks <- function(classifier, row, spec) {
  if (!oecd_conformity(classifier)) return(logical(0))
  share <- function(k) if (row$n_ref > 0L) k / row$n_ref else Inf
  c(ccf = isTRUE(row$ccf_r > 0),
    missed = share(row$missed) <= spec@max_missed,
    extra = share(row$extra) <= spec@max_extra,
    concordance = isTRUE(row$concordance_p < spec@alpha) &&
      isTRUE(row$concordance > row$concordance_expected))
}

#' @rdname Classifier-class
setMethod("leading_criteria", "OecdClassifier", function(classifier, row,
                                                         spec) {
  band <- oecd_band(classifier, spec)
  c(matched = isTRUE(row$n_matched >= classifier@min_matched),
    lead = isTRUE(row$median_lead >= band[["coincident"]]),
    if (oecd_peak_lead(classifier)) {
      c(peak = oecd_peak_fit(classifier, row, spec))
    },
    conformity_checks(classifier, row, spec))
})

# Lead of the cross-correlation peak of a composite validated as leading:
# at least the coincident band, after the desired outcome of a CLI "mean,
# median and peak lead above or equal to 2 months" (Fulop and Gyomai 2012,
# p. 5). Only in the criteria of a leading composite (cli_validate(), the
# selection loop and the scorecard), not in the classification of the
# candidates: the OECD keeps components whose peak is at lag 0 (consumer
# confidence and tourism in the CLI of Indonesia). TRUE when the classifier
# has no peak-lead check.
oecd_peak_fit <- function(classifier, row, spec) {
  if (!oecd_peak_lead(classifier)) return(TRUE)
  band <- oecd_band(classifier, spec)[["coincident"]]
  isTRUE(row$ccf_lag >= band - 1e-8)
}

#' @rdname Classifier-class
setMethod("classify_candidate", "OecdClassifier", function(classifier, row,
                                                           spec) {
  band <- oecd_band(classifier, spec)
  lead <- row$median_lead
  if (!isTRUE(row$n_matched >= classifier@min_matched) || is.na(lead)) {
    return(list(class = "rejected", reasons = "matched"))
  }
  conf <- conformity_checks(classifier, row, spec)
  if (!all(conf)) {
    return(list(class = "rejected",
                reasons = paste(names(conf)[!conf], collapse = ", ")))
  }
  if (lead >= band[["coincident"]]) {
    reasons <- if (lead > band[["long"]]) {
      sprintf("longer lead (over %s months)", classifier@long)
    } else {
      ""
    }
    return(list(class = "leading", reasons = reasons))
  }
  if (lead <= -band[["coincident"]]) {
    return(list(class = "lagging", reasons = "lead"))
  }
  # a coincident series also moves with the reference over the whole cycle:
  # its cross-correlation peak lies in the same band as its median lead
  if (!oecd_ccf_coincident(classifier, row, spec)) {
    return(list(class = "rejected", reasons = "ccf lag"))
  }
  list(class = "coincident", reasons = "lead")
})

# Cross-correlation condition of an OECD coincident series: with the
# conformity criteria, a positive peak strictly inside the coincident band
# (at lag 0 for quarterly data); TRUE without them (the median-lead table).
oecd_ccf_coincident <- function(classifier, row, spec) {
  if (!oecd_conformity(classifier)) return(TRUE)
  band <- oecd_band(classifier, spec)[["coincident"]]
  isTRUE(in_timing_band(classifier, row$ccf_lag, band)) &&
    isTRUE(row$ccf_r > 0)
}

# Cross-check of the OECD documents: the lead of the cross-correlation peak
# "should not be too different from the median lead" (GAA17 p. 286; GG12
# p. 8). The tolerance, in months, is a choice of cyclind.
oecd_ccf_fit <- function(classifier, row, spec) {
  tolerance <- classifier@ccf_tolerance * spec@freq / 12
  isTRUE(abs(row$ccf_lag - row$median_lead) <= tolerance + 1e-8)
}

#' @rdname Classifier-class
setMethod("leading_criteria", "OecdDocumentClassifier",
          function(classifier, row, spec) {
  c(callNextMethod(), ccf_fit = oecd_ccf_fit(classifier, row, spec))
})

#' @rdname Classifier-class
setMethod("classify_candidate", "OecdDocumentClassifier",
          function(classifier, row, spec) {
  out <- callNextMethod()
  if (out$class == "rejected" || oecd_ccf_fit(classifier, row, spec)) {
    return(out)
  }
  list(class = "rejected", reasons = "ccf lag")
})

# Where the direction came from; assessments made before 0.6.0 have none.
sign_sources <- function(tab) {
  if ("sign_source" %in% names(tab)) tab$sign_source else
    rep("data", nrow(tab))
}

# Signs declared in `meta$sign` (NA where the data decide), by candidate;
# candidate sets saved before 0.6.0 have no sign column.
declared_signs <- function(candidates) {
  nms <- candidate_names(candidates)
  meta <- candidates@meta
  s <- if ("sign" %in% names(meta)) {
    as.numeric(meta$sign[match(nms, meta$name)])
  } else {
    rep(NA_real_, length(nms))
  }
  stats::setNames(as.list(s), nms)
}

is_inverted <- function(cs) {
  sum(cs@steps == "inverted (counter-cyclical)") %% 2L == 1L
}

invert_cycle <- function(cs) {
  cs@cycle <- -cs@cycle
  cs@normalised <- -cs@normalised
  cs@steps <- c(cs@steps, "inverted (counter-cyclical)")
  cs
}

#' Classify candidates as leading, coincident, lagging or rejected
#'
#' For every candidate the function pairs its turning points with those of
#' the reference series and computes: the number of reference turning points
#' it can be compared with, matched, missed and extra turning points; the
#' median, mean and standard deviation of the lead; the share of reference
#' turning points it leads; the lag and value of the peak cross-correlation;
#' the concordance index at the median lead with a fixed-b test (see
#' [concordance()]); and the p-value of a Toda-Yamamoto test that the
#' candidate Granger-causes the reference.
#'
#' Countercyclical candidates are inverted first. The direction is the
#' `sign` given in the metadata of [cli_candidates()] (the OECD sets it from
#' the economic rationale); where it is missing, it is the sign of the
#' strongest cross-correlation at lags up to a quarter of the average
#' reference cycle. A longer window would let the opposite-phase peak of a
#' regular cycle decide: a series leading 6 months on a 4-year cycle
#' correlates almost as strongly, with opposite sign, at a lag of 18 months.
#' Leads beyond a quarter of the cycle cannot be told apart from inversion by
#' the data, so declare the sign for such series. When no sign can be read
#' the series is not inverted. The column `sign_source` records where the
#' direction came from: `"meta"`, `"data"` or `"none"` (not readable).
#' `inverted` means inverted relative to the original series, also when the
#' cycles passed in were inverted already. The lead of the cross-correlation
#' is then the peak of the oriented correlation within half a reference
#' cycle (and `ccf_lag_max`), since the same phase recurs a cycle later.
#'
#' The rule is the [Classifier-class] of the specification. With the default
#' [cyclind_classifier()], a candidate is **leading** when it has at least
#' three matched turning
#' points, its cross-correlation with the reference peaks with a positive sign
#' at a lead of at least `min_lead`, its median lead at turning points is at
#' least `min_median_lead`, it leads at least `min_consistency` of the
#' reference turning points, missed and extra turning points are at most
#' `max_missed` and `max_extra` of the reference turning points, its
#' concordance is significantly above the value under independence, and it
#' Granger-causes the reference at level `alpha`. The Granger criterion was
#' added after the Monte Carlo calibration showed it cuts false "leading"
#' labels of pure-noise series by a factor of about ten at almost no loss of
#' power. On cycles from a two-sided filter the Toda-Yamamoto test is itself
#' somewhat liberal (about 8 to 10 percent rejections of independent series
#' at the 5 percent level), so it is one criterion among several, not a test
#' to read alone. **Coincident** and **lagging** series pass the matching,
#' missed, extra and concordance criteria with a cross-correlation peak within
#' `coincident_band` or at a lag of at least `min_lead`. All others are
#' **rejected**; the `reasons` column lists the leading criteria they failed.
#'
#' With [oecd_classifier()] the class follows the OECD table of median leads
#' at turning points (coincident within +/- 2 months, lagging at -2 months
#' or less; Gyomai and Guidetti 2012, p. 9), after the conformity thresholds
#' of cyclind (`rule = "cyclind"`, the default) or with only the cross-check
#' of the lag of the cross-correlation peak written in the OECD documents
#' (`rule = "document"`); see [Classifier-class].
#'
#' The lead of the cross-correlation peak is the primary lead measure because
#' the Monte Carlo calibration of the package showed that median leads at
#' turning points shrink towards zero as idiosyncratic noise grows, while the
#' cross-correlation lead stays unbiased (see `vignette("cyclind")`).
#'
#' A reference cycle without turning points, for example a short sample or
#' a growth rate cycle that the dater leaves flat, stops with an error of
#' class `cyclind_error_reference_turning_points`. A reference with fewer
#' turning points than the classifier needs is assessed; every candidate is
#' then rejected, with `matched` among the reasons. A candidate whose span
#' contains none of the reference turning points is rejected the same way.
#'
#' @param candidates A [CandidateSet-class].
#' @param spec A [CliSpec-class].
#' @param cycles Optional output of [cli_cycles()] to avoid recomputation.
#' @param reference_tp Optional chronology of reference turning points fixed
#'   by an expert, which replaces the dating algorithm for the reference: a
#'   [TurningPoints-class] (for example from [edit_turning_points()]) or a
#'   data frame with `period` (or `time`) and `type`. See [expert_dater()]
#'   and the OECD practice there (Gyomai, Ahmad and Astolfi 2017, p. 285).
#' @return A [LeadAssessment-class].
#' @references
#' Atabek, A., Coşar, E. E. and Şahinöz, S. (2005). A new composite leading
#' indicator for Turkish economic activity. *Emerging Markets Finance and
#' Trade*, 41(1), 45--64.
#'
#' Toda, H. Y. and Yamamoto, T. (1995). Statistical inference in vector
#' autoregressions with possibly integrated processes. *Journal of
#' Econometrics*, 66(1--2), 225--250.
#' @examples
#' sim <- simulate_cycles(seed = 1)
#' meta <- data.frame(name = colnames(sim)[-1], rationale = "early_stage")
#' cand <- cli_candidates(sim, "reference", meta = meta)
#' a <- cli_assess(cand, cli_spec(freq = 12))
#' a
#' leaders(a)
#' @export
cli_assess <- function(candidates, spec, cycles = NULL, reference_tp = NULL) {
  check_inputs(candidates, spec)
  spec <- expert_reference_spec(spec, reference_tp, candidates)
  if (is.null(cycles)) cycles <- cli_cycles(candidates, spec)
  candidates <- drop_excluded(candidates, cycles)
  lost <- setdiff(c(candidates@reference, candidate_names(candidates)),
                  names(cycles))
  if (length(lost) > 0L) {
    cyclind_abort(sprintf("`cycles` has no cycle for: %s.",
                          paste(lost, collapse = ", ")),
                  "cyclind_error_argument")
  }
  ref_cs <- cycles[[candidates@reference]]
  ref_tp <- date_turning_points(spec@dater, ref_cs@normalised,
                                name = ref_cs@name)
  check_reference_turning_points(ref_tp)
  rows <- list()
  matches <- list()
  inverted <- character(0)
  declared <- declared_signs(candidates)
  k_sign <- sign_lag_max(ref_tp, spec)
  ref_v <- as.numeric(ref_cs@normalised)
  for (nm in candidate_names(candidates)) {
    cs <- cycles[[nm]]
    s <- declared[[nm]]
    source <- "meta"
    if (!is.na(s) && is_inverted(cs)) {
      # cycles that are already inverted (e.g. cycles(res)) keep their
      # orientation when it is the declared one
      s <- -s
    }
    if (is.na(s)) {
      source <- "data"
      cc <- cross_correlation(as.numeric(cs@normalised), ref_v,
                              spec@ccf_lag_max, min_overlap(spec@freq))
      s <- orient_sign(cc$all, cc$lags, k_sign)
      if (is.na(s)) source <- "none"
    }
    is_inv <- isTRUE(s < 0)
    if (is_inv) cs <- invert_cycle(cs)
    if (is_inverted(cs)) inverted <- c(inverted, nm)
    is_inv <- is_inverted(cs)
    tp <- date_turning_points(spec@dater, cs@normalised, name = nm)
    res <- assess_pair(ref_cs, ref_tp, cs, tp, spec)
    cls <- classify_row(res$row, spec)
    res$row$inverted <- is_inv
    res$row$sign_source <- source
    res$row$class <- cls$class
    res$row$reasons <- cls$reasons
    rows[[nm]] <- res$row
    matches[[nm]] <- res$pairs
  }
  tab <- do.call(rbind, rows)
  warn_short_tests(tab, spec)
  meta <- candidates@meta
  tab$rationale <- meta$rationale[match(tab$name, meta$name)]
  first <- c("name", "class", "rationale", "inverted", "sign_source")
  tab <- tab[, c(first, setdiff(names(tab), c(first, "reasons")), "reasons")]
  rownames(tab) <- NULL
  new("LeadAssessment", table = tab, matches = matches, inverted = inverted)
}
