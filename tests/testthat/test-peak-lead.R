# The lead of the cross-correlation peak of a composite in the OECD
# classifiers (review of the PKRT study, 2026-12-11). Fulop and Gyomai
# (2012, p. 5) define the desired outcome of a CLI as "mean, median and
# peak lead above or equal to 2 months". Before 0.2.1 the leading criteria
# of the OECD classifiers did not check the lag of the peak, so a composite
# whose peak lagged the reference by 3 months passed as leading. The
# classification of candidates does not use the check: the OECD keeps
# components whose peak is at lag 0.

peak_row <- function(median_lead, ccf_lag) {
  data.frame(name = "x", n_ref = 8, n_matched = 6, missed = 2, extra = 2,
             median_lead = median_lead, mean_lead = median_lead, sd_lead = 1,
             pct_led = 0.7, ccf_lag = ccf_lag, ccf_r = 0.6,
             concordance = 0.8, concordance_expected = 0.5,
             concordance_p = 0.01, granger_p = 0.01)
}

test_that("a leading composite needs a peak lead of the coincident band", {
  for (cl in list(oecd_classifier(), oecd_classifier(rule = "document"))) {
    s <- cli_spec(12, classifier = cl)
    chk <- leading_criteria(cl, peak_row(3, -3), s)
    expect_false(chk[["peak"]])
    expect_false(all(chk))
    expect_true(cyclind:::leading_checks(peak_row(3, 2), s)[["peak"]])
    expect_false(cyclind:::leading_checks(peak_row(3, 1), s)[["peak"]])
    expect_true(leading_criteria(cl, peak_row(3, NA), s)[["peak"]] == FALSE)
  }
})

test_that("the classification of candidates ignores the peak lead", {
  for (cl in list(oecd_classifier(), oecd_classifier(rule = "document"))) {
    s <- cli_spec(12, classifier = cl)
    # consumer confidence in the OECD CLI of Indonesia: median 5, peak 0
    expect_equal(cyclind:::classify_row(peak_row(5, 0), s)$class, "leading")
  }
  s <- cli_spec(12, classifier = oecd_classifier())
  expect_equal(cyclind:::classify_row(peak_row(3, -3), s)$class, "leading")
})

test_that("the peak lead is in quarters for quarterly data", {
  cl <- oecd_classifier()
  sq <- cli_spec(4, classifier = cl)
  expect_true(leading_criteria(cl, peak_row(1, 1), sq)[["peak"]])
  expect_false(leading_criteria(cl, peak_row(1, 0), sq)[["peak"]])
})

test_that("peak_lead = FALSE keeps the rule of 0.2.0", {
  for (cl in list(oecd_classifier(peak_lead = FALSE),
                  oecd_classifier(rule = "document", peak_lead = FALSE))) {
    s <- cli_spec(12, classifier = cl)
    chk <- leading_criteria(cl, peak_row(3, -3), s)
    expect_false("peak" %in% names(chk))
    expect_true(all(chk))
  }
  expect_error(oecd_classifier(peak_lead = NA),
               class = "cyclind_error_argument")
  # classifiers saved before 0.2.1 have no slot and keep the old rule
  old <- oecd_classifier()
  attr(old, "peak_lead") <- NULL
  expect_false("peak" %in% names(leading_criteria(
    old, peak_row(3, -3), cli_spec(12, classifier = old))))
})

test_that("the scorecard reports the peak lead as a criterion", {
  cl <- oecd_classifier()
  s <- cli_spec(12, classifier = cl)
  q <- cyclind:::quality_criteria(cl, peak_row(3, -3), s)
  peak <- q[q$criterion == "cross-correlation lead", ]
  expect_equal(peak$value, -3)
  expect_false(peak$passed)
  expect_equal(peak$threshold, ">= 2")
  expect_output(show(cl), "composite: cross-correlation peak lead >= 2")
  expect_output(show(s), "composite:   also cross-correlation peak lead")
})
