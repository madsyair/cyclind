# An optional upper bound on the lead of a candidate (review of the PKRT
# study, 2026-12-11): no classifier capped the lead, so a series with a
# median lead and a cross-correlation peak of 20 months was leading. The
# OECD keeps leads over 8 months as "longer leading" (GG12 p. 9) and aims
# at 6 to 9 months (GAA17 p. 278), so the bound is the analyst's choice and
# the default `Inf` changes nothing.

lead_row <- function(median_lead, ccf_lag = median_lead) {
  data.frame(name = "x", n_ref = 8, n_matched = 6, missed = 1, extra = 1,
             median_lead = median_lead, mean_lead = median_lead, sd_lead = 1,
             pct_led = 0.9, ccf_lag = ccf_lag, ccf_r = 0.7,
             concordance = 0.8, concordance_expected = 0.5,
             concordance_p = 0.01, granger_p = 0.01)
}

test_that("max_lead rejects leads beyond it, for every classifier", {
  for (cl in list(cyclind_classifier(), oecd_classifier(),
                  oecd_classifier(rule = "document"))) {
    s <- cli_spec(12, classifier = cl, max_lead = 12)
    out <- cyclind:::classify_row(lead_row(20), s)
    expect_equal(out$class, "rejected")
    expect_match(out$reasons, "lead beyond max_lead")
    # the peak alone beyond the bound
    expect_equal(cyclind:::classify_row(lead_row(6, 14), s)$class,
                 "rejected")
    expect_equal(cyclind:::classify_row(lead_row(6), s)$class, "leading")
    expect_equal(cyclind:::classify_row(lead_row(12), s)$class, "leading")
    # the default changes nothing
    s0 <- cli_spec(12, classifier = cl)
    expect_equal(s0@max_lead, Inf)
    expect_equal(cyclind:::classify_row(lead_row(20), s0)$class, "leading")
  }
})

test_that("max_lead bounds the lag of a lagging series", {
  s <- cli_spec(12, classifier = oecd_classifier(), max_lead = 12)
  expect_equal(cyclind:::classify_row(lead_row(-6), s)$class, "lagging")
  out <- cyclind:::classify_row(lead_row(-20), s)
  expect_equal(out$class, "rejected")
  expect_match(out$reasons, "lead beyond max_lead")
  expect_equal(cyclind:::classify_row(lead_row(0), s)$class, "coincident")
})

test_that("max_lead is checked, printed and kept by old specifications", {
  expect_error(cli_spec(max_lead = 0), "max_lead")
  expect_error(cli_spec(min_lead = 3, max_lead = 2), "max_lead")
  expect_error(cli_spec(max_lead = NA), "max_lead")
  expect_equal(oecd_spec(max_lead = 12)@max_lead, 12)
  expect_output(show(cli_spec(max_lead = 12)), "at most 12")
  expect_false(any(grepl("at most Inf", capture.output(show(cli_spec())))))
  s <- update(cli_spec(), max_lead = 9)
  expect_equal(s@max_lead, 9)
  old <- cli_spec()
  attr(old, "max_lead") <- NULL
  expect_equal(cyclind:::spec_max_lead(old), Inf)
  expect_equal(update(old, min_lead = 2)@max_lead, Inf)
})
