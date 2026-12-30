# Regression tests for the two bugs fixed in 1.8.1

test_that("exploratory routines accept maximum likelihood estimators", {
  skip_on_cran()
  data(Data_Expectativas, package = "OptimalFactor")
  for (est in c("MLR", "ML")) {
    r <- suppressWarnings(efa_boosting(
      Data_Expectativas, "EAF", n_factors = 2, verbose = FALSE,
      model_config = list(estimator = est),
      performance = list(emit_progress = FALSE)))
    b <- r$bondades_original[2, ]
    fit <- r$specifications[[2]]
    expect_length(lavaan::lavInspect(fit, "ordered"), 0L)
    suf <- if (est == "MLR") ".scaled" else ""
    fm  <- lavaan::fitMeasures(fit)
    expect_equal(b$cfi.scaled, round(fm[[paste0("cfi", suf)]], 3))
    expect_equal(b$rmsea.scaled, round(fm[[paste0("rmsea", suf)]], 3))
  }
})

test_that("ordinal estimators keep treating the items as ordinal", {
  expect_true(all(vapply(c("WLSMV", "ULSMV", "DWLS", "wlsmv"), .of_is_ordinal, NA)))
  expect_false(any(vapply(c("ML", "MLR", "mlr", "MLM", "GLS"), .of_is_ordinal, NA)))
})

test_that("efa_optimizer() fills in missing thresholds and model settings", {
  skip_on_cran()
  data(Data_Expectativas, package = "OptimalFactor")
  part <- suppressWarnings(efa_optimizer(
    Data_Expectativas, "EAF", n_factors = 2, verbose = FALSE,
    thresholds = list(loading = 0.30), model_config = list(estimator = "MLR")))
  full <- suppressWarnings(efa_optimizer(
    Data_Expectativas, "EAF", n_factors = 2, verbose = FALSE,
    model_config = list(estimator = "MLR", rotation = "oblimin")))
  expect_identical(part$removed_items, full$removed_items)
  expect_equal(part$final_structure, full$final_structure)
  expect_equal(part$config_used$thresholds$heywood_tol, 1e-6)
})
