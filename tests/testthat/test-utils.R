test_that("vocabularies match the ones the pipeline loops over", {
  expect_setequal(get_all_exp_class(), c("flood", "drought", "precipitation", "temperature"))
  expect_setequal(get_all_out_class(), c("occurrence", "incidence"))
  expect_setequal(
    get_all_effects(),
    c("corr", "diff", "ratio", "direction_positive", "direction_negative")
  )
})

test_that("Fisher z transform and its inverse round-trip", {
  r <- c(-0.95, -0.5, 0, 0.3, 0.9)
  expect_equal(inv_z_transform(z_transform(r)), r)
  expect_equal(z_transform(0.5), atanh(0.5))
  expect_equal(inv_z_transform(1), tanh(1))
})

test_that("Stan file names follow stan_<kind>_effect-..._strat-<s>-<l>.rds", {
  opt <- list(
    effect = "direction_positive", exp_class = "precipitation",
    out_class = "incidence", stratification = "continent", level = "Africa"
  )
  stem <- "effect-direction_positive_exp-precipitation_out-incidence_strat-continent-Africa.rds"
  # The builders print the file name; capture.output keeps the test log quiet.
  capture.output({
    f_data <- make_stan_data_filename(outdir = "out/", opt = opt)
    f_fit <- make_stan_fit_filename(outdir = "out/", opt = opt)
    f_gq <- make_stan_genquant_filename(outdir = "out/", opt = opt)
  })
  expect_equal(as.character(f_data), paste0("out/stan_data_", stem))
  expect_equal(as.character(f_fit), paste0("out/stan_fit_", stem))
  expect_equal(as.character(f_gq), paste0("out/stan_genquant_", stem))
})
