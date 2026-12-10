test_that("apply_iiv applies exponential and normal variability", {
  p <- list(CL = 5, V = 50, KA = 1)
  eta <- c(0.1, -0.2)
  expect_equal(
    apply_iiv(p, eta),
    list(CL = 5 * exp(0.1), V = 50 * exp(-0.2), KA = 1)
  )
  expect_equal(
    apply_iiv(p, eta, "normal"),
    list(CL = 5.1, V = 49.8, KA = 1)
  )
  expect_equal(
    apply_iiv(p, eta, c("normal", "exponential")),
    list(CL = 5.1, V = 50 * exp(-0.2), KA = 1)
  )
  expect_warning(apply_iiv(p, eta, rep("normal", 3)), "Length of `omega_type`")
})

test_that("prepare_dose_parameters removes late doses and expands t_inf", {
  p <- list(CL = 5, dose_times = c(0, 12, 24))
  expect_equal(prepare_dose_parameters(p), p)
  expect_equal(prepare_dose_parameters(p, t_max = 12)$dose_times, c(0, 12))
  expect_equal(prepare_dose_parameters(c(p, t_inf = 2))$t_inf, c(2, 2, 2))
})

test_that("set_infusion_rates only changes rates when t_inf is in parameters", {
  design <- data.frame(t = c(0, 1, 2, 12, 13, 14), rate = 0)
  p <- list(dose_times = c(0, 12), dose_amts = c(100, 200))
  expect_equal(set_infusion_rates(design, p), design)

  p$t_inf <- c(2, 1)
  expect_equal(set_infusion_rates(design, p)$rate, c(50, 50, 0, 200, 0, 0))
})

test_that("format_ode_output returns compartments and observations", {
  out <- list(
    time = c(0, 1),
    y = list(c(10, 1), c(8, 2)),
    obs = c(1, 0.8),
    obs_type = c(1, 1)
  )
  ode <- structure(list(), obs = list(cmt = 1, scale = 10))

  res <- as.data.frame(format_ode_output(out, ode, id = 3))
  expect_true(all(c("id", "t", "comp", "y", "obs_type") %in% names(res)))
  expect_equal(unique(res$id), 3)
  expect_equal(as.character(res$comp), rep(c("1", "2", "obs"), each = 2))
  expect_equal(res$y[1:4], c(10, 8, 1, 2))

  res_obs <- format_ode_output(out, ode, id = 3, only_obs = TRUE)
  expect_equal(as.character(res_obs$comp), c("obs", "obs"))
})

test_that("get_output_parameters drops dosing information", {
  expect_equal(
    get_output_parameters(list(CL = 5, dose_times = 1:2, dose_amts = 1:2, rate = 0)),
    list(CL = 5)
  )
})

test_that("add_covariates_to_output interpolates covariates", {
  design <- data.frame(
    t = c(0, 5, 10),
    cov_WT = c(70, 70, 80), cov_t_WT = c(0, 0, 10), gradients_WT = c(1, 1, 0),
    cov_AGE = 50, cov_t_AGE = 0, gradients_AGE = 0
  )
  res <- add_covariates_to_output(
    data.frame(t = c(0, 5, 10), y = 1:3), design, c("WT", "AGE")
  )
  expect_equal(res$WT, c(70, 75, 80))
  expect_equal(res$AGE, c(50, 50, 50))
  expect_equal(res$y, 1:3)
})

test_that("infusion rates from one individual are not used for later individuals", {
  local_mocked_bindings(
    sample_etas = function(...) matrix(c(log(8), 0), ncol = 1)
  )
  args <- list(
    ode = mod_1cmt_iv,
    parameters = list(t_inf = 1, CL = 5, V = 50),
    regimen = new_regimen(amt = 100, times = 1, type = "infusion", t_inf = 2),
    t_obs = c(2, 4, 6, 10),
    only_obs = TRUE
  )
  ref <- do.call(sim, args) # t_inf = 1 for the only individual
  res <- do.call(sim, c(args, list(omega = 1, n_ind = 2))) # t_inf = 8 and 1
  expect_equal(res$y[res$id == 2], ref$y)
})
