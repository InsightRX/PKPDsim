test_that("steady state helpers return input unchanged when no steady state regimen", {
  reg <- new_regimen(amt = 100, n = 2, interval = 12, type = "bolus")
  expect_equal(get_ss_duration(reg), 0)
  expect_identical(prepend_ss_regimen(reg), reg)
})

test_that("steady state doses are prepended to regimen", {
  reg <- new_regimen(
    amt = 100, n = 2, interval = 12, type = "bolus", ss = TRUE, n_ss = 3
  )
  expect_equal(get_ss_duration(reg), 36)
  expect_equal(prepend_ss_regimen(reg)$dose_times, c(0, 12, 24, 36, 48))
})

test_that("add_duplicate_doses adds doses to duplicate compartments", {
  reg <- new_regimen(amt = 100, n = 2, interval = 12, type = "oral")
  ode <- structure(list(), dose = list(cmt = 1))
  expect_identical(add_duplicate_doses(reg, ode), reg)

  ode <- structure(list(), dose = list(cmt = 1, duplicate = 2))
  res <- add_duplicate_doses(reg, ode)
  expect_equal(res$dose_times, c(0, 0, 12, 12))
  expect_equal(res$dose_amts, rep(100, 4))
  expect_equal(sort(res$cmt), c(1, 1, 2, 2))
})

test_that("shift_covariates shifts times for all covariates", {
  covs <- list(
    WT = new_covariate(c(70, 80), times = c(0, 24)),
    CRCL = new_covariate(c(5, 6), times = c(0, 12), implementation = "locf")
  )
  res <- shift_covariates(covs, t_init = 4, t_ss = 48)
  # new_covariate() ensures there is always a value at t = 0
  expect_equal(res$WT$times, c(0, 52, 76))
  expect_equal(res$CRCL$times, c(0, 52, 64))
  expect_equal(res$CRCL$implementation[1], "locf")
  expect_null(shift_covariates(NULL, 4, 48))
})

test_that("add_kappa_parameters only adds missing kappa parameters", {
  ode <- structure(list(), parameters = c("kappa_CL_1", "kappa_CL_2", "CL"))
  expect_message(
    res <- add_kappa_parameters(list(CL = 5, kappa_CL_1 = 0.1), ode, verbose = TRUE),
    "setting to 0"
  )
  expect_equal(res, list(CL = 5, kappa_CL_1 = 0.1, kappa_CL_2 = 0))

  ode <- structure(list(), parameters = c("CL", "V"))
  expect_silent(res <- add_kappa_parameters(list(CL = 5), ode, verbose = TRUE))
  expect_equal(res, list(CL = 5))
})

test_that("check_iov_bins checks number of bins", {
  ode1 <- structure(list(), iov = list(n_bins = 1))
  ode3 <- structure(list(), iov = list(n_bins = 3))
  expect_silent(check_iov_bins(c(0, 24), list()))
  expect_silent(check_iov_bins(NULL, ode1))
  expect_error(check_iov_bins(c(0, 24), ode1), "No IOV implemented")
  expect_silent(check_iov_bins(c(0, 24, 48, 72), ode3))
  expect_error(check_iov_bins(c(0, 24, 48, 72, 96), ode3), "is lower than")
  expect_warning(check_iov_bins(c(0, 24), ode3), "is higher than")
  expect_warning(check_iov_bins(NULL, ode3), "is higher than")
})

test_that("check_sim_model requires a usable model", {
  expect_error(check_sim_model(NULL, NULL), "should be provided to")
  expect_error(check_sim_model(function(x) x, NULL), "Non-C\\+\\+ functions")
  expect_silent(check_sim_model(NULL, "1cmt_iv_bolus"))
  expect_silent(check_sim_model(mod_1cmt_iv, NULL))
})

test_that("check_required_args throws error when arguments missing", {
  expect_error(check_required_args(NULL, NULL, list()), "Please specify 'parameters'")
  expect_error(check_required_args(list(CL = 5), NULL, NULL), "Please specify a regimen")
  expect_silent(check_required_args(list(CL = 5), NULL, list()))
  expect_silent(check_required_args(NULL, list(list(CL = 5)), list()))
})

test_that("parse_covariates converts numeric values and checks input", {
  expect_null(parse_covariates(NULL))
  wt <- new_covariate(70)
  res <- parse_covariates(list(WT = wt, AGE = 50))
  expect_identical(res$WT, wt)
  expect_s3_class(res$AGE, "covariate")
  expect_equal(res$AGE$value, 50)
  expect_error(parse_covariates(c(WT = 70)), "specified as a list")
  expect_error(
    parse_covariates(list(WT = 70), data.frame(WT = 70)),
    "Both `covariates` and `covariates_table`"
  )
})

test_that("population tables are converted to lists", {
  expect_null(parse_parameters_table(NULL))
  expect_null(parse_covariates_table(NULL))
  expect_error(parse_parameters_table(1), "misspecified")
  expect_error(parse_covariates_table(1), "misspecified")

  pars <- parse_parameters_table(data.frame(CL = c(5, 6), V = c(50, 60)))
  expect_equal(length(pars), 2)
  expect_equal(pars[[2]]$CL, 6)
  expect_identical(parse_parameters_table(pars), pars)

  covs <- parse_covariates_table(
    data.frame(id = 1:2, WT = c(50, 60)),
    list(WT = "locf")
  )
  expect_equal(length(covs), 2)
  expect_equal(covs[[2]]$WT$value, 60)
  expect_equal(covs[[2]]$WT$implementation, "locf")
})

test_that("missing model parameters and covariates are reported", {
  ode <- structure(
    list(),
    parameters = c("CL", "V"), covariates = c("WT", "AGE"), size = 1
  )
  expect_silent(check_model_parameters(ode, list(CL = 5, V = 50)))
  expect_error(check_model_parameters(ode, list(CL = 5)), "Missing: \n  V$")
  expect_error(check_model_parameters(ode, list(X = 5)), "Missing: \n  CL, V$")

  expect_silent(check_model_covariates(ode, list(WT = 1, AGE = 2)))
  expect_error(check_model_covariates(ode, list(WT = 1)), "Missing: \n  AGE$")
  expect_error(check_model_covariates(ode, list(X = 1)), "Missing: \n  WT, AGE$")
  expect_error(check_model_covariates(ode, NULL), "Missing: \n  WT, AGE$")
  expect_silent(check_model_covariates(list(), NULL))
})

test_that("get_mixture returns definition and checks group length", {
  expect_null(get_mixture(list()))
  ode <- structure(
    list(),
    mixture = list(CL = list(values = c(5, 15), probability = 0.3))
  )
  res <- get_mixture(ode, mixture_group = 1)
  expect_equal(res$parameter, "CL")
  expect_equal(res$values, c(5, 15))
  expect_message(get_mixture(ode, verbose = TRUE), "No `mixture_group` supplied")
  expect_error(get_mixture(ode, 1, parameters_table = list(1, 2)), "`parameters_table`")
  expect_error(get_mixture(ode, 1, covariates_table = list(1, 2)), "`covariates_table`")
})

test_that("sample_etas returns individuals as rows", {
  omega <- triangle_to_full(c(0.1, 0.01, 0.1))
  expect_equal(dim(sample_etas(omega, 1)), c(1, 2))
  expect_equal(dim(sample_etas(omega, 5)), c(5, 2))
  expect_equal(dim(sample_etas(omega, 5, sequence = "halton")), c(5, 2))
})
