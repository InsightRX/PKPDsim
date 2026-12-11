# Tests for the `covariates_table` and `covariates_implementation` arguments
# to `sim()`. Uses `oral_1cmt_allometric` from setup.R, in which CL scales
# with covariate WT. That model has no `obs` specification, so the default
# observation is the depot compartment, which does not depend on WT. Tests
# therefore look at the central compartment (`comp == "2"`) instead.

ct_par <- list(KA = 0.5, CL = 5, V = 50)
ct_reg <- new_regimen(amt = 100, n = 3, interval = 12, type = "oral")
ct_t_obs <- c(2, 6, 12, 18, 30)

central <- function(res) {
  res <- res[res$comp == "2", ]
  rownames(res) <- NULL
  res
}

sim_table <- function(...) {
  central(suppressMessages(sim_ode(
    ode = oral_1cmt_allometric,
    regimen = ct_reg,
    t_obs = ct_t_obs,
    ...
  )))
}

sim_single_ind <- function(covariates, parameters = ct_par) {
  central(sim_ode(
    ode = oral_1cmt_allometric,
    parameters = parameters,
    covariates = covariates,
    regimen = ct_reg,
    t_obs = ct_t_obs
  ))
}

test_that("covariates_table as data.frame applies covariates per individual", {
  cov_table <- data.frame(id = c(1, 2, 3), WT = c(40, 70, 120))
  expect_message(
    sim_ode(
      ode = oral_1cmt_allometric,
      parameters = ct_par,
      covariates_table = cov_table,
      regimen = ct_reg,
      t_obs = ct_t_obs
    ),
    "Simulating 3 individuals"
  )
  res <- sim_table(
    parameters = ct_par,
    covariates_table = cov_table,
    output_include = list(covariates = TRUE)
  )
  expect_equal(res$id, rep(1:3, each = length(ct_t_obs)))
  expect_equal(res$WT, rep(cov_table$WT, each = length(ct_t_obs)))
  for (i in 1:3) {
    ref <- sim_single_ind(list(WT = new_covariate(cov_table$WT[i])))
    expect_equal(res$y[res$id == i], ref$y)
  }
  # sanity check: covariate actually affects the simulated concentrations
  expect_false(isTRUE(all.equal(res$y[res$id == 1], res$y[res$id == 3])))
})

test_that("covariates_table overrides n_ind", {
  res <- sim_table(
    parameters = ct_par,
    covariates_table = data.frame(id = c(1, 2), WT = c(40, 120)),
    n_ind = 10
  )
  expect_equal(length(unique(res$id)), 2)
})

test_that("covariates_table as data.table or list of covariate lists gives same result", {
  cov_table <- data.frame(id = c(1, 2), WT = c(40, 120))
  cov_list <- list(
    list(WT = new_covariate(40)),
    list(WT = new_covariate(120))
  )
  res_df <- sim_table(parameters = ct_par, covariates_table = cov_table)
  res_dt <- sim_table(
    parameters = ct_par,
    covariates_table = data.table::as.data.table(cov_table)
  )
  res_list <- sim_table(parameters = ct_par, covariates_table = cov_list)
  expect_equal(res_dt, res_df)
  expect_equal(res_list, res_df)
})

test_that("covariates_table handles time-varying covariates", {
  cov_table <- data.frame(
    id = c(1, 2, 2),
    WT = c(50, 60, 90),
    t = c(0, 0, 12)
  )
  res <- sim_table(parameters = ct_par, covariates_table = cov_table)
  ref1 <- sim_single_ind(list(WT = new_covariate(50)))
  ref2 <- sim_single_ind(
    list(WT = new_covariate(value = c(60, 90), times = c(0, 12)))
  )
  expect_equal(res$y[res$id == 1], ref1$y)
  expect_equal(res$y[res$id == 2], ref2$y)
})

test_that("covariates_table accepts NONMEM-style ID/TIME columns", {
  cov_table <- data.frame(
    id = c(1, 2, 2),
    WT = c(50, 60, 90),
    t = c(0, 0, 12)
  )
  cov_table_nm <- data.frame(
    ID = c(1, 2, 2),
    WT = c(50, 60, 90),
    TIME = c(0, 0, 12)
  )
  res <- sim_table(parameters = ct_par, covariates_table = cov_table)
  res_nm <- sim_table(parameters = ct_par, covariates_table = cov_table_nm)
  expect_equal(res_nm, res)
})

test_that("covariates_implementation is respected for covariates_table", {
  cov_table <- data.frame(
    id = c(1, 1),
    WT = c(60, 90),
    t = c(0, 12)
  )
  res_interp <- sim_table(
    parameters = ct_par,
    covariates_table = cov_table,
    output_include = list(covariates = TRUE)
  )
  res_locf <- sim_table(
    parameters = ct_par,
    covariates_table = cov_table,
    covariates_implementation = list(WT = "locf"),
    output_include = list(covariates = TRUE)
  )
  # default is interpolation, so WT halfway (t = 6) is in between
  expect_equal(res_interp$WT[res_interp$t == 6], 75)
  expect_equal(res_locf$WT[res_locf$t == 6], 60)
  # after last covariate time, both carry forward the last value
  expect_equal(res_interp$WT[res_interp$t == 18], 90)
  expect_equal(res_locf$WT[res_locf$t == 18], 90)

  ref_interp <- sim_single_ind(list(
    WT = new_covariate(value = c(60, 90), times = c(0, 12))
  ))
  ref_locf <- sim_single_ind(list(
    WT = new_covariate(
      value = c(60, 90), times = c(0, 12), implementation = "locf"
    )
  ))
  expect_equal(res_interp$y, ref_interp$y)
  expect_equal(res_locf$y, ref_locf$y)
  expect_false(isTRUE(all.equal(res_interp$y, res_locf$y)))
})

test_that("covariates_implementation only applies to covariates listed", {
  cov_table <- data.frame(
    id = c(1, 1),
    WT = c(60, 90),
    t = c(0, 12)
  )
  res_default <- sim_table(parameters = ct_par, covariates_table = cov_table)
  res_other <- sim_table(
    parameters = ct_par,
    covariates_table = cov_table,
    covariates_implementation = list(CRCL = "locf")
  )
  expect_equal(res_other, res_default)
})

test_that("covariates_implementation is ignored when covariates_table is not used", {
  covs <- list(WT = new_covariate(value = c(60, 90), times = c(0, 12)))
  res <- central(sim_ode(
    ode = oral_1cmt_allometric,
    parameters = ct_par,
    covariates = covs,
    covariates_implementation = list(WT = "locf"),
    regimen = ct_reg,
    t_obs = ct_t_obs
  ))
  expect_equal(res, sim_single_ind(covs))
})

test_that("covariates_table can be combined with parameters_table", {
  res <- sim_table(
    parameters_table = data.frame(KA = 0.5, CL = c(5, 10), V = 50),
    covariates_table = data.frame(id = c(1, 2), WT = c(70, 140))
  )
  ref1 <- sim_single_ind(list(WT = new_covariate(70)))
  ref2 <- sim_single_ind(
    list(WT = new_covariate(140)),
    parameters = list(KA = 0.5, CL = 10, V = 50)
  )
  expect_equal(res$y[res$id == 1], ref1$y)
  expect_equal(res$y[res$id == 2], ref2$y)
})

test_that("covariates_table errors when combined with covariates", {
  expect_error(
    sim_ode(
      ode = oral_1cmt_allometric,
      parameters = ct_par,
      covariates = list(WT = new_covariate(70)),
      covariates_table = data.frame(id = 1, WT = 70),
      regimen = ct_reg,
      t_obs = ct_t_obs
    ),
    "Both `covariates` and `covariates_table` are specified"
  )
})

test_that("covariates_table errors when misspecified", {
  expect_error(
    sim_ode(
      ode = oral_1cmt_allometric,
      parameters = ct_par,
      covariates_table = "WT",
      regimen = ct_reg,
      t_obs = ct_t_obs
    ),
    "`covariates_table` seems to be misspecified"
  )
})

test_that("covariates_table errors when required covariate is missing", {
  expect_error(
    sim_table(
      parameters = ct_par,
      covariates_table = data.frame(id = c(1, 2), CRCL = c(4, 5))
    ),
    "Not all covariates for this model have been specified"
  )
})

test_that("covariates_table errors with multiple regimens", {
  regs <- structure(list(ct_reg, ct_reg), class = "regimen_multiple")
  expect_error(
    suppressMessages(sim_ode(
      ode = oral_1cmt_allometric,
      parameters = ct_par,
      covariates_table = data.frame(id = c(1, 2), WT = c(40, 120)),
      regimen = regs,
      t_obs = ct_t_obs
    )),
    "can't simulate multiple regimens for a population"
  )
})
