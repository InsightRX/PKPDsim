# Tests for the `omega_type` argument to `sim()`, which determines how
# between-subject variability (ETAs) is applied to parameters:
#   exponential: PAR = TVPAR * exp(ETA)
#   normal:      PAR = TVPAR + ETA

ot_par <- list(CL = 5, V = 50)
ot_omega <- c(0.1, 0.05, 0.1)
ot_reg <- new_regimen(amt = 100, times = 0, type = "bolus")

sim_omega_type <- function(omega_type, n_ind = 5, ...) {
  sim_ode(
    ode = mod_1cmt_iv,
    parameters = ot_par,
    omega = ot_omega,
    omega_type = omega_type,
    n_ind = n_ind,
    seed = 12345,
    regimen = ot_reg,
    t_obs = c(1, 5),
    only_obs = TRUE,
    output_include = list(parameters = TRUE),
    ...
  )
}

get_ind_pars <- function(res) {
  res[!duplicated(res$id), c("id", "CL", "V")]
}

test_that("omega_type defaults to exponential", {
  res_default <- sim_ode(
    ode = mod_1cmt_iv,
    parameters = ot_par,
    omega = ot_omega,
    n_ind = 5,
    seed = 12345,
    regimen = ot_reg,
    t_obs = c(1, 5),
    only_obs = TRUE,
    output_include = list(parameters = TRUE)
  )
  expect_equal(res_default, sim_omega_type("exponential"))
})

test_that("exponential and normal omega_type apply same ETAs differently", {
  pars_exp <- get_ind_pars(sim_omega_type("exponential"))
  pars_norm <- get_ind_pars(sim_omega_type("normal"))
  expect_equal(nrow(pars_exp), 5)
  # With the same seed, the same ETAs are drawn, so:
  #   log(PAR_exp / TVPAR) == PAR_norm - TVPAR
  expect_equal(log(pars_exp$CL / ot_par$CL), pars_norm$CL - ot_par$CL)
  expect_equal(log(pars_exp$V / ot_par$V), pars_norm$V - ot_par$V)
  # parameters actually vary between individuals
  expect_gt(stats::sd(pars_exp$CL), 0)
  expect_gt(stats::sd(pars_norm$V), 0)
})

test_that("simulated concentrations reflect individual parameters", {
  for (type in c("exponential", "normal")) {
    res <- sim_omega_type(type)
    expected <- (100 / res$V) * exp(-(res$CL / res$V) * res$t)
    expect_equal(res$y, expected, tolerance = 1e-5)
  }
})

test_that("omega_type can be specified per parameter", {
  pars_exp <- get_ind_pars(sim_omega_type("exponential"))
  pars_norm <- get_ind_pars(sim_omega_type("normal"))
  pars_mixed <- get_ind_pars(sim_omega_type(c("exponential", "normal")))
  pars_mixed2 <- get_ind_pars(sim_omega_type(c("normal", "exponential")))
  expect_equal(pars_mixed$CL, pars_exp$CL)
  expect_equal(pars_mixed$V, pars_norm$V)
  expect_equal(pars_mixed2$CL, pars_norm$CL)
  expect_equal(pars_mixed2$V, pars_exp$V)
})

test_that("omega_type is applied to a single individual", {
  pars_exp <- get_ind_pars(sim_omega_type("exponential", n_ind = 1))
  pars_norm <- get_ind_pars(sim_omega_type("normal", n_ind = 1))
  expect_equal(nrow(pars_exp), 1)
  expect_equal(log(pars_exp$CL / ot_par$CL), pars_norm$CL - ot_par$CL)
})

test_that("omega_type warns if length does not match number of omegas", {
  expect_warning(
    sim_omega_type(c("exponential", "normal", "normal"), n_ind = 1),
    "Length of `omega_type` vector is not equal"
  )
})

test_that("omega_type has no effect without omega", {
  res_exp <- sim_ode(
    ode = mod_1cmt_iv,
    parameters = ot_par,
    omega_type = "exponential",
    regimen = ot_reg,
    t_obs = c(1, 5),
    only_obs = TRUE
  )
  res_norm <- sim_ode(
    ode = mod_1cmt_iv,
    parameters = ot_par,
    omega_type = "normal",
    regimen = ot_reg,
    t_obs = c(1, 5),
    only_obs = TRUE
  )
  expect_equal(res_exp, res_norm)
})
