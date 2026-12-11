test_that("Simulating with table of parameters works", {
  skip_on_cran()
  parameters_table <- data.frame(
    KA = rnorm(10, 1, .1),
    CL = rnorm(10, 5, 5),
    V = rnorm(10, 5, 0.5)
  )

  par <- list(CL = 5, V = 50)
  reg <- new_regimen(amt = 2000, interval = 24, type = "infusion")
  covariates = list(WT = new_covariate(1))
  res <- sim_ode(
    ode = oral_1cmt_allometric,
    parameters_table = parameters_table,
    covariates = covariates,
    regimen = reg,
    only_obs = TRUE
  )

  expect_equal(length(unique(res$id)), 10)
  expect_equal(sum(is.na(res$y)), 0)
})


# Simple 1-cmt IV bolus: y = (amt / V) * exp(-(CL / V) * t)
pt_reg <- new_regimen(amt = 100, times = 0, type = "bolus")
pt_t_obs <- c(1, 5)
pt_table <- data.frame(CL = c(1, 2, 3), V = c(10, 20, 30))
pt_expected <- unlist(lapply(seq_len(nrow(pt_table)), function(i) {
  (100 / pt_table$V[i]) * exp(-(pt_table$CL[i] / pt_table$V[i]) * pt_t_obs)
}))

test_that("parameters_table as data.frame applies parameters per individual", {
  res <- sim_ode(
    ode = mod_1cmt_iv,
    parameters_table = pt_table,
    regimen = pt_reg,
    t_obs = pt_t_obs,
    only_obs = TRUE,
    output_include = list(parameters = TRUE)
  )
  expect_equal(res$id, rep(1:3, each = 2))
  expect_equal(res$CL, rep(pt_table$CL, each = 2))
  expect_equal(res$V, rep(pt_table$V, each = 2))
  expect_equal(res$y, pt_expected, tolerance = 1e-5)
})

test_that("parameters_table as data.table and list of lists give same result", {
  res_df <- sim_ode(
    ode = mod_1cmt_iv,
    parameters_table = pt_table,
    regimen = pt_reg,
    t_obs = pt_t_obs,
    only_obs = TRUE
  )
  res_dt <- sim_ode(
    ode = mod_1cmt_iv,
    parameters_table = data.table::as.data.table(pt_table),
    regimen = pt_reg,
    t_obs = pt_t_obs,
    only_obs = TRUE
  )
  res_list <- sim_ode(
    ode = mod_1cmt_iv,
    parameters_table = list(
      list(CL = 1, V = 10),
      list(CL = 2, V = 20),
      list(CL = 3, V = 30)
    ),
    regimen = pt_reg,
    t_obs = pt_t_obs,
    only_obs = TRUE
  )
  expect_equal(res_dt, res_df)
  expect_equal(res_list, res_df)
})

test_that("parameters_table overrides n_ind", {
  res <- sim_ode(
    ode = mod_1cmt_iv,
    parameters_table = pt_table,
    n_ind = 10,
    regimen = pt_reg,
    t_obs = pt_t_obs,
    only_obs = TRUE
  )
  expect_equal(length(unique(res$id)), nrow(pt_table))
})

test_that("parameters_table can be combined with omega", {
  res <- sim_ode(
    ode = mod_1cmt_iv,
    parameters_table = pt_table,
    omega = c(0.1, 0.05, 0.1),
    seed = 12345,
    regimen = pt_reg,
    t_obs = pt_t_obs,
    only_obs = TRUE,
    output_include = list(parameters = TRUE)
  )
  expect_equal(length(unique(res$id)), nrow(pt_table))
  expect_false(isTRUE(all.equal(res$CL, rep(pt_table$CL, each = 2))))
  expect_equal(sum(is.na(res$y)), 0)
})

test_that("parameters_table errors when combined with parameters", {
  expect_error(
    sim_ode(
      ode = mod_1cmt_iv,
      parameters = list(CL = 5, V = 50),
      parameters_table = pt_table,
      regimen = pt_reg,
      t_obs = pt_t_obs
    ),
    "Both `parameters` and `parameters_table` are specified"
  )
})

test_that("parameters_table errors when misspecified", {
  expect_error(
    sim_ode(
      ode = mod_1cmt_iv,
      parameters_table = "CL",
      regimen = pt_reg,
      t_obs = pt_t_obs
    ),
    "`parameters_table` seems to be misspecified"
  )
})

test_that("parameters_table errors when parameters are missing", {
  expect_error(
    sim_ode(
      ode = mod_1cmt_iv,
      parameters_table = data.frame(CL = c(1, 2)),
      regimen = pt_reg,
      t_obs = pt_t_obs
    ),
    "Not all parameters for this model have been specified"
  )
})
