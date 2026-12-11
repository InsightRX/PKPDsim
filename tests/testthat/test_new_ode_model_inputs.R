test_that("check_model_supplied requires some kind of model definition", {
  expect_error(
    check_model_supplied(NULL, NULL, NULL, NULL),
    "Either a model name .* have to be supplied.*pk_1cmt_iv"
  )
  expect_silent(check_model_supplied("pk_1cmt_iv", NULL, NULL, NULL))
  expect_silent(check_model_supplied(NULL, "dAdt[1] = 0", NULL, NULL))
})

test_that("R functions are returned and marked as non-C++", {
  mod <- new_ode_model(func = function(t, A, p) 0)
  expect_true(is.function(mod))
  expect_false(attr(mod, "cpp"))
  expect_error(new_ode_model(func = "abc"), "not a valid R function")
})

test_that("get_library_model returns model definition", {
  mod <- get_library_model("pk_2cmt_oral")
  expect_named(mod, c("code", "obs", "dose", "size"))
  expect_equal(mod$obs, list(cmt = 2, scale = "V"))
  expect_equal(mod$dose, list(cmt = 1))
  expect_equal(mod$size, 3)
})

test_that("get_library_model gets size from code if not specified", {
  local_mocked_bindings(
    model_library = function(...) list(code = "dAdt[1] = 0; dAdt[2] = -KA*A[2];")
  )
  expect_equal(get_library_model("test")$size, 2)
})

test_that("remove_code_comments removes comments", {
  expect_equal(
    remove_code_comments("CLi = CL # clearance\ndAdt[1] = 0 # ode\n"),
    "CLi = CL \ndAdt[1] = 0 \n"
  )
  expect_equal(remove_code_comments("dAdt[1] = 0"), "dAdt[1] = 0")
})

test_that("standardize_ode_code fixes capitalization and leading whitespace", {
  expect_equal(
    standardize_ode_code("\n  dadt[1] = 0\n  DADT[2] = 0"),
    "dAdt[1] = 0\n  dAdt[2] = 0"
  )
})

test_that("prepare_state_init only creates code if state_init is code", {
  expect_equal(prepare_state_init(NULL), list(state_init = NULL, code_init = ""))
  expect_equal(prepare_state_init(c(0, 1)), list(state_init = c(0, 1), code_init = ""))
  expect_equal(
    prepare_state_init("A[1] = TDM_INIT * V # init\nA[2] = 0"),
    list(
      state_init = "A[1] = TDM_INIT * V ;\nA[2] = 0",
      code_init = "A[0] = TDM_INIT * V ;\nA[1] = 0;\n"
    )
  )
})

test_that("determine_model_size uses specified size, or else detects it", {
  code <- "dAdt[1] = -KA*A[1]; dAdt[2] = KA*A[1]"
  expect_equal(determine_model_size(NULL, code), 2)
  expect_equal(determine_model_size(5, code), 5)
  expect_error(determine_model_size(NULL, "x = 1"), "no ODE system detected")
})

test_that("check_omega_matrix only allows positive definite matrices", {
  expect_silent(check_omega_matrix(NULL))
  expect_silent(check_omega_matrix(c(0.1, 0.05, 0.1)))
  expect_error(check_omega_matrix(c(1, 5, 1)), "not positive definite")
})

test_that("iov_bin_code creates code to select kappa", {
  expect_equal(
    iov_bin_code("kappa_CL", 2, time = "t", offset = " + 1e-6"),
    paste0(
      "    kappa_CL = 1e-6; \n",
      "    if(t >= iov_bin[0] && t < iov_bin[1]) { kappa_CL = kappa_CL_1 + 1e-6; }  \n",
      "    if(t >= iov_bin[1] && t < iov_bin[2]) { kappa_CL = kappa_CL_2 + 1e-6; }  \n"
    )
  )
})

test_that("add_iov does not change model without IOV", {
  res <- add_iov(
    iov = NULL,
    code = "dAdt[1] = -(CL/V)*A[1]",
    pk_code = NULL,
    parameters = c("CL", "V"),
    default_parameters = list(CL = 5),
    declare_variables = "CLi"
  )
  expect_equal(res, list(
    code = "dAdt[1] = -(CL/V)*A[1]",
    pk_code = NULL,
    parameters = c("CL", "V"),
    default_parameters = list(CL = 5),
    declare_variables = "CLi",
    iov = list(n_bins = 1)
  ))
})

test_that("add_iov adds IOV to ODE code", {
  code <- "dAdt[1] = -(CL*exp(kappa_CL)/V)*A[1]"
  iov <- list(cv = list(CL = 0.2), n_bins = 2)
  res <- add_iov(
    iov = iov,
    code = code,
    pk_code = "Vi = V",
    parameters = c("CL", "V", "kappa_CL_1"),
    default_parameters = list(CL = 5),
    declare_variables = "Vi"
  )
  expect_equal(
    res$code,
    paste0(iov_bin_code("kappa_CL", 2, "t", " + 1e-6"), code)
  )
  expect_equal(res$pk_code, "Vi = V")
  expect_equal(res$parameters, c("CL", "V", "kappa_CL_1", "kappa_CL_2"))
  expect_equal(
    res$default_parameters,
    list(CL = 5, kappa_CL_1 = 0, kappa_CL_2 = 0)
  )
  expect_equal(res$declare_variables, c("Vi", "kappa_CL"))
  expect_equal(res$iov, iov)
})

test_that("add_iov adds IOV to PK code", {
  pk_code <- "Fi = F * exp(kappa_F)"
  res <- add_iov(
    iov = list(cv = list(F = 0.2), n_bins = 1),
    code = "dAdt[1] = 0",
    pk_code = pk_code,
    parameters = "F",
    declare_variables = "kappa_F"
  )
  expect_equal(res$code, "dAdt[1] = 0")
  expect_equal(res$pk_code, paste0(iov_bin_code("kappa_F", 1, "times[i]"), pk_code))
  expect_equal(res$parameters, c("F", "kappa_F_1"))
  expect_equal(res$declare_variables, "kappa_F") # not duplicated
})

test_that("add_iov supports multiple parameters, and parameters that are not in the code", {
  expect_message(
    res <- add_iov(
      iov = list(cv = list(CL = 0.2, V = 0.1, KA = 0.1), n_bins = 1),
      code = "x = kappa_CL + kappa_V"
    ),
    "IOV requested for parameter KA"
  )
  expect_equal(
    res$code,
    paste0(
      iov_bin_code("kappa_CL", 1, "t", " + 1e-6"),
      iov_bin_code("kappa_V", 1, "t", " + 1e-6"),
      "x = kappa_CL + kappa_V"
    )
  )
  expect_equal(res$parameters, c("kappa_V_1", "kappa_CL_1"))
  expect_equal(res$declare_variables, c("kappa_KA", "kappa_V", "kappa_CL"))
})

test_that("add_iov checks IOV specification", {
  expect_error(add_iov(list(cv = 0.1), "dAdt[1] = 0"), "IOV misspecified")
})

test_that("get_parameter_names uses specified parameters, or else detects them", {
  code <- "dAdt[1] = -(CL/V)*A[1]"
  expect_equal(get_parameter_names(c("CL", "V"), code), c("CL", "V"))
  expect_equal(get_parameter_names(list(CL = 5, V = 50), code), c("CL", "V"))
  expect_equal(get_parameter_names(NULL, code), c("CL", "V"))
  expect_equal(
    get_parameter_names(
      NULL,
      code = "dAdt[1] = -(CLi/V)*A[1]",
      pk_code = "CLi = CL",
      declare_variables = "CLi"
    ),
    c("V", "CL")
  )
})

test_that("get_covariate_names supports vectors and lists", {
  expect_null(get_covariate_names(NULL))
  expect_equal(get_covariate_names(c("WT", "AGE")), c("WT", "AGE"))
  expect_equal(get_covariate_names(list(WT = new_covariate(70))), "WT")
})

test_that("check_covariate_overlap throws error when there is overlap", {
  expect_silent(check_covariate_overlap(NULL, NULL))
  expect_silent(check_covariate_overlap("WT", NULL))
  expect_silent(check_covariate_overlap("WT", "CLi"))
  expect_error(check_covariate_overlap("WT", c("CLi", "WT")), "cannot overlap")
})

test_that("get_covariate_variables returns all variables for covariates", {
  expect_null(get_covariate_variables(NULL))
  expect_equal(
    get_covariate_variables(c("WT", "AGE")),
    c("WT", "AGE", "WT_0", "AGE_0", "gr_WT", "gr_AGE", "t_prv_WT", "t_prv_AGE")
  )
})

test_that("get_required_parameters drops covariates and variables", {
  expect_equal(get_required_parameters(c("CL", "V")), c("CL", "V"))
  expect_equal(
    get_required_parameters(c("CL", "cov_WT", "WT", "CLi", "V"), c("CLi", "WT")),
    c("CL", "V")
  )
})
