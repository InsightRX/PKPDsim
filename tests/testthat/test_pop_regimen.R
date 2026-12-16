test_that("pop regimen without n", {
  keys <- c("oral", "infusion", "bolus")
  for(key in keys){
    reg1 <- new_regimen(amt = 2000, interval = 24, n = 6, type = key, t_inf = 1)
    reg1_s1 <- pop_regimen(reg1)

    expect_true("regimen" %in% class(reg1_s1))
    expect_equal(length(reg1_s1$dose_amts), 5)
  }
})

test_that("pop regimen with n specified", {
  keys <- c("oral", "infusion", "bolus")
  for(key in keys){
    reg1 <- new_regimen(amt = 2000, interval = 24, n = 6, type = key, t_inf = 1)
    reg1_s1 <- pop_regimen(reg1, 4)

    expect_true("regimen" %in% class(reg1_s1))
    expect_equal(length(reg1_s1$dose_amts), 2)
    expect_equal(length(reg1_s1$t_inf), 2)
  }
})

test_that("Amounts are taken from end and not start", {
  reg2 <- new_regimen(amt = c(1:6), times = c(0:5) * 24, type = "infusion")
  reg2_s1 <- pop_regimen(reg2, n = 3)
  expect_true("regimen" %in% class(reg2_s1))
  expect_equal(reg2_s1$dose_amts,  c(1, 2, 3))
})

test_that("returns NULL when no more doses", {
  reg2 <- new_regimen(amt = c(1:6), times = c(0:5) * 24, type = "infusion")
  reg2_s1 <- pop_regimen(reg2, n = 10)
  expect_null(reg2_s1)
})

test_that("Popping also removes the dosing compartments of the popped doses", {
  reg <- new_regimen(amt = c(100, 200, 300, 400), times = c(0, 12, 24, 36), type = "bolus", cmt = c(1, 2, 1, 2))
  reg_p <- pop_regimen(reg, n = 1)
  expect_equal(reg_p$cmt, c(1, 2, 1))
  design <- create_event_table(reg_p, t_obs = c(0, 12, 24), p = list(CL = 5, V = 50), covariates = NULL)
  expect_equal(design$dose[design$evid == 1], c(100, 200, 300))
  expect_equal(design$dose_cmt[design$evid == 1], c(1, 2, 1))
})
