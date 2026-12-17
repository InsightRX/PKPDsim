test_that("Shifting by 1 works", {
  keys <- c("oral", "infusion", "bolus")
  for(key in keys) {
    reg1 <- new_regimen(amt = 2000, interval = 24, n = 6, type = key, t_inf = 1)
    reg1_s1 <- shift_regimen(reg1)
    expect_true("regimen" %in% class(reg1_s1))
    expect_equal(length(reg1_s1$dose_amts), 5)
  }
})

test_that("Shifting by N works", {
  keys <- c("oral", "infusion", "bolus")
  for(key in keys) {
    reg2 <- new_regimen(amt = c(1:6), times = c(0:5) * 24, type = "infusion")
    reg2_s1 <- shift_regimen(reg2, n = 3)
    expect_true("regimen" %in% class(reg2_s1))
    expect_equal(length(reg2_s1$dose_amts), 3)
    expect_equal(length(reg2_s1$t_inf), 3)
    # amounts taken from end, not front
    expect_equal(reg2_s1$dose_amts, c(4, 5, 6))
  }
})

test_that("Shifting by N > length(regimen) produces NULL", {
  keys <- c("oral", "infusion", "bolus")
  for(key in keys) {
    reg2 <- new_regimen(amt = c(1:6), times = c(0:5) * 24, type = "infusion")
    reg2_s2 <- shift_regimen(reg2, n = 10)
    expect_null(reg2_s2)
  }
})

test_that("Shifting also removes the dosing compartments of the shifted doses", {
  reg <- new_regimen(amt = c(100, 200, 300, 400), times = c(0, 12, 24, 36), type = "bolus", cmt = c(1, 2, 1, 2))
  reg_s <- shift_regimen(reg, n = 1, reset_time = FALSE)
  expect_equal(reg_s$cmt, c(2, 1, 2))
  design <- create_event_table(reg_s, t_obs = c(12, 24, 36), p = list(CL = 5, V = 50), covariates = NULL)
  expect_equal(design$dose[design$evid == 1], c(200, 300, 400))
  expect_equal(design$dose_cmt[design$evid == 1], c(2, 1, 2))
})

test_that("Shifting works when there are fewer compartments than doses", {
  reg <- new_regimen(amt = c(100, 200, 300, 400), times = c(0, 12, 24, 36), type = "bolus")
  reg$cmt <- 2
  res <- shift_regimen(reg, n = 1, reset_time = FALSE)
  expect_equal(res$cmt, c(2, 2, 2))
  design <- create_event_table(res, t_obs = c(12, 24, 36), p = list(CL = 5, V = 50), covariates = NULL)
  expect_equal(design$dose[design$evid == 1], c(200, 300, 400))
  expect_equal(design$dose_cmt[design$evid == 1], c(2, 2, 2))
})

test_that("shift_regimen() with n = 0 removes no doses", {
  reg <- new_regimen(amt = c(100, 200, 300), times = c(0, 12, 24), type = "bolus", cmt = c(1, 2, 1))
  expect_equal(shift_regimen(reg, n = 0), reg)
})

test_that("shift_regimen() output can be merged with another regimen", {
  reg <- new_regimen(amt = c(100, 200, 300), times = c(0, 12, 24), type = "bolus")
  res <- shift_regimen(reg, n = 1)
  expect_equal(res$rate, c(0, 0))
  merged <- merge_regimen(list(res, reg))
  expect_equal(merged$dose_times, c(0, 0, 12, 12, 24))
  expect_equal(merged$dose_amts, c(200, 100, 300, 200, 300))
})

test_that("shift_regimen() errors when n is not a whole number of 0 or higher", {
  reg <- new_regimen(amt = 100, n = 4, interval = 12, type = "bolus")
  for(n in list(-1, 1.5, NA, NULL, c(1, 2), "1")) {
    expect_error(shift_regimen(reg, n = n), "`n` must be a single whole number")
  }
})
