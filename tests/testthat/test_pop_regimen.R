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

test_that("Popping works when there are fewer compartments than doses", {
  reg <- new_regimen(amt = c(100, 200, 300, 400), times = c(0, 12, 24, 36), type = "bolus")
  reg$cmt <- 2
  res <- pop_regimen(reg, n = 1)
  expect_equal(res$cmt, c(2, 2, 2))
  design <- create_event_table(res, t_obs = c(0, 12, 24), p = list(CL = 5, V = 50), covariates = NULL)
  expect_equal(design$dose[design$evid == 1], c(100, 200, 300))
  expect_equal(design$dose_cmt[design$evid == 1], c(2, 2, 2))
})

test_that("pop_regimen() with n = 0 removes no doses", {
  reg <- new_regimen(amt = c(100, 200, 300), times = c(0, 12, 24), type = "bolus", cmt = c(1, 2, 1))
  expect_equal(pop_regimen(reg, n = 0), reg)
})

test_that("pop_regimen() output can be merged with another regimen", {
  reg <- new_regimen(amt = c(100, 200, 300), times = c(0, 12, 24), type = "bolus")
  res <- pop_regimen(reg, n = 1)
  expect_equal(res$rate, c(0, 0))
  merged <- merge_regimen(list(res, reg))
  expect_equal(merged$dose_times, c(0, 0, 12, 12, 24))
  expect_equal(merged$dose_amts, c(100, 100, 200, 200, 300))
})

test_that("pop_regimen() errors when n is not a whole number of 0 or higher", {
  reg <- new_regimen(amt = 100, n = 4, interval = 12, type = "bolus")
  for(n in list(-1, 1.5, NA, NULL, c(1, 2), "1")) {
    expect_error(pop_regimen(reg, n = n), "`n` must be a single whole number")
  }
})

test_that("pop_regimen() updates the interval to match the remaining doses", {
  reg <- new_regimen(amt = 100, times = c(0, 12, 36), type = "bolus")
  expect_equal(reg$interval, 24)
  expect_equal(pop_regimen(reg, n = 1)$interval, 12)
  # no interval to calculate from a single dose
  expect_equal(pop_regimen(reg, n = 2)$interval, 24)
})

test_that("pop_regimen() leaves the per-dose intervals of merged regimens as they are", {
  reg <- new_regimen(amt = 100, times = c(0, 12, 36), type = "bolus")
  merged <- merge_regimen(list(reg, reg))
  expect_equal(pop_regimen(merged, n = 1)$interval, merged$interval)
})
