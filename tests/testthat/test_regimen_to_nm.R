test_that("regimen can be converted to nonmem format", {
  reg <- new_regimen(amt = 10, n = 5, interval = 12)
  reg_nm <- regimen_to_nm(reg, t_obs = c(1, 2, 3))
  expect_equal(nrow(reg_nm), 8)
  expect_equal(ncol(reg_nm), 7)
  expected_cols <- c(
    "ID",
    "TIME",
    "CMT",
    "DV",
    "AMT",
    "EVID",
    "MDV"
  )
  expect_true(all(expected_cols %in% colnames(reg_nm)))
})

test_that("regimen with infusion correctly recalculates rates when bioavailability specified", {
  reg <- new_regimen(amt = 10, n = 5, interval = 12, t_inf = 1, type = "infusion")
  expect_no_message(
    reg_nm <- regimen_to_nm(
      reg,
      t_obs = c(1, 2, 3),
      bioav = 0.5
    )
  )
  expect_message(
    reg_nm_param <- regimen_to_nm(
      reg,
      t_obs = c(1, 2, 3),
      bioav = "F1"
    ),
    "Setting rate to be handled in NONMEM model"
  )
  expected_cols <- c(
    "ID",
    "TIME",
    "CMT",
    "DV",
    "AMT",
    "EVID",
    "MDV",
    "RATE"
  )
  expect_true(all(expected_cols %in% colnames(reg_nm)))
  expect_equal(reg_nm$RATE, c(5, 0, 0, 0, 5, 5, 5, 5))
  expect_equal(reg_nm_param$RATE, c(-1, 0, 0, 0, -1, -1, -1, -1))
})

test_that("rate is calculated for any regimen with an infusion length", {
  reg <- new_regimen(
    amt = 10,
    n = 5,
    interval = 12,
    t_inf = c(0, 0, 0.5, 0.5, 0),
    type = c("d1", "d2", "d1", "d2", "d2") # must correspond to dose_cmt arg
  )
  reg_nm_one_cmt <- regimen_to_nm(
    reg,
    t_obs = c(1, 2, 3),
    bioav = 0.5
  )
  reg_nm_two_cmt <- regimen_to_nm(
    reg,
    t_obs = c(1, 2, 3),
    dose_cmt = c(1, 2, 1, 2, 2),
    bioav = c(0.5, 1)
  )
  expected_cols <- c(
    "ID",
    "TIME",
    "CMT",
    "DV",
    "AMT",
    "EVID",
    "MDV",
    "RATE"
  )
  expect_true(all(expected_cols %in% colnames(reg_nm_one_cmt)))
  expect_true(all(expected_cols %in% colnames(reg_nm_two_cmt)))
  # t_inf of 0 is imputed as 1 minute for these dose types: 10 * 60 = 600 before bioavailability
  expect_equal(reg_nm_one_cmt$RATE, c(300, 0, 0, 0, 300, 10, 10, 300))
  expect_equal(reg_nm_two_cmt$RATE, c(300, 0, 0, 0, 600, 10, 20, 600))
})

test_that("rate is kept (not set to -1) when bioavailability is exactly 1", {
  reg <- new_regimen(amt = 10, n = 5, interval = 12, t_inf = 1, type = "infusion")
  expect_no_message(
    {
      reg_nm <- regimen_to_nm(
        reg,
        t_obs = c(1, 2, 3),
        bioav = 1
      )
    },
    message = "Setting rate to be handled in NONMEM model"
  )
  expected_cols <- c(
    "ID",
    "TIME",
    "CMT",
    "DV",
    "AMT",
    "EVID",
    "MDV",
    "RATE"
  )
  expect_true(all(expected_cols %in% colnames(reg_nm)))
  # bioav == 1 means no recalculation is needed, so the rate (amt / t_inf = 10)
  # is kept for doses rather than being set to -1.
  expect_equal(reg_nm$RATE, c(10, 0, 0, 0, 10, 10, 10, 10))
})

test_that("rate is only set to -1 for infusions into compartments where bioav is a model parameter", {
  reg <- new_regimen(
    amt = 10,
    time = c(1, 2, 3, 4),
    t_inf = c(0, 0, 1, 1),
    type = c("oral", "oral", "infusion", "infusion")
  )
  expect_no_message(
    reg_nm <- regimen_to_nm(
      reg,
      dose_cmt = c(1, 1, 2, 2),
      bioav = c("Fi", 1)
    )
  )
  expect_equal(reg_nm$RATE, c(0, 0, 10, 10))
  reg_sc <- new_regimen(
    amt = 10,
    time = c(1, 2, 3, 4),
    t_inf = c(1, 1, 1, 1),  # now an infusion in the sc compartment
    type = c("sc", "sc", "infusion", "infusion")
  )
  expect_message(
    reg_nm_sc <- regimen_to_nm(
      reg_sc,
      dose_cmt = c(1, 1, 2, 2),
      n_ind = 2,
      bioav = c("Fi", 1)
    ),
    "Setting rate to be handled in NONMEM model"
  )
  expect_equal(reg_nm_sc$RATE, rep(c(-1, -1, 10, 10), 2))
})

test_that("rate is kept when bioavailability is 1 in multiple dosing compartments", {
  reg <- new_regimen(
    amt = c(3000, 375),
    times = c(0, 0),
    t_inf = c(1, 0.5),
    type = "infusion"
  )
  reg_nm <- regimen_to_nm(reg, dose_cmt = c(1, 3), bioav = c(1, 1, 1))
  expect_equal(reg_nm$RATE, c(3000, 750))
})

test_that("compartments without a bioav value have bioavailability 1", {
  reg <- new_regimen(amt = 100, times = c(0, 12), t_inf = 1, type = "infusion")
  reg_nm <- regimen_to_nm(reg, dose_cmt = 2, bioav = 0.5)
  expect_equal(reg_nm$RATE, c(100, 100))
})

test_that("RATE is included for bolus-only regimens when bioav is a model parameter", {
  reg <- new_regimen(amt = 10, times = c(0, 12), type = "bolus")
  reg_nm <- regimen_to_nm(reg, t_obs = 1, bioav = c(1, "Fi"))
  expect_equal(reg_nm$RATE, c(0, 0, 0))
  reg_nm_numeric <- regimen_to_nm(reg, t_obs = 1, bioav = c(1, 0.5))
  expect_null(reg_nm_numeric$RATE)
})
