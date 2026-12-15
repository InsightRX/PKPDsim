test_that("regimen can be converted to nonmem format", {
  a <- new_regimen(amt = 10, n = 5, interval = 12)
  b <- regimen_to_nm(a, t_obs = c(1, 2, 3))
  expect_equal(nrow(b), 8)
  expect_equal(ncol(b), 7)
  expected_cols <- c(
    "ID",
    "TIME",
    "CMT",
    "DV",
    "AMT",
    "EVID",
    "MDV"
  )
  expect_true(all(expected_cols %in% colnames(b)))
})

test_that("regimen with infusion correctly recalculates rates when bioavailability specified", {
  a <- new_regimen(amt = 10, n = 5, interval = 12, t_inf = 1, type = "infusion")
  expect_no_message(
    b <- regimen_to_nm(
      a,
      t_obs = c(1, 2, 3),
      bioav = 0.5
    )
  )
  expect_message(
    c <- regimen_to_nm(
      a,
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
  expect_true(all(expected_cols %in% colnames(b)))
  expect_equal(b$RATE, c(5, 0, 0, 0, 5, 5, 5, 5))
  expect_equal(c$RATE, c(-1, 0, 0, 0, -1, -1, -1, -1))
})

test_that("rate is calculated for any regimen with an infusion length", {
  a <- new_regimen(
    amt = 10,
    n = 5,
    interval = 12,
    t_inf = c(0, 0, 0.5, 0.5, 0),
    type = c("d1", "d2", "d1", "d2", "d2") # must correspond to dose_cmt arg
  )
  b <- regimen_to_nm(
    a,
    t_obs = c(1, 2, 3),
    bioav = 0.5
  )
  c <- regimen_to_nm(
    a,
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
  expect_true(all(expected_cols %in% colnames(b)))
  expect_true(all(expected_cols %in% colnames(c)))
  # t_inf of 0 is imputed as 1 minute for these dose types: 10 * 60 = 600 before bioavailability
  expect_equal(b$RATE, c(300, 0, 0, 0, 300, 10, 10, 300))
  expect_equal(c$RATE, c(300, 0, 0, 0, 600, 10, 20, 600))
})

test_that("rate is kept (not set to -1) when bioavailability is exactly 1", {
  a <- new_regimen(amt = 10, n = 5, interval = 12, t_inf = 1, type = "infusion")
  expect_no_message(
    {
      b <- regimen_to_nm(
        a,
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
  expect_true(all(expected_cols %in% colnames(b)))
  # bioav == 1 means no recalculation is needed, so the rate (amt / t_inf = 10)
  # is kept for doses rather than being set to -1.
  expect_equal(b$RATE, c(10, 0, 0, 0, 10, 10, 10, 10))
})

test_that("rate is only set to -1 for infusions into compartments where bioav is a model parameter", {
  a <- new_regimen(
    amt = 10,
    time = c(1, 2, 3, 4),
    t_inf = c(0, 0, 1, 1),
    type = c("oral", "oral", "infusion", "infusion")
  )
  expect_no_message(
    b <- regimen_to_nm(
      a,
      dose_cmt = c(1, 1, 2, 2),
      bioav = c("Fi", 1)
    )
  )
  expect_equal(b$RATE, c(0, 0, 10, 10))
  a2 <- new_regimen(
    amt = 10,
    time = c(1, 2, 3, 4),
    t_inf = c(1, 1, 1, 1),  # now an infusion in the sc compartment
    type = c("sc", "sc", "infusion", "infusion")
  )
  expect_message(
    b2 <- regimen_to_nm(
      a2,
      dose_cmt = c(1, 1, 2, 2),
      n_ind = 2,
      bioav = c("Fi", 1)
    ),
    "Setting rate to be handled in NONMEM model"
  )
  expect_equal(b2$RATE, rep(c(-1, -1, 10, 10), 2))
})

test_that("rate is kept when bioavailability is 1 in multiple dosing compartments", {
  a <- new_regimen(
    amt = c(3000, 375),
    times = c(0, 0),
    t_inf = c(1, 0.5),
    type = "infusion"
  )
  b <- regimen_to_nm(a, dose_cmt = c(1, 3), bioav = c(1, 1, 1))
  expect_equal(b$RATE, c(3000, 750))
})

test_that("compartments without a bioav value have bioavailability 1", {
  a <- new_regimen(amt = 100, times = c(0, 12), t_inf = 1, type = "infusion")
  b <- regimen_to_nm(a, dose_cmt = 2, bioav = 0.5)
  expect_equal(b$RATE, c(100, 100))
})

test_that("RATE is included for bolus-only regimens when bioav is a model parameter", {
  a <- new_regimen(amt = 10, times = c(0, 12), type = "bolus")
  b <- regimen_to_nm(a, t_obs = 1, bioav = c(1, "Fi"))
  expect_equal(b$RATE, c(0, 0, 0))
  c <- regimen_to_nm(a, t_obs = 1, bioav = c(1, 0.5))
  expect_null(c$RATE)
})
