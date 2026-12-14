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
  expect_message(
    {
      b <- regimen_to_nm(
        a,
        t_obs = c(1, 2, 3),
        bioav = 0.5
      )
    },
    "Setting rate to be handled in NONMEM model"
  )
  expect_warning(
    regimen_to_nm(
      a,
      t_obs = c(1, 2, 3),
      bioav = "F1"
    ),
    "For compartments where bioavailability is specified"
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
  expect_equal(b$RATE, c(-1, 0, 0, 0, -1, -1, -1, -1))
})

test_that("rate is calculated for any regimen with an infusion length", {
  a <- new_regimen(
    amt = 10,
    n = 5,
    interval = 12,
    t_inf = c(0, 0, 0.5, 0.5, 0),
    type = c("d1", "d2", "d1", "d2", "d2") # must correspond to dose_cmt arg
  )
  expect_message(
    {
      b <- regimen_to_nm(
        a,
        t_obs = c(1, 2, 3),
        bioav = 0.5
      )
    },
    "Setting rate to be handled in NONMEM model"
  )
  expect_message(
    {
      c <- regimen_to_nm(
        a,
        t_obs = c(1, 2, 3),
        dose_cmt = c(1, 2, 1, 2, 2),
        bioav = c(0.5, 1)
      )
    },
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
  expect_true(all(expected_cols %in% colnames(c)))
  # RATE is set to -1 only for infusions into compartments with bioav != 1, to
  # let NONMEM handle rate calculation. All doses here are infusions (dose types
  # d1 and d2 get t_inf = 1/60 for t_inf = 0), so doses into compartment 2
  # (bioav = 1) keep their rate: 10 / (1/60) = 600 and 10 / 0.5 = 20.
  expect_equal(b$RATE, c(-1, 0, 0, 0, -1, -1, -1, -1))
  expect_equal(c$RATE, c(-1, 0, 0, 0, 600, -1, 20, 600))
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

test_that("throws warning when bioav specified as model parameter and need to convert RATE, but not when not needed", {
  a <- new_regimen(
    amt = 10,
    time = c(1, 2, 3, 4),
    t_inf = c(0, 0, 1, 1),
    type = c("oral", "oral", "infusion", "infusion")
  )
  # oral doses into the compartment with parameter bioav are not infusions, and
  # infusions go into a compartment with bioav = 1, so no rate is model-defined
  expect_no_message({
    b <- regimen_to_nm(
      a,
      dose_cmt = c(1, 1, 2, 2),
      t_obs = c(1, 2, 3),
      bioav = c("Fi", 1)
    )
  }, message = "Setting rate to be handled in NONMEM model")
  expect_equal(b$RATE, c(0, 0, 0, 0, 10, 0, 10))
  a2 <- new_regimen(
    amt = 10,
    time = c(1, 2, 3, 4),
    t_inf = c(1, 1, 1, 1),  # now an infusion in the sc compartment and infusion lengths are >0, should throw warning!
    type = c("sc", "sc", "infusion", "infusion")
  )
  expect_warning(
    regimen_to_nm(
      a2,
      dose_cmt = c(1, 1, 2, 2),
      t_obs = c(1, 2, 3),
      bioav = c("Fi", 1)
    ),
    "For compartments where bioavailability is specified"
  )
})

test_that("rate is kept when bioavailability is 1 in all dosing compartments", {
  a <- new_regimen(
    amt = c(3000, 375, 3000, 375),
    times = c(0, 0, 12, 12),
    t_inf = c(1, 0.5, 1, 0.5),
    type = "infusion"
  )
  expect_no_message(
    b <- regimen_to_nm(a, dose_cmt = c(1, 3, 1, 3), bioav = c(1, 1, 1)),
    message = "Setting rate to be handled in NONMEM model"
  )
  expect_equal(b$RATE, c(3000, 750, 3000, 750))
})

test_that("bolus doses keep a rate of 0 when infusions get RATE = -1", {
  a <- new_regimen(
    amt = c(400, 200),
    times = c(0, 12),
    t_inf = c(0, 2),
    type = c("bolus", "infusion")
  )
  b <- suppressMessages(regimen_to_nm(a, n_ind = 2, bioav = 0.5))
  expect_equal(b$RATE, c(0, -1, 0, -1))
})

test_that("compartments beyond the length of bioav have bioavailability 1", {
  a <- new_regimen(amt = 100, times = c(0, 12), t_inf = 1, type = "infusion")
  expect_no_message(
    b <- regimen_to_nm(a, dose_cmt = 2, bioav = 0.5),
    message = "Setting rate to be handled in NONMEM model"
  )
  expect_equal(b$RATE, c(100, 100))
})

test_that("rate = 'explicit' writes rates scaled by numeric bioavailability", {
  a <- new_regimen(amt = 50, times = c(0, 12), type = "sc")
  expect_no_message(
    b <- regimen_to_nm(a, n_ind = 2, t_obs = 1, bioav = c(100, 0, 0), rate = "explicit"),
    message = "Setting rate to be handled in NONMEM model"
  )
  expect_equal(b$RATE[b$EVID == 1], rep(50 * 100 * 60, 4))
  expect_equal(b$RATE[b$EVID == 0], c(0, 0))
  expect_null(b$DUR)
})

test_that("rate = 'explicit' keeps rates for bioavailability 1 and bolus doses", {
  a <- new_regimen(
    amt = c(400, 200, 300),
    times = c(0, 12, 24),
    t_inf = c(0, 2, 2),
    type = c("bolus", "infusion", "infusion")
  )
  b <- regimen_to_nm(a, dose_cmt = c(1, 1, 2), bioav = c(0.5, 1), rate = "explicit")
  expect_equal(b$RATE, c(0, 200 * 0.5 / 2, 300 / 2))
})

test_that("rate = 'explicit' keeps RATE = -1 and adds DUR for parameter bioavailability", {
  a <- new_regimen(
    amt = c(400, 200, 100),
    times = c(0, 12, 24),
    t_inf = c(0, 2, 1),
    type = c("bolus", "infusion", "infusion")
  )
  expect_message(
    b <- regimen_to_nm(
      a, n_ind = 2, t_obs = 13, dose_cmt = c(1, 1, 2), bioav = c("Fi", 0.5), rate = "explicit"
    ),
    "Setting rate to be handled in NONMEM model"
  )
  dose <- b[b$EVID == 1, ]
  expect_equal(dose$RATE, rep(c(0, -1, 100 * 0.5 / 1), 2))
  expect_equal(dose$DUR, rep(c(0, 2, 0), 2))
  expect_equal(b$DUR[b$EVID == 0], c(0, 0))
})

test_that("rate = 'explicit' uses scaled infusion durations", {
  a <- new_regimen(amt = 100, times = 0, t_inf = 1, type = "infusion")
  a <- apply_duration_scale(a, duration_scale = 2)
  b <- regimen_to_nm(a, bioav = 0.5, rate = "explicit")
  expect_equal(b$RATE, 100 * 0.5 / 2)
  b <- suppressMessages(regimen_to_nm(a, bioav = "Fi", rate = "explicit"))
  expect_equal(b$DUR, 2)
})

test_that("rate = 'nonmem' is the default", {
  a <- new_regimen(amt = 100, times = c(0, 12), t_inf = 1, type = "infusion")
  expect_identical(
    suppressMessages(regimen_to_nm(a, bioav = 0.5)),
    suppressMessages(regimen_to_nm(a, bioav = 0.5, rate = "nonmem"))
  )
  expect_error(regimen_to_nm(a, bioav = 0.5, rate = "other"))
})
