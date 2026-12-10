comb <- data.table::data.table(
  id = 1,
  comp = "1",
  t = c(0, 0, 12, 12, 12, 24),
  obs_type = 1,
  y = c(0, 100, 50, 150, 150, 80)
)

test_that("remove_duplicate_rows removes all duplicate times if no extra t_obs", {
  res <- remove_duplicate_rows(comb, dose_times = c(0, 12), extra_t_obs = FALSE)
  expect_equal(res$t, c(0, 12, 24))
  expect_equal(res$y, c(0, 50, 80))
  expect_equal(res$t_obs_type, c("0_1", "12_1", "24_1"))
})

test_that("remove_duplicate_rows keeps pre- and post-dose values if extra t_obs", {
  res <- remove_duplicate_rows(comb, dose_times = c(0, 12), extra_t_obs = TRUE)
  expect_equal(res$t, c(0, 12, 12, 24))
  expect_equal(res$y, c(0, 50, 150, 80))
})

test_that("select_requested_obs returns only requested times, ordered", {
  dat <- remove_duplicate_rows(comb, dose_times = c(0, 12), extra_t_obs = FALSE)
  dat$CL <- 5
  dat$V <- 50
  dat <- rbind(transform(dat, id = 2), dat)
  res <- select_requested_obs(dat, t_obs = c(12, 24), obs_type = c(1, 1), extra_cols = "CL")
  expect_s3_class(res, "data.frame")
  expect_equal(names(res), c("id", "t", "comp", "y", "obs_type", "CL"))
  expect_equal(res$id, c(1, 1, 2, 2))
  expect_equal(res$t, c(12, 24, 12, 24))
  expect_equal(res$y, c(50, 80, 50, 80))
  expect_equal(rownames(res), as.character(1:4))
})
