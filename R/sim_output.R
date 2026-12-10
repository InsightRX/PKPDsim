## Helper functions for `sim()` that process the output from the simulation of
## all individuals.

#' Remove duplicate rows from simulation output
#'
#' Removes rows at dose times that are an exact duplicate of another row, and
#' rows with duplicate timepoints. When `extra_t_obs` is `TRUE` the latter are
#' only removed at t = 0, since e.g. for bolus doses we may want to show the
#' amounts both before and after the dose.
#'
#' @param comb data.table with simulation output
#' @param dose_times vector of dose times
#' @param extra_t_obs include extra observations at time of bolus doses?
#' @returns data.table with simulation output, with additional column
#'   `t_obs_type`, the key used in `select_requested_obs()`.
#' @noRd
remove_duplicate_rows <- function(comb, dose_times, extra_t_obs = TRUE) {
  ## `t_chr` is how paste() converts `t`, computed once and reused below.
  ## A row can only duplicate an earlier row with the same `t_chr`, so the
  ## (expensive) key including `y` is only built for rows sharing a `t_chr`
  ## with a row at a dose time.
  t_chr <- as.character(comb$t)
  is_dose_t <- comb$t %in% dose_times
  cand <- t_chr %in% t_chr[is_dose_t]
  dup_y <- logical(nrow(comb))
  dup_y[cand] <- duplicated(paste(comb$id[cand], comb$comp[cand], t_chr[cand], comb$obs_type[cand], comb$y[cand], sep="_"))
  .rows_keep <- !(is_dose_t & dup_y)
  comb <- comb[.rows_keep,]
  t_chr <- t_chr[.rows_keep]

  dup_t <- duplicated(paste(comb$id, comb$comp, t_chr, comb$obs_type, sep="_"))
  if(!extra_t_obs) {
    .rows_keep <- !dup_t
  } else { # only remove duplicates at t=0
    .rows_keep <- !(dup_t & comb$t == 0)
  }
  comb <- comb[.rows_keep,]
  comb$t_obs_type <- paste(t_chr[.rows_keep], comb$obs_type, sep = "_")
  comb
}

#' Select the requested observations from the simulation output
#'
#' @param comb data.table with simulation output, from `remove_duplicate_rows()`
#' @param t_obs vector of observation times. Should include any time shifts
#'   applied, since the times in the simulation output are also still shifted.
#' @param obs_type vector of observation types
#' @param extra_cols names of additional columns to keep in output
#' @returns data.frame with simulation output, ordered
#' @noRd
select_requested_obs <- function(comb, t_obs, obs_type, extra_cols = NULL) {
  grid <- expand.grid(paste(t_obs, obs_type, sep="_"), unique(comb$id), unique(comb$comp))
  colnames(grid) <- c("t_obs_type", "id", "comp")
  comb$rownr <- 1:nrow(comb) # keep row-ordering during merge
  comb <- merge_obs_grid(grid, comb)
  ord <- order(comb$id, comb$comp, comb$t, comb$obs_type, comb$rownr, decreasing = FALSE)
  comb <- comb[ord, c("id", "t", "comp", "y", "obs_type", extra_cols)]
  rownames(comb) <- NULL
  comb
}
