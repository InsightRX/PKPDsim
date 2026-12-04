#' Inner join of the observation grid with simulation output
#'
#' Fast replacement for `merge(grid, comb, all = FALSE)` as used in `sim()`.
#' Returns the same rows and columns (same column order and types), but the
#' rows are not sorted: `sim()` reorders them right after the join anyway.
#' This skips `merge()`'s `rbind()`/`cbind()` overhead and, most importantly,
#' its locale-aware sort on the pasted string keys.
#'
#' The join uses the same pasted key as `merge()` (`t_obs_type\rid\rcomp`).
#' With duplicate keys (e.g. duplicated `t_obs`), which produce repeated rows
#' in the join, this falls back to `merge()` itself.
#'
#' @param grid data.frame with columns `t_obs_type`, `id`, `comp`
#' @param comb data.frame or data.table with simulation output, including
#'   columns `t_obs_type`, `id`, `comp`
#' @returns data.frame
#' @noRd
merge_obs_grid <- function(grid, comb) {
  by <- c("t_obs_type", "id", "comp")
  if(!identical(names(grid), by) || !all(by %in% names(comb)) || anyDuplicated(names(comb)) ||
     nrow(grid) == 0 || nrow(comb) == 0) {
    ## e.g. a parameter named `comp` or `id` included in the output: let
    ## merge() handle (and reject) this exactly as before
    return(merge(grid, comb, all = FALSE))
  }
  y <- as.data.frame(comb)
  ## merge.data.frame() pastes the rbind() of both key data.frames. Pasting
  ## each side separately gives the same keys as long as rbind() does not
  ## coerce numbers to another type (factor vs. character is fine: both paste
  ## as their labels).
  same_type <- function(a, b) {
    if(is.factor(a)) a <- character(0)
    if(is.factor(b)) b <- character(0)
    identical(typeof(a), typeof(b))
  }
  if(!all(mapply(same_type, grid[by], y[by]))) {
    return(merge(grid, comb, all = FALSE))
  }
  kx <- paste(grid$t_obs_type, grid$id, grid$comp, sep = "\r")
  ky <- paste(y$t_obs_type, y$id, y$comp, sep = "\r")
  if(anyDuplicated(kx) || anyDuplicated(ky)) {
    return(merge(grid, comb, all = FALSE))
  }
  xi <- match(ky, kx)
  yi <- which(!is.na(xi))
  xi <- xi[yi]
  res <- c(
    lapply(grid[by], function(col) col[xi]),
    lapply(y[setdiff(names(y), by)], function(col) col[yi])
  )
  class(res) <- "data.frame"
  attr(res, "row.names") <- .set_row_names(length(xi))
  res
}

#' Reshape compartment amounts from wide to long format
#'
#' Fast replacement for the `reshape(direction = "long")` call in `sim()`.
#' Gives the same columns, column order and values. Row names and the
#' `reshapeLong` attribute differ, but `sim()` passes the result straight to
#' `data.table::rbindlist()`, which discards both. Falls back to `reshape()`
#' when column names could clash with the columns it creates.
#'
#' @param tmp data.frame with simulation output, wide format
#' @param y_cols indices of the compartment columns in `tmp`
#' @param comp_labels compartment labels, one per column in `y_cols`
#' @returns data.frame in long format
#' @noRd
reshape_comp_long <- function(tmp, y_cols, comp_labels) {
  if(nrow(tmp) == 0 || length(y_cols) == 0 || any(c("id", "comp") %in% names(tmp))) {
    return(reshape(
      tmp,
      direction = "long",
      varying = list(y_cols),
      v.names = "y",
      times = comp_labels,
      timevar = "comp"
    ))
  }
  n <- nrow(tmp)
  k <- length(y_cols)
  res <- lapply(tmp[-y_cols], rep, times = k)
  res$comp <- rep(comp_labels, each = n)
  res$y <- unlist(tmp[y_cols], use.names = FALSE)
  res$id <- rep(seq_len(n), times = k)
  class(res) <- "data.frame"
  attr(res, "row.names") <- .set_row_names(n * k)
  res
}
