#' Keep only selected doses of a PKPDsim regimen
#'
#' Subsets every per-dose field, so that they always have the same length.
#' Fields with fewer values than doses are recycled first.
#'
#' @param regimen PKPDsim regimen created using `new_regimen()`
#' @param idx indices of the doses to keep
#' @return Regimen with only the selected doses
#' @noRd
keep_doses <- function(regimen, idx) {
  n_doses <- length(regimen$dose_times)
  for(field in c("dose_amts", "dose_times", "type", "t_inf", "rate", "cmt")) {
    if(!is.null(regimen[[field]])) {
      regimen[[field]] <- rep(regimen[[field]], length.out = n_doses)[idx]
    }
  }
  regimen$n <- length(idx)
  regimen
}

#' Check the number of doses to remove from a regimen
#'
#' @param n number of doses to remove
#' @return `NULL`, invisibly. Throws an error if `n` is not a single whole
#'   number of 0 or higher.
#' @noRd
check_n_doses <- function(n) {
  if(!is.numeric(n) || length(n) != 1 || !is.finite(n) || n < 0 || n %% 1 != 0) {
    stop("`n` must be a single whole number of 0 or higher.", call. = FALSE)
  }
  invisible(NULL)
}
