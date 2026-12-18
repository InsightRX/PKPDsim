#' Remove doses from the start of a regimen
#'
#' Removes the first `n` doses from a regimen. By default, the times of the
#' remaining doses are then shifted so that the first of them is at t=0.
#'
#' To remove doses from the end of a regimen, use [pop_regimen()].
#'
#' @param regimen PKPDsim regimen created using `new_regimen()`
#' @param n number of doses to remove, a whole number of 0 or higher
#' @param reset_time shift the remaining doses to start at t=0? If `FALSE`, they
#'   keep their original times.
#'
#' @seealso [pop_regimen()], [new_regimen()]
#' @export
#' @return Regimen without the first `n` doses, or `NULL` if no doses are left
shift_regimen <- function(regimen, n = 1, reset_time = TRUE) {
  check_n_doses(n)
  n_keep <- length(regimen$dose_times) - n
  if(n_keep <= 0) {
    return(NULL)
  }
  regimen <- keep_doses(regimen, n + seq_len(n_keep))
  if(reset_time) {
    regimen$dose_times <- regimen$dose_times - regimen$dose_times[1]
  }
  regimen
}
