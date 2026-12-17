#' Remove doses from the end of a regimen
#'
#' Removes the last `n` doses from a regimen. The times of the remaining doses
#' do not change. If at least two doses remain, the regimen's `interval` is
#' updated to the time between the last two.
#'
#' To remove doses from the start of a regimen, use [shift_regimen()].
#'
#' @param regimen PKPDsim regimen created using `new_regimen()`
#' @param n number of doses to remove, a whole number of 0 or higher
#'
#' @seealso [shift_regimen()], [new_regimen()]
#' @export
#' @return Regimen without the last `n` doses, or `NULL` if no doses are left
pop_regimen <- function(regimen, n = 1) {
  check_n_doses(n)
  n_keep <- length(regimen$dose_times) - n
  if(n_keep <= 0) {
    return(NULL)
  }
  regimen <- keep_doses(regimen, seq_len(n_keep))
  # As in new_regimen(), the interval is the time between the last two doses.
  # Merged regimens have an interval per dose, so leave those as they are.
  if(n > 0 && n_keep > 1 && length(regimen$interval) == 1) {
    regimen$interval <- diff(utils::tail(regimen$dose_times, 2))
  }
  regimen
}
