#' Add IOV bin boundaries as events to the design
#'
#' The compiled model only switches inter-occasion variability (IOV) bins when
#' it processes an event: `kappa_*` values referenced in `pk_code` are updated
#' only at event times, and the integrator would otherwise take steps across
#' the switch when `kappa_*` is referenced in the ODE code. When there is a long
#' period without doses or observations around an IOV bin boundary, the
#' simulated values then depend on the sampling schedule. This function adds a
#' non-observation event (`evid = 2`) at each IOV bin boundary that falls
#' within the simulated time range and is not already in the design, so that
#' IOV is switched at the correct time regardless of the sampling schedule.
#'
#' Covariate columns are copied from the preceding event, so time-varying
#' covariates are unaffected. The added events are not included in the output
#' of [sim()], since they are not observation times.
#'
#' @param design design data.frame, as created by `create_event_table()`.
#' @param iov_bins numeric vector with IOV bin boundaries.
#' @returns design data.frame with extra rows for the IOV bin boundaries.
#' @keywords internal
add_iov_bin_events <- function(design, iov_bins) {
  if(is.null(iov_bins) || nrow(design) == 0) {
    return(design)
  }
  t_new <- unique(iov_bins[iov_bins > min(design$t) & iov_bins < max(design$t)])
  t_new <- setdiff(t_new, design$t)
  if(length(t_new) == 0) {
    return(design)
  }
  ## for each new time, copy the last preceding event (carries covariate values)
  idx_prv <- findInterval(t_new, design$t)
  new_rows <- design[idx_prv, , drop = FALSE]
  new_rows$t <- t_new
  event_cols <- intersect(
    c("dose", "type", "dum", "dose_cmt", "t_inf", "bioav", "rate", "obs_type"),
    names(design)
  )
  new_rows[event_cols] <- 0
  new_rows$evid <- 2
  design <- rbind(design, new_rows)
  design <- design[order(design$t, design$type, design$dum, decreasing = FALSE), ]
  rownames(design) <- NULL
  design
}
