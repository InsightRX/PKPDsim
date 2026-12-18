#' Convert PKPDsim regimen to NONMEM table (doses only)
#'
#' Note: when bioavailability is used for infusions: NONMEM behaves differently from PKPDsim and Monolix,
#' in that rates are not automatically recomputed for infusions where bioavailabiliy also applies.
#' In PKPDsim/Monolix, for a bioavailability of 50%, an AMT of 100 mg and rate of 100mg/hr would be recalculated
#' to 50 mg and 50 mg/hour, respectively, to keep the infusion length the same. This is not the case
#' in NONMEM. Therefore, the `RATE` column is multiplied by the bioavailability of the dosing compartment.
#' If that bioavailability is a model parameter its value is not known here, so `RATE` is set to `-1` and
#' the rate needs to be defined in the NONMEM model, as `R<n> = F<n> * AMT / <infusion length>`.
#' NONMEM does not allow `R<n>` in a model when the dataset has no `RATE` column, so in that case the
#' column is also included (as 0) for regimens without infusions.
#'
#' @param reg `PKPDsim` regimen, created using `new_regimen()` function
#' @param dose_cmt dosing compartment, if not specified in `reg` object
#' @param n_ind repeat for `n_ind` subjects
#' @param t_obs add observation time(s)
#' @param obs_cmt observation compartment for added observation time(s)
#' @param bioav bioavailability per compartment, either numeric or the name of a model
#'   parameter. Compartments without a value have a bioavailability of 1.
#'
#' @export
#' @return Data frame containing doses
regimen_to_nm <- function(
  reg = NULL,
  dose_cmt = 1,
  n_ind = 1,
  t_obs = NULL,
  obs_cmt = 1,
  bioav = NULL
) {
  if (is.null(reg) || ! "regimen" %in% class(reg)) {
    stop("No regimen or invalid regimen object supplied.")
  }
  dat <- data.frame(cbind(
    ID = rep(1:n_ind, each = length(reg$dose_times)),
    TIME = reg$dose_times,
    CMT = dose_cmt,
    DV = 0,
    AMT = reg$dose_amts,
    EVID = 1,
    MDV = 1)
  )
  has_t_inf <- isTRUE(any(reg$t_inf > 0))
  # NONMEM only accepts `R<n>` in the model if the dataset has a `RATE` column,
  # also if all doses are bolus
  has_model_bioav <- anyNA(suppressWarnings(as.numeric(bioav)))
  has_rate <- has_t_inf || has_model_bioav
  if (has_rate) {
    rate <- if (has_t_inf) reg$dose_amts / reg$t_inf else rep(0, length(reg$dose_amts))
    rate[reg$t_inf == 0] <- 0 # rate of zero indicates bolus
    if (!is.null(bioav)) {
      cmt <- rep_len(dose_cmt, length(rate))
      bioav_dose <- suppressWarnings(as.numeric(bioav[cmt])) # NA if a model parameter
      bioav_dose[cmt > length(bioav)] <- 1 # compartments without a value have bioavailability 1, as in sim()
      model_rate <- is.na(bioav_dose) & reg$t_inf > 0
      bioav_dose[is.na(bioav_dose)] <- 1
      rate <- rate * bioav_dose
      if (any(model_rate)) {
        rate[model_rate] <- -1
        message("Setting rate to be handled in NONMEM model using R parameters, for infusions where bioavailability is a model parameter.")
      }
    }
    dat$RATE <- rate
  }
  if (!is.null(t_obs)) {
    obs <- data.frame(
      ID = rep(1:n_ind, each = length(t_obs)),
      TIME = rep(t_obs, n_ind))
    obs$CMT <- obs_cmt
    obs$DV <- 0
    obs$AMT <- 0
    obs$EVID <- 0
    obs$MDV <- 0
    if (has_rate) {
      obs$RATE <- 0
    }
    dat <- rbind(dat, obs)
    dat <- dat[order(dat$ID, dat$TIME, -dat$EVID, dat$CMT),]
  }
  return(dat)
}
