#' Convert PKPDsim regimen to NONMEM table (doses only)
#'
#' Note: when bioavailability is used for infusions: NONMEM behaves differently from PKPDsim and Monolix,
#' in that rates are not automatically recomputed for infusions where bioavailabiliy also applies.
#' In PKPDsim/Monolix, for a bioavailability of 50%, an AMT of 100 mg and rate of 100mg/hr would be recalculated
#' to 50 mg and 50 mg/hour, respectively, to keep the infusion length the same. This is not the case
#' in NONMEM. Therefore, the easiest way to work around this is for the user to compute the rate manually
#' in NONMEM using custom code. Therefore, we set the `RATE` column to `-1` for such infusions.
#' This applies only to doses with an infusion time into compartments where bioavailability is not 1;
#' other doses keep their rate (0 for bolus and oral doses).
#'
#' @param reg `PKPDsim` regimen, created using `new_regimen()` function
#' @param dose_cmt dosing compartment, if not specified in `reg` object
#' @param n_ind repeat for `n_ind` subjects
#' @param t_obs add observation time(s)
#' @param obs_cmt observation compartment for added observation time(s)
#' @param bioav bioavailability per compartment (numeric, or character for
#'   bioavailability specified as a model parameter)
#' @param rate how to write the rate of infusions into compartments with
#'   bioavailability other than 1. `"nonmem"` (default) sets `RATE` to `-1`, so
#'   that the rate is defined in the NONMEM model. `"explicit"` writes the rate
#'   as `AMT * bioav / t_inf`, which keeps the infusion duration fixed as in the
#'   simulation. Where bioavailability is a model parameter, `"explicit"` keeps
#'   `RATE = -1` and adds the infusion duration in column `DUR` (0 for other
#'   records), so that the NONMEM model can compute the rate as
#'   `F<n> * AMT / DUR`. To scale infusion durations, apply
#'   [apply_duration_scale()] to `reg` first.
#'
#' @export
#' @return Data frame containing doses
regimen_to_nm <- function(
  reg = NULL,
  dose_cmt = 1,
  n_ind = 1,
  t_obs = NULL,
  obs_cmt = 1,
  bioav = NULL,
  rate = c("nonmem", "explicit")
) {
  rate <- match.arg(rate)
  if(is.null(reg) || ! "regimen" %in% class(reg)) {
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
  if(has_t_inf) {
    dat$RATE <- reg$dose_amts / reg$t_inf
    dat$RATE[reg$t_inf == 0] <- 0           # rate of zero indicates bolus
    if(!is.null(bioav)) {
      ## bioavailability per regimen dose. Compartments beyond the length of
      ## `bioav` have a bioavailability of 1, as in the simulation.
      n_dose <- length(reg$dose_times)
      cmt_dose <- rep_len(dose_cmt, n_dose)
      bioav <- unlist(bioav)
      if(length(bioav) < max(cmt_dose)) {
        bioav <- c(bioav, rep(1, max(cmt_dose) - length(bioav)))
      }
      suppressWarnings(
        bioav_dose <- as.numeric(bioav[cmt_dose])
      )
      t_inf <- rep_len(reg$t_inf, n_dose)
      is_infusion <- t_inf > 0
      if(rate == "nonmem" && any(is.na(bioav_dose) & is_infusion)) { # only warn when it actually concerns an infusion
        warning("For compartments where bioavailability is specified as model parameter and not as a number, any infusion rates are not corrected for bioavailability.")
      }
      ## Only set rate to model-specified for infusions into compartments
      ## with bioav != 1. For many IV models, bioav may be set explicitly to 1,
      ## and bolus or oral doses (t_inf = 0) keep a rate of 0.
      model_rate <- is_infusion & (is.na(bioav_dose) | bioav_dose != 1)
      if(rate == "explicit") {
        ## keep the infusion duration and scale the rate by bioavailability, as
        ## in the simulation. Parameter bioavailability stays model-defined,
        ## with the duration in `DUR`.
        numeric_f <- rep(model_rate & !is.na(bioav_dose), n_ind)
        explicit_rate <- rep(rep_len(reg$dose_amts, n_dose) * bioav_dose / t_inf, n_ind)
        dat$RATE[numeric_f] <- explicit_rate[numeric_f]
        model_rate <- model_rate & is.na(bioav_dose)
        if(any(model_rate)) {
          dat$DUR <- 0
          dat$DUR[rep(model_rate, n_ind)] <- rep(t_inf, n_ind)[rep(model_rate, n_ind)]
        }
      }
      if(any(model_rate)) {
        dat$RATE[rep(model_rate, n_ind)] <- -1
        message("Setting rate to be handled in NONMEM model using R parameters.")
      }
    }
  }
  if(!is.null(t_obs)) {
    obs <- data.frame(
      ID = rep(1:n_ind, each = length(t_obs)),
      TIME = rep(t_obs, n_ind))
    obs$CMT <- obs_cmt
    obs$DV <- 0
    obs$AMT <- 0
    obs$EVID <- 0
    obs$MDV <- 0
    if(has_t_inf) {
      obs$RATE <- 0
    }
    if(!is.null(dat$DUR)) {
      obs$DUR <- 0
    }
    dat <- rbind(dat, obs)
    dat <- dat[order(dat$ID, dat$TIME, -dat$EVID, dat$CMT),]
  }
  return(dat)
}
