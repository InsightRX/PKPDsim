## Helper functions for `sim()` that are called for each simulated individual.

#' Apply inter-individual variability to parameters
#'
#' The etas are applied to the first `length(eta)` parameters in the list.
#'
#' @param p list of parameters
#' @param eta vector of random effects for individual
#' @param omega_type `exponential` or `normal`, single value or vector
#' @returns list of parameters
#' @noRd
apply_iiv <- function(p, eta, omega_type = "exponential") {
  n_om <- length(eta)
  if(length(omega_type) == 1) {
    omega_type <- rep(omega_type, n_om)
  } else if(length(omega_type) != n_om) {
    warning("Length of `omega_type` vector is not equal to expected number of omega's. This could lead to errors or unexpected results.")
  }
  idx_om <- 1:n_om
  if(any(omega_type == "exponential")) {
    idx <- (omega_type == "exponential")[idx_om]
    p[idx_om[idx]] <- utils::relist(unlist(utils::as.relistable(p[idx_om])) * exp(eta))[idx]
  }
  if(any(omega_type == "normal")) {
    idx <- (omega_type == "normal")[idx_om]
    p[idx_om[idx]] <- utils::relist(unlist(utils::as.relistable(p[idx_om])) + eta)[idx]
  }
  p
}

#' Prepare the dose information that is passed along with the parameters
#'
#' Removes doses after the maximum simulation time, and ensures an infusion
#' length is available for each dose (if `t_inf` is in the parameter list).
#'
#' @param p list of parameters, including `dose_times`
#' @param t_max maximum simulation time, or NULL
#' @returns list of parameters
#' @noRd
prepare_dose_parameters <- function(p, t_max = NULL) {
  if(!is.null(t_max)) {
    p$dose_times <- p$dose_times[p$dose_times <= t_max]
  }
  if(length(p$t_inf) < length(p$dose_times)) {
    p$t_inf <- rep(p$t_inf[1], length(p$dose_times))
  }
  p
}

#' Set infusion rates in the design
#'
#' This only does something when `t_inf` is supplied in the parameters.
#' Works on the plain `rate` vector instead of assigning into a subset of the
#' data.frame for every dose (slow). Unusual cases (no or NA matches,
#' non-scalar rate) fall back to the data.frame assignment.
#'
#' @param design event table
#' @param p list of parameters, including `dose_times`, `dose_amts`, and
#'   optionally `t_inf`
#' @returns event table
#' @noRd
set_infusion_rates <- function(design, p) {
  rate_vec <- design$rate
  for(k in seq(p$dose_times)) {
    idx_rate <- design$t >= p$dose_times[k] & design$t < (p$dose_times[k] + p$t_inf[k])
    rate_k <- p$dose_amts[k] / p$t_inf[k]
    if(length(idx_rate) == 0 && length(rate_k) == 0) {
      next # no `t_inf` in parameters (the usual case): nothing to assign
    }
    if(length(rate_k) == 1 && length(idx_rate) == length(rate_vec) && !anyNA(idx_rate) && any(idx_rate)) {
      rate_vec[idx_rate] <- rate_k
    } else {
      design$rate <- rate_vec
      design[idx_rate,]$rate <- rate_k
      rate_vec <- design$rate
    }
  }
  design$rate <- rate_vec
  design
}

#' Combine compartment amounts and observations in a single long-format table
#'
#' @param ode_output list with output from ODE solver
#' @param ode ODE model
#' @param id id of individual
#' @param only_obs only return the observations?
#' @returns data.frame or data.table
#' @noRd
format_ode_output <- function(ode_output, ode, id, only_obs = FALSE) {
  ode_output$y <- matrix(unlist(ode_output$y), nrow = length(ode_output$time), byrow = TRUE)
  ode_output <- as.data.frame(ode_output)
  dat <- create_obs_data(
    ode_data = ode_output,
    obs_attr = attr(ode, "obs"),
    id = id
  )
  if(!only_obs) {
    y_cols <- grep("^y", colnames(ode_output))
    comp_labels <- gsub("y\\.", "", colnames(ode_output)[y_cols])
    # If there's just one y column it's called y, not y.1; make sure it gets
    # labeled 1
    comp_labels <- gsub("y", "1", comp_labels)
    dat_comp <- reshape_comp_long(ode_output, y_cols, comp_labels)
    dat_comp$id <- id
    dat <- data.table::rbindlist(list(dat_comp, dat), use.names = TRUE)
  }
  names(dat)[names(dat) == "time"] <- "t"
  dat
}

#' Get the parameters that can be included in the output
#'
#' @param p list of parameters
#' @returns list of parameters, without the dosing information
#' @noRd
get_output_parameters <- function(p) {
  p[!names(p) %in% c("dose_times", "dose_amts", "rate")]
}

#' Calculate covariate values over time, and add to output
#'
#' @param dat simulation output for individual
#' @param design event table
#' @param cov_names names of covariates to add
#' @returns simulation output, with a column for each covariate
#' @noRd
add_covariates_to_output <- function(dat, design, cov_names) {
  # List of data frames for each covariate
  calculated_covs <- lapply(cov_names, function(key) {
    calculated_cov <- unique(
      data.frame(
        t = design$t,
        # calculate covariate values based on time and gradient
        design[[paste0("cov_", key)]] + (design$t - design[[paste0("cov_t_", key)]]) * design[[paste0("gradients_", key)]]
      )
    )
    names(calculated_cov) <- c("t", key)
    calculated_cov
  })
  calculated_covs <- Reduce(
    function(x, y) merge(x, y, by = "t"),
    calculated_covs
  )
  merge(dat, calculated_covs, by = "t", all.x = TRUE)
}
