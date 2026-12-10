## Helper functions for `sim()` that check and prepare the input, before any
## individual is simulated.

#' Get the duration of the steady state regimen that precedes a regimen
#'
#' @param regimen regimen object
#' @returns time between start of steady state dosing and first dose in the
#'   regimen, or 0 if there is no steady state regimen.
#' @noRd
get_ss_duration <- function(regimen) {
  ss_regimen <- regimen$ss_regimen
  if(is.null(ss_regimen)) {
    return(0)
  }
  max(ss_regimen$dose_times) + ss_regimen$interval
}

#' Prepend doses to get to steady state, if defined for the regimen
#'
#' @param regimen regimen object
#' @returns regimen object
#' @noRd
prepend_ss_regimen <- function(regimen) {
  ss_regimen <- regimen$ss_regimen
  if(is.null(ss_regimen)) {
    return(regimen)
  }
  join_regimen(ss_regimen, regimen, interval = ss_regimen$interval)
}

#' Add duplicate "doses" to regimen, e.g. for double-absorption compartments
#'
#' @param regimen regimen object
#' @param ode ODE model
#' @returns regimen object
#' @noRd
add_duplicate_doses <- function(regimen, ode) {
  dose <- attr(ode, "dose")
  if(is.null(dose$duplicate)) {
    return(regimen)
  }
  if(is.null(regimen$cmt)) {
    regimen$cmt <- dose$cmt
  }
  regimen_dupl <- regimen
  for(cmt in dose$duplicate) {
    regimen_dupl$cmt <- cmt
    regimen <- merge_regimen(list(regimen, regimen_dupl))
  }
  regimen
}

#' Shift the times of all covariates
#'
#' @param covariates list of covariates, or NULL
#' @param t_init,t_ss times to add to the covariate times
#' @returns list of covariates, or NULL
#' @noRd
shift_covariates <- function(covariates, t_init, t_ss) {
  for(key in names(covariates)) {
    covariates[[key]] <- new_covariate(
      value = covariates[[key]]$value,
      times = covariates[[key]]$times + t_init + t_ss,
      implementation = covariates[[key]]$implementation
    )
  }
  covariates
}

#' Set IOV (kappa) parameters that are required by the model but not specified
#' by the user to 0, i.e. no IOV.
#'
#' @param parameters list of parameters
#' @param ode ODE model
#' @param verbose show more output
#' @returns list of parameters
#' @noRd
add_kappa_parameters <- function(parameters, ode, verbose = FALSE) {
  p_kappa <- grep("kappa_", attr(ode, "parameters"), value = TRUE)
  if(length(p_kappa) > 0 && verbose) {
    message("Some IOV parameters (kappa) not supplied, setting to 0.")
  }
  for(key in p_kappa) {
    if(is.null(parameters[[key]])) parameters[[key]] <- 0
  }
  parameters
}

#' Check that the IOV bins requested match with the model
#'
#' @param iov_bins vector of IOV bin separators, or NULL
#' @param ode ODE model
#' @returns NULL (invisible). Throws error or warning on mismatch.
#' @noRd
check_iov_bins <- function(iov_bins, ode) {
  n_bins <- attr(ode, "iov")$n_bins
  if(is.null(n_bins)) {
    return(invisible(NULL))
  }
  if(!is.null(iov_bins) && n_bins == 1) {
    stop("No IOV implemented for this model, please set `iov_bins` argument to `NULL`.")
  }
  if(n_bins > 1) {
    if(n_bins < (length(iov_bins)-1)) {
      stop("Number of allowed IOV bins for model is lower than number of bins supplied in `iov_bins`. Please reduce the number of requested IOV bins in the `sim()` call, or increase the number of IOV bins allowed for the model.")
    } else if (n_bins > (length(iov_bins)-1)) {
      warning("Number of allowed IOV bins for model is higher than number of bins supplied in `iov_bins`.")
    }
  }
  invisible(NULL)
}

#' Check that the model is specified and can be used for simulation
#'
#' @param ode ODE model
#' @param analytical name of analytical model
#' @returns NULL (invisible). Throws error when model not specified correctly.
#' @noRd
check_sim_model <- function(ode, analytical) {
  ## test_pointer looks if the model is in memory, will throw error if needs to be recompiled.
  test_pointer(ode)
  if(is.null(ode) && is.null(analytical)) {
    stop("Either an ODE system (`ode`) or an analytical equation (`analytical`) should be provided to `sim()`")
  }
  if(is.null(analytical) && !isTRUE(attr(ode, "cpp"))) {
    stop("Sorry. Non-C++ functions are deprecated as input for ODE.")
  }
  invisible(NULL)
}

#' Check that required arguments for simulation are specified
#'
#' @param parameters list of parameters
#' @param parameters_table parameters for population
#' @param regimen regimen object
#' @returns NULL (invisible). Throws error when a required argument is missing.
#' @noRd
check_required_args <- function(parameters, parameters_table, regimen) {
  if(is.null(parameters) && is.null(parameters_table)) {
    stop("Please specify 'parameters' (or `parameters_table`) for the model.")
  }
  if(is.null(regimen)) {
    stop("Please specify a regimen created using the `new_regimen()` function.")
  }
  invisible(NULL)
}

#' Check covariates for an individual, and convert numeric values to covariates
#'
#' @param covariates list of covariates, or NULL
#' @param covariates_table covariates for population, or NULL
#' @returns list of covariates, or NULL
#' @noRd
parse_covariates <- function(covariates, covariates_table = NULL) {
  if(is.null(covariates)) {
    return(NULL)
  }
  if(!is.null(covariates_table)) {
    stop("Both `covariates` and `covariates_table` are specified!")
  }
  if(!inherits(covariates, "list")) {
    stop("Covariates need to be specified as a list!")
  }
  for(key in names(covariates)) {
    if(inherits(covariates[[key]], "numeric")) { # auto-conversion for convenience
      covariates[[key]] <- new_covariate(covariates[[key]])
    }
  }
  covariates
}

#' Convert parameters for population to list of parameters per individual
#'
#' @param parameters_table parameters for population, or NULL
#' @returns list of lists, or NULL
#' @noRd
parse_parameters_table <- function(parameters_table) {
  if(is.null(parameters_table)) {
    return(NULL)
  }
  if(inherits(parameters_table, "data.frame")) {
    parameters_table <- table_to_list(parameters_table)
  }
  if(!inherits(parameters_table, "list")) {
    stop("Sorry, covariates for population seem to be misspecified. See manual for more information.")
  }
  parameters_table
}

#' Convert covariates for population to list of covariates per individual
#'
#' @param covariates_table covariates for population, or NULL
#' @param covariates_implementation list of implementation methods
#' @returns list of lists, or NULL
#' @noRd
parse_covariates_table <- function(covariates_table, covariates_implementation = list()) {
  if(is.null(covariates_table)) {
    return(NULL)
  }
  if(inherits(covariates_table, "data.frame")) {
    covariates_table <- covariates_table_to_list(covariates_table, covariates_implementation)
  }
  if(!inherits(covariates_table, "list")) {
    stop("Sorry, covariates for population seem to be misspecified. See manual for more information.")
  }
  covariates_table
}

#' Check that all parameters required by the ODE model are specified
#'
#' @param ode ODE model
#' @param p list of parameters (for single individual)
#' @param covariates list of covariates
#' @returns NULL (invisible). Throws error when parameters are missing.
#' @noRd
check_model_parameters <- function(ode, p, covariates = NULL) {
  pars_ode <- attr(ode, "parameters")
  rates <- paste0("rate[", 0:(attr(ode, "size")-1), "]")
  if(!all(pars_ode %in% c(names(p), rates))) {
    missing_pars <- setdiff(pars_ode, c(names(p), names(covariates)))
    stop("Not all parameters for this model have been specified. Missing: \n  ", paste(missing_pars, collapse=", "))
  }
  invisible(NULL)
}

#' Check that all covariates required by the ODE model are specified
#'
#' @param ode ODE model
#' @param covariates list of covariates (for single individual)
#' @returns NULL (invisible). Throws error when covariates are missing.
#' @noRd
check_model_covariates <- function(ode, covariates = NULL) {
  covs_ode <- attr(ode, "covariates")
  missing_covs <- setdiff(covs_ode, names(covariates))
  if(all(covs_ode != "") && length(missing_covs) > 0) {
    stop("Not all covariates for this model have been specified. Missing: \n  ", paste(missing_covs, collapse=", "))
  }
  invisible(NULL)
}

#' Get mixture model definition from model, and check it against other input
#'
#' @param ode ODE model
#' @param mixture_group vector of mixture groups, or NULL
#' @param parameters_table list of parameters per individual, or NULL
#' @param covariates_table list of covariates per individual, or NULL
#' @param verbose show more output
#' @returns list with mixture definition (including element `parameter`), or
#'   NULL if not a mixture model
#' @noRd
get_mixture <- function(
  ode,
  mixture_group = NULL,
  parameters_table = NULL,
  covariates_table = NULL,
  verbose = FALSE
) {
  if(is.null(attr(ode, "mixture"))) {
    return(NULL)
  }
  mixture <- attr(ode, "mixture")[[1]]
  mixture$parameter <- names(attr(ode, "mixture"))[[1]]
  if(!is.null(parameters_table) && length(parameters_table) != length(mixture_group)) {
    stop("Length of `mixture_group` vector should be same as length of `parameters_table`.")
  }
  if(!is.null(covariates_table) && length(covariates_table) != length(mixture_group)) {
    stop("Length of `mixture_group` vector should be same as length of `covariates_table`.")
  }
  if(is.null(mixture_group) && verbose) {
    message(paste0(
      "No `mixture_group` supplied, using value specified in `parameters` for ",
      mixture$parameter, "."
    ))
  }
  mixture
}

#' Sample random effects (etas)
#'
#' @param omega_mat full omega matrix
#' @param n_ind number of individuals
#' @param sequence pseudo-random sequence to use, or NULL
#' @returns matrix with individuals as rows, and random effects as columns
#' @noRd
sample_etas <- function(omega_mat, n_ind, sequence = NULL) {
  etas <- mvrnorm2(
    n = n_ind,
    mu = rep(0, nrow(omega_mat)),
    Sigma = omega_mat,
    sequence = sequence
  )
  if(n_ind == 1) {
    etas <- t(matrix(etas))
  }
  etas
}

#' Simulate using analytical equations (ADVAN)
#'
#' @inheritParams sim
#' @returns data.frame with simulation output
#' @noRd
sim_analytical <- function(
  analytical,
  regimen,
  parameters,
  t_obs,
  covariates = NULL,
  covariate_model = NULL,
  extra_t_obs = TRUE
) {
  ana_model <- advan(analytical, cpp = TRUE)
  simdata <- advan_create_data(
    regimen = regimen,
    parameters = parameters,
    cmts = attr(ana_model, "cmt"),
    t_obs = t_obs,
    covariates = covariates,
    covariate_model = covariate_model
  )
  advan_parse_output(
    ana_model(simdata),
    cmts = attr(ana_model, "cmt"),
    t_obs = t_obs,
    extra_t_obs = extra_t_obs,
    regimen = regimen
  )
}
