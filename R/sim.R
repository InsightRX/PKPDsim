#' Simulate ODE or analytical equation
#'
#' Simulates a specified regimen using ODE system or analytical equation
#'
#' @param ode function describing the ODE system
#' @param analytical string specifying analytical equation model to use (similar to ADVAN1-5 in NONMEM). If specified, will not use ODEs.
#' @param parameters model parameters
#' @param parameters_table dataframe of parameters (with parameters as columns) containing parameter estimates for individuals to simulate. Formats accepted: data.frame, data.table, or list of lists.
#' @param mixture_group mixture group for models containing mixtures. If
#'   individual PK parameters are supplied, this value should be `NULL`. If
#'   population PK parameters are supplied, a value of `1` or `2` should be
#'   passed, since currently only two mixture groups are supported.
#' @param omega vector describing the lower-diagonal of the between-subject variability matrix
#' @param omega_type `exponential` or `normal`, specified as vector or single 
#' value. This specifies the shape of the between-subject variability terms.
#' `exponential` corresponds to this NONMEM code `PAR = TVPAR * EXP(ETA(x))`, 
#' while `normal` corresponds to `PAR = TVPAR + ETA(x)`. Default is
#' `exponential`.
#' @param res_var residual variability. Expected a list with arguments `prop`, `add`, and/or `exp`. NULL by default.
#' @param iov_bins allow override of the default IOV bins for a model. Specified
#' as a vector of timepoints specifying the bin separators, e.g.
#' `iov_bins = c(0, 24, 48, 72, 9999)`. A warning will be thrown when less bins
#' are requested than was defined for the model during compilation. When the
#' number of bins is higher than defined for the model an error will be thrown.
#' @param seed set seed for reproducible results
#' @param sequence if not NULL specifies the pseudo-random sequence to use, e.g. "halton" or "sobol". See `mvrnorm2` for more details.
#' @param n_ind number of individuals to simulate
#' @param event_table use a previously created `design` object used for ODE simulation instead of calling create_event_table() to create a new one. Especially useful for repeated calling of sim(), such as in optimizations or optimal design analysis. Also see `sim_core()` for even faster simulations using precalculated `design` objects.
#' @param regimen a regimen object created using the regimen() function
#' @param lagtime either a value (numeric) or a parameter (character) or NULL.
#' @param A_init vector with the initial state of the ODE system
#' @param covariates list of covariates (for single individual) created using `new_covariate()` function
#' @param covariates_table data.frame (or unnamed list of named lists per individual) with covariate values
#' @param covariates_implementation used only for `covariates_table`, a named list of covariate implementation methods per covariate, e.g. `list(WT = "interpolate", BIN = "locf")`
#' @param covariate_model R code used to pre-calculate effective parameters for use in ADVAN-style analytical equations. Not used in ODE simulations.
#' @param only_obs only return the observations
#' @param obs_step_size the step size between the observations
#' @param int_step_size the step size for the numerical integrator
#' @param t_max maximum simulation time, if not specified will pick the end of the regimen as maximum
#' @param t_obs vector of observation times, only output these values (only used when t_obs==NULL)
#' @param t_tte vector of observation times for time-to-event simulation
#' @param t_init initialization time before first dose, default 0.
#' @param obs_type vector of observation types. Only valid in combination with equal length vector `t_obs`.
#' @param duplicate_t_obs allow duplicate t_obs in output? E.g. for optimal design calculations when t_obs = c(0,1,2,2,3). Default is FALSE.
#' @param extra_t_obs include extra t_obs in output for bolus doses? This is only activated when `t_obs` is not specified manually. E.g. for a bolus dose at t=24, if FALSE, PKPDsim will output only the trough, so for bolus doses you might want to switch this setting to TRUE. When set to "auto" (default), it will be TRUE by default, but will switch to FALSE whenever `t_obs` is specified manually.
#' @param rtte should repeated events be allowed (FALSE by default)
#' @param output_include list specifying what to include in output table, with keys `parameters` and `covariates`. Both are FALSE by default.
#' @param checks perform input checks? Default is TRUE. For calculations where sim_ode is invoked many times (e.g. population estimation, optimal design) it makes sense to switch this to FALSE (after confirming the input is correct) to improve speed.
#' @param return_event_table return the event table for the simulation only, does not run the actual simulation. Useful for iterative use of sim().
#' @param return_design returns the design (event table and several other details) for the simulation, does not run the actual simulation. Useful for iterative functions like estimation in combination with `sim_core()`, e.g. for estimation and optimal design.
#' @param verbose show more output
#' 
#' @return a data frame of compartments with associated concentrations at requested times
#' @export
#' @seealso \link{sim_ode_shiny}
#' @return Simulated regimen
#' @examples
#' \donttest{
#' p <- list(
#'   CL = 38.48,
#'   V  = 7.4,
#'   Q  = 7.844,
#'   V2 = 5.19,
#'   Q2  = 9.324,
#'   V3 = 111
#' )
#'
#' omega <- c(0.3,       # IIV CL
#'            0.1, 0.3)  # IIV V
#'
#' r1 <- new_regimen(
#'   amt = 100,
#'   times = c(0, 24, 36),
#'   type = "infusion"
#' )
#'
#' mod <- new_ode_model("pk_3cmt_iv")
#' dat <- sim(
#'   ode = mod,
#'   parameters = p,
#'   omega = omega,
#'   n_ind = 20,
#'   regimen = r1
#' )
#' }
sim <- function (ode = NULL,
                 analytical = NULL,
                 parameters = NULL,
                 parameters_table = NULL,
                 mixture_group = NULL,
                 omega = NULL,
                 omega_type = "exponential",
                 res_var = NULL,
                 iov_bins = NULL,
                 seed = NULL,
                 sequence = NULL,
                 n_ind = 1,
                 event_table = NULL,
                 regimen = NULL,
                 lagtime = NULL,
                 covariates = NULL,
                 covariates_table = NULL,
                 covariates_implementation = list(),
                 covariate_model = NULL,
                 A_init = NULL,
                 only_obs = FALSE,
                 obs_step_size = NULL,
                 int_step_size = 0.01,
                 t_max = NULL,
                 t_obs = NULL,
                 t_tte = NULL,
                 t_init = 0,
                 obs_type = NULL,
                 duplicate_t_obs = FALSE,
                 extra_t_obs = TRUE,
                 rtte = FALSE,
                 checks = TRUE,
                 verbose = FALSE,
                 return_event_table = FALSE,
                 return_design = FALSE,
                 output_include = list(parameters = FALSE, covariates = FALSE)
                 ) {

  if(!is.null(t_obs)) {
    extra_t_obs <- FALSE # when t_obs specified manually, we want to return the exact requested timepoints without any duplicates
    t_obs <- round(t_obs, 6)
  }
  if(!is.null(seed)) {
    set.seed(seed)
  }
  is_option_set <- function(x) !is.null(x) && x # for `output_include`

  ## Prepare regimen, and shift times for steady state and initialization
  regimen_orig <- regimen
  # if we have both TDM before the first dose and steady state dosing, we want
  # to shift dosing only as much as we need to. Keep t_init and t_ss as separate
  # variables, however, since we need to refer to these time shifts in different
  # places.
  t_ss <- get_ss_duration(regimen)
  t_init <- pmax(0, t_init - t_ss)
  t_shift <- t_init + t_ss
  t_obs_orig <- t_obs + t_init
  if (!is.null(t_max)) t_max <- t_max + t_init + t_ss
  regimen <- prepend_ss_regimen(regimen)
  regimen <- add_duplicate_doses(regimen, ode)
  lagtime <- parse_lagtime(lagtime, ode, parameters)
  if(!is.null(attr(ode, "dose")$duration_scale)) {
    regimen <- apply_duration_scale(
      regimen,
      attr(ode, "dose")$duration_scale,
      parameters,
      attr(ode, "cmt_mapping")
    )
  }
  if(t_init != 0 || t_ss != 0) {
    regimen$dose_times <- regimen$dose_times + t_init
    if (!is.null(covariates)) {
      covariates <- shift_covariates(covariates, t_init, t_ss)
    } else if (!is.null(covariates_table)) {
      covariates_table$t <- covariates_table$t + t_init + t_ss
    }
  }

  ## Check and parse input
  p <- as.list(parameters)
  if(checks) {
    if(!is.null(parameters) && !is.null(parameters_table)) {
      stop("Both `parameters` and `parameters_table` are specified!")
    }
    check_sim_model(ode, analytical)
    parameters <- add_kappa_parameters(parameters, ode, verbose)
    p <- as.list(parameters)
    check_iov_bins(iov_bins, ode)
    check_required_args(parameters, parameters_table, regimen)
    covariates <- parse_covariates(covariates, covariates_table)
    parameters_table <- parse_parameters_table(parameters_table)
    if(!is.null(parameters_table)) {
      n_ind <- length(parameters_table)
      p <- parameters_table[[1]]
    }
    covariates_table <- parse_covariates_table(covariates_table, covariates_implementation)
    if(!is.null(covariates_table)) {
      n_ind <- length(covariates_table)
      message(paste0("Simulating ", n_ind, " individuals."))
    }
    if(is.null(analytical)) {
      check_model_parameters(ode, p, covariates)
      check_model_covariates(
        ode,
        if(is.null(covariates_table)) covariates else covariates_table[[1]]
      )
    }
    if(!inherits(regimen, c("regimen", "regimen_multiple"))) {
      stop("Please create a regimen using the new_regimen() function!")
    }
    if(verbose) {
      message("Simulating...")
    }
  }

  ## Sample inter-individual variability
  if(!is.null(omega)) {
    omega_mat <- triangle_to_full(omega)
    etas <- sample_etas(omega_mat, n_ind, sequence)
  }

  ## Create the design (event table)
  multiple_regimens <- inherits(regimen, "regimen_multiple")
  if(multiple_regimens) { # designs are created per individual, below
    n_ind <- length(regimen)
  } else {
    if(is.null(t_obs)) {
      # find reasonable default to output. Since regimen has already been
      # updated to include steady state doses, do not need to pass t_ss
      t_obs <- get_t_obs_from_regimen(
        regimen, obs_step_size, t_max,
        covariates, extra_t_obs, t_init = t_init
      )
    }
    if(is.null(obs_type)) {
      obs_type <- rep(1, length(t_obs))
    }
    if(is.null(event_table)) {
      design <- create_event_table(
        regimen, t_max, t_obs, t_tte, t_init = t_shift, p,
        if(is.null(covariates_table)) covariates else covariates_table[[1]],
        model = ode, obs_type = obs_type
      )
      if(return_event_table) {
        return(design)
      }
    } else {
      design <- event_table
    }
    p$dose_times <- regimen$dose_times
    p$dose_amts  <- regimen$dose_amts
  }

  ## Use analytical equations (ADVAN):
  if(!is.null(analytical)) {
    return(sim_analytical(
      analytical,
      regimen = regimen,
      parameters = parameters,
      t_obs = t_obs,
      covariates = covariates,
      covariate_model = covariate_model,
      extra_t_obs = extra_t_obs
    ))
  }

  ## Continue with ODE simulation
  if(multiple_regimens && !is.null(covariates_table)) {
    stop("Sorry, can't simulate multiple regimens for a population in single call to PKPDsim. Use a loop instead.")
  }
  if(is.null(A_init)) {
    A_init <- rep(0, attr(ode, "size"))
  }
  if(is.null(iov_bins)) {
    iov_bins <- c(0, 99999) # dummy
  }
  mixture <- get_mixture(ode, mixture_group, parameters_table, covariates_table, verbose)
  ## Override integrator step size if precision tied to model
  if(!is.null(attr(ode, "int_step_size"))) {
    int_step_size <- as.num(attr(ode, "int_step_size"))
  }
  comb <- vector(mode = "list", length = n_ind)
  for (i in 1:n_ind) {
    ## Individual parameters, covariates, and design
    p_i <- if(is.null(parameters_table)) p else parameters_table[[i]]
    if(!is.null(mixture) && !is.null(mixture_group)) {
      p_i[[mixture$parameter]] <- mixture$values[mixture_group[i]]
    }
    covariates_i <- if(is.null(covariates_table)) covariates else covariates_table[[i]]
    if(multiple_regimens) {
      if(is.null(t_obs)) { # find reasonable default to output
        t_obs <- get_t_obs_from_regimen(
          regimen[[i]], obs_step_size, t_max,
          covariates, extra_t_obs)
      }
      if(is.null(obs_type)) {
        obs_type <- rep(1, length(t_obs))
      }
      design_i <- create_event_table(regimen[[i]], t_max, t_obs, t_tte, t_init = t_shift, p_i, covariates_i)
      p_i$dose_times <- regimen[[i]]$dose_times
      p_i$dose_amts <- regimen[[i]]$dose_amts
    } else if(!is.null(covariates_table)) {
      design_i <- create_event_table(regimen, t_max, t_obs, t_tte, t_init = t_shift, p, covariates_i, model = ode, obs_type = obs_type)
    } else {
      design_i <- design
    }
    # design_i will already have adjusted t_obs for t_init and t_ss but we need
    # it updated in this scope too. Ensure precision is not too high.
    # TODO: this shifts `t_obs` again for every individual, so with `t_init` or
    # steady state dosing the output is incorrect when `n_ind` > 1.
    t_obs <- round(t_obs + t_init + t_ss, 6)
    if(!is.null(omega)) {
      p_i <- apply_iiv(p_i, etas[i,], omega_type)
    }
    p_i <- prepare_dose_parameters(p_i, t_max)
    design_i <- set_infusion_rates(design_i, p_i)
    p_i$rate <- 0

    if(return_design) {
      return(list(
        A_init = A_init,
        design = design_i,
        p = p_i,
        int_step_size = int_step_size,
        t_obs = t_obs,
        t_obs_orig = t_obs_orig,
        obs_type = obs_type,
        iov_bins = iov_bins
      ))
    }

    #################### Main call to ODE solver #######################
    tmp <- ode(A_init, design_i, p_i, iov_bins, lagtime, int_step_size)
    ####################################################################

    dat_ind <- format_ode_output(tmp, ode, id = i, only_obs = only_obs)

    ## Add parameters, variables and/or covariates, if needed. Implementation is slow, can be improved.
    if(is_option_set(output_include$parameters)) {
      # These should be single values, so ok to repeat them for every row in
      # the data
      dat_ind <- cbind(dat_ind, as.data.frame(get_output_parameters(p_i)))
    }
    cov_names <- NULL
    if(is_option_set(output_include$covariates) && (!is.null(covariates) || !is.null(covariates_table))) {
      cov_names <- names(covariates_i)
      dat_ind <- add_covariates_to_output(dat_ind, design_i, cov_names)
    }
    var_names <- setdiff(attr(ode, "variables"), c(cov_names, "NULL"))
    if(is.null(output_include$variables) || isFALSE(output_include$variables)) {
      ## Drop variable names if not requested
      dat_ind[names(dat_ind) %in% var_names] <- NULL
    }

    comb[[i]] <- dat_ind
  }
  comb <- data.table::rbindlist(comb, use.names = TRUE)

  ## Select the requested observations
  par_names <- NULL
  if(is_option_set(output_include$parameters)) {
    par_names <- names(get_output_parameters(p_i))
  }
  extra_cols <- unique(c(par_names, cov_names, var_names))
  extra_cols <- intersect(extra_cols, names(comb)) # only cols that appear in data
  comb <- remove_duplicate_rows(
    comb,
    dose_times = design_i[design_i$evid > 0, ]$t,
    extra_t_obs = extra_t_obs
  )
  comb <- select_requested_obs(comb, t_obs, obs_type, extra_cols)

  ## Undo time shifts. Not in one step, to avoid differences in rounding.
  comb$t <- comb$t - t_ss
  comb$t <- comb$t - t_init

  ## add residual variability
  if(!is.null(res_var)) {
    comb[comb$comp == 'obs',]$y <- add_ruv(
      x = comb[comb$comp == 'obs',]$y,
      ruv = res_var,
      obs_type = comb[comb$comp == 'obs',]$obs_type)
  }

  class(comb) <- c("PKPDsim_data", class(comb))
  attr(comb, "regimen") <- regimen_orig
  attr(comb, "ode_code") <- attr(ode, "code")
  attr(comb, "parameters") <- attr(ode, "parameters")
  return(comb)
}
