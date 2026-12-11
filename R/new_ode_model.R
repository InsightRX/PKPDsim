#' Create new ODE model
#'
#' @param model model name from model library
#' @param code C++ code specifying ODE system
#' @param pk_code C++ code called at any event, i.e. at the start of each
#'   integration interval between consecutive event-table rows (doses, infusion
#'   ends, covariate update times, and requested observation times). Variables
#'   computed here are held constant over the interval. Time-varying covariates
#'   with `implementation = "interpolate"` take their interpolated value at the
#'   *end* of the interval, analogous to NONMEM's `$PK` (next observation
#'   carried backward). As a consequence, results can depend on which
#'   observation times are requested. To have a covariate effect follow the
#'   interpolated covariate continuously, put the covariate-dependent
#'   expression in `code` instead. See [new_covariate()] for details.
#' @param dose_code C++ code called at dose event only
#' @param file file containing C++ code
#' @param func R function to be used with deSolve library
#' @param state_init vector of state init
#' @param parameters list or vector of parameter values
#' @param reparametrization list of parameters with definitions that reparametrize the linear PK model to a 1-, 2- o4 3-compartment PK with standardized parametrization.
#' @param mixture for mixture models, provide a list of the parameter associated with the mixture and it's possible values and probabilities (of the first value), e.g. `list(CL = list(value = c(10, 20), probability = 0.3)`.
#' @param units list or vector of parameter units
#' @param size size of state vector for model. Size will be extracted automatically from supplied code, use this argument to override.
#' @param lagtime lag time
#' @param obs list with "scale": character string with definition for scale, e.g. "V" or "V*(WT/70)". If NULL, scale defaults to 1., and "cmt" the observation compartment
#' @param dose specify default dose compartment, e.g. list(cmt = 1)
#' @param covariates specify covariates, either as a character vector or a list. if specified as list, it allows use of timevarying covariates (see `new_covariate()` function for more info)
#' @param declare_variables declare variables
#' @param fixed parameters that should not have iiv added.
#' @param iiv inter-individual variability, can optionally be added to library
#' @param iov inter-occasion variability, can optionally be added to library
#' @param development Information about the model development population, can optionally be added to library
#' @param omega_matrix variance-covariance matrix for inter-individual variability, can optionally be added to library
#' @param ruv residual variability, can optionally be added to library
#' @param ltbs log-transform both sides. Not used in simulations, only for fitting (sets attribute `ltbs`).
#' @param misc a list of miscellaneous model metadata
#' @param cmt_mapping list indicating which administration routes apply to which compartments. Example: `list("oral" = 1, "infusion" = 2)`
#' @param int_step_size step size for integrator. Can be pre-specified for model, to override default for `sim_ode()`
#' @param default_parameters population or specific patient values, can optionally be added to library
#' @param cpp_show_code show generated C++ code
#' @param package package name when saving as package
#' @param test_file optional test file to be included with package
#' @param install install package after compilation?
#' @param folder base folder name to create package in
#' @param lib_location install into folder (`--library` argument)
#' @param verbose show more output
#' @param as_is use C-code as-is, don't substitute line-endings or shift indices
#' @param nonmem add NONMEM code as attribute to model object
#' @param comments comments for model
#' @param version number of library
#' @param quiet passed on to `system2` as setting for stderr and stdout; how to
#' output cmd line output. Default (`""`) is R console, NULL or FALSE discards.
#' TRUE captures the output and saves as a file.
#' @param definition optional, filename for the JSON file the full definition
#' for the model. The definition file will be stored as `definition.json` in the
#' resulting package.
#' @param ferx add FeRx code as attribute to model object
#' @export
#' @return If package name is NULL, returns the model object. Otherwise has no
#'   return value.
new_ode_model <- function (model = NULL,
                           code = NULL,
                           pk_code = NULL,
                           dose_code = NULL,
                           file = NULL,
                           func = NULL,
                           state_init = NULL,
                           parameters = NULL,
                           reparametrization = NULL,
                           mixture = NULL,
                           units = NULL,
                           size = NULL,
                           lagtime = NULL,
                           obs = list("cmt" = 1, "scale" = 1),
                           dose = list("cmt" = 1),
                           covariates = NULL,
                           declare_variables = NULL,
                           iiv = NULL,
                           iov = NULL,
                           development = NULL,
                           omega_matrix = NULL,
                           ruv = NULL,
                           ltbs = NULL,
                           misc = NULL,
                           cmt_mapping = NULL,
                           int_step_size = NULL,
                           default_parameters = NULL,
                           fixed = NULL,
                           cpp_show_code = FALSE,
                           package = NULL,
                           test_file = NULL,
                           install = TRUE,
                           folder = NULL,
                           lib_location = NULL,
                           verbose = FALSE,
                           as_is = FALSE,
                           nonmem = NULL,
                           comments = NULL,
                           version = "0.1.0",
                           quiet = "",
                           definition = NULL,
                           ferx = NULL
                          ) {
  check_model_supplied(model, code, file, func)
  if(!is.null(func)) {
    return(new_ode_model_from_function(func))
  }

  ## ODE code and compartments
  if(!is.null(model)) {
    library_model <- get_library_model(model)
    code <- library_model$code
    obs <- library_model$obs
    dose <- library_model$dose
    size <- library_model$size
  }
  code <- remove_code_comments(code)
  if(inherits(state_init, "character")) {
    code <- standardize_ode_code(code)
  }
  init <- prepare_state_init(state_init)
  size <- determine_model_size(size, code)

  ## Variability
  check_omega_matrix(omega_matrix)
  model_iov <- add_iov(
    iov = iov,
    code = code,
    pk_code = pk_code,
    parameters = parameters,
    default_parameters = default_parameters,
    declare_variables = declare_variables
  )
  code <- model_iov$code
  pk_code <- model_iov$pk_code

  ## Parameters, covariates, and variables
  variables <- model_iov$declare_variables
  parameters <- get_parameter_names(
    parameters = model_iov$parameters,
    code = code,
    pk_code = pk_code,
    state_init = init$state_init,
    declare_variables = variables
  )
  check_mixture_model(mixture, parameters)
  cov_names <- get_covariate_names(covariates)
  check_covariate_overlap(cov_names, variables)
  declare_variables <- c(variables, get_covariate_variables(cov_names))

  ## Observations and doses
  obs <- check_obs_input(obs)
  if(is.null(dose$cmt)) {
    dose$cmt <- 1
  }

  ## Full specification of the model
  spec <- list(
    code = cleanup_code(code),
    pk_code = cleanup_code(pk_code),
    dose_code = cleanup_code(dose_code),
    state_init = init$state_init,
    size = size,
    required_parameters = get_required_parameters(parameters, declare_variables),
    default_parameters = model_iov$default_parameters,
    units = units,
    fixed = fixed,
    reparametrization = reparametrization,
    mixture = mixture,
    cov_names = cov_names,
    variables = variables,
    obs = obs,
    dose = dose,
    lagtime = lagtime,
    cmt_mapping = cmt_mapping,
    iiv = iiv,
    iov = model_iov$iov,
    omega_matrix = omega_matrix,
    ruv = ruv,
    ltbs = ltbs,
    int_step_size = int_step_size,
    development = development,
    misc = misc,
    comments = comments,
    nonmem = nonmem,
    ferx = ferx
  )

  compiled <- compile_sim_cpp(
    code = spec$code,
    pk_code = spec$pk_code,
    dose_code = spec$dose_code,
    size = spec$size,
    p = parameters,
    cpp_show_code = cpp_show_code,
    code_init = init$code_init,
    state_init = spec$state_init,
    declare_variables = declare_variables,
    variables = spec$variables,
    covariates = covariates,
    obs = spec$obs,
    dose = spec$dose,
    verbose = verbose,
    compile = is.null(package), # don't compile if saving as package
    as_is = as_is,
    iov = spec$iov
  )
  sim_func <- take_compiled_function()

  if(is.null(package)) {
    return(create_model_object(sim_func, spec))
  }

  pkg_folder <- write_model_package(
    spec = spec,
    cpp_code = compiled$cpp,
    package = package,
    folder = folder,
    version = version,
    definition = definition,
    test_file = test_file,
    verbose = verbose
  )
  if(install) {
    install_model_package(pkg_folder, lib_location, quiet)
  } else {
    build_model_package(pkg_folder, package, version, quiet)
  }
  return()
}
