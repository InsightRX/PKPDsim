#' Load model definition from API, and compile to R library
#'
#' @param url URL or file path to JSON representation of model
#' @param model model id (used in messages)
#' @param nonmem URL or file path to NONMEM file. Only read when the model
#' definition lists a NONMEM implementation, otherwise ignored with a warning.
#' @param verbose verbosity (T/F)
#' @param get_definition return only the model definition, do not compile
#' @param to_package compile to package?
#' @param force force install even if same version number of model already installed.
#' @param install_all force install all, even if model inactive
#' @param ferx URL or file path to FeRx file. Only read when the model
#' definition lists a FeRx implementation, otherwise ignored with a warning.
#' @param ... arguments passed to `new_ode_model()` function
#' @export
#' @return Model object created with [PKPDsim::new_ode_model()]
#' @md
model_from_api <- function(url,
                           model = NULL,
                           nonmem = NULL,
                           verbose = TRUE,
                           get_definition = FALSE,
                           to_package = FALSE,
                           force = FALSE,
                           install_all = FALSE,
                           ferx = NULL,
                           ...) {
  def <- read_model_json(url)
  if(verbose) {
    message("- Retrieving model definition (", model, ")...")
  }
  if(is.null(def) || is.null(def$ode_code)) {
    stop("Returned model definition is empty, please make sure the specified URL or path is correct.")
  }
  if(get_definition) {
    return(def)
  }
  if(!isTRUE(def$build) && !install_all) {
    message(paste0("- Model ", model, " not flagged for building, skipping compilation. Use `install_all=TRUE` to force build."))
  }
  if(isTRUE(def$misc$init_parameter) && !is.null(def$misc$model_type)) {
    ## Add a parameter and initialization code for setting the initial concentration based on a TDM value
    def <- define_tdm_init_model(def)
  }
  nonmem <- read_implementation(nonmem, def$implementations$nonmem, "nonmem", "NONMEM")
  ferx <- read_implementation(ferx, def$implementations$ferx, "ferx", "FeRx")
  if(is.null(def$comments)) def$comments <- ""
  mod <- NULL
  if(isTRUE(def$build) || install_all) {
    build <- TRUE
    package <- NULL
    if(to_package) {
      package <- gsub("_", "", def$id)
    }
    if(!force) {
      build <- is_newer_package(package, def$version)
    }
    if(build) {
      if(verbose) {
        message("- Compiling model.")
      }
      mod <- PKPDsim::new_ode_model(
        code = def$ode_code,
        pk_code = def$pk_code,
        dose_code = def$dose_code,
        obs = def$obs,
        dose = def$dose,
        size = def$n_comp,
        parameters = names(def$parameters),
        reparametrization = def$reparametrization,
        mixture = def$mixture,
        units = def$units,
        declare_variables = def$variables,
        covariates = def$covariates,
        as_is = TRUE,
        package = package,
        iiv = def$iiv,
        iov = def$iov,
        development = def$development,
        omega_matrix = def$omega_matrix,
        ruv = def$ruv,
        ltbs = def$ltbs,
        misc = def$misc,
        cmt_mapping = def$cmt_mapping,
        lagtime = def$lagtime,
        default_parameters = def$parameters,
        fixed = get_fixed_parameters(def),
        state_init = def$state_init,
        verbose = verbose,
        nonmem = nonmem,
        ferx = ferx,
        int_step_size = def$simulation$int_step_size,
        comments = stringr::str_replace_all(def$comments, '\\"', ""),
        version = ifelse(!is.null(def$version), def$version, "0.1.0"),
        definition = url,
        ...
      )
    }
  }
  if(!is.null(mod)) {
    return(mod)
  }
}

#' Read a NONMEM or FeRx implementation file, if the model definition lists it
#'
#' @param path path to the file, or `NULL`
#' @param listed the entry in the `implementations` of the model definition
#' @param arg name of the argument, for the warning
#' @param label name of the software, for the warning
#' @returns file contents as a single string, or `NULL` (with a warning if a
#' path was given but the implementation is not listed)
#' @noRd
read_implementation <- function(path, listed, arg, label) {
  if(is.null(path)) return(NULL)
  if(is.null(listed)) {
    warning("Model definition does not list a ", label, " implementation; ignoring `", arg, "`.", call. = FALSE)
    return(NULL)
  }
  paste(readLines(path), collapse="\n")
}
