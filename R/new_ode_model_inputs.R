## Helper functions for `new_ode_model()` that check and prepare the input
## before the model is compiled or written to a package.

#' Check that some kind of model definition was supplied
#'
#' @inheritParams new_ode_model
#' @returns nothing, throws an error if no model definition was supplied.
#' @noRd
check_model_supplied <- function(model, code, file, func) {
  if(is.null(model) && is.null(code) && is.null(file) && is.null(func)) {
    stop(
      "Either a model name (from the PKPDsim library), ODE code, an R function, ",
      "or a file containing code for the ODE system have to be supplied to this ",
      "function. The following models are available:\n  ", model_library()
    )
  }
  invisible(NULL)
}

#' Create a model object from an R function
#'
#' @param func R function
#' @returns `func`, marked as not being a C++ model
#' @noRd
new_ode_model_from_function <- function(func) {
  if(!inherits(func, "function")) {
    stop("The object specified in 'func' is not a valid R function.")
  }
  attr(func, "cpp") <- FALSE
  func
}

#' Get the definition of a model in the model library
#'
#' @param model name of model in the library
#' @returns list with `code`, `obs`, `dose`, and `size`
#' @noRd
get_library_model <- function(model) {
  mod_def <- model_library(model)
  size <- mod_def$size
  if(is.null(size)) {
    size <- get_ode_model_size(mod_def$code)
  }
  list(code = mod_def$code, obs = mod_def$obs, dose = mod_def$dose, size = size)
}

#' Remove comments (`# ...`) from model code
#'
#' A comment is only recognized when followed by a line ending.
#'
#' @param code model code
#' @returns model code without comments
#' @noRd
remove_code_comments <- function(code) {
  gsub("(#).*?\\n", "\n", code)
}

#' Use consistent capitalization for `dAdt`, and remove leading whitespace
#'
#' @param code ODE code
#' @returns ODE code
#' @noRd
standardize_ode_code <- function(code) {
  code <- gsub("dadt|DADT", "dAdt", code)
  gsub("^(\\s)*", "", code)
}

#' Prepare the state initialization code
#'
#' @param state_init state initialization, either C++ code or a vector
#' @returns list with `state_init`, in which comments have been removed and line
#'   endings added if it is C++ code, and `code_init`, the C++ code to insert
#'   into the model (an empty string if `state_init` is not C++ code).
#' @noRd
prepare_state_init <- function(state_init) {
  code_init <- ""
  if(inherits(state_init, "character")) {
    state_init <- remove_code_comments(state_init)
    state_init <- gsub("\\n", ";\n", state_init) # make sure each line has a line ending
    code_init <- shift_state_indices(paste0(state_init, ";\n"), -1)
  }
  list(state_init = state_init, code_init = code_init)
}

#' Determine the number of compartments of the model
#'
#' @param size size specified by the user, or `NULL`
#' @param code ODE code
#' @returns number of compartments
#' @noRd
determine_model_size <- function(size, code) {
  if(!is.null(size)) {
    return(size)
  }
  size <- get_ode_model_size(code)
  if(size == 0) {
    stop("Sorry, no ODE system detected. Please specify ODEs using 'dAdt[...] = ...'")
  }
  size
}

#' Check that the omega matrix, if specified, is positive definite
#'
#' @param omega_matrix omega matrix, or `NULL`
#' @returns nothing, throws an error if omega matrix is not positive definite.
#' @noRd
check_omega_matrix <- function(omega_matrix) {
  if(!is.null(omega_matrix) && !is_positive_definite(omega_matrix)) {
    stop("Specified omega matrix is not positive definite.")
  }
  invisible(NULL)
}

#' Create C++ code that sets `kappa` to the value for the current IOV bin
#'
#' @param kappa name of kappa variable, e.g. `kappa_CL`
#' @param n_bins number of IOV bins
#' @param time C++ expression for the current time
#' @param offset C++ code to add to the value of kappa
#' @returns C++ code
#' @noRd
iov_bin_code <- function(kappa, n_bins, time = "t", offset = "") {
  bins <- seq_len(n_bins)
  paste0(
    "    ", kappa, " = 1e-6;\ \n",
    paste0(
      "    if(", time, " >= iov_bin[", bins - 1, "] && ", time, " < iov_bin[", bins, "]) { ",
      kappa, " = ", kappa, "_", bins, offset, "; } \ \n",
      collapse = ""
    )
  )
}

#' Add inter-occasion variability (IOV) to the model
#'
#' For each parameter with IOV, code is added in front of the ODE code and / or
#' the PK code (wherever the kappa for the parameter is used) to select the kappa
#' for the current IOV bin.
#'
#' @inheritParams new_ode_model
#' @returns list with updated values for `code`, `pk_code`, `parameters`,
#'   `default_parameters`, `declare_variables`, and `iov`.
#' @noRd
add_iov <- function(
  iov,
  code,
  pk_code = NULL,
  parameters = NULL,
  default_parameters = NULL,
  declare_variables = NULL
) {
  if(is.null(iov)) {
    iov <- list(n_bins = 1) # dummy
  } else {
    check_iov_specification(iov, code, pk_code)
    for(par_name in rev(names(iov$cv))) {
      kappa <- paste0("kappa_", par_name)
      in_code <- any(grepl(kappa, code))
      in_pk_code <- any(grepl(kappa, pk_code))
      if(in_code) {
        code <- paste0(
          iov_bin_code(kappa, iov$n_bins, time = "t", offset = " + 1e-6"),
          code
        )
      }
      if(in_pk_code) {
        pk_code <- paste0(
          iov_bin_code(kappa, iov$n_bins, time = "times[i]"),
          pk_code
        )
      }
      if(in_code || in_pk_code) {
        kappa_bins <- paste0(kappa, "_", seq_len(iov$n_bins))
        parameters <- c(parameters, kappa_bins[!kappa_bins %in% parameters])
        for(par in kappa_bins) {
          default_parameters[[par]] <- 0
        }
      }
      if(!kappa %in% declare_variables) {
        declare_variables <- c(declare_variables, kappa)
      }
    }
  }
  list(
    code = code,
    pk_code = pk_code,
    parameters = parameters,
    default_parameters = default_parameters,
    declare_variables = declare_variables,
    iov = iov
  )
}

#' Get the names of the model parameters
#'
#' If the user did not specify parameters, they are extracted from the code.
#'
#' @inheritParams new_ode_model
#' @returns vector of parameter names
#' @noRd
get_parameter_names <- function(
  parameters,
  code,
  pk_code = NULL,
  state_init = NULL,
  declare_variables = NULL
) {
  if(is.null(parameters)) {
    if(!is.null(pk_code)) {
      code <- paste(code, pk_code, sep = "\n")
    }
    return(get_parameters_from_code(code, state_init, declare_variables))
  }
  if(inherits(parameters, "list")) {
    return(names(parameters))
  }
  parameters
}

#' Get the names of the model covariates
#'
#' @param covariates covariates, either a character vector or a named list
#' @returns vector of covariate names, or `NULL` if there are no covariates
#' @noRd
get_covariate_names <- function(covariates) {
  if(inherits(covariates, "character")) {
    return(covariates)
  }
  if(inherits(covariates, "list")) {
    return(names(covariates))
  }
  NULL
}

#' Check that no covariate is also declared as variable
#'
#' @param cov_names vector of covariate names
#' @param variables vector of variable names
#' @returns nothing, throws an error if there is overlap.
#' @noRd
check_covariate_overlap <- function(cov_names, variables) {
  if(length(intersect(cov_names, variables)) > 0) {
    stop("Covariates and specified variables cannot overlap.")
  }
  invisible(NULL)
}

#' Get the variables that need to be declared in C++ for the covariates
#'
#' @param cov_names vector of covariate names
#' @returns vector of variable names, or `NULL` if there are no covariates
#' @noRd
get_covariate_variables <- function(cov_names) {
  if(is.null(cov_names)) {
    return(NULL)
  }
  c(
    cov_names,
    paste0(cov_names, "_0"),
    paste0("gr_", cov_names),
    paste0("t_prv_", cov_names)
  )
}

#' Get the parameters that the user needs to supply when simulating
#'
#' @param parameters vector of parameter names
#' @param declare_variables vector of declared variables, including covariates
#' @returns vector of parameter names
#' @noRd
get_required_parameters <- function(parameters, declare_variables = NULL) {
  parameters <- parameters[!grepl("cov_", parameters)]
  parameters[!parameters %in% declare_variables]
}
