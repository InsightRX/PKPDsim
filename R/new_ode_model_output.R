## Helper functions for `new_ode_model()` that turn the model specification into
## a model object, or into an R package. The model specification (`spec`) is the
## list of checked and prepared model components created by `new_ode_model()`.
##
## To add a new component to models, add it to `spec` in `new_ode_model()`, to
## `get_model_attributes()` and to `get_template_values()` (and to
## `inst/template/R/model.R`).

#' Create a model object from the compiled simulation function
#'
#' @param sim_func simulation function
#' @param spec model specification
#' @returns model object, i.e. the simulation function with the model
#'   specification stored in its attributes.
#' @noRd
create_model_object <- function(sim_func, spec) {
  model_attributes <- get_model_attributes(spec)
  for(key in names(model_attributes)) {
    attr(sim_func, key) <- model_attributes[[key]]
  }
  class(sim_func) <- c("PKPDsim", class(sim_func))
  sim_func
}

#' Get the attributes for a model object
#'
#' @param spec model specification
#' @returns named list of attributes. Attributes that are `NULL` are not set on
#'   the model object.
#' @noRd
get_model_attributes <- function(spec) {
  list(
    code = spec$code,
    pk_code = spec$pk_code,
    parameters = spec$required_parameters,
    mixture = spec$mixture,
    reparametrization = spec$reparametrization,
    covariates = spec$cov_names,
    variables = spec$variables,
    fixed = spec$fixed,
    cpp = TRUE,
    size = spec$size,
    obs = spec$obs,
    dose = spec$dose,
    lagtime = spec$lagtime,
    ltbs = spec$ltbs,
    misc = spec$misc,
    cmt_mapping = spec$cmt_mapping,
    iov = spec$iov,
    development = spec$development,
    comments = format_model_comments(spec$comments),
    int_step_size = spec$int_step_size,
    nonmem = if(!is.null(spec$nonmem)) paste(spec$nonmem, collapse = "\n"),
    ferx = if(!is.null(spec$ferx)) paste(spec$ferx, collapse = "\n")
  )
}

#' Format model comments as a bulleted list
#'
#' @param comments vector of comments
#' @returns single string
#' @noRd
format_model_comments <- function(comments) {
  paste0("\n", paste0(" - ", comments, collapse = "\n"))
}

#' Get the compiled simulation function, and remove it from the global environment
#'
#' `Rcpp::sourceCpp()` creates the simulation function in the global environment.
#'
#' @returns simulation function, or `NULL` if not available
#' @noRd
take_compiled_function <- function() {
  # don't look in attached packages, which may also contain a compiled model
  if(!exists("sim_wrapper_cpp", envir = globalenv(), inherits = FALSE)) {
    return(NULL)
  }
  sim_func <- get("sim_wrapper_cpp", envir = globalenv())
  rm("sim_wrapper_cpp", envir = globalenv())
  sim_func
}

#' Write the model to an R package, without building or installing it
#'
#' @param spec model specification
#' @param cpp_code C++ code for the model
#' @inheritParams new_ode_model
#' @returns path to the package source folder
#' @noRd
write_model_package <- function(
  spec,
  cpp_code,
  package,
  folder = NULL,
  version = "0.1.0",
  definition = NULL,
  test_file = NULL,
  verbose = FALSE
) {
  if(is.null(folder)) {
    folder <- tempdir()
  }
  pkg_folder <- file.path(folder, package)
  copy_package_template(pkg_folder)
  copy_model_definition(definition, pkg_folder, verbose)
  writeLines(cpp_code, file.path(pkg_folder, "src", "sim_wrapper_cpp.cpp"))
  fill_package_template(pkg_folder, get_template_values(spec, package, version), verbose)
  file.rename(
    file.path(pkg_folder, "man", "modulename-package.Rd"),
    file.path(pkg_folder, "man", paste0(package, ".Rd"))
  )
  copy_model_test_file(test_file, pkg_folder, package)
  unlink(file.path(pkg_folder, c("R/RcppExports.R", "src/RcppExports.cpp")))
  Rcpp::compileAttributes(pkg_folder)
  pkg_folder
}

#' Copy the template for model packages
#'
#' @param pkg_folder folder to copy to, created if it does not exist
#' @noRd
copy_package_template <- function(pkg_folder) {
  if(!file.exists(pkg_folder)) {
    dir.create(pkg_folder)
  }
  template <- system.file("template", package = "PKPDsim")
  file.copy(
    from = file.path(template, dir(template)),
    to = pkg_folder,
    overwrite = TRUE,
    recursive = TRUE,
    copy.mode = FALSE
  )
  invisible(NULL)
}

#' Copy definition JSON file into package, if model was created from one
#'
#' @param pkg_folder package source folder
#' @inheritParams new_ode_model
#' @noRd
copy_model_definition <- function(definition, pkg_folder, verbose = FALSE) {
  if(is.null(definition) || !file.exists(definition)) {
    return(invisible(NULL))
  }
  dir.create(file.path(pkg_folder, "inst"))
  copied <- file.copy(
    from = definition,
    to = file.path(pkg_folder, "inst", "definition.json5")
  )
  if(verbose) {
    if(copied) {
      message("* Adding model definition to R package.")
    } else {
      message("* Could not add model definition to R package.")
    }
  }
  invisible(NULL)
}

#' Copy test file into package
#'
#' @param pkg_folder package source folder
#' @inheritParams new_ode_model
#' @noRd
copy_model_test_file <- function(test_file, pkg_folder, package) {
  if(is.null(test_file)) {
    return(invisible(NULL))
  }
  if(!file.exists(test_file[1])) {
    warning("Specified test file not found.")
    return(invisible(NULL))
  }
  test_folder <- file.path(pkg_folder, "tests")
  if(!file.exists(test_folder)) dir.create(test_folder)
  file.copy(test_file[1], file.path(test_folder, paste0(package, ".R")))
  invisible(NULL)
}

#' Get the values for the placeholders in the package template
#'
#' @param spec model specification
#' @inheritParams new_ode_model
#' @returns list with an element for each file that contains placeholders. Each
#'   element is a named list, with the placeholders as names (without brackets)
#'   and the values to replace them with (as strings of R code). Placeholders are
#'   replaced in the order in which they are listed.
#' @noRd
get_template_values <- function(spec, package, version = "0.1.0") {
  values <- list(
    "R/model.R" = list(
      MODULE = package,
      N_COMP = spec$size,
      OBS_COMP = spec$obs$cmt,
      DOSE_COMP = spec$dose$cmt,
      OBS_SCALE = spec$obs$scale,
      OBS_VARIABLE = deparse_to_string(spec$obs$variable),
      DOSE_BIOAV = bioavailability_to_R_code(spec$dose$bioav),
      DOSE_DUPLICATE = deparse_to_string(spec$dose$duplicate),
      CODE = spec$code,
      PK_CODE = ifelse0(spec$pk_code, ""),
      STATE_INIT = if(is.null(spec$state_init)) "NULL" else add_quotes(spec$state_init),
      PARS = vector_to_R_code(spec$required_parameters),
      REPARAM = deparse_to_string(spec$reparametrization),
      MIXTURE = deparse_to_string(spec$mixture),
      VARS = vector_to_R_code(spec$variables),
      COVS = vector_to_R_code(spec$cov_names),
      FIXED = vector_to_R_code(spec$fixed),
      LAGTIME = vector_to_R_code(spec$lagtime),
      DURATION_SCALE = deparse_to_string(spec$dose$duration_scale),
      IOV = print_list(spec$iov, FALSE),
      DEVELOPMENT = print_list(spec$development, FALSE),
      LTBS = ifelse0(spec$ltbs, FALSE),
      MISC = deparse_to_string(spec$misc),
      CMT_MAPPING = deparse_to_string(spec$cmt_mapping),
      INT_STEP_SIZE = ifelse0(spec$int_step_size, "NULL"),
      COMMENTS = format_model_comments(spec$comments),
      NONMEM = external_code_to_R_code(spec$nonmem),
      FERX = external_code_to_R_code(spec$ferx)
    ),
    "R/iiv.R" = list(IIV = print_list(spec$iiv, FALSE)),
    "R/iov.R" = list(IOV = print_list(spec$iov, FALSE)),
    "R/omega_matrix.R" = list(OMEGA_MATRIX = omega_matrix_to_R_code(spec$omega_matrix)),
    "R/parameters.R" = list(
      PARAMETERS = print_list(spec$default_parameters, FALSE),
      UNITS = if(is.null(spec$units)) "''" else print_list(spec$units, TRUE)
    ),
    "R/fixed.R" = list(FIXED = vector_to_R_code(spec$fixed)),
    "R/ruv.R" = list(RUV = print_list(spec$ruv, FALSE)),
    "DESCRIPTION" = list(MODULE = package, VERSION = version),
    "NAMESPACE" = list(MODULE = package),
    "man/modulename-package.Rd" = list(MODULE = package)
  )
  check_template_values(values)
  values
}

#' Check that there is exactly one value for each placeholder
#'
#' @param values values for placeholders, see `get_template_values()`
#' @returns nothing, throws an error if there are no or multiple values.
#' @noRd
check_template_values <- function(values) {
  for(file in names(values)) {
    invalid <- names(values[[file]])[lengths(values[[file]]) != 1]
    if(length(invalid) > 0) {
      stop(
        "Cannot create model package, need exactly one value for: ",
        paste(invalid, collapse = ", "), " (in ", file, ")."
      )
    }
  }
  invisible(NULL)
}

#' Replace the placeholders in the package template
#'
#' @param pkg_folder package source folder
#' @param values values for placeholders, see `get_template_values()`
#' @param verbose print the values used for the model?
#' @noRd
fill_package_template <- function(pkg_folder, values, verbose = FALSE) {
  if(verbose) {
    print(values[["R/model.R"]])
  }
  for(file in names(values)) {
    search_replace_in_file(
      file.path(pkg_folder, file),
      find = paste0("\\[", names(values[[file]]), "\\]"),
      replacement = vapply(values[[file]], as.character, character(1))
    )
  }
  invisible(NULL)
}

#' Deparse object to a single string of R code
#'
#' @param x object
#' @returns single string
#' @noRd
deparse_to_string <- function(x) {
  paste0(deparse(x), collapse = "")
}

#' Convert model code in another language (e.g. NONMEM) to R code
#'
#' @param x vector with lines of code
#' @returns string with R code for a string literal, which is `"NULL"` if there
#'   is no code.
#' @noRd
external_code_to_R_code <- function(x) {
  if(length(x) == 0) {
    x <- "NULL"
  }
  string_to_R_literal(x)
}

#' Convert omega matrix to R code
#'
#' @param omega_matrix omega matrix
#' @returns string with R code for a vector, empty if there is no omega matrix.
#' @noRd
omega_matrix_to_R_code <- function(omega_matrix) {
  if(is.null(omega_matrix)) {
    return("")
  }
  paste0("c(", paste(omega_matrix, collapse = ", "), ")")
}

#' Install model package
#'
#' @param pkg_folder package source folder
#' @inheritParams new_ode_model
#' @noRd
install_model_package <- function(pkg_folder, lib_location = NULL, quiet = "") {
  lib_location_arg <- ""
  if(!is.null(lib_location)) {
    lib_location_arg <- paste0("--library=", lib_location)
  }
  args <- c(
    "CMD", "INSTALL",
    lib_location_arg,
    "--no-docs",
    "--no-demo",
    "--no-help",
    "--no-multiarch",
    "--with-keep.source",
    "--pkglock",
    "--no-staged-install",
    shQuote(normalizePath(pkg_folder))
  )
  run_R_cmd(args, quiet)
}

#' Build model package (`.tar.gz`) in the working directory
#'
#' @param pkg_folder package source folder
#' @inheritParams new_ode_model
#' @noRd
build_model_package <- function(pkg_folder, package, version = "0.1.0", quiet = "") {
  run_R_cmd(c("CMD", "build", shQuote(normalizePath(pkg_folder))), quiet)
  pkg_file <- paste0(package, "_", version, ".tar.gz")
  if(file.exists(pkg_file)) {
    message("Package built in: ", file.path(getwd(), pkg_file))
  } else {
    message("Package not created.")
  }
  invisible(NULL)
}

#' Run R on the command line
#'
#' @param args command line arguments
#' @inheritParams new_ode_model
#' @noRd
run_R_cmd <- function(args, quiet = "") {
  system2(
    file.path(Sys.getenv("R_HOME"), "bin", "R"),
    args,
    stdout = quiet,
    stderr = quiet
  )
  invisible(NULL)
}
