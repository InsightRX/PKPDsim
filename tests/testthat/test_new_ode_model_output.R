# Minimal model specification, see `new_ode_model()`
test_spec <- function(...) {
  spec <- list(
    code = "dAdt[1] = -(CL/V)*A[1];\n",
    size = 1,
    required_parameters = c("CL", "V"),
    obs = list(cmt = 1, scale = "V"),
    dose = list(cmt = 1),
    iov = list(n_bins = 1)
  )
  utils::modifyList(spec, list(...))
}

new_package_folder <- function() {
  folder <- tempfile("model_pkg")
  dir.create(folder)
  file.path(folder, "testpkg")
}

new_file <- function(lines) {
  file <- tempfile()
  writeLines(lines, file)
  file
}

test_that("create_model_object stores specification as attributes", {
  mod <- create_model_object(
    function() NULL,
    test_spec(cov_names = "WT", nonmem = c("$PROB", "$PK"), comments = c("a", "b"))
  )
  expect_s3_class(mod, "PKPDsim")
  expect_true(is.function(mod))
  expect_true(attr(mod, "cpp"))
  expect_equal(attr(mod, "parameters"), c("CL", "V"))
  expect_equal(attr(mod, "covariates"), "WT")
  expect_equal(attr(mod, "nonmem"), "$PROB\n$PK")
  expect_equal(attr(mod, "comments"), "\n - a\n - b")
  expect_false(any(c("pk_code", "ltbs", "ferx") %in% names(attributes(mod))))
})

test_that("take_compiled_function removes function from global environment", {
  fn <- function() "test"
  assign("sim_wrapper_cpp", fn, envir = globalenv())
  expect_identical(take_compiled_function(), fn)
  expect_false(exists("sim_wrapper_cpp", envir = globalenv(), inherits = FALSE))
  expect_null(take_compiled_function())
})

test_that("all placeholders in the package template have a value", {
  template <- system.file("template", package = "PKPDsim")
  values <- get_template_values(test_spec(), "testpkg")
  placeholder <- "\\[[A-Z][A-Z_]+\\]"
  for(file in list.files(template, recursive = TRUE)) {
    txt <- readLines(file.path(template, file), warn = FALSE)
    found <- unlist(regmatches(txt, gregexpr(placeholder, txt)))
    # [VERSION] in model.R is currently not replaced
    if(file == "R/model.R") found <- setdiff(found, "[VERSION]")
    expect_setequal(sprintf("[%s]", as.character(names(values[[file]]))), as.character(found))
  }
})

test_that("get_template_values uses defaults for components that are not specified", {
  values <- get_template_values(test_spec(), "testpkg", "1.2.3")
  mod <- values[["R/model.R"]]
  expect_equal(mod$PK_CODE, "")
  expect_equal(mod$STATE_INIT, "NULL")
  expect_equal(mod$DOSE_BIOAV, 'c("1")')
  expect_equal(mod$PARS, 'c("CL", "V")')
  expect_equal(mod$VARS, "NULL")
  expect_equal(mod$LTBS, FALSE)
  expect_equal(mod$INT_STEP_SIZE, "NULL")
  expect_equal(mod$NONMEM, '"NULL"')
  expect_equal(values[["R/iiv.R"]]$IIV, "")
  expect_equal(values[["R/omega_matrix.R"]]$OMEGA_MATRIX, "")
  expect_equal(values[["R/parameters.R"]], list(PARAMETERS = "", UNITS = "''"))
  expect_equal(values[["DESCRIPTION"]], list(MODULE = "testpkg", VERSION = "1.2.3"))
})

test_that("get_template_values errors if there is not exactly one value", {
  spec <- test_spec(obs = list(cmt = c(1, 2), scale = c("1", "V")))
  expect_error(
    get_template_values(spec, "testpkg"),
    "exactly one value for: OBS_COMP, OBS_SCALE (in R/model.R)",
    fixed = TRUE
  )
  spec <- test_spec()
  spec$size <- NULL
  expect_error(get_template_values(spec, "testpkg"), "N_COMP")
})

test_that("write_model_package creates package source", {
  pkg_folder <- new_package_folder()
  test_file <- new_file("## my test")
  definition <- new_file("{}")
  res <- write_model_package(
    test_spec(
      pk_code = "CLi = CL;\n",
      default_parameters = list(CL = 5, V = 50),
      units = list(CL = "L/hr"),
      omega_matrix = c(0.1, 0.05, 0.1),
      ruv = list(prop = 0.1),
      fixed = "V"
    ),
    cpp_code = "// my code",
    package = "testpkg",
    folder = dirname(pkg_folder),
    version = "1.2.3",
    definition = definition,
    test_file = test_file
  )
  # compare normalized paths: on Windows, dirname() returns "/" separators
  expect_equal(normalizePath(res), normalizePath(pkg_folder))

  read_pkg <- function(...) readLines(file.path(pkg_folder, ...))
  expect_true("// my code" %in% read_pkg("src", "sim_wrapper_cpp.cpp"))
  expect_true("Package: testpkg" %in% read_pkg("DESCRIPTION"))
  expect_true("Version: 1.2.3" %in% read_pkg("DESCRIPTION"))
  expect_equal(read_pkg("inst", "definition.json5"), "{}")
  expect_equal(read_pkg("tests", "testpkg.R"), "## my test")
  expect_equal(list.files(file.path(pkg_folder, "man")), "testpkg.Rd")

  env <- new.env()
  for(file in c("parameters", "omega_matrix", "ruv", "fixed", "iiv", "iov")) {
    sys.source(file.path(pkg_folder, "R", paste0(file, ".R")), env)
  }
  expect_equal(
    env$parameters(),
    structure(list(CL = 5, V = 50), units = list(CL = "L/hr"))
  )
  expect_equal(env$omega_matrix(), c(0.1, 0.05, 0.1))
  expect_equal(env$ruv(), list(prop = 0.1))
  expect_equal(env$fixed(), "V")
  expect_equal(env$iiv(), list())
  expect_equal(env$iov(), list(n_bins = 1))

  # stub the lookup of the compiled function, since package is not installed
  env$as.environment <- function(...) emptyenv()
  env$get <- function(...) function() NULL
  sys.source(file.path(pkg_folder, "R", "model.R"), env)
  mod <- env$model()
  expect_s3_class(mod, "PKPDsim")
  expect_equal(attr(mod, "pk_code"), "CLi = CL;\n")
  expect_equal(attr(mod, "parameters"), c("CL", "V"))
  expect_equal(attr(mod, "fixed"), "V")
})

test_that("missing test file gives warning", {
  expect_warning(
    copy_model_test_file("does_not_exist.R", tempdir(), "testpkg"),
    "Specified test file not found"
  )
})

test_that("copy_model_definition reports whether definition was copied", {
  pkg_folder <- new_package_folder()
  dir.create(pkg_folder)
  definition <- new_file("{}")
  expect_silent(copy_model_definition(NULL, pkg_folder, verbose = TRUE))
  expect_silent(copy_model_definition("does_not_exist", pkg_folder, verbose = TRUE))
  expect_message(
    copy_model_definition(definition, pkg_folder, verbose = TRUE),
    "Adding model definition"
  )
})

test_that("install_model_package passes library location", {
  captured <- NULL
  local_mocked_bindings(run_R_cmd = function(args, quiet) captured <<- args)
  install_model_package(tempdir(), lib_location = "/my/lib")
  expect_equal(captured[1:3], c("CMD", "INSTALL", "--library=/my/lib"))
  install_model_package(tempdir())
  expect_equal(captured[1:3], c("CMD", "INSTALL", ""))
})

test_that("build_model_package reports whether package was created", {
  old_wd <- setwd(dirname(new_package_folder()))
  on.exit(setwd(old_wd))
  local_mocked_bindings(run_R_cmd = function(args, quiet) NULL)
  expect_message(build_model_package(".", "testpkg"), "Package not created")
  file.create("testpkg_1.0.0.tar.gz")
  expect_message(build_model_package(".", "testpkg", "1.0.0"), "Package built in")
})
