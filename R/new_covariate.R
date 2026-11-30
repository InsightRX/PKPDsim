#' New covariate
#'
#' Describe data for a covariate, either fixed or time-variant
#' @param value a numeric vector
#' @param times NULL for time-invariant covariate or a numeric vector specifying
#'   the update times for the covariate
#' @param implementation for time-varying covariates either 'locf' (last
#'   observation carried forward) or 'interpolate' (default). Non-numeric
#'   covariate values are assumed to be locf. See Details for how
#'   interpolated covariates are applied in `pk_code` vs. the ODE `code`.
#' @param interpolation_join_limit for `interpolate` option, if covariate
#'   timepoints are spaced too close together, the ODE solver sometimes chokes.
#'   This argument sets a lower limit on the space between timepoints. It will
#'   create average values on joint timepoints instead. If undesired set to
#'   `NULL` or 0.
#' @param unit specify covariate unit (optional, for documentation purposes
#'   only)
#' @param remove_negative_times should times before zero be discarded (with
#'   value at time zero determined based on `implementation` argument), `TRUE`
#'   or `FALSE`.
#' @param round_times round times to specified number of digits. If `NULL`, will
#'  not round.
#' @param comments `NULL`, or vector of length equal to `value` specifying
#'  comments to each observation (optional, for documentation only)
#' @param verbose verbosity
#'
#' @details
#' With `implementation = "interpolate"`, the covariate changes linearly
#' between update times. How that is used in the model depends on where it
#' appears in the model code (see [new_ode_model()]):
#'
#' * In the ODE block (`code`), the covariate is recomputed at every evaluation
#'   of the ODE system, so it follows the interpolated values continuously.
#' * In `pk_code`, the covariate is evaluated once per integration interval
#'   between consecutive event-table rows (doses, infusion ends, covariate
#'   update times, and requested observation times), using its interpolated
#'   value at the *end* of the interval. Any parameter derived from it in
#'   `pk_code` is held constant over that interval.
#'
#' The `pk_code` behavior is intentional and mirrors NONMEM, where `$PK` is
#' evaluated for each data record and the values computed for a record are
#' used to advance the system from the previous event up to that record (next
#' observation carried backward). As in NONMEM, this means that for parameters
#' calculated in `pk_code`, predictions can change slightly when additional
#' observation times are requested, especially for covariates that change
#' quickly relative to the spacing of the event grid (e.g. recovering renal
#' function or neonatal weight). If the covariate effect should follow the
#' interpolated covariate continuously, regardless of the requested
#' observation times, write the covariate-dependent expression in `code`, e.g.
#' `dAdt[1] = -(CL * CRCL / 100.0 / V) * A[1];`, at a small cost in speed.
#'
#' @export
#' @return Object of class `"covariate"`
#' @md
new_covariate <- function(
  value = NULL,
  times = NULL,
  implementation = c("interpolate", "locf"),
  unit = NULL,
  interpolation_join_limit = 1,
  remove_negative_times = TRUE,
  round_times = NULL,
  comments = NULL,
  verbose = TRUE) {
  if(is.null(value)) {
    stop("Covariate value required!")
  }
  if(is.null(times)) { # time invariant
    times <- c(0)
    value <- value[1]
  }
  implementation <- tolower(implementation)
  implementation <- match.arg(implementation, c("interpolate", "locf"))
  if (mode(value) != "numeric" || is.factor(value)) {
    if (implementation == "interpolate" && verbose) {
      message("Non-numeric values cannot be interpolated. Switching to 'locf'.")
    }
    implementation <- "locf"
    value <- as.character(value)
  }
  srt <- order(times)
  times <- times[srt]
  values <- value[srt]
  if(is.null(unit)) unit <- "undefined"
  if(length(unit) == 1) {
    unit <- rep(as.character(unit), length(srt))
  } else {
    unit <- as.character(unit[srt])
  }
  if(implementation == "interpolate" && isTRUE(interpolation_join_limit > 0)) {
    new_times <- c()
    new_values <- c()
    new_unit <- c()
    tmp <- data.frame(cbind(t = times, incl = FALSE))
    msg <- FALSE
    for(i in 1:length(tmp$t)) {
      if(!tmp[i,]$incl) {
        id <- abs(tmp$t - tmp$t[i]) < interpolation_join_limit
        if(sum(id) > 1) {
          msg <- TRUE
        }
        new_times <- c(new_times, mean(times[id]))
        new_values <- c(new_values, mean(values[id]))
        new_unit <- c(new_unit, unit[id][1])
        tmp$incl[id] <- TRUE
      }
    }
    if(verbose && msg) {
      message("Note: Some covariate observations were joined to protect against ODE solver issues, see help on `interpolation_join_limit` argument for more info. Important: Units are disregarded in this join, so please preprocess data if units vary!")
    }
  } else {
    new_times <- times
    new_values <- values
    new_unit <- unit
  }
  if(remove_negative_times) {
    if(any(new_times < 0)) { # extend to time zero if any observation is < 0
      if(! (0 %in% new_times)) {
        # add zero time, and remove all t < 0
        if(any(new_times > 0)) { # add the interpolated obs before and after 0 as t=0
          if(mode(new_values) == "numeric" && implementation == "interpolate") {
            new_times <- c(new_times, 0)
            y1 <- utils::tail(new_values[new_times < 0],1)
            y2 <- utils::head(new_values[new_times > 0],1)
            t1 <- utils::tail(new_times[new_times < 0],1)
            t2 <- utils::head(new_times[new_times > 0],1)
            grad <-  (y2-y1) / (t2-t1)
            new_values <- c(new_values, y1 + grad * (0-t1))
            new_unit <- c(new_unit, utils::tail(new_unit[new_times < 0],1))
          } else { # add the last obs before 0 as t=0
            new_times <- c(new_times, 0)
            new_values <- c(new_values, utils::tail(new_values[new_times < 0], 1))
            new_unit <- c(new_unit, utils::tail(new_unit[new_times < 0], 1))
          }
        } else {
          new_times <- 0
          new_values <- utils::tail(new_values,1)
          new_unit <- utils::tail(new_unit,1)
        }
      }
    }
    new_values <- new_values[new_times >= 0]
    new_unit <- new_unit[new_times >= 0]
    new_times <- new_times[new_times >= 0]
    srt <- order(new_times)
    new_times <- new_times[srt]
    new_values <- new_values[srt]
    new_unit <- new_unit[srt]
  }
  if(min(new_times) > 0) { # extend to time zero if first observation is > 0
    if(new_times[1] > interpolation_join_limit) {
      # add observation at t=0
      new_times <- c(0, new_times)
      new_values <- c(new_values[1], new_values)
      new_unit <- c(new_unit[1], new_unit)
    } else {
      # assume observation was at t=0
      new_times <- c(0, new_times[-1])
      if (verbose) message("Note: time for first covariate measurement set to 0.")
    }
  }
  if(length(new_unit) > length(new_values)) {
    new_unit <- new_unit[1:length(new_values)]
  }
  if(!is.null(round_times)) {
    new_times <- round(new_times, round_times)
  }
  cov <- list(
    value = new_values,
    times = new_times,
    implementation = implementation,
    unit = new_unit,
    comments = comments
  )
  class(cov) <- c("covariate", class(cov))
  return(cov)
}
