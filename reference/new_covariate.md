# New covariate

Describe data for a covariate, either fixed or time-variant

## Usage

``` r
new_covariate(
  value = NULL,
  times = NULL,
  implementation = c("interpolate", "locf"),
  unit = NULL,
  interpolation_join_limit = 1,
  remove_negative_times = TRUE,
  round_times = NULL,
  comments = NULL,
  verbose = TRUE
)
```

## Arguments

- value:

  a numeric vector

- times:

  NULL for time-invariant covariate or a numeric vector specifying the
  update times for the covariate

- implementation:

  for time-varying covariates either 'locf' (last observation carried
  forward) or 'interpolate' (default). Non-numeric covariate values are
  assumed to be locf. See Details for how interpolated covariates are
  applied in `pk_code` vs. the ODE `code`.

- unit:

  specify covariate unit (optional, for documentation purposes only)

- interpolation_join_limit:

  for `interpolate` option, if covariate timepoints are spaced too close
  together, the ODE solver sometimes chokes. This argument sets a lower
  limit on the space between timepoints. It will create average values
  on joint timepoints instead. If undesired set to `NULL` or 0.

- remove_negative_times:

  should times before zero be discarded (with value at time zero
  determined based on `implementation` argument), `TRUE` or `FALSE`.

- round_times:

  round times to specified number of digits. If `NULL`, will not round.

- comments:

  `NULL`, or vector of length equal to `value` specifying comments to
  each observation (optional, for documentation only)

- verbose:

  verbosity

## Value

Object of class `"covariate"`

## Details

With `implementation = "interpolate"`, the covariate changes linearly
between update times. How that is used in the model depends on where it
appears in the model code (see
[`new_ode_model()`](https://insightrx.github.io/PKPDsim/reference/new_ode_model.md)):

- In the ODE block (`code`), the covariate is recomputed at every
  evaluation of the ODE system, so it follows the interpolated values
  continuously.

- In `pk_code`, the covariate is evaluated once per integration interval
  between consecutive event-table rows (doses, infusion ends, covariate
  update times, and requested observation times), using its interpolated
  value at the *end* of the interval. Any parameter derived from it in
  `pk_code` is held constant over that interval.

The `pk_code` behavior is intentional and mirrors NONMEM, where `$PK` is
evaluated for each data record and the values computed for a record are
used to advance the system from the previous event up to that record
(next observation carried backward). As in NONMEM, this means that for
parameters calculated in `pk_code`, predictions can change slightly when
additional observation times are requested, especially for covariates
that change quickly relative to the spacing of the event grid (e.g.
recovering renal function or neonatal weight). If the covariate effect
should follow the interpolated covariate continuously, regardless of the
requested observation times, write the covariate-dependent expression in
`code`, e.g. `dAdt[1] = -(CL * CRCL / 100.0 / V) * A[1];`, at a small
cost in speed.
