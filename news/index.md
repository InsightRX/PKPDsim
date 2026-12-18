# Changelog

## PKPDsim (development version)

- Faster ODE simulation: the compiled solver no longer copies the event
  table at every event, no longer allocates an unused matrix per
  integration interval, and passes the ODE system to odeint in an
  inlinable form. The ODE call is roughly 2-10x faster for designs with
  many events. Simulation results are unchanged (bit-identical). Note:
  custom `pk_code` can no longer modify `times`, `doses`, `dose_cmt`,
  `dose_type` or `iov_bin` (these are now read-only). A non-positive
  integration step size (`int_step_size`) now gives an informative
  error.
- Faster
  [`sim()`](https://insightrx.github.io/PKPDsim/reference/sim.md):
  reduced R overhead around the ODE call (event table construction,
  de-duplication, joining output to the observation grid, wide-to-long
  reshape), making
  [`sim()`](https://insightrx.github.io/PKPDsim/reference/sim.md)
  roughly 2-3x faster. Simulated values, columns and row order are
  unchanged; the only visible difference is that the row names of the
  output are now simply `1..n`.
- Documented how time-varying covariates with
  `implementation = "interpolate"` are applied in `pk_code` (evaluated
  once per event interval at the end-of-interval value, consistent with
  NONMEM `$PK`) versus the ODE `code` block (continuous). See
  [`?new_covariate`](https://insightrx.github.io/PKPDsim/reference/new_covariate.md)
  and
  [`?new_ode_model`](https://insightrx.github.io/PKPDsim/reference/new_ode_model.md)
  ([\#150](https://github.com/InsightRX/PKPDsim/issues/150)).
- [`shift_regimen()`](https://insightrx.github.io/PKPDsim/reference/shift_regimen.md)
  and
  [`pop_regimen()`](https://insightrx.github.io/PKPDsim/reference/pop_regimen.md)
  now also remove the dosing compartments (`cmt`) and infusion rates
  (`rate`) of the removed doses.
  [`shift_regimen()`](https://insightrx.github.io/PKPDsim/reference/shift_regimen.md)
  with `n = 0` now removes no doses,
  [`pop_regimen()`](https://insightrx.github.io/PKPDsim/reference/pop_regimen.md)
  now updates the dosing `interval` to match the remaining doses, and
  both give an error if `n` is not a whole number of 0 or higher
  ([\#165](https://github.com/InsightRX/PKPDsim/issues/165)).
- Fixed IOV results depending on the sampling schedule when there was a
  long period without doses or observations around an IOV bin boundary.
  [`sim()`](https://insightrx.github.io/PKPDsim/reference/sim.md) now
  adds a (non-output) event at each IOV bin boundary, so the bin
  switches at the correct time both when `kappa_*` is used in `pk_code`
  (previously the previous bin was kept until the next event) and in the
  ODE code (previously the integrator stepped across the switch).

## PKPDsim 1.4.1

CRAN release: 2025-04-17

This release fixes a few minor issues:

- an edge case where dose-dependent variables or parameters were not
  correctly initialized
- a bug in the Cpp template for ODE models related to IOV bins that
  could potentially result in runtime error

Also: - small improvements to the README - grammar and code style fixes
in vignettes - removed test for warning in
[`is_positive_definite()`](https://insightrx.github.io/PKPDsim/reference/is_positive_definite.md)
that is not thrown on macos-arm64

## PKPDsim 1.4.0

CRAN release: 2024-08-19

This release fixes an issue introduced with an upgrade in Rcpp (1.0.13),
as described here: <https://github.com/RcppCore/Rcpp/issues/1311>.

Minor other fixes include: - Fixed the logic regarding a warning about
infusion lengths - Added several example model metadata files, and
improve functionality for installing example models - Ensure that paths
with spaces are properly parsed - Update debugging informational
messages - Make it easier to work with model characteristics - Make sure
infusion length can be used with ‘sc’ or other non-iv administration
types - Added feature to allow scaling of the infusion duration - Added
feature to calculate AUC pre-ss - Fix interpolation of time-varying
covariates in `pk` blocks. - Fix regimen_to_nm() conversion function -
Added requirement that metadata has `fixed` definition - Minor fixes to
warnings and messages

### Version 1.3.0

This release addresses the Feb. 16 email from Professor Ripley regarding
the use of Boost headers that are not compliant with recent C++
versions.

- Regarding note “Package in Depends/Imports which should probably only
  be in LinkingTo: ‘BH’”:

The BH package provides Boost C++ library headers. The BH library is not
used in any of the code in /R or /src, but only in the C++ templates
that comes with the package (in /inst/cpp). The C++ templates are used
when creating a model using the new_ode_model() function, which is then
compiled on-the-fly. If the BH package is removed from the Depends
field, it won’t be installed and hence models cannot be compiled and
run. BH cannot be moved to the LinkingTo field.

## PKPDsim 1.1.1

CRAN release: 2022-04-01

This is the first version of PKPDsim that is released to CRAN. PKPDsim
has been in development since 2014, but previous versions were only made
available at Github (InsightRX/PKPDsim).
