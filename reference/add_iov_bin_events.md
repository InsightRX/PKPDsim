# Add IOV bin boundaries as events to the design

The compiled model only switches inter-occasion variability (IOV) bins
when it processes an event: `kappa_*` values referenced in `pk_code` are
updated only at event times, and the integrator would otherwise take
steps across the switch when `kappa_*` is referenced in the ODE code.
When there is a long period without doses or observations around an IOV
bin boundary, the simulated values then depend on the sampling schedule.
This function adds a non-observation event (`evid = 2`) at each IOV bin
boundary that falls within the simulated time range and is not already
in the design, so that IOV is switched at the correct time regardless of
the sampling schedule.

## Usage

``` r
add_iov_bin_events(design, iov_bins)
```

## Arguments

- design:

  design data.frame, as created by
  [`create_event_table()`](https://insightrx.github.io/PKPDsim/reference/create_event_table.md).

- iov_bins:

  numeric vector with IOV bin boundaries.

## Value

design data.frame with extra rows for the IOV bin boundaries.

## Details

Covariate columns are copied from the preceding event, so time-varying
covariates are unaffected. The added events are not included in the
output of
[`sim()`](https://insightrx.github.io/PKPDsim/reference/sim.md), since
they are not observation times.
