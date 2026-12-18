# Convert PKPDsim regimen to NONMEM table (doses only)

Note: when bioavailability is used for infusions: NONMEM behaves
differently from PKPDsim and Monolix, in that rates are not
automatically recomputed for infusions where bioavailabiliy also
applies. In PKPDsim/Monolix, for a bioavailability of 50%, an AMT of 100
mg and rate of 100mg/hr would be recalculated to 50 mg and 50 mg/hour,
respectively, to keep the infusion length the same. This is not the case
in NONMEM. Therefore, the `RATE` column is multiplied by the
bioavailability of the dosing compartment. If that bioavailability is a
model parameter its value is not known here, so `RATE` is set to `-1`
and the rate needs to be defined in the NONMEM model, as
`R<n> = F<n> * AMT / <infusion length>`. NONMEM does not allow `R<n>` in
a model when the dataset has no `RATE` column, so in that case the
column is also included (as 0) for regimens without infusions.

## Usage

``` r
regimen_to_nm(
  reg = NULL,
  dose_cmt = 1,
  n_ind = 1,
  t_obs = NULL,
  obs_cmt = 1,
  bioav = NULL
)
```

## Arguments

- reg:

  `PKPDsim` regimen, created using
  [`new_regimen()`](https://insightrx.github.io/PKPDsim/reference/new_regimen.md)
  function

- dose_cmt:

  dosing compartment, if not specified in `reg` object

- n_ind:

  repeat for `n_ind` subjects

- t_obs:

  add observation time(s)

- obs_cmt:

  observation compartment for added observation time(s)

- bioav:

  bioavailability per compartment, either numeric or the name of a model
  parameter. Compartments without a value have a bioavailability of 1.

## Value

Data frame containing doses
