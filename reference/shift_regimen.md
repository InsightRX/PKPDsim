# Remove doses from the start of a regimen

Removes the first `n` doses from a regimen. By default, the times of the
remaining doses are then shifted so that the first of them is at t=0.

## Usage

``` r
shift_regimen(regimen, n = 1, reset_time = TRUE)
```

## Arguments

- regimen:

  PKPDsim regimen created using
  [`new_regimen()`](https://insightrx.github.io/PKPDsim/reference/new_regimen.md)

- n:

  number of doses to remove, a whole number of 0 or higher

- reset_time:

  shift the remaining doses to start at t=0? If `FALSE`, they keep their
  original times.

## Value

Regimen without the first `n` doses, or `NULL` if no doses are left

## Details

To remove doses from the end of a regimen, use
[`pop_regimen()`](https://insightrx.github.io/PKPDsim/reference/pop_regimen.md).

## See also

[`pop_regimen()`](https://insightrx.github.io/PKPDsim/reference/pop_regimen.md),
[`new_regimen()`](https://insightrx.github.io/PKPDsim/reference/new_regimen.md)
