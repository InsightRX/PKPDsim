# Remove doses from the end of a regimen

Removes the last `n` doses from a regimen. The times of the remaining
doses do not change. If at least two doses remain, the regimen's
`interval` is updated to the time between the last two.

## Usage

``` r
pop_regimen(regimen, n = 1)
```

## Arguments

- regimen:

  PKPDsim regimen created using
  [`new_regimen()`](https://insightrx.github.io/PKPDsim/reference/new_regimen.md)

- n:

  number of doses to remove, a whole number of 0 or higher

## Value

Regimen without the last `n` doses, or `NULL` if no doses are left

## Details

To remove doses from the start of a regimen, use
[`shift_regimen()`](https://insightrx.github.io/PKPDsim/reference/shift_regimen.md).

## See also

[`shift_regimen()`](https://insightrx.github.io/PKPDsim/reference/shift_regimen.md),
[`new_regimen()`](https://insightrx.github.io/PKPDsim/reference/new_regimen.md)
