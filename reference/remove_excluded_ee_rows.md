# Remove rows excluded by per-comparison EE-type exclusivity

Remove rows excluded by per-comparison EE-type exclusivity

## Usage

``` r
remove_excluded_ee_rows(tb, ...)
```

## Arguments

- tb:

  Classified cohort tibble.

- ...:

  Arguments forwarded to
  [`add_ee_type_cols()`](https://ready4-dev.github.io/compendium/reference/add_ee_type_cols.md).

## Value

Tibble containing only retained rows (with `.keep_ee_lgl` dropped).
