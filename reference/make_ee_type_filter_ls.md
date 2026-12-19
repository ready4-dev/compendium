# Split a classified cohort tibble using per-comparison EE-type exclusivity

Split a classified cohort tibble using per-comparison EE-type
exclusivity

## Usage

``` r
make_ee_type_filter_ls(tb, ...)
```

## Arguments

- tb:

  Classified cohort tibble.

- ...:

  Arguments forwarded to
  [`add_ee_type_cols()`](https://ready4-dev.github.io/compendium/reference/add_ee_type_cols.md).

## Value

Named list with `kept_tb`, `dropped_tb`, and `tagged_tb`.
