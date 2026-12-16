# Prepare Shared Author, Result, and Shading Columns for Styled Tables

Parses author names and publication years, formats cost-effectiveness
results, and computes CI/CE cell shading classes.

## Usage

``` r
make_styled_catalogue_dt(tb, uncertain_is_none_1L_lgl = FALSE)
```

## Arguments

- tb:

  Input tibble to transform or prepare.

- uncertain_is_none_1L_lgl:

  Logical scalar; whether uncertain cost-effectiveness classifications
  should receive `"none"` shading rather than `"red_mod"`.

## Value

Tibble of parsed author/year, formatted CE result, and shading class
columns.
