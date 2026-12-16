# Build Standardised Intervention Menu Table

Maps raw intervention and nomination fields onto the standardised EAG
intervention menu schema.

## Usage

``` r
make_intervention_menu_tb(tb, map_ls, expand_pf_tokens_1L_lgl = TRUE)
```

## Arguments

- tb:

  Input tibble to transform or prepare.

- map_ls:

  Named list mapping standardised intervention menu fields to raw input
  column names.

- expand_pf_tokens_1L_lgl:

  Logical scalar; whether multi-valued PF category tokens should be
  split into individual rows.

## Value

Tibble of standardised intervention menu records.
