# Build Effectiveness Distribution Summary Table

Summarises intervention effectiveness counts across target Prevention
First categories.

## Usage

``` r
make_effectiveness_dist_tb(
  eff_tb,
  target_pf_cats_chr = character(),
  expand_pf_tokens_1L_lgl = TRUE
)
```

## Arguments

- eff_tb:

  Tibble of effectiveness evaluation records.

- target_pf_cats_chr:

  Character vector of target Prevention First (PF) category labels.

- expand_pf_tokens_1L_lgl:

  Logical scalar; whether multi-valued PF category tokens should be
  split into individual rows.

## Value

Tibble of effectiveness counts and percentages by PF category.
