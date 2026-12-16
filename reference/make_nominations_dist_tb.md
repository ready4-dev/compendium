# Build Nominations Distribution Summary Table

Summarises nominated intervention counts across target Prevention First
categories.

## Usage

``` r
make_nominations_dist_tb(
  nom_tb,
  target_pf_cats_chr = character(),
  expand_pf_tokens_1L_lgl = TRUE,
  exclude_med_neuro_1L_lgl = TRUE
)
```

## Arguments

- nom_tb:

  Tibble of nominated intervention records.

- target_pf_cats_chr:

  Character vector of target Prevention First (PF) category labels.

- expand_pf_tokens_1L_lgl:

  Logical scalar; whether multi-valued PF category tokens should be
  split into individual rows.

- exclude_med_neuro_1L_lgl:

  Logical scalar; whether to exclude medical/neurological
  non-mental-health entries.

## Value

Tibble of nomination counts and percentages by PF category.
