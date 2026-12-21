# Add reviewer-vs-algorithm conflict flags with allowable-set and Marginally CE controls

Add reviewer-vs-algorithm conflict flags with allowable-set and
Marginally CE controls

## Usage

``` r
add_ce_conflict_flags_tb(
  tb,
  algo_verdict_col_1L_chr = c("CE_Algo_Fixed", "CE_Classification_Algo"),
  marginal_ce_policy_1L_chr = c("strict", "compatible")
)
```

## Arguments

- tb:

  Cohort tibble already processed by
  [`add_official_ce_qa_tb()`](https://ready4-dev.github.io/compendium/reference/add_official_ce_qa_tb.md).

- algo_verdict_col_1L_chr:

  Either `"CE_Algo_Fixed"` (default) or `"CE_Classification_Algo"`.

- marginal_ce_policy_1L_chr:

  `"strict"` treats `CE` vs `Marginally CE` (including reviewer `CE`
  against `"Marginally CE; Uncertain"`) as an active conflict;
  `"compatible"` treats `CE` and `Marginally CE` as equivalent for
  conflict checks.

## Value

`tb` with reviewer, algorithm, allowable-set, and conflict flag columns
added.
