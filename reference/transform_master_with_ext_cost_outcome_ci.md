# Enrich Master Evaluations With Extended Cost, Outcome, and CE Bounds

Matches `master_tb` rows against parsed extended cost, outcome, and
cost-effectiveness records via
[`make_match_to_ext_bounds()`](https://ready4-dev.github.io/compendium/reference/make_match_to_ext_bounds.md),
applies target-currency and point-in-CI bracket guards, and records full
field-level provenance (`Master_Original` vs. `Extended_Backfill`).

## Usage

``` r
transform_master_with_ext_cost_outcome_ci(
  master_tb,
  ext_cost_outcome_tb,
  backfill_point_estimates_lgl = TRUE,
  cost_priority_chr = c("total_first", "healthcare_first", "any"),
  tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first"),
  target_currency_chr = "AUD",
  roles_chr = c("outcome", "cost", "ce"),
  ontology_ls = NULL
)
```

## Arguments

- master_tb:

  Master evaluation tibble.

- ext_cost_outcome_tb:

  Parsed extended metric tibble containing `Metric_Type`.

- backfill_point_estimates_lgl:

  Logical scalar; if `TRUE`, backfills missing target-currency point
  estimates from matched extended rows.

- cost_priority_chr:

  Cost selection priority passed to
  [`make_match_to_ext_bounds()`](https://ready4-dev.github.io/compendium/reference/make_match_to_ext_bounds.md).

- tie_policy_chr:

  Tie resolution policy passed to
  [`make_match_to_ext_bounds()`](https://ready4-dev.github.io/compendium/reference/make_match_to_ext_bounds.md).

- target_currency_chr:

  Canonical target currency code (default `"AUD"`).

- roles_chr:

  Subset of metric roles (`"outcome"`, `"cost"`, `"ce"`) to match.

- ontology_ls:

  Optional domain ontology list passed to
  [`make_match_to_ext_bounds()`](https://ready4-dev.github.io/compendium/reference/make_match_to_ext_bounds.md).

## Value

Enriched master evaluation tibble with matched values, CIs, confidence
labels, and provenance columns.
