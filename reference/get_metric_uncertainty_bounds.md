# Extract Cost or Outcome Uncertainty Bounds From Multi-Clause Result Text

Splits `text_chr` into clauses, excludes ICER/cost-effectiveness ratio
clauses so CE dominance intervals do not bleed into cost or outcome
bounds, matches `metric_pattern_chr`, and parses bounds via
[`get_uncertainty_bounds_from_text()`](https://ready4-dev.github.io/compendium/reference/get_uncertainty_bounds_from_text.md)
and
[`transform_to_normalize_metric_boundary()`](https://ready4-dev.github.io/compendium/reference/transform_to_normalize_metric_boundary.md).

## Usage

``` r
get_metric_uncertainty_bounds(
  text_chr,
  metric_pattern_chr,
  metric_role_chr = c("cost", "outcome"),
  require_metric_match_lgl = TRUE
)
```

## Arguments

- text_chr:

  Scalar result string.

- metric_pattern_chr:

  Regex pattern identifying target cost or outcome clauses.

- metric_role_chr:

  Role of the metric (`"cost"` or `"outcome"`).

- require_metric_match_lgl:

  Logical scalar; if `TRUE`, returns missing bounds when no non-CE
  clause matches `metric_pattern_chr`.

## Value

One-row tibble with columns `CI_Lower`, `CI_Upper`, `CI_Lower_Status`,
and `CI_Upper_Status`.
