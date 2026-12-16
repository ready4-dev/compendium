# Extract Line-Level Cost-Effectiveness Results With Context From Extended Text

Splits extended results text by line, tracks contextual headers (time
horizon, perspective, intervention vs. comparator), parses
ICER/dominance point values and uncertainty intervals via
[`get_uncertainty_bounds_from_text()`](https://ready4-dev.github.io/compendium/reference/get_uncertainty_bounds_from_text.md),
and numbers slices within
`(Paper_id, Ext_Perspective, Ext_Time_Horizon)`.

## Usage

``` r
get_ce_results_from_extended_tb(
  extended_tb,
  id_col_chr = "paper_id",
  results_col_chr = "Results"
)
```

## Arguments

- extended_tb:

  Data frame or tibble containing study identifiers and free-text
  results.

- id_col_chr:

  Name of the study identifier column (default `"paper_id"`).

- results_col_chr:

  Name of the free-text results column (default `"Results"`).

## Value

Tibble of extracted cost-effectiveness slices with contextual metadata
and sequence indices.
