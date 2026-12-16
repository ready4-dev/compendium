# Extract Cost-Effectiveness Point Estimates and Uncertainty Bounds From Extended Text

Parses free-text extended results (`extended_tb`) and optional
structured summary rows (`summary_tb`) to extract ICER, INMB, and ROI
point estimates, confidence/uncertainty intervals, dominance/inferiority
statuses, analysis type, perspective, time horizon, and arm labels using
`ontology_ls`.

## Usage

``` r
get_ce_bounds_from_extended_tb(
  extended_tb,
  summary_tb = NULL,
  ontology_ls = make_he_extraction_ontology_ls()
)
```

## Arguments

- extended_tb:

  Data frame or tibble containing `Paper_id` (or `paper_id`) and
  free-text `Results` (or `Result`/`Text`).

- summary_tb:

  Optional summary data frame or tibble providing baseline context and
  summary cost-effectiveness cells.

- ontology_ls:

  Health-economic extraction ontology list returned by
  [`make_he_extraction_ontology_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_extraction_ontology_ls.md).

## Value

Tibble of extracted cost-effectiveness estimates and bounds.
