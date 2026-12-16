# Extract Incremental Cost and Incremental Outcome Estimates From Extended Text

Parses free-text extended study results (`extended_tb`) to extract
standalone incremental cost and incremental outcome point estimates and
uncertainty bounds (excluding ICER/INMB/ROI ratios) along with analysis
type, perspective, time horizon, and comparison arms.

## Usage

``` r
get_cost_outcome_results_from_extended_tb(
  extended_tb,
  ontology_ls = make_he_extraction_ontology_ls()
)
```

## Arguments

- extended_tb:

  Data frame or tibble containing `Paper_id` (or `paper_id`) and
  free-text `Results` (or `Result`/`Text`).

- ontology_ls:

  Health-economic extraction ontology list returned by
  [`make_he_extraction_ontology_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_extraction_ontology_ls.md).

## Value

Tibble of extracted incremental cost and outcome rows.
