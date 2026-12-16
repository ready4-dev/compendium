# Build Extracted Versus Source Comparison Table

Creates a side-by-side audit table comparing extracted Stage 2 bounds
against raw Extended and Summary source text.

## Usage

``` r
make_extracted_vs_source_tb(
  master_ci_tb,
  extended_tb = NULL,
  summary_tb = NULL
)
```

## Arguments

- master_ci_tb:

  Tibble of master evaluations augmented with matched cost/outcome
  bounds and QA flags.

- extended_tb:

  Tibble representing the raw or validated Extended extraction sheet.

- summary_tb:

  Tibble representing the Summary extraction sheet or a cohort summary
  table.

## Value

Tibble for visual verification of extracted cost and outcome bounds.
