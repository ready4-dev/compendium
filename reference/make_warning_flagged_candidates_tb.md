# Extract Warning-Flagged Candidate Rows

Filters master rows carrying validation warnings or Summary-vs-Extended
discrepancies for targeted review.

## Usage

``` r
make_warning_flagged_candidates_tb(
  master_tb,
  validation_tb,
  ce_comparison_tb = NULL
)
```

## Arguments

- master_tb:

  Tibble of Stage 1 master cost-effectiveness evaluations.

- validation_tb:

  Tibble of Stage 1 validation flags and diagnostic checks.

- ce_comparison_tb:

  Tibble comparing Summary versus Extended cost-effectiveness results
  across candidate rows.

## Value

Tibble of warning-flagged candidate evaluations.
