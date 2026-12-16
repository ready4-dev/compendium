# Audit Unmatched Extended Cost and Outcome Candidates

Identifies Extended sheet cost or outcome candidates that were not
linked to any master evaluation row.

## Usage

``` r
make_unmatched_ext_audit_tb(master_ci_tb, ext_cost_out_tb)
```

## Arguments

- master_ci_tb:

  Tibble of master evaluations augmented with matched cost/outcome
  bounds and QA flags.

- ext_cost_out_tb:

  Tibble of cost and outcome candidate results parsed from the Extended
  sheet.

## Value

Tibble of unmatched Extended candidates with diagnostic context.
