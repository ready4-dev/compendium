# Build New Data Cut Diagnostic Bundle

Summarises schema coverage, dropped papers, grain conflicts, and QA
flags for newly ingested data cuts.

## Usage

``` r
make_new_data_diagnostics_ls(pipe_res)
```

## Arguments

- pipe_res:

  Named list returned by
  [`make_he_pipeline_results_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_pipeline_results_ls.md).

## Value

Named list of diagnostic tables for new data cuts.
