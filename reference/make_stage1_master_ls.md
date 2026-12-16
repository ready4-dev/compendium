# Assemble Stage 1 Master Evaluation Bundle

Parses Summary and Extended inputs, expands multi-horizon/subgroup
results, deduplicates grain keys, and builds the reporting master table.

## Usage

``` r
make_stage1_master_ls(
  updated_inputs_ls,
  config_ls = make_he_pipeline_config_ls()
)
```

## Arguments

- updated_inputs_ls:

  Named list of validated and cleaned input sheets (`summary` and
  `extended`).

- config_ls:

  Named pipeline configuration list created by
  [`make_he_pipeline_config_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_pipeline_config_ls.md).

## Value

Named list containing `reporting_master_tb`, `ce_comparison_tb`,
`dropped_papers_tb`, and diagnostic tables.
