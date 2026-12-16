# Export Planning Framework Summary CSVs, RDS, and Tabbed Interactive HTML

Export Planning Framework Summary CSVs, RDS, and Tabbed Interactive HTML

## Usage

``` r
write_pf_summaries_outputs(classified_tb, config_ls)
```

## Arguments

- classified_tb:

  Classified catalogue tibble.

- config_ls:

  Pipeline configuration list from
  [`make_vc_pipeline_config_ls()`](https://ready4-dev.github.io/compendium/reference/make_vc_pipeline_config_ls.md).

## Value

Invisibly returns a list with `summaries_ls` and `html_path`.
