# Export Full Value Catalogue Pipeline CSV, RDS, HTML, and PF Summary Deliverables

Export Full Value Catalogue Pipeline CSV, RDS, HTML, and PF Summary
Deliverables

## Usage

``` r
write_vc_pipeline_outputs(classified_tb, summary_tb, config_ls)
```

## Arguments

- classified_tb:

  Classified catalogue tibble.

- summary_tb:

  Summary counts tibble.

- config_ls:

  Pipeline configuration list from
  [`make_vc_pipeline_config_ls()`](https://ready4-dev.github.io/compendium/reference/make_vc_pipeline_config_ls.md).

## Value

Invisibly returns the main catalogue HTML path with attributes
`pf_summaries_html_path` and `pf_summaries_ls`.
