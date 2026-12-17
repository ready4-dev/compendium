# Filter and Prepare Value Catalogue Rows by Perspective, Completeness, and QA

Applies perspective priority filtering (`Healthcare` \> `Payer` \>
`Societal`), removes incomplete evaluations (unless
`allow_ce_only_lgl = TRUE`), excludes flagged QA patterns and conversion
audit statuses, and parses author/year display fields.

## Usage

``` r
update_to_clean_filtered_catalogue_tb(
  joined_tb,
  pipe_res_ls,
  config_ls,
  perspective_priority_chr = c("Healthcare", "Payer", "Societal")
)
```

## Arguments

- joined_tb:

  Joined master and metadata tibble.

- pipe_res_ls:

  Pipeline results list containing `stage4_ls$conversion_audit_tb`.

- config_ls:

  Configuration list from
  [`make_vc_pipeline_config_ls()`](https://ready4-dev.github.io/compendium/reference/make_vc_pipeline_config_ls.md).

- perspective_priority_chr:

  Perspective priority sequence.

## Value

Filtered catalogue tibble ready for classification and export.
