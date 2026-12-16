# Build Evidence Advisory Group Menu Bundle

Assembles intervention menus, nomination distributions, and
effectiveness summaries for EAG review.

## Usage

``` r
make_eag_menu_bundle_ls(
  ingested_ls,
  pooled_analysis_ls,
  exclude_med_neuro_1L_lgl = TRUE
)
```

## Arguments

- ingested_ls:

  Named list of ingested EAG workbook sheets and metadata.

- pooled_analysis_ls:

  Named list returned by
  [`make_pooled_ce_analysis_ls()`](https://ready4-dev.github.io/compendium/reference/make_pooled_ce_analysis_ls.md).

- exclude_med_neuro_1L_lgl:

  Logical scalar; whether to exclude medical/neurological
  non-mental-health entries.

## Value

Named list of EAG menu and distribution tables.
