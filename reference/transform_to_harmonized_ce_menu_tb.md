# Re-Aggregate Harmonized Cost-Effectiveness Menu Counts Across Canonical PF Labels

Normalizes `PF_Category` via
[`transform_to_norm_pf_cat_chr()`](https://ready4-dev.github.io/compendium/reference/transform_to_norm_pf_cat_chr.md),
collapses rows sharing identical taxonomy keys, recomputes `N (%)`
summary strings, and preserves cohort count attributes.

## Usage

``` r
transform_to_harmonized_ce_menu_tb(ce_tb)
```

## Arguments

- ce_tb:

  Cost-effectiveness menu summary tibble.

## Value

Re-aggregated menu tibble with preserved cohort attributes.
