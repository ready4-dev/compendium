# Integrate Clinical Effectiveness Evidence Into the Cost-Effectiveness Menu

Harmonizes Planning Framework categories between `ce_menu_tb` and
`eff_tb` via
[`make_effectiveness_dist_tb()`](https://ready4-dev.github.io/compendium/reference/make_effectiveness_dist_tb.md),
attaches effectiveness summaries onto matching menu strata, and appends
effectiveness-only strata with placeholder (`"—"`) cost-effectiveness
cells.

## Usage

``` r
add_effectiveness_to_menu_tb(ce_menu_tb, eff_tb)
```

## Arguments

- ce_menu_tb:

  Cost-effectiveness menu summary tibble.

- eff_tb:

  Clinical effectiveness evidence tibble (or `NULL`).

## Value

Integrated menu tibble with `Eff_Total`, `Effective_Overall`,
`Variation_Features`, `Evidence_Sources`, and `In_CE_Dataset` columns,
plus preserved cohort count attributes.
