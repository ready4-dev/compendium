# Integrate Stakeholder Nominations Into the Integrated Menu Table

Harmonizes Planning Framework categories between `base_menu_tb` and
`nom_tb` via
[`make_nominations_dist_tb()`](https://ready4-dev.github.io/compendium/reference/make_nominations_dist_tb.md),
updates `Nominated` flags and `Specific_Interventions` labels on
matching strata, and appends nomination-only strata with placeholder
(`"—"`) CE and effectiveness cells.

## Usage

``` r
add_nominations_to_menu_tb(
  base_menu_tb,
  nom_tb,
  exclude_med_neuro_1L_lgl = TRUE
)
```

## Arguments

- base_menu_tb:

  Integrated menu tibble (from
  [`add_effectiveness_to_menu_tb()`](https://ready4-dev.github.io/compendium/reference/add_effectiveness_to_menu_tb.md)).

- nom_tb:

  Stakeholder nominations tibble (or `NULL`).

- exclude_med_neuro_1L_lgl:

  Logical scalar passed to
  [`make_nominations_dist_tb()`](https://ready4-dev.github.io/compendium/reference/make_nominations_dist_tb.md)
  to exclude medication and neuromodulation nominations (default
  `TRUE`).

## Value

Updated menu tibble with nominations merged and attributes preserved.
