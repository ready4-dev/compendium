# Filter International Evidence Cohort to In-Scope Interventions and Primary Slices

Harmonizes PF taxonomy categories, applies optional study-level QA
overrides, excludes out-of-scope pharmacotherapy and neuromodulation
arms, prioritizes perspectives (`Healthcare` \> `Payer` \> `Societal`)
and outcomes (`QALY` \> `DALY`), and removes redundant `"Unknown"`
header stubs.

## Usage

``` r
update_to_filter_intl(tb, qa_overrides_tb = NULL)
```

## Arguments

- tb:

  International master evaluation tibble.

- qa_overrides_tb:

  Optional override tibble passed to
  [`transform_with_he_qa_overrides()`](https://ready4-dev.github.io/compendium/reference/transform_with_he_qa_overrides.md)
  (e.g., to correct study-specific parser artifacts before filtering).

## Value

Filtered international tibble.
