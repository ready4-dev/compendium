# Make Tab 5B Audited Comparator Drops & Out-of-Scope Exclusions table

Make Tab 5B Audited Comparator Drops & Out-of-Scope Exclusions table

## Usage

``` r
make_interv_dropped_tb(
  base_tb,
  prio_subset_lbl_1L_chr = NULL,
  exclude_reason_1L_chr = "Excluded: medication-only intervention (out of scope)"
)
```

## Arguments

- base_tb:

  Reviewer base tibble.

- prio_subset_lbl_1L_chr:

  Optional display header for priority-perspective subset column.

- exclude_reason_1L_chr:

  Audit label matching
  [`add_record_tier_flags_tb()`](https://ready4-dev.github.io/compendium/reference/add_record_tier_flags_tb.md).

## Value

Audit tibble of comparator drops, kept H2H-only rows, and excluded arms.
