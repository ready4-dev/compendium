# Add 4-tier record-set flags, configurable scope exclusions, and dropped-result counts

Add 4-tier record-set flags, configurable scope exclusions, and
dropped-result counts

## Usage

``` r
add_record_tier_flags_tb(
  tb,
  persp_priority_chr = c("Societal", "Healthcare", "Payer"),
  exclude_arm_fn = calculate_med_only_arm_lgl,
  exclude_reason_1L_chr = "Excluded: medication-only intervention (out of scope)"
)
```

## Arguments

- tb:

  Cohort tibble (typically `tagged_tb` from
  [`make_ee_type_filter_ls()`](https://ready4-dev.github.io/compendium/reference/make_ee_type_filter_ls.md)).

- persp_priority_chr:

  Perspective priority permutation (default
  `c("Societal", "Healthcare", "Payer")`).

- exclude_arm_fn:

  Optional predicate function taking an intervention character vector
  and returning a logical vector (`TRUE` = exclude from analytical
  tiers; default `calculate_med_only_arm_lgl`; pass `NULL` to disable).

- exclude_reason_1L_chr:

  Plain-English audit label for rows excluded by `exclude_arm_fn`.

## Value

`tb` augmented with `Is_Excluded_Interv_lgl`, `In_Interv_1perInt_lgl`,
`In_Primary_1perComp_lgl`, `In_Priority_Set_lgl`, `N_Dropped_Tier0_int`,
`N_Dropped_Tier1_int`, `N_Dropped_Tier2_int`, `Drop_Reason_Tier0`,
`Interv_View_Lbl`, `Primary_View_Lbl`, `Priority_View_Lbl`, and
`Record_Tier_Key`.
