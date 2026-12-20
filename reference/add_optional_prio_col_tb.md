# Helper: conditionally append named priority-subset column when configured

Helper: conditionally append named priority-subset column when
configured

## Usage

``` r
add_optional_prio_col_tb(out_tb, src_tb, prio_subset_lbl_1L_chr = NULL)
```

## Arguments

- out_tb:

  Formatted output tibble.

- src_tb:

  Matching source tibble containing `In_Prio_Subset_Lbl`.

- prio_subset_lbl_1L_chr:

  Optional display column name (`NULL` omits the column).

## Value

Tibble with optional column appended before `Record_Tier_Key` (if
present).
