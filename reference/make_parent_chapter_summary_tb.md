# Make deduplicated parent-chapter CE comparison counts

Counts distinct HQ CE comparisons and papers per `PF_Parent_Category` so
comparisons mapped to multiple sibling sub-categories within the same
parent stream are not double-counted in chapter summaries.

## Usage

``` r
make_parent_chapter_summary_tb(
  source_hq_tb,
  pf_col_1L_chr = "Class_PF_Category",
  parent_map_tb = make_pf_parent_map_tb(),
  drop_excluded_1L_lgl = TRUE
)
```

## Arguments

- source_hq_tb:

  Pooled high-quality coded tibble (pre-menu aggregation).

- pf_col_1L_chr:

  Fallback column holding `PF_Category` tokens when `PF_Category` is
  absent or all `NA` in `source_hq_tb`.

- parent_map_tb:

  Parent-chapter mapping tibble from
  [`make_pf_parent_map_tb()`](https://ready4-dev.github.io/compendium/reference/make_pf_parent_map_tb.md).

- drop_excluded_1L_lgl:

  Logical; drop excluded (`Include_In_Menu == FALSE`) rows.

## Value

Tibble with one row per `PF_Parent_Category` and unique comparison/paper
counts.
