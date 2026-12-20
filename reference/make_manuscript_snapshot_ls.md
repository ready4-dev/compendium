# Compare a live make_manuscript_mirror_ls() table against a reviewer-built manuscript snapshot

Compare a live make_manuscript_mirror_ls() table against a
reviewer-built manuscript snapshot

## Usage

``` r
make_manuscript_snapshot_ls(ms_mirror_ls, snapshot_tb)
```

## Arguments

- ms_mirror_ls:

  Output list from
  [`make_manuscript_mirror_ls()`](https://ready4-dev.github.io/compendium/reference/make_manuscript_mirror_ls.md).

- snapshot_tb:

  Data frame of leaf rows with columns `Intervention`,
  `Delivery_Setting`, `MS_n`, `MS_CE`, `MS_Marg`, `MS_Not`, `MS_Unc`
  (optional `Starred_lgl` auto-detected if `*` present).

## Value

Named list with `cell_cmp_tb`, `diff_tb`, `totals_tb`, and
`n_diff_cells`.
