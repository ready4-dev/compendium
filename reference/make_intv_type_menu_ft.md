# Make landscape flextable for one Intervention Type subsection

Make landscape flextable for one Intervention Type subsection

## Usage

``` r
make_intv_type_menu_ft(
  sub_tb,
  fn_labels_chr = NULL,
  font_1L = NULL,
  font_size_dbl = NULL,
  header_bg_1L = "#1E293B"
)
```

## Arguments

- sub_tb:

  Subset of `menu_tb` for a single Intervention Type.

- fn_labels_chr:

  Optional character vector of row footnote labels.

- font_1L:

  Optional character vector specifying font face.

- font_size_dbl:

  Optional character vector specifying font size.

- header_bg_1L:

  Optional character vector specifying header background.

## Value

A `flextable` object, or `NULL` if `sub_tb` is empty.
