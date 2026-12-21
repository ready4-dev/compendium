# Force page size, orientation, and margins in every sectPr of a .docx file

Writes explicit OOXML twip dimensions so output is immune to
[`officer::page_size()`](https://davidgohel.github.io/officer/reference/page_size.html)
swapping width/height on landscape pages or Pandoc inheriting a portrait
section from a multi-section template.

## Usage

``` r
update_docx_page_orientation(
  docx_path_1L,
  landscape_1L_lgl = TRUE,
  mar_lr_in_dbl = 0.47,
  mar_tb_in_dbl = 0.6,
  hdr_ftr_in_dbl = 0.3
)
```

## Arguments

- docx_path_1L:

  Path to `.docx` file to modify in place.

- landscape_1L_lgl:

  Logical; `TRUE` for A4 landscape (`11.69 x 8.27 in`).

- mar_lr_in_dbl:

  Left/right margin in inches (`0.47` -\> `10.75 in` usable).

- mar_tb_in_dbl:

  Top/bottom margin in inches (`0.60` leaves room for headers).

- hdr_ftr_in_dbl:

  Header/footer distance from page edge in inches.

## Value

Invisibly returns `docx_path_1L`.
