# Make landscape reference docx inheriting styles from an existing Word document

Make landscape reference docx inheriting styles from an existing Word
document

## Usage

``` r
make_embed_ref_docx(target_docx_1L, ref_out_1L, landscape_1L_lgl = TRUE)
```

## Arguments

- target_docx_1L:

  Path to the existing Word report (never modified).

- ref_out_1L:

  Output path for the cloned landscape reference `.docx`.

- landscape_1L_lgl:

  Logical; `TRUE` keeps A4 landscape (`11.69 x 8.27 in`) for `10.72 in`
  menu tables; `FALSE` preserves target doc orientation.

## Value

Path `ref_out_1L`.
