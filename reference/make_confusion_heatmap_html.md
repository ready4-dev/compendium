# Make Reviewer Verdict vs. Auto Verdict confusion-matrix heatmap HTML

Make Reviewer Verdict vs. Auto Verdict confusion-matrix heatmap HTML

## Usage

``` r
make_confusion_heatmap_html(
  cm_ls,
  heading_1L_chr,
  panel_id_1L_chr = "cm_panel",
  hidden_1L_lgl = FALSE
)
```

## Arguments

- cm_ls:

  Output list from
  [`calculate_confusion_mat_ls()`](https://ready4-dev.github.io/compendium/reference/calculate_confusion_mat_ls.md).

- heading_1L_chr:

  Heading displayed above the matrix.

- panel_id_1L_chr:

  DOM id for toggle visibility.

- hidden_1L_lgl:

  Logical; when `TRUE`, starts hidden until activated by
  [`make_cm_switcher_html()`](https://ready4-dev.github.io/compendium/reference/make_cm_switcher_html.md).

## Value

`htmltools::tags$div` confusion-matrix card.
