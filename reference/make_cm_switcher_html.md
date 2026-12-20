# Make tier switcher pill bar for Overview confusion-matrix heatmaps

Make tier switcher pill bar for Overview confusion-matrix heatmaps

## Usage

``` r
make_cm_switcher_html(panels_meta_ls)
```

## Arguments

- panels_meta_ls:

  List of panel lists, each with `id`, `label`, and `active`
  (`TRUE`/`FALSE`).

## Value

`htmltools::tags$div` pill switcher bar.
