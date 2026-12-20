# Make responsive KPI card strip HTML

Make responsive KPI card strip HTML

## Usage

``` r
make_kpi_cards_html(cards_ls)
```

## Arguments

- cards_ls:

  List of card lists, each with `label`, `value`, optional `sub`, and
  optional `tone` (`"neutral"`, `"good"`, `"warn"`, `"alert"`,
  `"info"`).

## Value

`htmltools::tags$div` KPI grid.
