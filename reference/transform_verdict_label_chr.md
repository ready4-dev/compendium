# Transform CE verdict codes into consistent plain labels

Transform CE verdict codes into consistent plain labels

## Usage

``` r
transform_verdict_label_chr(
  x,
  short_lgl = FALSE,
  verdict_short_map_chr = c(`read paper and make judgement call` =
    "ROI > 1 (Judgement call)")
)
```

## Arguments

- x:

  Character vector of CE verdicts.

- short_lgl:

  Logical; apply `verdict_short_map_chr` abbreviations for compact
  displays.

- verdict_short_map_chr:

  Optional named character vector mapping case-insensitive regex
  patterns (names) to short display labels (values) when
  `short_lgl = TRUE`.

## Value

Plain-English verdict vector.
