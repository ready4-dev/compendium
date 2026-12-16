# Detect Result Dimensions Present in a Text String

Detect Result Dimensions Present in a Text String

## Usage

``` r
get_detected_dimensions(text_chr, result_dimension_patterns_ls)
```

## Arguments

- text_chr:

  Scalar result string.

- result_dimension_patterns_ls:

  Named list mapping dimension names to fixed substring patterns.

## Value

Semicolon-separated scalar string of detected dimensions, or
`NA_character_` if none match.
