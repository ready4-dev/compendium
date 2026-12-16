# Parse Status, Unscaled Numeric Value, and Scale Unit From Result Text

Parse Status, Unscaled Numeric Value, and Scale Unit From Result Text

## Usage

``` r
get_numeric_result(text_chr)
```

## Arguments

- text_chr:

  Scalar result string.

## Value

Named list with elements `status` (`"Dominant"`, `"Dominated"`,
`"Numeric"`, `"Unknown"`, or `NA_character_`), `value` (numeric), and
`scale` (`"billion"`, `"million"`, or `NA_character_`).
