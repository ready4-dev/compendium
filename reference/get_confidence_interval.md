# Extract Lower and Upper Bounds From a Parenthetical 95% CI/UI Clause

Extract Lower and Upper Bounds From a Parenthetical 95% CI/UI Clause

## Usage

``` r
get_confidence_interval(text_chr)
```

## Arguments

- text_chr:

  Scalar result string potentially containing `(95% CI ...)` or
  `(95% UI ...)`.

## Value

Named list with scalar character elements `lower` and `upper` (or
`NA_character_` when no valid `"<lower> to <upper>"` interval is found).
