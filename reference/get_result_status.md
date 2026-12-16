# Classify Qualitative or Numeric Status of a Result String

Classify Qualitative or Numeric Status of a Result String

## Usage

``` r
get_result_status(text_chr, result_status_patterns_ls, numeric_patterns_chr)
```

## Arguments

- text_chr:

  Scalar result text string.

- result_status_patterns_ls:

  Named list mapping qualitative status labels to regex pattern vectors.

- numeric_patterns_chr:

  Character vector of regex patterns indicating a numeric estimate.

## Value

Matched status label, `"Numeric"`, or `"Unknown"`.
