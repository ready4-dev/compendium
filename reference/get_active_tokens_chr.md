# Extract Sorted Unique Non-Placeholder Tokens From a Character Vector

Splits strings on pipe (`|`) or comma (`,`) delimiters, squishes
whitespace, and removes empty strings and placeholder labels
(`"Unspecified"`, `"General / None"`, `"NA"`).

## Usage

``` r
get_active_tokens_chr(vec)
```

## Arguments

- vec:

  Vector coercible to character containing delimited tokens.

## Value

Sorted character vector of unique active tokens.
