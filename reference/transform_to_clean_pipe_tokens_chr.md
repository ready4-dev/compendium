# Deduplicate and Normalize Pipe-Delimited Token Strings

Splits strings on `"|"`, squishes whitespace, removes placeholder/empty
tokens (`"NA"`, `"NONE"`, `"TBD"`, `"—"`, `"-"`), and rejoins unique
tokens with `" | "`.

## Usage

``` r
transform_to_clean_pipe_tokens_chr(vec)
```

## Arguments

- vec:

  Character vector of pipe-delimited strings.

## Value

Character vector of cleaned pipe-delimited strings (or `NA_character_`).
