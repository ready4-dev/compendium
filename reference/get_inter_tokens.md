# Tokenize Normalized Intervention Text Into Informative Word Sets

Tokenize Normalized Intervention Text Into Informative Word Sets

## Usage

``` r
get_inter_tokens(txt_chr)
```

## Arguments

- txt_chr:

  Character vector of normalized lower-case intervention strings.

## Value

List of character vectors containing unique alphanumeric tokens of
length `>= 2` with common intervention stopwords removed.
