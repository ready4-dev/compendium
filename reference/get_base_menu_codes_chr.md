# Extract Deduplicated Base Menu Codes With Optional Compound-Token Splitting

Extracts active menu tokens via
[`get_menu_tokens_chr()`](https://ready4-dev.github.io/compendium/reference/get_menu_tokens_chr.md),
splits space-separated compound tokens when every constituent word
matches a known codebook entry in `cb_norm_set_chr`, strips trailing `+`
qualifiers via
[`transform_to_strip_trailing_plus()`](https://ready4-dev.github.io/compendium/reference/transform_to_strip_trailing_plus.md),
and deduplicates case- and separator-insensitively.

## Usage

``` r
get_base_menu_codes_chr(vec, cb_norm_set_chr = character())
```

## Arguments

- vec:

  Vector coercible to character containing delimited menu tokens.

- cb_norm_set_chr:

  Character vector of upper-cased, space-normalized codebook keys used
  to validate multi-word token splitting.

## Value

Sorted character vector of unique base menu codes.
