# Harmonize Planning Framework Categories and SPT Codes on Classification Tables

Splits concatenated camel-case or pipe-delimited `Class_PF_Category`
strings, canonicalizes each token via
[`transform_to_normalized_pf_token()`](https://ready4-dev.github.io/compendium/reference/transform_to_normalized_pf_token.md),
and standardizes `Class_SPT_Code` formatting.

## Usage

``` r
transform_to_harmonize_pf_taxonomy(tb)
```

## Arguments

- tb:

  Tibble containing `Class_PF_Category` and `Class_SPT_Code`.

## Value

Tibble with harmonized `Class_PF_Category` and `Class_SPT_Code`.
