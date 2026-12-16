# Clean and Standardize Domain Classification Code Strings

Normalizes pipe-delimited classification tokens, replaces placeholder/NA
strings with `fallback_1L`, fixes common spelling typos (`"Bipoar"`,
`"Sypmtoms"`, `"Miced:"`), and applies
[`transform_to_norm_intv_type_chr()`](https://ready4-dev.github.io/compendium/reference/transform_to_norm_intv_type_chr.md)
when `domain_1L = "spt"`.

## Usage

``` r
transform_to_clean_code_str(vec, fallback_1L, domain_1L = "other")
```

## Arguments

- vec:

  Character vector of raw classification code strings.

- fallback_1L:

  Replacement scalar used when values are missing or placeholder tokens.

- domain_1L:

  Classification domain: `"disorder"`, `"severity"`, `"spt"`, or
  `"other"`.

## Value

Cleaned character vector.
