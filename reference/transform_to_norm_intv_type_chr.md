# Normalize Intervention Subtype / SPT Token Strings

Collapses placeholder values to `"General / Unspecified"`, maps
`"Mixed:"` combinations to `"Mixed"`, deduplicates same-base `+`
variants (preferring `"CBT+"` over `"CBT"`), and sorts multi-token
strings alphabetically.

## Usage

``` r
transform_to_norm_intv_type_chr(vec)
```

## Arguments

- vec:

  Character vector of raw intervention type codes.

## Value

Character vector of normalized intervention type strings.
