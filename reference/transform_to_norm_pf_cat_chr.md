# Normalize Planning Framework Category Labels Against Target Taxonomy

Maps raw or variant Planning Framework category labels onto canonical
labels and optionally aligns against `target_pf_cats_chr` using
case-insensitive, `&`/`and`-normalized, singularized, and acronym
matching.

## Usage

``` r
transform_to_norm_pf_cat_chr(vec, target_pf_cats_chr = character())
```

## Arguments

- vec:

  Character vector of Planning Framework category strings.

- target_pf_cats_chr:

  Optional character vector of target canonical PF category labels.

## Value

Character vector of canonical PF category labels.
