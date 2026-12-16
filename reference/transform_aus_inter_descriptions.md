# Classify Australian Intervention Descriptions Into Standardized Categories

Maps Australian free-text intervention descriptions, Planning Framework
categories, and structured psychological therapy (SPT) codes onto
canonical intervention description codes via
[`transform_to_normalized_inter_desc_code()`](https://ready4-dev.github.io/compendium/reference/transform_to_normalized_inter_desc_code.md).

## Usage

``` r
transform_aus_inter_descriptions(final_inter_chr, pf_cat_chr, spt_code_chr)
```

## Arguments

- final_inter_chr:

  Character vector of intervention description strings.

- pf_cat_chr:

  Character vector of Planning Framework category labels.

- spt_code_chr:

  Character vector of SPT subcategory codes.

## Value

Character vector of normalized intervention description codes.
