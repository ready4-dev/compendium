# Strip Leading Arm Numbers and Category Prefixes From Intervention Descriptions

Strip Leading Arm Numbers and Category Prefixes From Intervention
Descriptions

## Usage

``` r
transform_to_clean_single_desc(desc_chr, extra_prefixes_chr = character())
```

## Arguments

- desc_chr:

  Character vector of intervention or comparator descriptions.

- extra_prefixes_chr:

  Optional additional category prefix strings to strip before colon
  delimiters.

## Value

Cleaned character vector with sentence capitalization restored.
