# Expand and Normalize Delimited Study Perspective Strings

Expand and Normalize Delimited Study Perspective Strings

## Usage

``` r
get_study_perspective_blocks(perspective_chr, perspective_normalization_ls)
```

## Arguments

- perspective_chr:

  Character string containing one or more perspectives delimited by
  newlines or semicolons.

- perspective_normalization_ls:

  Named list mapping canonical perspective labels to vectors of raw
  variant strings.

## Value

Tibble with single column `Expanded_Perspective` containing unique
normalized perspective labels.
