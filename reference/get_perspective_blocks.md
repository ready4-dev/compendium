# Segment Result Text Into Perspective-Tagged Blocks

Locates perspective headers from `perspective_patterns_ls`, discards
nested sub-matches, and prepends any shared preamble text preceding the
first perspective header to each extracted block.

## Usage

``` r
get_perspective_blocks(text_chr, perspective_patterns_ls)
```

## Arguments

- text_chr:

  Scalar result string.

- perspective_patterns_ls:

  Named list mapping canonical perspectives to pattern vectors.

## Value

Tibble with columns `.Perspective` and `.Text`.
