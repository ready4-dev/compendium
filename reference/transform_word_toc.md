# Insert a Formatted Table of Contents Into a Rendered Word `.docx` File

Strips outline numbering XML nodes via
[`transform_strip_word_numpr()`](https://ready4-dev.github.io/compendium/reference/transform_strip_word_numpr.md),
inserts a level-1 Table of Contents with page breaks after the
front-matter cover block, and overwrites `docx_1L`.

## Usage

``` r
transform_word_toc(
  docx_1L,
  date_str_1L,
  font_1L = "Arial",
  toc_level_1L_int = 2L
)
```

## Arguments

- docx_1L:

  Path to the rendered Word `.docx` file.

- date_str_1L:

  Fallback report date string used to locate the cover-page anchor if
  the EAG title line is absent.

- font_1L:

  Font family name for the `"Table of Contents"` heading (default
  `"Arial"`).

- toc_level_1L_int:

  Heading level to use in table of contents.

## Value

Invisibly returns `docx_1L`.
