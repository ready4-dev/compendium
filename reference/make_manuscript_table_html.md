# Make a publication-style HTML manuscript table from `make_manuscript_mirror_ls()` output

Make a publication-style HTML manuscript table from
[`make_manuscript_mirror_ls()`](https://ready4-dev.github.io/compendium/reference/make_manuscript_mirror_ls.md)
output

## Usage

``` r
make_manuscript_table_html(mirror_ls, footnotes_chr = NULL)
```

## Arguments

- mirror_ls:

  Output list returned by
  [`make_manuscript_mirror_ls()`](https://ready4-dev.github.io/compendium/reference/make_manuscript_mirror_ls.md).

- footnotes_chr:

  Optional character vector of footnotes displayed beneath the table.

## Value

An `htmltools` tag list containing scoped styles, the formatted table,
and optional footnotes.
