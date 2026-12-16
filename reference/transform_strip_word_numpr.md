# Strip Automatic Heading Numbering XML Nodes From an Unpacked `.docx` Directory

Removes `<w:numPr>` elements from `word/styles.xml` and heading
paragraphs in `word/document.xml` so Pandoc/Word reference styles do not
inject unwanted outline numbers.

## Usage

``` r
transform_strip_word_numpr(pkg_dir_1L)
```

## Arguments

- pkg_dir_1L:

  Path to the unpacked Word `.docx` directory (e.g.,
  `doc[["package_dir"]]`).

## Value

Invisibly returns `TRUE` when `xml2` is available and XML files were
processed, or `FALSE` otherwise.
