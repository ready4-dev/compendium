# Get numbered entries parsed from a summary-sheet cell

Splits strings formatted like `"(1) Telehealth\n(2) Online"` into a
named character vector keyed by the entry index. Returns `character(0)`
for blank inputs, unnumbered text, or range notation such as
`"(1)-(4)"`.

## Usage

``` r
get_numbered_entries_chr(x)
```

## Arguments

- x:

  Length-1 character value (or vector coerced to character) containing
  numbered entries.

## Value

Named character vector mapping entry index strings (e.g., `"1"`, `"2"`)
to trimmed entry labels, or `character(0)` when no standalone numbered
entries are parsed.
