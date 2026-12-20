# Sanitise result text for dominant vs dominated status scanning

Strips non-status mentions (non-dominated, footnote markers, probability
statements) and normalises active-verb dominance phrasing to "dominant".

## Usage

``` r
transform_dom_status_scan_chr(text_chr)
```

## Arguments

- text_chr:

  Character vector of result text strings.

## Value

Lowercase squished character vector ready for status matching.
