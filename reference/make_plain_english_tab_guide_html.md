# Make a plain-English reviewer orientation callout card for HTML report tabs

Builds an `htmltools` callout box for the top of each validation report
tab stating what is shown, how it was generated, and what reviewers
should check.

## Usage

``` r
make_plain_english_tab_guide_html(
  what_1L_chr,
  how_1L_chr,
  action_1L_chr,
  title_1L_chr = "Quick Guide for Reviewers",
  accent_hex_1L_chr = "#1b6ca8"
)
```

## Arguments

- what_1L_chr:

  Length-1 character summary of what the tab displays.

- how_1L_chr:

  Length-1 character plain-English summary of how it was built.

- action_1L_chr:

  Length-1 character guidance on what reviewers need to do.

- title_1L_chr:

  Length-1 character heading (default `"Quick Guide for Reviewers"`).

- accent_hex_1L_chr:

  Length-1 character hex colour for left border accent.

## Value

An `htmltools` tag object ready for inclusion in Rmd chunks or
`tagList()`.
