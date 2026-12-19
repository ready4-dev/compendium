# Normalize Multi-Line or Numbered Reviewer Cost-Effectiveness Labels

Parses raw reviewer CE judgment strings-including multi-arm
`(1) ... (2) ...` annotations-into canonical labels (`"CE"`,
`"Marginally CE"`, `"Not CE"`, `"Uncertain"`).

## Usage

``` r
transform_reviewer_ce(ce_code_raw_chr, item_nbr_int = NA_integer_)
```

## Arguments

- ce_code_raw_chr:

  Character vector of raw reviewer CE codes.

- item_nbr_int:

  Optional integer vector of item numbers used to select the matching
  numbered line when present.

## Value

Character vector of canonical reviewer CE labels.
