# Parse Lower and Upper Uncertainty Interval Bounds and Statuses From Text

Extracts parenthetical or labeled `90%`/`95%`/`99%` `CI`/`UI`/`CrI`
ranges, handling numeric bounds with `k`/`m`/`b` scale suffixes as well
as qualitative endpoints (`"Dominant"`, `"Dominated"`, `"Similar"`).

## Usage

``` r
get_uncertainty_bounds_from_text(text_chr)
```

## Arguments

- text_chr:

  Scalar result string.

## Value

One-row tibble with columns `CI_Lower`, `CI_Upper`, `CI_Lower_Status`,
and `CI_Upper_Status`.
