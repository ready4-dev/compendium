# Infer Cost Sign Direction From Textual Cues

Infer Cost Sign Direction From Textual Cues

## Usage

``` r
get_cost_direction(cost_text_chr, cost_direction_patterns_ls)
```

## Arguments

- cost_text_chr:

  Scalar cost string.

- cost_direction_patterns_ls:

  Named list mapping direction labels to vectors of regex patterns.

## Value

Matched direction label, or `"Explicit_Sign"` when no directional phrase
is detected.
