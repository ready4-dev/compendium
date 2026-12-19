# Append a horizon-matched CE probability to a segmented result string

Extracts a probability annotation matching `horizon_chr` (for example,
`"96% (1-year)"` inside a shared tail such as
`"81% (3-month); 96% (1-year)"`) and appends it to `seg_chr`. Spaces and
hyphens in `horizon_chr` are matched interchangeably using word
boundaries so `"1 year"` matches `"(1-year)"` without matching
`"(31-year)"`.

## Usage

``` r
add_horizon_prob(seg_chr, horizon_chr, prob_tail_chr, prob_prefix_chr)
```

## Arguments

- seg_chr:

  Character scalar containing a single horizon-specific result segment.

- horizon_chr:

  Character scalar naming the target time horizon (for example,
  `"1 year"` or `"3-month"`).

- prob_tail_chr:

  Character scalar containing the shared probability tail from a
  multi-horizon cell.

- prob_prefix_chr:

  Character scalar label prefixed to the matched probability. Falls back
  to `"CE probability"` when `NA` or empty.

## Value

A character scalar equal to `seg_chr` with the matched probability
appended (separated by a space), or `seg_chr` unchanged if no match is
found or `horizon_chr` / `prob_tail_chr` is `NA` or empty.
