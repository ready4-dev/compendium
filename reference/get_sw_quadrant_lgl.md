# Detect south-west quadrant cost-effectiveness evaluations

Uses incremental cost and outcome signs when both are available
(matching less costly and less effective evaluations), and falls back to
result-text patterns while ignoring percentage-tagged quadrant
probability splits.

## Usage

``` r
get_sw_quadrant_lgl(
  text_chr,
  inc_cost_dbl = NULL,
  inc_out_dbl = NULL,
  sw_flag_lgl = NULL
)
```

## Arguments

- text_chr:

  Character vector of result text strings.

- inc_cost_dbl:

  Optional numeric vector of incremental costs.

- inc_out_dbl:

  Optional numeric vector of incremental outcomes.

- sw_flag_lgl:

  Optional existing logical vector of SW-quadrant flags.

## Value

Logical vector flagging south-west quadrant evaluations.
