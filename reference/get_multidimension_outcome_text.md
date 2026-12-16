# Isolate One Outcome Dimension Segment From Multi-Dimension Outcome Text

Isolate One Outcome Dimension Segment From Multi-Dimension Outcome Text

## Usage

``` r
get_multidimension_outcome_text(
  outcome_text_chr,
  outcome_dimension_chr,
  multidimension_outcome_patterns_ls
)
```

## Arguments

- outcome_text_chr:

  Scalar outcome text containing one or more outcome dimensions.

- outcome_dimension_chr:

  Scalar target outcome dimension key.

- multidimension_outcome_patterns_ls:

  Named list mapping outcome dimensions to anchor regex patterns.

## Value

Scalar character string spanning the requested outcome dimension.
