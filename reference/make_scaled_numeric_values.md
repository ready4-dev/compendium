# Apply Unit Scale Multipliers to Numeric Values

Multiplies numeric values by their corresponding scale factors (e.g.,
million, billion).

## Usage

``` r
make_scaled_numeric_values(values_dbl, scales_chr, scale_multipliers_dbl)
```

## Arguments

- values_dbl:

  Numeric vector of unscaled point or interval values.

- scales_chr:

  Character vector of unit scale labels corresponding to `values_dbl`.

- scale_multipliers_dbl:

  Named numeric vector mapping unit scale strings (e.g., `"million"`,
  `"billion"`) to multipliers.

## Value

Numeric vector of scaled values.
