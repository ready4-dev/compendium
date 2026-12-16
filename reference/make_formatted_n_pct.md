# Format Count and Percentage Strings

Formats integer counts and denominators as `'n (xx.x%)'` strings.

## Usage

``` r
make_formatted_n_pct(n_int, denom_int)
```

## Arguments

- n_int:

  Integer scalar or vector of counts.

- denom_int:

  Integer vector of denominators corresponding to `n_int`.

## Value

Character vector of formatted count-and-percentage labels.
