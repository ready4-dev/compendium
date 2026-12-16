# Normalize Cost or Outcome Confidence Interval Boundary Status Strings

Normalize Cost or Outcome Confidence Interval Boundary Status Strings

## Usage

``` r
transform_to_normalize_metric_boundary(
  status_chr,
  metric_role_chr = c("cost", "outcome")
)
```

## Arguments

- status_chr:

  Character vector of raw boundary status labels.

- metric_role_chr:

  Either `"cost"` or `"outcome"`.

## Value

Character vector of canonical boundary statuses (`"Cost saving"`,
`"Cost increasing"`, `"Superior"`, `"Inferior"`, `"Numeric"`, or `NA`).
