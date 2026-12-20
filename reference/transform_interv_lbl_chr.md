# Transform raw intervention labels into standardised manuscript categories

Collapses internal whitespace, standardises known case variants
(`"Support services"`, `"Collaborative care"`), and optionally applies a
case-insensitive rename map.

## Usage

``` r
transform_interv_lbl_chr(x, rename_chr = NULL)
```

## Arguments

- x:

  Character vector of raw intervention labels.

- rename_chr:

  Optional named character vector mapping raw intervention labels
  (matched case-insensitively) to preferred display labels.

## Value

Character vector of standardised intervention labels (`"Not stated"` for
blank or missing inputs).
