# Run Structural Error and Plausibility Warning Checks on the Master Table

Evaluates grain uniqueness, self-loop comparisons, inverted confidence
intervals, missing required fields, and cross-slice value cloning.

## Usage

``` r
validate_master_table(master_tb, grain_cols_chr)
```

## Arguments

- master_tb:

  Master evaluation tibble.

- grain_cols_chr:

  Character vector of columns defining the unique grain.

## Value

A 3-column tibble (`Check`, `Severity`, `Count`).
