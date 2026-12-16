# Check Whether Currency Codes Differ From the Target Currency

Check Whether Currency Codes Differ From the Target Currency

## Usage

``` r
validate_non_target_currency(curr_code_chr, target_currency_chr = "AUD")
```

## Arguments

- curr_code_chr:

  Character vector of currency codes or symbols.

- target_currency_chr:

  Canonical target currency code (default `"AUD"`).

## Value

Logical vector (`TRUE` where canonical currency is known and not
`target_currency_chr`).
