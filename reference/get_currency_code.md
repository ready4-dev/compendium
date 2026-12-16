# Detect Currency Codes From Economic Text and Study Country

Identifies explicit currency symbols/ISO codes and disambiguates bare
`$` and `kr` tokens using `country_chr` or `default_dollar_chr`.

## Usage

``` r
get_currency_code(
  x_chr,
  country_chr = NULL,
  default_dollar_chr = "AUD_BARE_DOLLAR"
)
```

## Arguments

- x_chr:

  Character vector of text strings containing monetary amounts.

- country_chr:

  Optional character vector of study country names.

- default_dollar_chr:

  Fallback currency code when `$` appears without a country prefix or
  country context (default `"AUD_BARE_DOLLAR"`).

## Value

Character vector of detected currency codes (or `NA_character_`).
