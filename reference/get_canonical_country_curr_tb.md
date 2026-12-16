# Return Canonical Country-Alias, ISO3, and Currency Lookup Table

Centralizes lowercase country/alias keys, canonical country names, ISO-3
country codes, and ISO-4217 currency codes for harmonised lookups across
study metadata, macro index retrieval, and PPP/CPI conversion.

## Usage

``` r
get_canonical_country_curr_tb()
```

## Value

Tibble with columns `Alias_Key`, `Country_Canonical`, `ISO3`, and
`Currency_Code`.
