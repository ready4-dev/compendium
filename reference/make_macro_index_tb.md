# Build Country-Year Macroeconomic Price and PPP Index Table

Downloads and harmonises World Bank WDI (GDP deflator, general CPI, GDP
PPP) and OECD Health CPI/PPP series.

## Usage

``` r
make_macro_index_tb(
  start_year_int = 1990L,
  end_year_int = as.integer(format(Sys.Date(), "%Y")),
  cache_path_chr = NULL,
  refresh_cache_lgl = FALSE,
  custom_health_overrides_tb = NULL,
  use_gdp_deflator_for_general_lgl = TRUE
)
```

## Arguments

- start_year_int:

  Integer scalar specifying the starting calendar year for World Bank
  and OECD macro series.

- end_year_int:

  Integer scalar specifying the final calendar year to retrieve from
  World Bank and OECD series.

- cache_path_chr:

  Optional scalar file path for reading or saving cached macroeconomic
  index data.

- refresh_cache_lgl:

  Logical scalar; whether to bypass any cached macroeconomic `.rds` file
  and re-query APIs.

- custom_health_overrides_tb:

  Optional tibble of custom country-year health price index or PPP
  overrides.

- use_gdp_deflator_for_general_lgl:

  Logical scalar; whether to prefer the World Bank GDP deflator over
  general CPI for general inflation adjustments.

## Value

Tibble of country-year general and health price indices and PPP
conversion factors.
