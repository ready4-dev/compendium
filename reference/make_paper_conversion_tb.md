# Compute Paper-Level PPP and CPI Conversion Factors

Calculates source-to-target general and health conversion factors for
each study based on country, currency, and price year.

## Usage

``` r
make_paper_conversion_tb(
  study_meta_tb,
  macro_index_tb,
  target_country_chr = "Australia",
  target_currency_chr = "AUD",
  target_price_year_int = 2024L,
  ccemg_order_chr = c("inflate_then_ppp", "ppp_then_inflate"),
  missing_recent_index_chr = c("extrapolate_cagr", "clamp_latest", "na"),
  max_extrap_years_int = 3L
)
```

## Arguments

- study_meta_tb:

  Tibble of resolved study-level currency and price-year metadata built
  by
  [`make_study_meta_tb()`](https://ready4-dev.github.io/compendium/reference/make_study_meta_tb.md).

- macro_index_tb:

  Tibble of country-year price indices and PPP conversion factors built
  by
  [`make_macro_index_tb()`](https://ready4-dev.github.io/compendium/reference/make_macro_index_tb.md).

- target_country_chr:

  Scalar character name or ISO3 code of the target country (default
  `"Australia"`).

- target_currency_chr:

  Scalar three-letter ISO currency code for harmonised outputs (default
  `"AUD"`).

- target_price_year_int:

  Integer scalar target price year for inflation and PPP harmonisation
  (default `2024L`).

- ccemg_order_chr:

  Scalar character string specifying CCEMG conversion order
  (`"inflate_then_ppp"` or `"ppp_then_inflate"`).

- missing_recent_index_chr:

  Scalar character policy for handling missing recent price indices
  (`"extrapolate_cagr"`, `"clamp_latest"`, or `"na"`).

- max_extrap_years_int:

  Integer scalar maximum number of years permitted when extrapolating
  missing recent price indices.

## Value

Tibble of paper-level conversion factors, index tracks, and diagnostic
notes.
