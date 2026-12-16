# Resolve Study-Level Currency and Price Year Metadata

Extracts and reconciles currency codes and price years across Summary,
Extended, and manual override sources.

## Usage

``` r
make_study_meta_tb(
  he_pipe_ls,
  raw_data_ls = NULL,
  manual_overrides_tb = NULL,
  target_price_year_int = 2024L,
  pub_year_fallback_lag_int = 1L,
  min_valid_year_int = 1990L,
  max_valid_year_int = as.integer(format(Sys.Date(), "%Y"))
)
```

## Arguments

- he_pipe_ls:

  Named list of upstream Stage 1-3 health-economic pipeline objects.

- raw_data_ls:

  Named list of raw ingested input sheets (typically `summary` and
  `extended`).

- manual_overrides_tb:

  Optional tibble of manual currency or price-year overrides keyed by
  `Paper_id`.

- target_price_year_int:

  Integer scalar target price year for inflation and PPP harmonisation
  (default `2024L`).

- pub_year_fallback_lag_int:

  Integer scalar lag (in years) subtracted from `Publication_Year` when
  inferring a fallback price year.

- min_valid_year_int:

  Integer scalar lower bound for valid extracted price years.

- max_valid_year_int:

  Integer scalar upper bound for valid extracted price years.

## Value

Tibble of resolved study currency and price-year metadata keyed by
`Paper_id`.
