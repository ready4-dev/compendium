# Attach Cleaned Intervention Descriptions From Source Tables

Normalizes an existing description column on `hq_tb` when present, or
joins Australian and international intervention/comparator metadata
tables (`aus_ic_tb`, `intl_ic_tb`) using multi-criteria arm, acronym,
quality, and taxonomy similarity scoring to disambiguate multi-arm
studies.

## Usage

``` r
add_intervention_descriptions_tb(hq_tb, aus_ic_tb = NULL, intl_ic_tb = NULL)
```

## Arguments

- hq_tb:

  High-quality evaluation tibble.

- aus_ic_tb:

  Optional Australian intervention/comparator metadata tibble.

- intl_ic_tb:

  Optional international intervention/comparator metadata tibble.

## Value

`hq_tb` with `Intervention_Description_Clean` populated.
