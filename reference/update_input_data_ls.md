# Apply Schema Aliases and Row Identifiers to Raw Input Sheets

Normalizes column names on `raw_data_ls` sheets using a schema
validation report and optional custom renames, assigns deterministic row
IDs, and standardizes `Paper_id` strings.

## Usage

``` r
update_input_data_ls(raw_data_ls, schema_report_tb, custom_renames_ls = list())
```

## Arguments

- raw_data_ls:

  Named list of raw input data frames (e.g., `summary`, `extended`).

- schema_report_tb:

  Tibble produced by
  [`validate_input_schema()`](https://ready4-dev.github.io/compendium/reference/validate_input_schema.md).

- custom_renames_ls:

  Optional named list of rename vectors keyed by sheet name.

## Value

Updated list of input tibbles with canonical column names.
