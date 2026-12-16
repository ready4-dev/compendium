# Validate Raw Input Sheets Against the Pipeline Schema Contract

Checks required and optional columns across `raw_data_ls`, detects
summary cost-effectiveness result columns, and optionally triggers
[`validate_cross_sheet_alignment()`](https://ready4-dev.github.io/compendium/reference/validate_cross_sheet_alignment.md).

## Usage

``` r
validate_input_schema(
  raw_data_ls,
  extraction_scope_chr = c("full", "ce_only"),
  contract_ls = make_he_input_contract_ls(extraction_scope_chr),
  strict_lgl = TRUE,
  check_cross_sheet_lgl = TRUE,
  stop_on_severe_shift_lgl = TRUE
)
```

## Arguments

- raw_data_ls:

  Named list of raw input data frames (`summary`, `extended`).

- extraction_scope_chr:

  Extraction mode: `"full"` or `"ce_only"`.

- contract_ls:

  Schema specification list from
  [`make_he_input_contract_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_input_contract_ls.md).

- strict_lgl:

  Logical scalar; if `TRUE`, halts on missing required columns.

- check_cross_sheet_lgl:

  Logical scalar; if `TRUE`, runs cross-sheet alignment checks.

- stop_on_severe_shift_lgl:

  Logical scalar; passed to
  [`validate_cross_sheet_alignment()`](https://ready4-dev.github.io/compendium/reference/validate_cross_sheet_alignment.md).

## Value

Schema validation tibble with optional attribute
`"cross_sheet_alignment_tb"`.
