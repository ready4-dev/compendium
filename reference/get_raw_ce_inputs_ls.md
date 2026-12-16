# Load Raw Cost-Effectiveness Summary and Extended Input Tables

Reads `.rds` or `.xlsx` files configured under
`config_ls$input_dir_1L_chr` (`Cost_Effectiveness` subdirectory) and
validates that both `"summary"` and `"extended"` tables exist with
non-empty extended results.

## Usage

``` r
get_raw_ce_inputs_ls(config_ls)
```

## Arguments

- config_ls:

  Configuration list containing `input_dir_1L_chr`, `file_names_chr`,
  and `sheet_names_chr`.

## Value

Named list of loaded data frames/tibbles including `"summary"` and
`"extended"`.
