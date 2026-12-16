# Clean Classification Columns on a Menu or Evidence Table

Applies
[`transform_to_clean_pipe_tokens_chr()`](https://ready4-dev.github.io/compendium/reference/transform_to_clean_pipe_tokens_chr.md)
and domain-specific
[`transform_to_clean_code_str()`](https://ready4-dev.github.io/compendium/reference/transform_to_clean_code_str.md)
rules across available `Class_*` and `Intervention_Description_Code`
columns on `tb`.

## Usage

``` r
transform_to_clean_menu_tb(tb)
```

## Arguments

- tb:

  Data frame or tibble containing classification columns.

## Value

Cleaned tibble.
