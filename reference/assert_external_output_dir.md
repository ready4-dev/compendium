# Assert output directory exists and (optionally) sits outside a protected directory

Assert output directory exists and (optionally) sits outside a protected
directory

## Usage

``` r
assert_external_output_dir(out_dir_1L_chr, forbid_dir_1L_chr = getwd())
```

## Arguments

- out_dir_1L_chr:

  Target output directory path.

- forbid_dir_1L_chr:

  Optional directory path that must not contain `out_dir_1L_chr`
  (defaults to [`getwd()`](https://rdrr.io/r/base/getwd.html) to avoid
  writing HTML artefacts into a git repository; pass `NULL` to disable).

## Value

Invisibly returns normalised output directory path.
