# Write Classified Value Catalogue CSV, RDS, and Summary CSV Files

Write Classified Value Catalogue CSV, RDS, and Summary CSV Files

## Usage

``` r
write_ce_classified_out(
  classified_tb,
  summary_tb,
  out_dir_1L_chr,
  prefix_1L_chr = "value_catalogue_v0_5_classified"
)
```

## Arguments

- classified_tb:

  Classified catalogue tibble.

- summary_tb:

  Summary counts tibble.

- out_dir_1L_chr:

  Output directory path.

- prefix_1L_chr:

  Filename prefix.

## Value

Invisibly returns `out_dir_1L_chr`.
