# Write a Named List of Data Frames to Individual CSV Files

Write a Named List of Data Frames to Individual CSV Files

## Usage

``` r
write_named_csv_ls(tables_ls, out_dir_1L, prefix_1L = "")
```

## Arguments

- tables_ls:

  Named list of data frames or tibbles.

- out_dir_1L:

  Output directory path.

- prefix_1L:

  Optional filename prefix.

## Value

Invisibly returns a named character vector of written CSV file paths.
