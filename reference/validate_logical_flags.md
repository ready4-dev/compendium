# Assert That a Logical Flag Vector Contains No Missing Values

Assert That a Logical Flag Vector Contains No Missing Values

## Usage

``` r
validate_logical_flags(x, flag_name_chr)
```

## Arguments

- x:

  Logical vector to check.

- flag_name_chr:

  Name of the flag included in the error message if `NA` is found.

## Value

Invisibly returns `NULL`; throws an error if `any(is.na(x))`.
