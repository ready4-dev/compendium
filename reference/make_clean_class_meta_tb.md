# Clean Study Classification Metadata Table

Normalises intervention, population, age, severity, and disorder
classification metadata for joining.

## Usage

``` r
make_clean_class_meta_tb(class_meta_tb)
```

## Arguments

- class_meta_tb:

  Tibble of raw classification metadata linking papers and interventions
  to PF categories, SPT codes, and population attributes.

## Value

Cleaned classification metadata tibble.
