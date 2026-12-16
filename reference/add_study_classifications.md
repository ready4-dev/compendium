# Attach Study Classification Metadata Using Intervention Token Similarity

Joins `class_meta_tb` onto `data_tb` by `Paper_id`, scores candidate
matches using substring and token overlap between `Final_Intervention`
and cleaned classification interventions, collapses tied best-scoring
classification attributes with `" | "`, and backfills missing `Country`
values when `Class_Country` is available.

## Usage

``` r
add_study_classifications(data_tb, class_meta_tb)
```

## Arguments

- data_tb:

  Data frame or tibble of evaluation rows containing `Paper_id`.

- class_meta_tb:

  Study classification metadata tibble (or `NULL`).

## Value

`data_tb` with matched `Class_*` metadata columns attached.
