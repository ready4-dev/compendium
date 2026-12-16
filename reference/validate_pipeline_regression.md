# Run Regression Assertions on Normalized Pipeline Output

Run Regression Assertions on Normalized Pipeline Output

## Usage

``` r
validate_pipeline_regression(
  final_normalized_tb,
  target_counts_int = c(132L, 2L),
  target_papers_chr = c("511")
)
```

## Arguments

- final_normalized_tb:

  Normalized evaluation tibble.

- target_counts_int:

  Length-2 integer vector: expected row count and expected `NA` count in
  `Statistic_Type`.

- target_papers_chr:

  Character vector of `Paper_id` values expected to have
  `Final_Result_Status == "Dominant"`.

## Value

Invisibly returns `TRUE` when all assertions pass.
