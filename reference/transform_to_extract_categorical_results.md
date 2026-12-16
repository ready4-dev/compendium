# Extract Parenthetical Categorical Results Into a List-Column

Extract Parenthetical Categorical Results Into a List-Column

## Usage

``` r
transform_to_extract_categorical_results(
  .data,
  source_col,
  category_patterns_ls,
  output_col = "Categorical_Results"
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing result text.

- category_patterns_ls:

  Named list of category label vectors.

- output_col:

  Output list-column name (default `"Categorical_Results"`).

## Value

`.data` with list-column `output_col`.
