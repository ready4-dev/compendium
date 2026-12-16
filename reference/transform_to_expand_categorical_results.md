# Expand Parenthetical Categorical Results Into Separate Rows

Extracts subgroup/category-tagged values via
[`transform_to_extract_categorical_results()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_categorical_results.md)
and unnests them into long format.

## Usage

``` r
transform_to_expand_categorical_results(
  .data,
  source_col,
  category_patterns_ls,
  category_type_col = "Category_Type",
  category_label_col = "Category_Label",
  expanded_text_col = "Categorical_Result_Text"
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing result text.

- category_patterns_ls:

  Named list of category label vectors.

- category_type_col:

  Output column name for category types.

- category_label_col:

  Output column name for matched category labels.

- expanded_text_col:

  Output column name for matched result snippets.

## Value

Expanded tibble with one row per extracted categorical result.
