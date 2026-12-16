# Resolve `Final_Perspective` From Result-Level and Study-Level Perspectives

Resolve `Final_Perspective` From Result-Level and Study-Level
Perspectives

## Usage

``` r
transform_to_resolved_perspectives(
  .data,
  result_perspective_col = "Result_Perspective",
  study_perspective_col = "Study_Perspective",
  perspective_normalization_ls
)
```

## Arguments

- .data:

  Data frame or tibble.

- result_perspective_col:

  Name of the result-level perspective column.

- study_perspective_col:

  Name of the study-level perspective column.

- perspective_normalization_ls:

  Named list mapping canonical perspectives to string variants.

## Value

`.data` with `Final_Perspective` resolved
(`"Unspecified_Multi_Perspective"` when multiple study perspectives
exist without a result-level label).
