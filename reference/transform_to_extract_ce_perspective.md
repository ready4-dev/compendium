# Extract Single Study Perspective Label and Strip Matched Prefix From Text

Extract Single Study Perspective Label and Strip Matched Prefix From
Text

## Usage

``` r
transform_to_extract_ce_perspective(
  .data,
  source_col,
  variants_ls,
  perspective_col = "Perspective",
  original_text_col = NULL,
  matched_pattern_col = NULL
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing text with perspective labels.

- variants_ls:

  Named list of perspective string variants.

- perspective_col:

  Output column name for detected perspective.

- original_text_col:

  Optional output column name preserving unstripped text.

- matched_pattern_col:

  Optional output column name recording matched token.

## Value

`.data` with extracted perspective and cleaned `source_col`.
