# Expand Parenthetically Numbered Items `(1)`, `(2)`, ... Into Separate Rows

Splits strings containing `(1)`, `(2)` item markers into separate rows
while preserving leading header text (`pre_item_text_col`) and trailing
notes on the final item (`post_item_text_col`).

## Usage

``` r
transform_to_expand_numbered_items(
  .data,
  source_col,
  item_nbr_col = "Item_Nbr",
  item_seq_col = "Item_Seq",
  item_text_col = "Item_Text",
  pre_item_text_col = "Pre_Item_Text",
  post_item_text_col = "Post_Item_Text",
  original_text_col = NULL,
  keep_unmatched_rows_lgl = TRUE
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing numbered text.

- item_nbr_col:

  Output column name for raw `(n)` marker.

- item_seq_col:

  Output column name for integer sequence index.

- item_text_col:

  Output column name for item-specific text.

- pre_item_text_col:

  Output column name for text preceding `(1)`.

- post_item_text_col:

  Output column name for final item text.

- original_text_col:

  Optional output column name preserving unsplit text.

- keep_unmatched_rows_lgl:

  Logical scalar; if `TRUE`, retains rows with no `(n)` markers.

## Value

Expanded tibble with one row per numbered item.
