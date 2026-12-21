# Build a Word OOXML paragraph with a cached, auto-numbered SEQ Table caption

Build a Word OOXML paragraph with a cached, auto-numbered SEQ Table
caption

## Usage

``` r
make_table_caption_ooxml_chr(
  caption_1L,
  seq_num_1L_int,
  bookmark_1L,
  caption_style_1L = "Caption",
  seq_id_1L = "Table",
  pre_label_1L = "Table 1-",
  post_label_1L = ": ",
  bkm_id_1L_int = 9000L + as.integer(seq_num_1L_int)
)
```

## Arguments

- caption_1L:

  Descriptive caption text (without table number prefix).

- seq_num_1L_int:

  Fallback integer displayed immediately on open (updated automatically
  by Word when fields are refreshed).

- bookmark_1L:

  Unique ASCII bookmark name (max 40 chars).

- caption_style_1L:

  Word `styleId` (e.g., `"Caption"`).

- seq_id_1L:

  Word SEQ field identifier (default `"Table"`).

- pre_label_1L:

  Text before the sequence number (e.g., `"Table 1-"`).

- post_label_1L:

  Text after the sequence number (default `": "`; pass `" "` to omit the
  colon).

- bkm_id_1L_int:

  Unique numeric OOXML bookmark ID.

## Value

Scalar character string containing a raw OpenXML block.
