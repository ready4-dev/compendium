# Update flextable with a Word SEQ Table auto-numbered caption

Update flextable with a Word SEQ Table auto-numbered caption

## Usage

``` r
update_menu_ft_caption(
  ft,
  caption_1L,
  bookmark_1L,
  caption_style_1L = "Caption",
  seq_id_1L = "Table",
  pre_label_1L = "Table ",
  post_label_1L = ": ",
  tnd_1L_int = NULL,
  tns_1L_chr = "-",
  start_at_1L_int = NULL
)
```

## Arguments

- ft:

  A `flextable` object.

- caption_1L:

  Descriptive caption text (without `"Table N:"` prefix).

- bookmark_1L:

  Unique ASCII bookmark ID starting with a letter (max 40 chars).

- caption_style_1L:

  Word paragraph style name (e.g., `"Caption"` or `"Table Caption"`).

- seq_id_1L:

  Word SEQ field identifier (`"Table"` matches Insert Caption).

- pre_label_1L:

  Prefix to use for table caption numbers, default: "Table "

- post_label_1L:

  Suffix to use for table caption numbers, default: ": "

- tnd_1L_int:

  Default, NULL

- tns_1L_chr:

  Separator between chapter and table numbers, default: "-"

- start_at_1L_int:

  Start at reference number, default: NULL

## Value

Updated `flextable` object.
