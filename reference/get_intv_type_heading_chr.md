# Get formatted subsection heading for an Intervention Type code

Get formatted subsection heading for an Intervention Type code

## Usage

``` r
get_intv_type_heading_chr(
  itype_1L,
  cb_tb = NULL,
  include_code_1L_lgl = FALSE,
  plus_suffix_1L_chr = " (plus additional components)",
  heading_overrides_chr = c(AEBT = "Acceptance-enhanced behaviour therapy", MIXED =
    "Mixed delivery modes", NS = "Unspecified psychological therapy", `PM+` =
    "Problem management plus", TFP = "Transference-focused psychotherapy", Mindfulness =
    "Mindfulness"),
  prefix_map_chr = c(Brief = "Brief", ST = "Short-term"),
  literal_plus_codes_chr = c("PM+")
)
```

## Arguments

- itype_1L:

  Scalar Intervention Type code.

- cb_tb:

  Optional active codebook tibble with `Domain`, `Code`, and `Label`.

- include_code_1L_lgl:

  Logical; if `FALSE` (default), return only long descriptions (falling
  back to the cleaned code when unmapped).

- plus_suffix_1L_chr:

  Label appended when a trailing `+` code falls back to its base
  codebook entry. Set to `""` to leave `+` codes literal.

- heading_overrides_chr:

  Optional named character vector mapping raw codes to preferred heading
  text.

- prefix_map_chr:

  Optional named character vector mapping leading prefix tokens for
  space-separated codes.

- literal_plus_codes_chr:

  Character vector of codes whose trailing `+` is part of the name
  itself and must not be stripped automatically.

## Value

Scalar character subsection heading.
