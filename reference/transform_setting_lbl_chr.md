# Transform raw delivery-setting labels into standardised display categories

Trims whitespace, line breaks, and trailing punctuation, then maps
common variants (clinical, non-clinical/community, online, telehealth,
mixed) to canonical setting labels.

## Usage

``` r
transform_setting_lbl_chr(x, non_clinical_lbl_1L = "Community")
```

## Arguments

- x:

  Character vector of raw delivery-setting labels from a summary sheet.

- non_clinical_lbl_1L:

  Length-1 character display label applied to `"Non-clinical"` and
  `"Community"` values (default `"Community"`).

## Value

Character vector of standardised delivery-setting labels (`"Not stated"`
for blank or missing inputs).
