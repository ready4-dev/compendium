# Derive QA Triage Status Bucket From Concatenated QA Flags

Classifies each evaluation row into `"Implausible"`, `"Flagged"`, or
`"Clean"` based on its `QA_Flags` string.

## Usage

``` r
get_qa_status_chr(qa_flags_chr)
```

## Arguments

- qa_flags_chr:

  Character vector of semicolon-delimited QA flag strings.

## Value

Character vector of `"Implausible"`, `"Flagged"`, or `"Clean"`.
