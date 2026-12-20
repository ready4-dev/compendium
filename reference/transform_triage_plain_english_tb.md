# Transform technical reconciliation triage labels into plain-English reviewer guidance

Adds readable `Action Needed By` and `Plain-English Explanation` columns
to a Tab 9C reconciliation table so reviewers can filter to items
requiring clinical/summary checks while hiding internal data-import
notes.

## Usage

``` r
transform_triage_plain_english_tb(triage_tb)
```

## Arguments

- triage_tb:

  Tibble from `reconcile_tagged_ls` (returns unchanged if empty or if
  `Triage_Bucket` / `Owner` columns are not present).

## Value

`triage_tb` with plain-English columns prepended before technical
details.
