# Apply Manual Field-Level Quality Assurance Overrides to the Master Table

Overwrites specified fields on matching
`(Paper_id, Perspective, Time_Horizon, Outcome_Measure, Final_Intervention, Final_Comparator)`
slices and stamps the corresponding `*_Source` provenance column as
`"QA_Override"`.

## Usage

``` r
transform_with_he_qa_overrides(master_ci_tb, overrides_tb)
```

## Arguments

- master_ci_tb:

  Master evaluation tibble with confidence intervals.

- overrides_tb:

  Tibble of override instructions containing `Paper_id`, `Field_Name`,
  `Override_Value`, and optional slice filter columns.

## Value

Updated master evaluation tibble.
