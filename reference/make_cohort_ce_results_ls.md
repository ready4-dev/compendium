# Build Cohort Cost-Effectiveness Results Bundle

Runs cleaning, classification, summary aggregation, and optional HTML
export for a single study cohort.

## Usage

``` r
make_cohort_ce_results_ls(
  cohort_1L_chr,
  ingested_ls,
  export_html_1L_lgl = (cohort_1L_chr == "Australia")
)
```

## Arguments

- cohort_1L_chr:

  Scalar character string naming the target cohort (e.g., `"Australia"`
  or `"International"`).

- ingested_ls:

  Named list of ingested EAG workbook sheets and metadata.

- export_html_1L_lgl:

  Logical scalar; whether to write standalone HTML tables for the cohort
  bundle.

## Value

Named list containing cleaned data, classified comparisons, and summary
tables for the cohort.
