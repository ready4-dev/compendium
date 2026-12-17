# Build Cohort Cost-Effectiveness Results Bundle

Runs cleaning, classification, summary aggregation, and optional HTML
export for a single study cohort.

## Usage

``` r
make_cohort_ce_results_ls(
  cohort_1L_chr,
  ingested_ls,
  export_html_1L_lgl = (cohort_1L_chr == "Australia"),
  grain_cols_chr = NULL,
  perspective_priority_chr = c("Healthcare", "Payer", "Societal"),
  exclude_interventions_chr = if (cohort_1L_chr == "Australia") "Neuromodulation" else
    character(0),
  exclude_qa_pattern_1L_chr = NULL,
  include_reviewer_ce_1L_lgl = TRUE,
  reviewer_ce_cols_chr = c("CE_Code_Raw", "CE_Effective_Raw")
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

- grain_cols_chr:

  Character vector specifying the columns that define the grain the
  represent a unique strata.

- perspective_priority_chr:

  Perspective priority sequence.

- exclude_interventions_chr:

  Intervention categories to drop from the dataset.

- exclude_qa_pattern_1L_chr:

  Pattern defining QA flags that trigger record exclusions.

- include_reviewer_ce_1L_lgl:

  Logical, use reviewer assessments of cost-effectiveness where
  available,

- reviewer_ce_cols_chr:

  Character vector specifying the columns that define reviewer
  assessments of cost-effectiveness.

## Value

Named list containing cleaned data, classified comparisons, and summary
tables for the cohort.
