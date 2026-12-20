# Make unified Data Input Issues queue (library-ready; accepts optional manual notes)

Make unified Data Input Issues queue (library-ready; accepts optional
manual notes)

## Usage

``` r
make_data_input_issues_tb(
  base_tb,
  conv_ls,
  author_year_tb,
  manual_notes_tb = NULL,
  flag_citation_diffs_1L_lgl = TRUE,
  exclude_issue_type_1L_chr = "Medication-only intervention (excluded)"
)
```

## Arguments

- base_tb:

  Reviewer base tibble from
  [`transform_reviewer_base_tb()`](https://ready4-dev.github.io/compendium/reference/transform_reviewer_base_tb.md).

- conv_ls:

  Output from
  [`make_currency_conv_ls()`](https://ready4-dev.github.io/compendium/reference/make_currency_conv_ls.md).

- author_year_tb:

  One-row-per-study Author / Year lookup.

- manual_notes_tb:

  Optional project-specific tibble of logged review notes with columns:
  `Priority`, `Issue_Type`, `Study_ID`, `Ref_Code`, `What_We_Noticed`,
  `Suggested_Action`.

- flag_citation_diffs_1L_lgl:

  Logical; automatically flag studies where metadata and source-sheet
  `Author_Year` strings differ.

- exclude_issue_type_1L_chr:

  Issue-type label for rows flagged by `Is_Excluded_Interv_lgl`.

## Value

Sorted reviewer-facing triage tibble.
