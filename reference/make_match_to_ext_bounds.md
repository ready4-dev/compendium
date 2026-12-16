# Match Master Evaluations to Extended Cost or Outcome Bounds

Scores and links Extended sheet cost or outcome point estimates and
confidence intervals to master rows.

## Usage

``` r
make_match_to_ext_bounds(
  m_tb,
  ext_sub_tb,
  is_outcome_lgl = FALSE,
  cost_priority_chr = c("total_first", "healthcare_first", "any"),
  tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first"),
  metric_role_chr = NULL,
  ontology_ls = NULL
)
```

## Arguments

- m_tb:

  Tibble of Stage 2 master evaluation rows to augment with matched
  Extended bounds.

- ext_sub_tb:

  Tibble of Extended sheet cost or outcome candidates prepared for
  matching.

- is_outcome_lgl:

  Logical scalar; `TRUE` when matching incremental outcomes, `FALSE`
  when matching incremental costs.

- cost_priority_chr:

  Scalar character string specifying cost selection priority
  (`"total_first"` or `"incremental_first"`).

- tie_policy_chr:

  Scalar character string specifying tie-breaking policy when multiple
  Extended candidates match equally (`"prefer_higher_score"` or
  `"flag_ambiguous"`).

- metric_role_chr:

  Scalar character string describing the metric role being matched
  (e.g., `"Cost"` or `"Outcome"`).

- ontology_ls:

  Named list of Stage 2 extraction and QA ontology rules created by
  [`make_he_extraction_ontology_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_extraction_ontology_ls.md).

## Value

Tibble of master rows augmented with matched Extended bounds and
provenance columns.
