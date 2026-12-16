# Run Stage 2 Cost and Outcome Extraction Pipeline

Normalises uncertainty bounds, matches Extended cost/outcome candidates,
resolves ties, and runs QA audits.

## Usage

``` r
make_extraction_results_ls(
  master_tb,
  extended_tb = NULL,
  summary_tb = NULL,
  extraction_scope_chr = c("full", "ce_only"),
  target_currency_chr = "AUD",
  cost_priority_chr = c("total_first", "healthcare_first", "any"),
  backfill_point_estimates_lgl = TRUE,
  tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first"),
  overrides_tb = NULL,
  ontology_ls = make_he_extraction_ontology_ls(cost_priority_chr)
)
```

## Arguments

- master_tb:

  Tibble of Stage 1 master cost-effectiveness evaluations.

- extended_tb:

  Tibble representing the raw or validated Extended extraction sheet.

- summary_tb:

  Tibble representing the Summary extraction sheet or a cohort summary
  table.

- extraction_scope_chr:

  Scalar character string indicating extraction scope (`"full"` or
  `"ce_only"`).

- target_currency_chr:

  Scalar three-letter ISO currency code for harmonised outputs (default
  `"AUD"`).

- cost_priority_chr:

  Scalar character string specifying cost selection priority
  (`"total_first"` or `"incremental_first"`).

- backfill_point_estimates_lgl:

  Logical scalar; whether missing numeric cost or outcome point
  estimates should be backfilled from matched Extended results.

- tie_policy_chr:

  Scalar character string specifying tie-breaking policy when multiple
  Extended candidates match equally (`"prefer_higher_score"` or
  `"flag_ambiguous"`).

- overrides_tb:

  Optional tibble of manual cost/outcome matching overrides.

- ontology_ls:

  Named list of Stage 2 extraction and QA ontology rules created by
  [`make_he_extraction_ontology_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_extraction_ontology_ls.md).

## Value

Named list containing `master_ci_tb`, `ext_cost_out_tb`, `qa_audit_tb`,
and `visual_review_tb`.
