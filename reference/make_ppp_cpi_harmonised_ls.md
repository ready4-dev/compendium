# Harmonise Costs and Cost-Effectiveness Estimates via PPP and CPI

Converts unconverted costs and cost-effectiveness estimates to the
target currency and price year while preserving verified reviewer
conversions.

## Usage

``` r
make_ppp_cpi_harmonised_ls(
  he_pipe_ls,
  paper_conversion_tb = NULL,
  extraction_scope_chr = NULL,
  target_currency_chr = "AUD",
  target_price_year_int = 2024L,
  preserve_reviewer_conversions_lgl = TRUE,
  adjust_unconverted_costs_lgl = TRUE,
  adjust_unconverted_ce_lgl = FALSE,
  adjust_ce_ci_backfill_lgl = TRUE,
  decompose_societal_lgl = TRUE,
  allow_empirical_cross_currency_lgl = FALSE,
  min_cpi_same_curr_dbl = 0.85,
  max_cpi_same_curr_dbl = 1.8,
  max_rel_spread_dbl = 0.02,
  same_scale_tol_dbl = 0.01,
  soft_audit_tol_dbl = 0.1,
  implausible_audit_tol_dbl = 0.25
)
```

## Arguments

- he_pipe_ls:

  Named list of upstream Stage 1-3 health-economic pipeline objects.

- paper_conversion_tb:

  Tibble of paper-level currency and price-year conversion factors built
  by
  [`make_paper_conversion_tb()`](https://ready4-dev.github.io/compendium/reference/make_paper_conversion_tb.md).

- extraction_scope_chr:

  Scalar character string indicating extraction scope (`"full"` or
  `"ce_only"`).

- target_currency_chr:

  Scalar three-letter ISO currency code for harmonised outputs (default
  `"AUD"`).

- target_price_year_int:

  Integer scalar target price year for inflation and PPP harmonisation
  (default `2024L`).

- preserve_reviewer_conversions_lgl:

  Logical scalar; whether empirically verified reviewer price
  conversions should be preserved.

- adjust_unconverted_costs_lgl:

  Logical scalar; whether to apply macro PPP/CPI conversion to
  unconverted incremental cost estimates.

- adjust_unconverted_ce_lgl:

  Logical scalar; whether to apply macro PPP/CPI conversion to
  unconverted cost-effectiveness point estimates.

- adjust_ce_ci_backfill_lgl:

  Logical scalar; whether to rescale backfilled cost-effectiveness
  confidence intervals to match the target price year and currency.

- decompose_societal_lgl:

  Logical scalar; whether societal-perspective costs should be
  decomposed into healthcare and non-healthcare components prior to
  indexing.

- allow_empirical_cross_currency_lgl:

  Logical scalar; whether empirical reviewer conversion ratios may be
  reused across currencies when official macro indices are absent.

- min_cpi_same_curr_dbl:

  Numeric scalar lower bound on plausible same-currency CPI inflation
  ratios.

- max_cpi_same_curr_dbl:

  Numeric scalar upper bound on plausible same-currency CPI inflation
  ratios.

- max_rel_spread_dbl:

  Numeric scalar maximum allowable relative spread across candidate
  empirical conversion factors.

- same_scale_tol_dbl:

  Numeric scalar relative tolerance used to judge whether
  reviewer-converted and macro-converted figures are on the same order
  of magnitude.

- soft_audit_tol_dbl:

  Numeric scalar relative tolerance above which conversion discrepancies
  trigger a soft QA warning.

- implausible_audit_tol_dbl:

  Numeric scalar relative tolerance above which conversion discrepancies
  are flagged as implausible.

## Value

Named list containing the harmonised master table, skipped rows, and
conversion audit summaries.
