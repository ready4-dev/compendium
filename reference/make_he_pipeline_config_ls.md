# Build Health-Economic Pipeline Configuration

Creates a validated configuration list governing Stages 1-4 of the
health-economic harmonisation pipeline.

## Usage

``` r
make_he_pipeline_config_ls(
  extraction_scope_chr = c("full", "ce_only"),
  target_country_chr = "Australia",
  target_currency_chr = "AUD",
  target_price_year_int = 2024L,
  adjust_unconverted_ce_lgl = FALSE,
  cost_priority_chr = "total_first",
  tie_policy_chr = "flag_and_leave_na",
  ccemg_order_chr = "inflate_then_ppp",
  missing_recent_index_chr = "extrapolate_cagr",
  macro_cache_dir_chr = "data/cache",
  macro_cache_path_chr = NULL,
  refresh_macro_cache_lgl = FALSE,
  grain_cols_chr = c("Paper_id", "Final_Intervention", "Final_Comparator", "Perspective",
    "Time_Horizon", "Outcome_Measure", "Statistic_Type", "Final_Result_Text"),
  ontology_ls = make_he_extraction_ontology_ls(cost_priority_chr),
  stage1_ontology_ls = make_stage1_ontology_ls(),
  passthrough_meta_cols_ls = list(summary = c("Quality"), extended = c("Cost-effective",
    "Type_of_EE", "No. intervention evaluated")),
  ce_source_overrides_tb = NULL,
  qa_overrides_tb = NULL,
  study_meta_overrides_tb = NULL,
  custom_health_overrides_tb = NULL,
  custom_input_renames_ls = list()
)
```

## Arguments

- extraction_scope_chr:

  Scalar character string indicating extraction scope (`"full"` or
  `"ce_only"`).

- target_country_chr:

  Scalar character name or ISO3 code of the target country (default
  `"Australia"`).

- target_currency_chr:

  Scalar three-letter ISO currency code for harmonised outputs (default
  `"AUD"`).

- target_price_year_int:

  Integer scalar target price year for inflation and PPP harmonisation
  (default `2024L`).

- adjust_unconverted_ce_lgl:

  Logical scalar; whether to apply macro PPP/CPI conversion to
  unconverted cost-effectiveness point estimates.

- cost_priority_chr:

  Scalar character string specifying cost selection priority
  (`"total_first"` or `"incremental_first"`).

- tie_policy_chr:

  Scalar character string specifying tie-breaking policy when multiple
  Extended candidates match equally (`"prefer_higher_score"` or
  `"flag_ambiguous"`).

- ccemg_order_chr:

  Scalar character string specifying CCEMG conversion order
  (`"inflate_then_ppp"` or `"ppp_then_inflate"`).

- missing_recent_index_chr:

  Scalar character policy for handling missing recent price indices
  (`"extrapolate_cagr"`, `"clamp_latest"`, or `"na"`).

- macro_cache_dir_chr:

  Optional scalar directory path for caching macroeconomic index files.

- macro_cache_path_chr:

  Optional scalar file path to the cached macroeconomic index `.rds`
  file.

- refresh_macro_cache_lgl:

  Logical scalar; whether to force a fresh download of World Bank and
  OECD macroeconomic indices.

- grain_cols_chr:

  Character vector of column names defining the primary analytic
  comparison grain.

- ontology_ls:

  Named list of Stage 2 extraction and QA ontology rules created by
  [`make_he_extraction_ontology_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_extraction_ontology_ls.md).

- stage1_ontology_ls:

  Named list of Stage 1 parsing patterns and rules built by
  [`make_stage1_ontology_ls()`](https://ready4-dev.github.io/compendium/reference/make_stage1_ontology_ls.md).

- passthrough_meta_cols_ls:

  Optional named list of extra metadata columns to carry forward from
  Summary/Extended sheets.

- ce_source_overrides_tb:

  Optional tibble specifying manual Summary vs. Extended
  cost-effectiveness source overrides by `Paper_id`.

- qa_overrides_tb:

  Optional tibble of manual QA flag overrides keyed by `Paper_id` or
  grain.

- study_meta_overrides_tb:

  Optional tibble of manual study currency/year metadata overrides.

- custom_health_overrides_tb:

  Optional tibble of custom country-year health price index or PPP
  overrides.

- custom_input_renames_ls:

  Optional named list of column rename mappings applied to raw input
  sheets.

## Value

Named list of pipeline configuration parameters.
