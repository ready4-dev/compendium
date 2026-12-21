# Make policy-controlled EAG Intervention Menu bundle from locked cohorts

Make policy-controlled EAG Intervention Menu bundle from locked cohorts

## Usage

``` r
make_eag_menu_policy_bundle_ls(
  ingested_ls,
  aus_cohort_ls,
  intl_cohort_ls,
  out_dir_1L_chr,
  persp_priority_chr = c("Societal", "Healthcare", "Payer"),
  grain_1L_chr = c("paper_interv", "paper_comp", "priority", "all"),
  verdict_source_1L_chr = c("reviewer", "algorithm"),
  algo_verdict_col_1L_chr = c("CE_Algo_Fixed", "CE_Classification_Algo"),
  conflict_policy_1L_chr = c("keep", "exclude_active"),
  conflict_timing_1L_chr = c("after_collapse", "before_collapse"),
  marginal_ce_policy_1L_chr = c("strict", "compatible"),
  menu_marginal_bucket_1L_chr = c("ce", "uncertain"),
  exclude_med_only_arm_1L_lgl = TRUE,
  exclude_med_neuro_1L_lgl = TRUE,
  drop_excluded_pf_cats_1L_lgl = TRUE,
  use_parent_chapters_1L_lgl = FALSE,
  parent_map_tb = make_pf_parent_map_tb()
)
```
