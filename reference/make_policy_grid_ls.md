# Build Report 3 Policy Sensitivity Envelope from cached cohorts

Keeps Neuromodulation IN scope by default and Prevention excluded per
study protocol. Uses update_to_filter_intl() directly for International
presets and separates SW-quadrant WTA rows ("per QALY/DALY lost", e.g.,
Paper 491) from NE-quadrant WTP sweeps.

## Usage

``` r
make_policy_grid_ls(
  aus_def_ls,
  intl_all_persp_ls,
  ingested_ls = NULL,
  run_upstream_toggles_lgl = FALSE
)
```

## Arguments

- aus_def_ls:

  Cached make_cohort_ce_results_ls("Australia", ...) object.

- intl_all_persp_ls:

  Cached INTL object run with perspective_priority_chr = NULL.

- ingested_ls:

  Full ingested inputs list (used only if upstream toggle requested).

- run_upstream_toggles_lgl:

  Logical; if TRUE, also runs exclude_neuromod sensitivity.

## Value

List with summary_tb, wtp_sweep_tb (NE-quadrant ICERs), and wta_rows_tb.
