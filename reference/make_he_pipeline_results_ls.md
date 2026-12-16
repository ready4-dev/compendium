# Run End-to-End Health-Economic Harmonisation Pipeline

Executes Stages 1 through 4 (master assembly, extraction, PPP/CPI
harmonisation, and visual QA output).

## Usage

``` r
make_he_pipeline_results_ls(
  raw_data_ls,
  assemble_master_fn,
  config_ls = make_he_pipeline_config_ls(),
  stop_after_stage_chr = c("stage5_export", "stage0_schema", "stage1_master",
    "stage2_extract", "stage3_pricing", "stage4_harmonise"),
  macro_cache_dir_chr = NULL,
  html_out_path_chr = NULL,
  open_browser_lgl = FALSE
)
```

## Arguments

- raw_data_ls:

  Named list of raw ingested input sheets (typically `summary` and
  `extended`).

- assemble_master_fn:

  Function used to assemble the Stage 1 master evaluation table from
  validated inputs and pipeline configuration.

- config_ls:

  Named pipeline configuration list created by
  [`make_he_pipeline_config_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_pipeline_config_ls.md).

- stop_after_stage_chr:

  Scalar character string indicating the final pipeline stage to run
  (`"all"`, `"stage1"`, `"stage2"`, `"stage3"`, or `"stage4"`).

- macro_cache_dir_chr:

  Optional scalar directory path for caching macroeconomic index files.

- html_out_path_chr:

  Optional scalar file path where the interactive HTML comparison report
  should be written.

- open_browser_lgl:

  Logical scalar; whether to open the generated HTML visual comparison
  file in a browser.

## Value

Named list containing all intermediate and final pipeline tables and
diagnostics.
