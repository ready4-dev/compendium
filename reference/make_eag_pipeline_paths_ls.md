# Build EAG Pipeline File Paths Configuration

Constructs and validates standard input, output, function, and R
Markdown template paths for the EAG workflow.

## Usage

``` r
make_eag_pipeline_paths_ls(
  path_to_input_1L_chr,
  path_to_output_1L_chr,
  functions_path_1L_chr = "R/functions.R",
  rmd_template_1L_chr = "inst/rmd/eag_intervention_menu.Rmd"
)
```

## Arguments

- path_to_input_1L_chr:

  Scalar directory path to input workbooks.

- path_to_output_1L_chr:

  Scalar directory path for generated outputs.

- functions_path_1L_chr:

  Scalar file path to the directory containing pipeline R function
  scripts.

- rmd_template_1L_chr:

  Scalar file path to the R Markdown report template.

## Value

Named list of resolved directory and file paths.
