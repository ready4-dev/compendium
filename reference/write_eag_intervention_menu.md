# Render EAG Intervention Menu Reports in PDF, Word, and HTML Formats

Renders the EAG intervention menu R Markdown template into each
requested format and strips automatic heading numbering from Word
outputs via
[`transform_word_toc()`](https://ready4-dev.github.io/compendium/reference/transform_word_toc.md).

## Usage

``` r
write_eag_intervention_menu(
  paths_ls,
  menu_bundle_ls,
  formats_chr = c("pdf", "docx", "html")
)
```

## Arguments

- paths_ls:

  Named list of file and directory paths (`pooled_out_dir_1L`,
  `rds_04_menu_1L`, and optional `rmd_template_1L` and
  `functions_path_1L`).

- menu_bundle_ls:

  Named list containing `report_date_1L` and `ref_docx_1L`.

- formats_chr:

  Character vector of output formats (`"pdf"`, `"docx"`, `"html"`).

## Value

Invisibly returns `paths_ls[["pooled_out_dir_1L"]]`.
