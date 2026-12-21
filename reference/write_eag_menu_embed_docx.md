# Write embeddable Word document shifted to match a parent report

Reuses a saved `04_eag_menu_bundle_ls.rds` without rebuilding data,
applies Pandoc heading shifting, clones styles from `target_docx_1L`,
and omits cover metadata and TOC so the file drops directly into an
existing Word report.

## Usage

``` r
write_eag_menu_embed_docx(
  bundle_rds_1L,
  rmd_template_1L,
  target_docx_1L,
  out_dir_1L,
  out_file_1L = "eag_intervention_menu_embed.docx",
  heading_shift_1L_int = 2L,
  include_heading_nums_1L_lgl = TRUE,
  section_prefix_1L_chr = "1.4",
  number_intv_headings_1L_lgl = TRUE,
  caption_style_1L_chr = "Caption",
  table_pre_label_1L_chr = "Table ",
  table_chapter_tnd_1L_int = 1L,
  table_chapter_tns_1L_chr = "-",
  table_font_1L_chr = "Arial Narrow",
  table_font_size_dbl = 8,
  table_header_bg_1L_chr = "#00384E",
  landscape_1L_lgl = TRUE
)
```
