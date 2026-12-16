# Write High-Quality Intervention Divergence HTML Report

Renders a self-contained HTML report containing interactive
[`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html) tables
comparing high-quality pooled intervention results across Australia and
international cohorts by PF category, domain-expanded PF, and
intervention description code.

## Usage

``` r
write_hq_inter_divergence_html(div_tables_ls, html_out_1L)
```

## Arguments

- div_tables_ls:

  Named list of data frames or tibbles containing
  `by_pf_cat_x_intervention_code`, `by_pf_domain_x_intervention_code`,
  and `by_intervention_code`.

- html_out_1L:

  Output HTML file path.

## Value

Invisibly returns `html_out_1L`.
