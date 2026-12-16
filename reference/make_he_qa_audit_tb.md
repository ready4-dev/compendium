# Audit Stage 2 Extracted Bounds and Consistency

Checks numeric bounds, point-in-CI bracketing, currency consistency, and
plausibility across `master_ci_tb`.

## Usage

``` r
make_he_qa_audit_tb(
  master_ci_tb,
  ontology_ls = make_he_extraction_ontology_ls()
)
```

## Arguments

- master_ci_tb:

  Tibble of master evaluations augmented with matched cost/outcome
  bounds and QA flags.

- ontology_ls:

  Named list of Stage 2 extraction and QA ontology rules created by
  [`make_he_extraction_ontology_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_extraction_ontology_ls.md).

## Value

Tibble of row-level Stage 2 QA flags and audit diagnostics.
