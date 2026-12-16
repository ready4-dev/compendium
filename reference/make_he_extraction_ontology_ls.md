# Build Stage 2 Extraction and QA Ontology

Defines regex patterns, unit scales, perspective normalisers, and QA
thresholds for Stage 2 extraction.

## Usage

``` r
make_he_extraction_ontology_ls(
  cost_priority_chr = c("total_first", "healthcare_first", "any")
)
```

## Arguments

- cost_priority_chr:

  Scalar character string specifying cost selection priority
  (`"total_first"` or `"incremental_first"`).

## Value

Named list of Stage 2 ontology definitions.
