# Detect Canonical Outcome Measure Label Using Extraction Ontology

Detect Canonical Outcome Measure Label Using Extraction Ontology

## Usage

``` r
get_ontology_outcome_chr(x, ontology_ls = make_he_extraction_ontology_ls())
```

## Arguments

- x:

  Scalar text string to match against `ontology_ls$outcome_measures_tb`.

- ontology_ls:

  Health-economic extraction ontology list returned by
  [`make_he_extraction_ontology_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_extraction_ontology_ls.md).

## Value

Canonical outcome measure label, or `NA_character_` if unmatched.
