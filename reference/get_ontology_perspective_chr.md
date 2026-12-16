# Detect Canonical Study Perspective Label Using Extraction Ontology

Detect Canonical Study Perspective Label Using Extraction Ontology

## Usage

``` r
get_ontology_perspective_chr(x, ontology_ls = make_he_extraction_ontology_ls())
```

## Arguments

- x:

  Scalar text string to match against `ontology_ls$perspectives_tb`.

- ontology_ls:

  Health-economic extraction ontology list returned by
  [`make_he_extraction_ontology_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_extraction_ontology_ls.md).

## Value

Canonical study perspective label, or `NA_character_` if unmatched.
