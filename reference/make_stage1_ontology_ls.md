# Build Stage 1 Parsing and Normalisation Ontology

Defines regex patterns for perspectives, statistics, outcomes, statuses,
time horizons, and unit multipliers.

## Usage

``` r
make_stage1_ontology_ls(
  outcome_grammar_paper_ids_ls = list(Embedded_CE_Tuple = character(),
    Clinical_Outcome_Table = character(), ICER_Only = character(), Narrative =
    character(), Non_Standard_Outcome = character()),
  joinability_overrides_tb = NULL
)
```

## Arguments

- outcome_grammar_paper_ids_ls:

  Optional named list of `Paper_id` vectors assigned to specific
  multi-outcome parsing grammars.

- joinability_overrides_tb:

  Optional tibble mapping `Paper_id` values to explicit Stage 1
  `Joinability` labels.

## Value

Named list of Stage 1 ontology patterns and lookup tables.
