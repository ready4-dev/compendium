# Print Full Diagnostic Audit Trace for a Single Paper

Prints raw summary and extended rows, Stage 1 ontology warnings,
summary-vs-extended CE source comparisons, Stage 1 master rows, and
Stage 2 QA audit rows for a single `Paper_id`.

## Usage

``` r
print_paper(paper_id_chr, pipe_ls, raw_data_ls = NULL)
```

## Arguments

- paper_id_chr:

  Character or numeric scalar identifying the `Paper_id` to inspect.

- pipe_ls:

  Named list returned by the extraction and QA pipeline.

- raw_data_ls:

  Optional fallback list containing `summary` and `extended` tibbles if
  not present in `pipe_ls$updated_inputs_ls`.

## Value

Invisibly returns `as.character(paper_id_chr)`.
