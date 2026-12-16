# Build Stage 1 Diagnostic Triage Bundle

Summarises dropped papers, parsing coverage, and grain conflicts from
Stage 1 outputs.

## Usage

``` r
make_stage1_triage_ls(pipe_ls, raw_data_ls)
```

## Arguments

- pipe_ls:

  Named list of intermediate Stage 1-4 pipeline objects.

- raw_data_ls:

  Named list of raw ingested input sheets (typically `summary` and
  `extended`).

## Value

Named list of Stage 1 triage tables.
