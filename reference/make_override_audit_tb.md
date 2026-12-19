# Audit qa_overrides_37_tb against visual_compare_tb for silent misses (Report 1)

Audit qa_overrides_37_tb against visual_compare_tb for silent misses
(Report 1)

## Usage

``` r
make_override_audit_tb(overrides_tb, vc_tb)
```

## Arguments

- overrides_tb:

  ingested_ls\$qa_overrides_37_tb.

- vc_tb:

  aus_def\$pipe_ls\$visual_compare_tb.

## Value

Tibble indicating matched row counts for every override entry.
