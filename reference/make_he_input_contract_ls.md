# Build Input Sheet Schema Contract

Specifies required and optional columns for Summary and Extended
extraction sheets by extraction scope.

## Usage

``` r
make_he_input_contract_ls(extraction_scope_chr = c("full", "ce_only"))
```

## Arguments

- extraction_scope_chr:

  Scalar character string indicating extraction scope (`"full"` or
  `"ce_only"`).

## Value

Named list defining the input schema contract.
