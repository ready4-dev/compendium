# Transform raw cost-effectiveness text tokens into the 4 manuscript buckets

Maps free-text CE labels from a summary sheet into `"Cost-effective"`,
`"Marginal cost-effective"`, `"Not cost-effective"`, or `"Uncertain"`.

## Usage

``` r
transform_ce_token_bucket_chr(x)
```

## Arguments

- x:

  Character vector of raw CE text tokens.

## Value

Character vector of manuscript verdict bucket labels, with
`NA_character_` for tokens that do not match any known pattern.
