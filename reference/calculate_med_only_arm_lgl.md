# Calculate whether an arm label represents standalone pharmacotherapy/medication only

Calculate whether an arm label represents standalone
pharmacotherapy/medication only

## Usage

``` r
calculate_med_only_arm_lgl(arm_chr, extra_med_terms_chr = NULL)
```

## Arguments

- arm_chr:

  Character vector of intervention or comparator names.

- extra_med_terms_chr:

  Optional character vector of additional regex terms to treat as
  standalone medications.

## Value

Logical vector (`TRUE` for pure medication arms like `SSRI`,
`Pharmacotherapy alone`, `ADM monotherapy`; `FALSE` for combined
psychosocial + medication arms like `CBT + SSRI`).
