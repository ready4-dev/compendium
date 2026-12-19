# Parse a cost-effectiveness probability and WTP threshold from text

Extracts the reported probability of cost-effectiveness and its
associated willingness-to-pay (WTP) threshold from a free-text result
string. Strips parenthetical `CI`, `UI`, and `CrI` clauses before
matching so confidence interval labels are never mistaken for
cost-effectiveness probabilities, and supports `$`, `A$`, `AU$`, `US$`,
`NZ$`, `CA$`, and `AUD` currency prefixes as well as `k`/`K` thousands
multipliers.

## Usage

``` r
get_ce_probability(text_chr)
```

## Arguments

- text_chr:

  Character scalar containing a single reported cost-effectiveness
  result string (for example, `Final_Result_Text`).

## Value

A named list with two numeric scalars:

- prob:

  Probability of cost-effectiveness as a proportion in `[0, 1]`, or
  `NA_real_` when missing, unmatched, or outside `[0, 100]` percent.

- wtp:

  Associated WTP threshold as a numeric value (in the source currency),
  or `NA_real_` when not reported.

## Details

Handles label-first phrasings with WTP either before or after the
percentage (for example,
`"CE probabilities at $50,000/QALY gained: 96% (1-year)"`,
`"CE probabilities: 0% at $64,000..."`,
`"probability of being cost-effective at $50,000/QALY: 72%"`) and
percentage-first phrasings (for example, `"73% CE at A$50,000 per QALY"`
or `"87% cost-effective at $50,000/QALY gained"`).
