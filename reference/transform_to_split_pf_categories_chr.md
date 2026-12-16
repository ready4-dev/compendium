# Split Multi-Category Slash-Delimited PF Strings Into Pipe-Delimited Tokens

Protects internal slashes within single Planning Framework category
names (such as `"Other Structured / Lifestyle Interventions"` and
`"Sub-Acute Services (Step Up / Step Down)"`) before converting
multi-category `"/"` separators into `" | "`.

## Usage

``` r
transform_to_split_pf_categories_chr(vec)
```

## Arguments

- vec:

  Character vector of slash-delimited PF category strings.

## Value

Character vector with multi-category delimiters replaced by `" | "`.
