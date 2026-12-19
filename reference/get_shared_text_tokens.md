# Tokenize Normalized Text Into Unique Alphanumeric Tokens

Lowercases strings, splits on non-alphanumeric characters, and strips
empty tokens, specified stopwords, and single-digit tokens
(`"1"`-`"9"`).

## Usage

``` r
get_shared_text_tokens(
  txt_chr,
  stop_words_chr = character(),
  min_chars_1L_int = 1L
)
```

## Arguments

- txt_chr:

  Character vector of text strings to tokenize.

- stop_words_chr:

  Optional character vector of lowercase stopwords to exclude.

- min_chars_1L_int:

  Minimum character length required to retain a token (default `1L`).

## Value

List of character vectors of unique retained tokens.
