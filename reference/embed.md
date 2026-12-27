# Compute text embeddings using an Embedder or vectorizer function

Compute text embeddings using an Embedder or vectorizer function

## Usage

``` r
embed(x, texts, ...)
```

## Arguments

- x:

  An
  [`Embedder()`](https://jameshwade.github.io/dsprrr/reference/embedder.md)
  object or a vectorizer function `function(texts) -> numeric matrix`.

- texts:

  Character vector of strings to embed.

- ...:

  Additional arguments reserved for methods.

## Value

A numeric matrix with `length(texts)` rows and `d` columns.

## See also

Other embeddings:
[`Embedder()`](https://jameshwade.github.io/dsprrr/reference/embedder.md),
[`as_vectorizer()`](https://jameshwade.github.io/dsprrr/reference/as_vectorizer.md)

## Examples

``` r
emb <- embedder(function(texts) {
  cbind(len = nchar(texts), upper = nchar(gsub("[^A-Z]", "", texts)))
})
embed(emb, c("Alpha", "BETA"))
#>      len upper
#> [1,]   5     1
#> [2,]   4     4
```
