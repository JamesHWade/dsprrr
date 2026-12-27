# Convert an Embedder to a plain vectorizer function

Wraps an
[`Embedder()`](https://jameshwade.github.io/dsprrr/reference/embedder.md)
object as a standard `function(texts)` returning a numeric embedding
matrix, for APIs that expect a bare function (such as
`ragnar::ragnar_store_create(embed = ...)`). Plain functions are
returned unchanged.

## Usage

``` r
as_vectorizer(x)
```

## Arguments

- x:

  An
  [`Embedder()`](https://jameshwade.github.io/dsprrr/reference/embedder.md)
  object or a function.

## Value

A function taking a character vector and returning a numeric matrix.

## See also

Other embeddings:
[`Embedder()`](https://jameshwade.github.io/dsprrr/reference/embedder.md),
[`embed()`](https://jameshwade.github.io/dsprrr/reference/embed.md)

## Examples

``` r
emb <- embedder(function(texts) cbind(nchar(texts)))
fn <- as_vectorizer(emb)
fn(c("a", "abc"))
#>      [,1]
#> [1,]    1
#> [2,]    3
```
