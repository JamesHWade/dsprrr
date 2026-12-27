# Unified text embedding abstraction

`Embedder` wraps a text-embedding model or custom vectorization function
behind a single interface with batching, per-text caching, shape
validation, and optional L2 normalization (analogous to DSPy's
`dspy.Embedder`).

Use `embedder()` to construct an `Embedder`,
[`embed()`](https://jameshwade.github.io/dsprrr/reference/embed.md) to
compute embeddings as a numeric matrix (one row per input string), and
[`as_vectorizer()`](https://jameshwade.github.io/dsprrr/reference/as_vectorizer.md)
when a plain function is required. `Embedder` objects work directly as
`vectorizer` in
[`KNNFewShot()`](https://jameshwade.github.io/dsprrr/reference/KNNFewShot.md)
and as `embedding_fn` in
[`create_search_tool()`](https://jameshwade.github.io/dsprrr/reference/create_search_tool.md).

## Usage

``` r
Embedder(
  model = "custom",
  provider = "custom",
  fn = function() NULL,
  batch_size = 200L,
  caching = TRUE,
  normalize = FALSE,
  dimensions = NULL,
  args = list(),
  cache = NULL
)

embedder(
  model,
  batch_size = 200L,
  caching = TRUE,
  normalize = FALSE,
  dimensions = NULL,
  ...
)
```

## Arguments

- model:

  Character identifier (`"provider/model"` or `"provider"`) or a custom
  function taking a character vector and returning a numeric matrix with
  one row per string. Supported provider prefixes (delegated to
  `ragnar::embed_*()` when installed): `"openai"`, `"ollama"`,
  `"google_gemini"`, `"google_vertex"`, `"bedrock"`, `"azure_openai"`,
  `"databricks"`, `"lm_studio"`, and `"snowflake"`.

- provider:

  Internal provider label (inferred automatically by `embedder()`).

- fn:

  Internal callable backing the embedder.

- batch_size:

  Positive integer maximum number of uncached texts sent per backend
  call (default `200L`).

- caching:

  Logical; cache individual text embeddings in memory so repeated
  strings do not re-invoke the backend (default `TRUE`).

- normalize:

  Logical; L2-normalize each embedding row to unit length (default
  `FALSE`). Zero-norm rows are left unchanged.

- dimensions:

  Optional positive integer expected embedding dimension. Forwarded to
  supported providers and verified against returned matrices.

- args:

  Named list of extra arguments forwarded to the backend.

- cache:

  Internal `cachem` memory cache instance (or `NULL`).

- ...:

  Additional named arguments forwarded to the embedding provider
  function (for example `api_key`, `base_url`, or `batch_size`).

## Value

An S7 `Embedder` object.

## See also

Other embeddings:
[`as_vectorizer()`](https://jameshwade.github.io/dsprrr/reference/as_vectorizer.md),
[`embed()`](https://jameshwade.github.io/dsprrr/reference/embed.md)

## Examples

``` r
letter_fn <- function(texts) {
  t(vapply(
    tolower(texts),
    function(x) tabulate(utf8ToInt(x) - 96L, nbins = 26L),
    integer(26)
  ))
}
emb <- embedder(letter_fn, batch_size = 2L, normalize = TRUE)
mat <- embed(emb, c("cat", "dog", "cat"))
dim(mat)
#> [1]  3 26
```
