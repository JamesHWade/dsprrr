# Compare two signatures

`signature_equal()` compares instructions and ordered input and output
fields, including descriptions, nested types, required flags and input
metadata. Explicit input types enable validation, so declaring a string
type differs from leaving it implicit. Names on the outer list of inputs
and the order of named input metadata do not affect the comparison.

## Usage

``` r
signature_equal(x, y)
```

## Arguments

- x, y:

  Signatures from
  [`signature()`](https://jameshwade.github.io/dsprrr/reference/signature.md)
  or signature strings.

## Value

A single logical value.

## Details

For local storage, use
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) and
[`readRDS()`](https://rdrr.io/r/base/readRDS.html) with a trusted file
and compatible package versions. Use
[`save_program()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md)
and
[`load_program()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md)
for versioned program artifacts.

## See also

Other signatures:
[`has_reasoning()`](https://jameshwade.github.io/dsprrr/reference/has_reasoning.md),
[`input()`](https://jameshwade.github.io/dsprrr/reference/input.md),
[`signature()`](https://jameshwade.github.io/dsprrr/reference/signature.md),
[`with_instructions()`](https://jameshwade.github.io/dsprrr/reference/with_instructions.md),
[`with_reasoning()`](https://jameshwade.github.io/dsprrr/reference/with_reasoning.md),
[`with_updated_fields()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md),
[`without_reasoning()`](https://jameshwade.github.io/dsprrr/reference/without_reasoning.md)

## Examples

``` r
sig <- signature("query -> answer")
signature_equal(sig, "query -> answer")
#> [1] TRUE
signature_equal(sig, with_instructions(sig, "Be brief."))
#> [1] FALSE
```
