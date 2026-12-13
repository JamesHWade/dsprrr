# Edit, add or delete fields in a signature

`with_updated_fields()` edits existing fields. The other functions
insert a field at the start or end of the inputs or outputs, or remove
one field. All return a new signature and leave the original unchanged.

## Usage

``` r
with_updated_fields(.signature, ...)

append_input(x, field)

prepend_input(x, field)

append_output(x, name, type)

prepend_output(x, name, type)

delete_field(x, name)
```

## Arguments

- .signature, x:

  A signature from
  [`signature()`](https://jameshwade.github.io/dsprrr/reference/signature.md)
  or a signature string.

- ...:

  One named list of changes per field. Supply a `description` (a string
  or `NULL`), a `type` (an ellmer type or a label accepted by
  [`input()`](https://jameshwade.github.io/dsprrr/reference/input.md)),
  or a logical `required` flag. For inputs you can also change existing
  extra metadata by name.

- field:

  An [`input()`](https://jameshwade.github.io/dsprrr/reference/input.md)
  specification.

- name:

  A field name. Inputs and outputs share one namespace.

- type:

  An ellmer type for a new output.

## Value

A new signature.

## Details

Replacing a type keeps its existing required flag unless you also supply
`required`. A replacement without a description inherits the old one.
For inputs, `description` sets the prompt label. Setting the input type
explicitly enables type checking.

A bare output can be edited as `answer`. Adding a second output wraps
the original type in an object under that name. You must keep at least
one output, and at least one input unless you provide instructions.

## See also

Other signatures:
[`has_reasoning()`](https://jameshwade.github.io/dsprrr/reference/has_reasoning.md),
[`input()`](https://jameshwade.github.io/dsprrr/reference/input.md),
[`signature()`](https://jameshwade.github.io/dsprrr/reference/signature.md),
[`signature_equal()`](https://jameshwade.github.io/dsprrr/reference/signature_equal.md),
[`with_instructions()`](https://jameshwade.github.io/dsprrr/reference/with_instructions.md),
[`with_reasoning()`](https://jameshwade.github.io/dsprrr/reference/with_reasoning.md),
[`without_reasoning()`](https://jameshwade.github.io/dsprrr/reference/without_reasoning.md)

## Examples

``` r
sig <- signature("text -> title")
with_updated_fields(sig, title = list(description = "A short title"))
#> 
#> ── Signature ──
#> 
#> ── Inputs 
#> • text: "string" - Input: text
#> 
#> ── Output 
#> Type: "object(title: string)"
#> 
#> ── Instructions 
#> Given the fields `text`, produce the fields `title`.
sig |>
  prepend_input(input("language")) |>
  append_output("confidence", ellmer::type_number()) |>
  delete_field("language")
#> 
#> ── Signature ──
#> 
#> ── Inputs 
#> • text: "string" - Input: text
#> 
#> ── Output 
#> Type: "object(title: string, confidence: number)"
#> 
#> ── Instructions 
#> Given the fields `text`, produce the fields `title`.
```
