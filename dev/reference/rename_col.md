# Rename columns in the sample or variable information tibble

These two functions provide a way to rename columns in the sample or
variable information of a `SummarizedExperiment`.

The same syntax as
[`dplyr::rename()`](https://dplyr.tidyverse.org/reference/rename.html)
is used. For example, to rename the "group" column in the sample
information tibble to "condition", use
`rename_col(exp, condition = group)`. Rename ordinary annotations with
these verbs. Use
[`mutate_col()`](https://glycoverse.github.io/glyexp/dev/reference/mutate_col.md)
or
[`mutate_row()`](https://glycoverse.github.io/glyexp/dev/reference/mutate_col.md)
to change the dimension names.

## Usage

``` r
rename_col(exp, ...)

rename_row(exp, ...)
```

## Arguments

- exp:

  A `SummarizedExperiment` object.

- ...:

  \<[`data-masking`](https://rlang.r-lib.org/reference/args_data_masking.html)\>
  Name pairs to rename. Use `new_name = old_name` to rename columns.

## Value

An object of the same class as `exp`.

## Identifier columns

For a `SummarizedExperiment`, sample and variable identifiers live in
`colnames(exp)` and `rownames(exp)`, rather than in
[`SummarizedExperiment::colData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
or
[`SummarizedExperiment::rowData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html).
Column verbs expose `colnames(exp)` as a virtual `.sample` column, and
row verbs expose `rownames(exp)` as a virtual `.variable` column. These
dot-prefixed names distinguish dimension identifiers from regular
metadata columns. After the operation, the virtual column is removed and
its values are written back to the corresponding dimension names.

Consequently, `sample` in `colData(exp)` and `variable` in
`rowData(exp)` remain ordinary metadata columns. The names `.sample` and
`.variable` are reserved; an input containing either name in the
corresponding metadata raises an error rather than overwriting that
column.

If the corresponding dimension names are `NULL`, the virtual identifier
is unavailable and referring to it raises an error.
`mutate_col(.sample = ...)` or `mutate_row(.variable = ...)` can be used
to create the missing names.

## Examples

``` r
toy_exp <- real_experiment
toy_exp
#> 
#> ── GlycoproteomicSE ────────────────────────────────────────────────────────────
#> ℹ Abundance assay: 12 samples, 4262 variables
#> ℹ Glycan type: N
#> ℹ Row data fields: peptide <chr>, peptide_site <int>, protein <chr>, protein_site <int>, gene <chr>, glycan_composition <comp>, glycan_structure <struct>
#> ℹ Column data fields: group <fct>
#> ℹ Metadata fields: glycan_type <chr>, quant_method <chr>, scale <chr>

# Rename columns in sample information tibble
rename_col(toy_exp, condition = group)
#> 
#> ── GlycoproteomicSE ────────────────────────────────────────────────────────────
#> ℹ Abundance assay: 12 samples, 4262 variables
#> ℹ Glycan type: N
#> ℹ Row data fields: peptide <chr>, peptide_site <int>, protein <chr>, protein_site <int>, gene <chr>, glycan_composition <comp>, glycan_structure <struct>
#> ℹ Column data fields: condition <fct>
#> ℹ Metadata fields: glycan_type <chr>, quant_method <chr>, scale <chr>

# Rename columns in variable information tibble
rename_row(toy_exp, gene_symbol = gene)
#> 
#> ── GlycoproteomicSE ────────────────────────────────────────────────────────────
#> ℹ Abundance assay: 12 samples, 4262 variables
#> ℹ Glycan type: N
#> ℹ Row data fields: peptide <chr>, peptide_site <int>, protein <chr>, protein_site <int>, gene_symbol <chr>, glycan_composition <comp>, glycan_structure <struct>
#> ℹ Column data fields: group <fct>
#> ℹ Metadata fields: glycan_type <chr>, quant_method <chr>, scale <chr>
```
