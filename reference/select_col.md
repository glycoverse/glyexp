# Select columns of the sample or variable information tibble

Keep selected columns in `colData(exp)` or `rowData(exp)` using
[`dplyr::select()`](https://dplyr.tidyverse.org/reference/select.html)
syntax. For example, `select_col(exp, group)` keeps only the `group`
sample annotation. Dimension names are preserved automatically.

## Usage

``` r
select_col(exp, ...)

select_row(exp, ...)
```

## Arguments

- exp:

  A `SummarizedExperiment` object.

- ...:

  \<[`data-masking`](https://rlang.r-lib.org/reference/args_data_masking.html)\>
  Column names to select. If empty, all annotations on the selected axis
  are discarded.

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

toy_exp_2 <- toy_exp |>
  select_col(group) |>
  select_row(protein, protein_site, glycan_composition, peptide)

toy_exp_2
#> 
#> ── GlycoproteomicSE ────────────────────────────────────────────────────────────
#> ℹ Abundance assay: 12 samples, 4262 variables
#> ℹ Glycan type: N
#> ℹ Row data fields: protein <chr>, protein_site <int>, glycan_composition <comp>, peptide <chr>
#> ℹ Column data fields: group <fct>
#> ℹ Metadata fields: glycan_type <chr>, quant_method <chr>, scale <chr>
```
