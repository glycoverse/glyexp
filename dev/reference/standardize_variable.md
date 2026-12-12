# Standardize variable IDs in an experiment

Converts meaningless variable IDs (like "GP1", "V1") into meaningful,
human-readable IDs based on the experiment type and available columns.

The default format depends on the class of `exp`.

- `GlycomicSE` uses `{glycan_composition}`.

- `GlycoproteomicSE` uses
  `{protein}-{protein_site}-{glycan_composition}`.

If duplicate IDs are generated (e.g., same composition with multiple
PSMs), a unique integer suffix is appended using the `unique_suffix`
pattern.

## Usage

``` r
standardize_variable(exp, format = NULL, unique_suffix = "-{N}")
```

## Arguments

- exp:

  A
  [`GlycomicSE()`](https://glycoverse.github.io/glyexp/dev/reference/GlycomicSE.md)
  or
  [`GlycoproteomicSE()`](https://glycoverse.github.io/glyexp/dev/reference/GlycoproteomicSE.md).

- format:

  A format string specifying how to construct variable IDs. Use
  `{column_name}` to insert annotation values. For SE objects,
  `{.variable}` refers to the variable-axis ID and `{variable}` refers
  to an ordinary `rowData` column, if present. A `.variable` annotation
  is reserved and must be renamed before this operation. For example,
  `"{gene}-{glycan_composition}"` would produce "GENE1-Hex(5)". If
  `NULL` (default), the class determines the format.

- unique_suffix:

  A string pattern for making IDs unique when duplicates exist. Must
  contain `{N}` which will be replaced with the numeric suffix (1, 2,
  3...). Default is `"-{N}"` which produces IDs like "Hex(5)-1",
  "Hex(5)-2".

## Value

`exp` with standardized variable IDs. The input container class is
preserved.

## Examples

``` r
standardize_variable(real_experiment2[1:3, ])
#> 
#> ── GlycomicSE ──────────────────────────────────────────────────────────────────
#> ℹ Abundance assay: 144 samples, 3 variables
#> ℹ Glycan type: N
#> ℹ Row data fields: glycan_composition <comp>, glycan_structure <struct>
#> ℹ Column data fields: group <fct>
#> ℹ Metadata fields: glycan_type <chr>, scale <chr>
standardize_variable(real_experiment[1:3, ])
#> 
#> ── GlycoproteomicSE ────────────────────────────────────────────────────────────
#> ℹ Abundance assay: 12 samples, 3 variables
#> ℹ Glycan type: N
#> ℹ Row data fields: peptide <chr>, peptide_site <int>, protein <chr>, protein_site <int>, gene <chr>, glycan_composition <comp>, glycan_structure <struct>
#> ℹ Column data fields: group <fct>
#> ℹ Metadata fields: glycan_type <chr>, quant_method <chr>, scale <chr>
standardize_variable(real_experiment[1:3, ], format = "{protein}-{glycan_composition}")
#> 
#> ── GlycoproteomicSE ────────────────────────────────────────────────────────────
#> ℹ Abundance assay: 12 samples, 3 variables
#> ℹ Glycan type: N
#> ℹ Row data fields: peptide <chr>, peptide_site <int>, protein <chr>, protein_site <int>, gene <chr>, glycan_composition <comp>, glycan_structure <struct>
#> ℹ Column data fields: group <fct>
#> ℹ Metadata fields: glycan_type <chr>, quant_method <chr>, scale <chr>
```
