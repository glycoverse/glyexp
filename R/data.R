#' Real glycoproteomics experiment
#'
#' A real glycoproteomics experiment object.
#' This dataset is derived from the ProteomeXchange dataset PXD063749.
#' It contains 12 LC–MS/MS run-level measurements of pooled serum across four
#' clinical groups: healthy (H), hepatitis (M), cirrhosis (Y), and hepatocellular
#' carcinoma (C). The columns represent instrument runs, not individual patients.
#' The dataset does not identify which runs came from independently prepared
#' pools; do not treat the columns as independent biological replicates.
#' Glycopeptide identification and annotation were performed using pGlyco3
#' (https://github.com/pFindStudio/pGlyco3), and quantification was carried out with pGlycoQuant
#' (https://github.com/Power-Quant/pGlycoQuant).
#' The raw data were imported with `glyread::read_pglyco3_pglycoquant()`.
#'
#' @references Fu, B. et al. (2026). Large-scale serum N-glycomics tracks
#' N-glycosylation dynamics in hepatocellular carcinoma progression and enables
#' early diagnosis. *Nature Communications*, 17, 1885.
#' \doi{10.1038/s41467-026-68579-x}
#'
#' @format A [GlycoproteomicSE()] object with 4262 variables and 12 run-level columns.
#'
#' ## Variable information:
#' - `peptide`: peptide sequence
#' - `peptide_site`: site position on the peptide
#' - `protein`: protein accession
#' - `protein_site`: site position on the protein
#' - `gene`: gene symbol
#' - `glycan_composition`: glycan composition (glyrepr::glycan_composition())
#' - `glycan_structure`: glycan structure (glyrepr::glycan_structure())
#'
#' ## Sample information:
#' - `group`: disease group, one of "H" (healthy), "M" (hepatitis), "Y" (cirrhosis), and "C" (hepatocellular carcinoma)
#'
"real_experiment"

#' Real glycomics experiment
#'
#' A real glycomics experiment object.
#' This dataset is derived from the GlycoPOST dataset GPST000584.
#' It contains serum N-glycome profiles from 144 samples with different liver conditions:
#' healthy (H), hepatitis (M), cirrhosis (Y), and hepatocellular carcinoma (C).
#'
#' @references Fu, B. et al. (2026). Large-scale serum N-glycomics tracks
#' N-glycosylation dynamics in hepatocellular carcinoma progression and enables
#' early diagnosis. *Nature Communications*, 17, 1885.
#' \doi{10.1038/s41467-026-68579-x}
#'
#' @format An [GlycomicSE()] object with 67 variables and 144 samples.
#'
#' ## Variable information:
#' - `glycan_composition`: glycan composition (glyrepr::glycan_composition())
#' - `glycan_structure`: glycan structure (glyrepr::glycan_structure())
#'
#' ## Sample information:
#' - `group`: disease group, one of "H" (healthy), "M" (hepatitis), "Y" (cirrhosis), and "C" (hepatocellular carcinoma)
#'
"real_experiment2"
