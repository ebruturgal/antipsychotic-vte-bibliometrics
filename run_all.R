# Run from this repository's root: Rscript run_all.R
# Or, in R/RStudio: source('run_all.R')
source('R/reproduce_from_processed.R')
source('R/additional_descriptive_analyses.R')
additional_descriptive_analyses('.')

source('R/sync_final_supplementary_figures.R')
sync_final_supplementary_figures('.')
