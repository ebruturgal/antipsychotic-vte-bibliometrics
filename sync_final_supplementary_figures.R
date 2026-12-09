# Copy the analytical outputs to the final supplementary numbering.
sync_final_supplementary_figures <- function(root='.') {
  fig <- file.path(root,'results/figures')
  pairs <- c('Figure2_temporal_trends'='Supplementary_Figure_S1_cohort_citations',
             'FigureS3_period_robustness'='Supplementary_Figure_S2_period_sensitivity')
  for (old in names(pairs)) for (ext in c('png','pdf')) {
    from <- file.path(fig,paste0(old,'.',ext))
    if(file.exists(from))file.copy(from,file.path(fig,paste0(pairs[[old]],'.',ext)),overwrite=TRUE)
  }
}
