# =====================================================================
# run_all.R -- reproduce the radius, every number in the main text, both
# figures, the supplementary tables and the supplementary figures.
#
#   Rscript run_all.R                 figures as 300 dpi PNG
#   FIG_FORMAT=pdf Rscript run_all.R  figures as vector PDF
#
# Run from the repository folder. Figures go to fig/; the printed output
# of all scripts (output/analysis_output.txt), the radius and the
# supplementary tables (output/supp_csv/) go to output/.
#
# Not included, run separately:
#
#   Rscript 09_sensitivity.R   Table S11 (about two minutes)
#   Rscript 10_animation.R     the animated trajectories (needs gifski or magick)
#   Rscript 99_verify_crqa.R   check against the crqa package (needs crqa)
# =====================================================================
scripts <- c("03_radius.R",
             "04_analysis.R",
             "05_figure_trajectories.R",
             "06_figure_approaches.R",
             "07_supplement_tables.R",
             "08_supplement_figures.R")

dir.create("output", showWarnings = FALSE)
sink("output/analysis_output.txt", split = TRUE)
for (s in scripts) {
  cat(sprintf("\n\n##################  %s  ##################\n", s))
  source(s, local = new.env(), echo = FALSE)   # a fresh environment per script
}
sink()
cat("\nall done. see output/analysis_output.txt\n")
