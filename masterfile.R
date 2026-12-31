###############################################################################
# masterfile.R
#
# Runs the whole analysis, from the raw ECHOES data to every table and figure in
# the paper and Appendix A. This is the only file you need to run.
#
#   1. Open echoes.Rproj.
#   2. Run this file: source("masterfile.R")
#   The raw data are included and unpacked automatically (see data/raw/README.md).
#
#   Script               What it does                           Results
#   00_setup.R           loads all packages, creates folders    -
#   01_data.R            prepares the raw survey data           data/processed/echoes_votes.rds
#   02_descriptives.R    descriptives and all figures           Tables A1 and A2, Figures 2 and 3
#   03_analysis.R        regressions, model checks, tests       Tables 1 and 2
#
# Tables are saved in output/tables/, figures in paper/figures/.
# Figure 1 is drawn in LaTeX (paper/figures/referendum_design.tex).
###############################################################################
source("R/00_setup.R")
source("R/01_data.R", print.eval = TRUE)
source("R/02_descriptives.R", print.eval = TRUE)
source("R/03_analysis.R", print.eval = TRUE)

# Record the R and package versions used for this run
writeLines(capture.output(sessionInfo()), "session_info.txt")

message("Masterfile finished.")
