# run_all -- runs the pipeline from the CPS extract to every figure and table
# Author - Ben Glasner
# research title - Ten Facts about the Job Market for Twenty-Somethings
# research question - How has the employment of Americans ages 22-29 changed since 2019, for whom, and through which labor-force margins?

rm(list = ls())
options(scipen = 999)
set.seed(42)

here::i_am("code/run_all.R")

# Packages (versions used for the published outputs, R 4.5.2):
#   dplyr 1.2.1, tidyr 1.3.2, tibble 3.3.1, readr 2.2.0, haven 2.5.5,
#   ipumsr 0.10.0, arrow 25.0.0, openxlsx2 1.31, readxl 1.5.0, here 1.0.2,
#   ggplot2 4.0.3, ggrepel 0.9.8, scales 1.4.0, gtable 0.3.6, ragg 1.5.2,
#   svglite 2.2.2, systemfonts 1.3.2, gt 1.3.0, webshot2 0.1.2 (the table's
#   PNG; needs a Chrome or Chromium browser).
# Fonts: Source Serif 4 and Open Sans. Without them the figures use a
#   fallback font, with a warning.

################################################################################
###                            1. Select scripts                             ###
################################################################################

# 1) 01 needs an IPUMS API key and downloads a large file; 02 reads it. Both
#    are off by default: set them to TRUE for the first run.
stage_toggles <- c(
  "01_download_data.R" = FALSE,
  "02_build_panel.R" = FALSE,
  "03_figure_data.R" = TRUE,
  "04_job_flows.R" = TRUE,
  "05_ai_exposure.R" = TRUE,
  "06_figures.R" = TRUE
)

################################################################################
###                               2. Run them                                ###
################################################################################

# 2) Each script runs in a fresh R process; the first failure stops the run.
rscript_chr <- file.path(R.home("bin"), "Rscript")
for (stage_chr in names(stage_toggles)[stage_toggles]) {
  message("Running ", stage_chr)
  status_int <- system2(rscript_chr, shQuote(here::here("code", stage_chr)))
  if (status_int != 0L) {
    stop("Stage failed: ", stage_chr, call. = FALSE)
  }
}
message("All selected stages complete.")
