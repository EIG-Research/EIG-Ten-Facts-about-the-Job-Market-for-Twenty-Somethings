# 02_build_panel -- reads the IPUMS extract and writes one parquet file per year
# Author - Ben Glasner
# research title - Ten Facts about the Job Market for Twenty-Somethings
# research question - How has the employment of Americans ages 22-29 changed since 2019, for whom, and through which labor-force margins?

rm(list = ls())
options(scipen = 999)
set.seed(42)

here::i_am("code/02_build_panel.R")

# Reads the newest codebook (.xml) in data/raw/cps/, or the one named in the
# CPS_DDI environment variable, and keeps ages 22 to 64 from 2015 on.

################################################################################
###                           1. Find the extract                            ###
################################################################################

source(here::here("code", "00_setup.R"))

ddi_chr <- Sys.getenv("CPS_DDI")
if (!nzchar(ddi_chr)) {
  ddi_all_chr <- list.files(path_raw, pattern = "^cps_[0-9]+\\.xml$",
                            full.names = TRUE)
  if (length(ddi_all_chr) == 0L) {
    stop("No extract in data/raw/cps/. Run code/01_download_data.R first.")
  }
  ddi_chr <- max(ddi_all_chr)
}
variables_chr <- c("YEAR", "MONTH", "MISH", "CPSID", "CPSIDP", "CPSIDV",
                   "WTFINL", "LNKFW1MWT", "EMPSTAT", "AGE", "SEX", "EDUC",
                   "SCHLCOLL", "OCC2010")
integer_chr <- setdiff(variables_chr, c("CPSID", "CPSIDP", "CPSIDV", "WTFINL",
                                        "LNKFW1MWT"))

################################################################################
###                            2. Read in chunks                             ###
################################################################################

# 1) The file is large, so it is read a million rows at a time.
reader <- ipumsr::read_ipums_micro_yield(
  ipumsr::read_ipums_ddi(ddi_chr), vars = dplyr::all_of(variables_chr),
  verbose = FALSE)
chunk_list <- list()
while (!reader$is_done()) {
  chunk_tbl <- reader$yield(1e6)
  chunk_list[[length(chunk_list) + 1L]] <- chunk_tbl |>
    haven::zap_labels() |>
    dplyr::filter(YEAR >= 2015, AGE >= 22, AGE <= 64) |>
    dplyr::mutate(dplyr::across(dplyr::all_of(integer_chr), as.integer))
}
panel_tbl <- dplyr::bind_rows(chunk_list)
rm(chunk_list, chunk_tbl)

################################################################################
###                            3. Check and write                            ###
################################################################################

# 2) Every month from January 2015 is present except October 2025.
present_ym_int <- sort(unique(panel_tbl$YEAR * 12L + panel_tbl$MONTH))
missing_ym_int <- setdiff(seq(2015L * 12L + 1L, max(present_ym_int)),
                          present_ym_int)
if (!identical(as.integer(missing_ym_int), gap_ym_int)) {
  stop("Expected every month from January 2015 except October 2025.")
}

# 3) A fixed row order, so later steps are reproducible.
panel_tbl <- dplyr::arrange(panel_tbl, YEAR, MONTH, CPSID, CPSIDP, MISH, AGE,
                            SEX)
for (year_int in unique(panel_tbl$YEAR)) {
  arrow::write_parquet(dplyr::filter(panel_tbl, YEAR == year_int),
                       file.path(path_panel,
                                 sprintf("cps_%d.parquet", year_int)))
}
message("Wrote ", nrow(panel_tbl), " person-months, 2015 to ",
        max(panel_tbl$YEAR), ".")
