# 01_download_data -- requests the IPUMS CPS extract through the API and downloads it
# Author - Ben Glasner
# research title - Ten Facts about the Job Market for Twenty-Somethings
# research question - How has the employment of Americans ages 22-29 changed since 2019, for whom, and through which labor-force margins?

rm(list = ls())
options(scipen = 999)
set.seed(42)

here::i_am("code/01_download_data.R")

# Needs a free IPUMS CPS account and an API key in the IPUMS_API_KEY
# environment variable (https://account.ipums.org/api_keys).

################################################################################
###                          1. Define the extract                           ###
################################################################################

library(ipumsr)
source(here::here("code", "00_setup.R"))

if (!nzchar(Sys.getenv("IPUMS_API_KEY"))) {
  stop("IPUMS_API_KEY is not set.", call. = FALSE)
}

# 1) The basic monthly samples, January 2015 to November 2026 (no October
#    2025), and the 14 variables the scripts use.
samples_tbl <- readr::read_csv(here::here("code", "ipums_samples.csv"),
                               col_types = "cii")
variables_chr <- c("YEAR", "MONTH", "MISH", "CPSID", "CPSIDP", "CPSIDV",
                   "WTFINL", "LNKFW1MWT", "EMPSTAT", "AGE", "SEX", "EDUC",
                   "SCHLCOLL", "OCC2010")
extract_definition <- ipumsr::define_extract_micro(
  collection = "cps",
  description = "Ten Facts about the Job Market for Twenty-Somethings",
  samples = samples_tbl$sample, variables = variables_chr,
  data_format = "fixed_width", data_structure = "rectangular",
  rectangular_on = "P")

################################################################################
###                       2. Submit, wait and download                       ###
################################################################################

# 2) IPUMS can take an hour or more to prepare the file.
extract_submitted <- ipumsr::submit_extract(extract_definition)
message("Submitted extract ", extract_submitted$number, "; waiting.")
extract_ready <- ipumsr::wait_for_extract(extract_submitted,
                                          timeout_seconds = 6L * 3600L)
files_chr <- ipumsr::download_extract(extract_ready, download_dir = path_raw)
message("Downloaded: ", paste(basename(files_chr), collapse = ", "))
