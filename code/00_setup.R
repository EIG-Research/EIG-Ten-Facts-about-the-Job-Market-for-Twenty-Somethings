# 00_setup -- paths and shared definitions (sourced by the other scripts)
# Author - Ben Glasner
# research title - Ten Facts about the Job Market for Twenty-Somethings
# research question - How has the employment of Americans ages 22-29 changed since 2019, for whom, and through which labor-force margins?

# Sourced, so it does not clear its caller's objects. It reads no data.

################################################################################
###                          1. Packages and paths                           ###
################################################################################

library(dplyr)
library(tidyr)
library(tibble)

path_raw <- here::here("data", "raw", "cps")
path_panel <- here::here("data", "processed")
path_tables <- here::here("output", "tables")
path_figures <- here::here("output", "figures")
for (path_chr in c(path_raw, path_panel, path_tables, path_figures)) {
  dir.create(path_chr, showWarnings = FALSE, recursive = TRUE)
}

################################################################################
###                          2. Shared definitions                           ###
################################################################################

# 1) Months are counted as year * 12 + month. October 2025 was not collected
#    (federal shutdown): it is a gap, never interpolated.
gap_ym_int <- 2025L * 12L + 10L

# Purpose: the first day of a month, from its index.
ym_to_date <- function(ym_int) {
  as.Date(sprintf("%d-%02d-01", (ym_int - 1L) %/% 12L,
                  (ym_int - 1L) %% 12L + 1L))
}

# 2) Labor-force status from EMPSTAT. The armed forces (1) and not-in-universe
#    (0) are NA, so a non-missing status means civilian.
# Purpose: E (employed), U (unemployed), N (not in the labor force) or NA.
lf_status <- function(empstat_int) {
  dplyr::case_when(empstat_int %in% c(10L, 12L) ~ "E",
                   empstat_int %in% 20L:22L ~ "U",
                   empstat_int %in% 30L:36L ~ "N",
                   TRUE ~ NA_character_)
}

# 3) Degree from EDUC: 111 is a bachelor's degree, 123 to 125 are graduate
#    degrees. An unlisted code is NA, never folded into "<BA".
# Purpose: "BA+", "<BA" or NA.
degree_group <- function(educ_int) {
  dplyr::case_when(
    educ_int %in% c(111L, 123L, 124L, 125L) ~ "BA+",
    educ_int %in% c(2L, 10L, 20L, 30L, 40L, 50L, 60L, 71L, 73L, 81L, 91L,
                    92L) ~ "<BA",
    TRUE ~ NA_character_)
}

# 4) Enrolled in school: SCHLCOLL 1 to 4 (high school or college, full or part
#    time).
enrolled_codes_int <- 1L:4L

# Purpose: one year of the panel, without value labels.
read_panel_year <- function(year_int, columns_chr) {
  arrow::read_parquet(file.path(path_panel, sprintf("cps_%d.parquet",
                                                    year_int)),
                      col_select = dplyr::all_of(columns_chr))
}

# 5) The years present in the panel.
panel_years_int <- sort(as.integer(sub(
  "^cps_([0-9]{4})\\.parquet$", "\\1",
  list.files(path_panel, pattern = "^cps_[0-9]{4}\\.parquet$"))))
