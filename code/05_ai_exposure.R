# 05_ai_exposure -- mean AI exposure of employed 22-29s by sex and degree (Fact 9 table)
# Author - Ben Glasner
# research title - Ten Facts about the Job Market for Twenty-Somethings
# research question - How has the employment of Americans ages 22-29 changed since 2019, for whom, and through which labor-force margins?

rm(list = ls())
options(scipen = 999)
set.seed(42)

here::i_am("code/05_ai_exposure.R")

# Exposure = the GPT-4 beta score of the worker's occupation (Eloundou et al.
# 2024), 0 to 1, by OCC2010; see data/reference/exposure/README.md.

################################################################################
###                        1. Read scores and workers                        ###
################################################################################

source(here::here("code", "00_setup.R"))
source(here::here("code", "theme", "eig_theme.R"))

table_stem_chr <- file.path(path_tables, "fact09_ai_exposure")
score_tbl <- readr::read_csv(
  here::here("data", "reference", "exposure", "gpt4_beta_occ2010.csv"),
  col_types = "id") |>
  dplyr::rename(OCC2010 = occ2010, beta_num = gpt4_beta)
worker_tbl <- lapply(c(2019L, max(panel_years_int) - 1L, max(panel_years_int)),
                     read_panel_year,
                     columns_chr = c("YEAR", "MONTH", "AGE", "SEX", "EMPSTAT",
                                     "EDUC", "OCC2010", "WTFINL")) |>
  dplyr::bind_rows() |>
  dplyr::filter(AGE <= 29L, lf_status(EMPSTAT) == "E", WTFINL > 0) |>
  dplyr::left_join(score_tbl, by = "OCC2010", relationship = "many-to-one") |>
  dplyr::mutate(ym_int = YEAR * 12L + MONTH,
                sex_chr = dplyr::if_else(SEX == 2L, "Women", "Men"),
                degree_chr = degree_group(EDUC))
stopifnot(!anyNA(worker_tbl$degree_chr))

################################################################################
###                        2. Mean exposure by period                        ###
################################################################################

# 1) All of 2019 and the latest 12 months: weighted mean by month over workers
#    whose occupation has a score, then the mean over months.
recent_ym_int <- (max(worker_tbl$ym_int) - 11L):max(worker_tbl$ym_int)
stopifnot(all(recent_ym_int %in% worker_tbl$ym_int))
exposure_tbl <- worker_tbl |>
  dplyr::mutate(period_chr = dplyr::case_when(
    YEAR == 2019L ~ "2019", ym_int %in% recent_ym_int ~ "recent",
    TRUE ~ NA_character_)) |>
  dplyr::filter(!is.na(period_chr)) |>
  dplyr::group_by(sex_chr, degree_chr, period_chr, ym_int) |>
  dplyr::summarise(
    mean_beta = stats::weighted.mean(beta_num, WTFINL, na.rm = TRUE),
    scored_pct = 100 * sum(WTFINL[!is.na(beta_num)]) / sum(WTFINL),
    n_scored = sum(!is.na(beta_num)), .groups = "drop_last") |>
  dplyr::summarise(mean_beta = mean(mean_beta), scored_pct = mean(scored_pct),
                   n_scored = sum(n_scored), .groups = "drop") |>
  tidyr::pivot_wider(names_from = period_chr,
                     values_from = c(mean_beta, scored_pct, n_scored)) |>
  dplyr::mutate(change = mean_beta_recent - mean_beta_2019) |>
  dplyr::arrange(sex_chr, dplyr::desc(degree_chr == "BA+"))
stopifnot(all(exposure_tbl$scored_pct_2019 > 95),
          all(exposure_tbl$scored_pct_recent > 95))
readr::write_csv(exposure_tbl, paste0(table_stem_chr, ".csv"))

################################################################################
###                               3. The table                               ###
################################################################################

recent_label_chr <- paste0(
  format(ym_to_date(min(recent_ym_int)), "%b\u00a0%Y"), "\u2013 ",
  format(ym_to_date(max(recent_ym_int)), "%b\u00a0%Y"))
shown_tbl <- tibble::tibble(
  Sex = exposure_tbl$sex_chr,
  Education = sub("^<BA$", "< BA", exposure_tbl$degree_chr),
  base = sprintf("%.3f", exposure_tbl$mean_beta_2019),
  recent = sprintf("%.3f", exposure_tbl$mean_beta_recent),
  Change = sub("-", "\u2212", sprintf("%+.3f", exposure_tbl$change)))
names(shown_tbl)[3:4] <- c("2019", recent_label_chr)
exposure_gt <- gt::gt(shown_tbl) |>
  gt::tab_header(
    title = "AI exposure of employed young adults, by sex and degree",
    subtitle = paste("Mean occupational AI exposure score (0 to 1), ages",
                     "22\u201329")) |>
  gt::cols_align("left", columns = 1:2) |>
  gt::cols_align("right", columns = 3:5) |>
  gt::cols_width(1:2 ~ gt::px(140), 3:5 ~ gt::px(120)) |>
  gt::tab_source_note(paste(
    "Note: Exposure = GPT-4 beta score of the worker's occupation (Eloundou",
    "et al. 2024). Averages of monthly weighted means. Changes are from",
    "unrounded means. BA+ = bachelor's degree or higher; <\u00a0BA = less",
    "than a bachelor's degree.")) |>
  gt::tab_source_note(figure_source_chr) |>
  gt::tab_options(
    table.font.names = "Open Sans", table.font.size = gt::px(15),
    table.width = gt::px(640), heading.align = "left",
    heading.title.font.size = gt::px(20),
    heading.subtitle.font.size = gt::px(15),
    heading.border.bottom.width = gt::px(0),
    table.border.top.width = gt::px(0),
    table.border.bottom.width = gt::px(0),
    column_labels.border.top.width = gt::px(0),
    source_notes.font.size = gt::px(12)) |>
  gt::tab_style(style = gt::cell_text(font = "Source Serif 4", weight = 600),
                locations = gt::cells_title(groups = "title")) |>
  gt::tab_style(style = list(gt::cell_fill(color = col_all),
                             gt::cell_text(color = col_white, weight = 600)),
                locations = gt::cells_column_labels())
gt::gtsave(exposure_gt, paste0(table_stem_chr, ".png"), vwidth = 680,
           zoom = 2, expand = 8)
message("Wrote fact09_ai_exposure.csv and .png.")
