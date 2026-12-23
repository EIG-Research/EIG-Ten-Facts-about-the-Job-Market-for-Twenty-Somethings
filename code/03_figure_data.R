# 03_figure_data -- computes the numbers behind every figure except Fact 7
# Author - Ben Glasner
# research title - Ten Facts about the Job Market for Twenty-Somethings
# research question - How has the employment of Americans ages 22-29 changed since 2019, for whom, and through which labor-force margins?

rm(list = ls())
options(scipen = 999)
set.seed(42)

here::i_am("code/03_figure_data.R")

# Writes output/tables/figure_data.xlsx: a README sheet (titles and notes), a
# run_info sheet, and one sheet per figure.
# Sample: civilians with a positive WTFINL. Rates are weighted by WTFINL,
# computed by month and then averaged over months. Lines are 12-month trailing
# means; a window that spans October 2025 (not collected) has 11 months.

################################################################################
###                               1. Settings                                ###
################################################################################

source(here::here("code", "00_setup.R"))

workbook_chr <- file.path(path_tables, "figure_data.xlsx")
line_start_ym_int <- 2016L * 12L + 1L
base_ym_int <- 2019L * 12L + 12L        # the window that is calendar 2019
jan_2026_ym_int <- 2026L * 12L + 1L     # base of Fact 10's second figure
tol_num <- 1e-9
period_levels_chr <- c("2019", "Latest 12 months")
stopifnot(identical(panel_years_int, 2015L:max(panel_years_int)))

################################################################################
###                             2. Monthly cells                             ###
################################################################################

# 1) Weighted and unweighted counts by month, single year of age, sex, degree,
#    status and enrollment. Everything below sums these cells.
cell_list <- list()
for (year_int in panel_years_int) {
  cell_list[[as.character(year_int)]] <- read_panel_year(
    year_int, c("YEAR", "MONTH", "AGE", "SEX", "EMPSTAT", "EDUC", "SCHLCOLL",
                "WTFINL")) |>
    dplyr::mutate(ym_int = YEAR * 12L + MONTH, age_int = AGE,
                  sex_chr = dplyr::if_else(SEX == 2L, "Women", "Men"),
                  degree_chr = dplyr::coalesce(degree_group(EDUC),
                                               "Unclassified"),
                  status_chr = lf_status(EMPSTAT),
                  enrolled_flag = SCHLCOLL %in% enrolled_codes_int) |>
    dplyr::filter(!is.na(status_chr), !is.na(WTFINL), WTFINL > 0) |>
    dplyr::group_by(ym_int, age_int, sex_chr, degree_chr, status_chr,
                    enrolled_flag) |>
    dplyr::summarise(w_num = sum(WTFINL), n_int = dplyr::n(),
                     .groups = "drop")
}
cell_tbl <- dplyr::bind_rows(cell_list)
young_tbl <- dplyr::filter(cell_tbl, age_int <= 29L)
present_ym_int <- sort(unique(cell_tbl$ym_int))
latest_ym_int <- max(present_ym_int)
latest_chr <- format(ym_to_date(latest_ym_int), "%B %Y")

################################################################################
###                3. Line figures (Facts 1, 2, 3, 5 and 10)                 ###
################################################################################

# 2) One row per series and cell. "All" keeps people whose degree is
#    unclassified; the degree series do not.
series_cell_tbl <- dplyr::bind_rows(
  dplyr::mutate(young_tbl, series_chr = "All"),
  cell_tbl |>
    dplyr::filter(age_int >= 30L) |>
    dplyr::mutate(series_chr = paste("All", cut(
      age_int, c(29L, 39L, 49L, 59L, 64L),
      labels = c("30-39", "40-49", "50-59", "60-64")))),
  young_tbl |>
    dplyr::filter(degree_chr != "Unclassified") |>
    dplyr::mutate(series_chr = degree_chr),
  young_tbl |>
    dplyr::filter(degree_chr != "Unclassified") |>
    dplyr::mutate(series_chr = paste(degree_chr, sex_chr)),
  young_tbl |>
    dplyr::mutate(series_chr = as.character(cut(
      age_int, c(21L, 23L, 25L, 27L, 29L),
      labels = c("22-23", "24-25", "26-27", "28-29")))),
  cell_tbl |>
    dplyr::filter(sex_chr == "Women", age_int <= 54L) |>
    dplyr::mutate(series_chr = dplyr::if_else(age_int <= 29L, "Women 22-29",
                                              "Women 30-54")))

# 3) Monthly rates, percent of the group's population: the employment rate,
#    or for the two women's series (Fact 5) the labor force participation rate.
monthly_tbl <- series_cell_tbl |>
  dplyr::mutate(counted_flag = status_chr == "E" |
                  (startsWith(series_chr, "Women ") & status_chr == "U")) |>
  dplyr::group_by(series_chr, ym_int) |>
  dplyr::summarise(monthly_pct = 100 * sum(w_num[counted_flag]) / sum(w_num),
                   n_month_int = sum(n_int), .groups = "drop")

# 4) 12-month trailing means, and their index to the 2019 mean.
line_tbl <- tidyr::expand_grid(
  end_ym_int = present_ym_int[present_ym_int >= line_start_ym_int],
  offset_int = 0L:11L) |>
  dplyr::mutate(ym_int = end_ym_int - offset_int) |>
  dplyr::inner_join(monthly_tbl, by = "ym_int",
                    relationship = "many-to-many") |>
  dplyr::group_by(series_chr, end_ym_int) |>
  dplyr::summarise(trailing_pct = mean(monthly_pct),
                   window_months_int = dplyr::n(),
                   n_window_int = sum(n_month_int), .groups = "drop") |>
  dplyr::rename(ym_int = end_ym_int) |>
  dplyr::inner_join(monthly_tbl, by = c("series_chr", "ym_int"),
                    relationship = "one-to-one",
                    unmatched = c("error", "drop")) |>
  dplyr::group_by(series_chr) |>
  dplyr::mutate(
    base_2019_pct = trailing_pct[ym_int == base_ym_int],
    index_2019_100 = 100 * trailing_pct / base_2019_pct,
    base_2026_01_pct = trailing_pct[ym_int == jan_2026_ym_int],
    index_2026_01_100 = 100 * trailing_pct / base_2026_01_pct) |>
  dplyr::ungroup() |>
  dplyr::mutate(date = ym_to_date(ym_int))
expected_months_int <- dplyr::if_else(
  line_tbl$ym_int >= gap_ym_int & line_tbl$ym_int <= gap_ym_int + 11L, 11L,
  12L)
stopifnot(all(line_tbl$window_months_int == expected_months_int),
          dplyr::n_distinct(line_tbl$series_chr) == 17L)

line_cols_chr <- c("series_chr", "date", "ym_int", "monthly_pct",
                   "trailing_pct", "base_2019_pct", "index_2019_100",
                   "window_months_int", "n_month_int", "n_window_int")
# Purpose: the rows of the named series, in that order.
pick_series <- function(series_wanted_chr) {
  line_tbl |>
    dplyr::filter(series_chr %in% series_wanted_chr) |>
    dplyr::arrange(match(series_chr, series_wanted_chr), ym_int) |>
    dplyr::select(dplyr::all_of(line_cols_chr))
}
pair_levels_chr <- c("22-23", "24-25", "26-27", "28-29")
fact01_tbl <- pick_series(c("All", "All 30-39", "All 40-49", "All 50-59",
                            "All 60-64"))
fact02_tbl <- pick_series(c("All", "BA+", "<BA"))
fact03_tbl <- pick_series(c("BA+ Women", "BA+ Men", "<BA Women", "<BA Men"))
fact05_tbl <- pick_series(c("Women 22-29", "Women 30-54"))
fact10a_tbl <- pick_series(pair_levels_chr)
fact10b_tbl <- line_tbl |>
  dplyr::filter(series_chr %in% pair_levels_chr,
                ym_int >= jan_2026_ym_int) |>
  dplyr::arrange(match(series_chr, pair_levels_chr), ym_int) |>
  dplyr::select(series_chr, date, ym_int, monthly_pct, trailing_pct,
                base_2026_01_pct, index_2026_01_100, window_months_int,
                n_month_int, n_window_int)

################################################################################
###                 4. Two-period figures (Facts 4, 6 and 8)                 ###
################################################################################

# 5) Latest 12 months = the collected months among the 12 ending at the latest
#    month. 2019 = the same calendar months of 2019, so seasonal swings cannot
#    create a change. Each value is the mean of the monthly rates.
recent_ym_int <- present_ym_int[present_ym_int > latest_ym_int - 12L]
window_tbl <- dplyr::bind_rows(
  tibble::tibble(ym_int = recent_ym_int, period_chr = period_levels_chr[2L]),
  tibble::tibble(ym_int = 2019L * 12L + (recent_ym_int - 1L) %% 12L + 1L,
                 period_chr = period_levels_chr[1L]))

# 6) Monthly shares by age group, sex and degree.
group_month_tbl <- cell_tbl |>
  dplyr::filter(age_int <= 54L, degree_chr != "Unclassified") |>
  dplyr::mutate(age_chr = dplyr::if_else(age_int <= 29L, "22-29",
                                         "30-54")) |>
  dplyr::inner_join(window_tbl, by = "ym_int",
                    relationship = "many-to-one") |>
  dplyr::group_by(age_chr, sex_chr, degree_chr, period_chr, ym_int) |>
  dplyr::summarise(
    employed_pct = 100 * sum(w_num[status_chr == "E"]) / sum(w_num),
    unemployed_pct = 100 * sum(w_num[status_chr == "U"]) / sum(w_num),
    nilf_pct = 100 * sum(w_num[status_chr == "N"]) / sum(w_num),
    enrolled_working_pct = 100 * sum(w_num[status_chr == "E" &
                                             enrolled_flag]) /
      sum(w_num[status_chr == "E"]),
    enrolled_not_working_pct = 100 * sum(w_num[status_chr != "E" &
                                                 enrolled_flag]) /
      sum(w_num[status_chr != "E"]),
    enrolled_all_pct = 100 * sum(w_num[enrolled_flag]) / sum(w_num),
    n_int = sum(n_int), .groups = "drop")

# 7) Fact 4: the employment rate, both ages.
period_tbl <- group_month_tbl |>
  dplyr::group_by(sex_chr, degree_chr, age_chr, period_chr) |>
  dplyr::summarise(dplyr::across(dplyr::ends_with("_pct"), mean),
                   months_int = dplyr::n(), n_person_months_int = sum(n_int),
                   .groups = "drop")
stopifnot(nrow(period_tbl) == 16L,
          all(period_tbl$months_int == length(recent_ym_int)))
fact04_tbl <- dplyr::select(period_tbl, sex_chr, degree_chr, age_chr,
                            period_chr, employed_pct, months_int,
                            n_person_months_int)

# 8) Fact 6: employed + unemployed + not in the labor force = 100, so the
#    change in the employment rate is minus the changes in the other two.
change_tbl <- period_tbl |>
  dplyr::filter(age_chr == "22-29") |>
  dplyr::mutate(period_chr = dplyr::if_else(period_chr == "2019", "base",
                                            "recent")) |>
  dplyr::select(sex_chr, degree_chr, period_chr, dplyr::ends_with("_pct"),
                n_person_months_int) |>
  tidyr::pivot_wider(names_from = period_chr,
                     values_from = c(dplyr::ends_with("_pct"),
                                     n_person_months_int))
fact06_tbl <- change_tbl |>
  dplyr::transmute(
    sex_chr, degree_chr,
    employed_pct_base, employed_pct_recent,
    unemployed_pct_base, unemployed_pct_recent,
    nilf_pct_base, nilf_pct_recent,
    net_change_pp = employed_pct_recent - employed_pct_base,
    unemployed_contribution_pp = unemployed_pct_base - unemployed_pct_recent,
    nilf_contribution_pp = nilf_pct_base - nilf_pct_recent,
    n_person_months_int_base, n_person_months_int_recent)
stopifnot(max(abs(fact06_tbl$unemployed_contribution_pp +
                    fact06_tbl$nilf_contribution_pp -
                    fact06_tbl$net_change_pp)) < tol_num)

# 9) Fact 8: the share enrolled in school among people working, not working,
#    and all.
fact08_tbl <- dplyr::bind_rows(
  dplyr::transmute(change_tbl, sex_chr, degree_chr, work_chr = "Working",
                   enrolled_base_pct = enrolled_working_pct_base,
                   enrolled_recent_pct = enrolled_working_pct_recent),
  dplyr::transmute(change_tbl, sex_chr, degree_chr, work_chr = "Not working",
                   enrolled_base_pct = enrolled_not_working_pct_base,
                   enrolled_recent_pct = enrolled_not_working_pct_recent),
  dplyr::transmute(change_tbl, sex_chr, degree_chr, work_chr = "All",
                   enrolled_base_pct = enrolled_all_pct_base,
                   enrolled_recent_pct = enrolled_all_pct_recent)) |>
  dplyr::mutate(enrolled_change_pp = enrolled_recent_pct - enrolled_base_pct)

# 10) 90 percent intervals for Fact 8's changes: Poisson(1) weights per
#     household (CPSID), one draw per replicate shared by every month and
#     group, 5th to 95th percentile. They cover repeat interviews and the 2019
#     sample, not PSU clustering or ratio estimation (IPUMS has no design
#     identifiers).
fact08_reps_int <- 500L
fact08_window_tbl <- dplyr::bind_rows(
  tibble::tibble(ym_int = recent_ym_int, period_chr = "recent"),
  tibble::tibble(ym_int = 2019L * 12L + (recent_ym_int - 1L) %% 12L + 1L,
                 period_chr = "base"))
person_list <- list()
for (year_int in unique((fact08_window_tbl$ym_int - 1L) %/% 12L)) {
  person_list[[as.character(year_int)]] <- read_panel_year(
    year_int, c("YEAR", "MONTH", "AGE", "SEX", "EMPSTAT", "EDUC", "SCHLCOLL",
                "CPSID", "WTFINL")) |>
    dplyr::mutate(ym_int = YEAR * 12L + MONTH,
                  sex_chr = dplyr::if_else(SEX == 2L, "Women", "Men"),
                  degree_chr = degree_group(EDUC),
                  status_chr = lf_status(EMPSTAT),
                  employed_flag = status_chr == "E",
                  enrolled_flag = SCHLCOLL %in% enrolled_codes_int) |>
    dplyr::filter(AGE >= 22L, AGE <= 29L, !is.na(status_chr),
                  !is.na(degree_chr), !is.na(WTFINL), WTFINL > 0) |>
    dplyr::inner_join(fact08_window_tbl, by = "ym_int",
                      relationship = "many-to-one")
}
person_tbl <- dplyr::bind_rows(person_list)
if (anyNA(person_tbl$CPSID) || any(person_tbl$CPSID == 0)) {
  stop("Fact 8 intervals: a record has no household id (CPSID).")
}
household_id_num <- sort(unique(person_tbl$CPSID))
household_int <- match(person_tbl$CPSID, household_id_num)
boot_cell_tbl <- person_tbl |>
  dplyr::distinct(sex_chr, degree_chr, period_chr, ym_int) |>
  dplyr::arrange(sex_chr, degree_chr, period_chr, ym_int)
boot_cell_int <- match(
  with(person_tbl, paste(sex_chr, degree_chr, ym_int)),
  with(boot_cell_tbl, paste(sex_chr, degree_chr, ym_int)))
# Columns: working, not working, then the same two for the enrolled only.
boot_flag_mat <- with(person_tbl, cbind(
  employed_flag, !employed_flag, employed_flag & enrolled_flag,
  !employed_flag & enrolled_flag))
# Replicate 0 uses the survey weights as they are (the check below).
boot_change_list <- vector("list", fact08_reps_int + 1L)
for (rep_int in 0L:fact08_reps_int) {
  multiplier_num <- if (rep_int == 0L) {
    rep(1, length(household_id_num))
  } else {
    stats::rpois(length(household_id_num), 1)
  }
  sum_mat <- rowsum(
    boot_flag_mat * person_tbl$WTFINL * multiplier_num[household_int],
    boot_cell_int, reorder = TRUE)
  share_mat <- 100 * cbind(
    "Working" = sum_mat[, 3L] / sum_mat[, 1L],
    "Not working" = sum_mat[, 4L] / sum_mat[, 2L],
    "All" = (sum_mat[, 3L] + sum_mat[, 4L]) /
      (sum_mat[, 1L] + sum_mat[, 2L]))
  boot_change_list[[rep_int + 1L]] <- dplyr::bind_cols(
    boot_cell_tbl, tibble::as_tibble(share_mat)) |>
    tidyr::pivot_longer(c("Working", "Not working", "All"),
                        names_to = "work_chr", values_to = "share_pct") |>
    dplyr::group_by(sex_chr, degree_chr, work_chr) |>
    dplyr::summarise(
      boot_change_pp = mean(share_pct[period_chr == "recent"]) -
        mean(share_pct[period_chr == "base"]), .groups = "drop") |>
    dplyr::mutate(rep_int = rep_int)
}
fact08_ci_tbl <- dplyr::bind_rows(boot_change_list) |>
  dplyr::group_by(sex_chr, degree_chr, work_chr) |>
  dplyr::summarise(
    boot_point_pp = boot_change_pp[rep_int == 0L],
    change_ci90_low_pp = stats::quantile(boot_change_pp[rep_int > 0L], 0.05,
                                         names = FALSE),
    change_ci90_high_pp = stats::quantile(boot_change_pp[rep_int > 0L], 0.95,
                                          names = FALSE),
    ci_replicates_int = sum(rep_int > 0L), .groups = "drop")
fact08_tbl <- dplyr::inner_join(
  fact08_tbl, fact08_ci_tbl, by = c("sex_chr", "degree_chr", "work_chr"),
  relationship = "one-to-one", unmatched = "error")
stopifnot(nrow(fact08_tbl) == 12L,
          max(abs(fact08_tbl$boot_point_pp -
                    fact08_tbl$enrolled_change_pp)) < tol_num)
fact08_tbl <- dplyr::select(fact08_tbl, -boot_point_pp)

################################################################################
###                           5. Titles and notes                            ###
################################################################################

# 11) The figure script reads the titles and on-image notes from here.
index_note_chr <- paste0(
  "Note: 12-month trailing averages of monthly rates; each group's 2019 ",
  "= 100. Shaded: NBER recession.")
readme_tbl <- tibble::tribble(
  ~sheet_chr, ~title_chr, ~note_chr, ~definition_chr,
  "fact01", "Only 20-somethings' employment rate sits below the 2019 level",
  paste(index_note_chr, "BA+ = bachelor's degree or higher."),
  "Employment rate (employed / civilian population) by age group.",
  "fact02", "Employment by degree",
  paste(index_note_chr, "BA+ = bachelor's degree or higher."),
  "Employment rate, ages 22-29, by degree.",
  "fact03", "Employment by degree and sex",
  paste(index_note_chr, "BA+ = bachelor's degree or higher."),
  "Employment rate, ages 22-29, by sex and degree.",
  "fact04",
  "Employment rates, 2019 vs. the latest 12 months, younger vs. older",
  paste0("Note: Means of monthly rates; latest 12 months end ", latest_chr,
         ". BA+ = bachelor's degree or higher; < BA = less than a bachelor's ",
         "degree. Each panel's y-axis spans the same number of points, at a ",
         "different level."),
  "Employment rate by sex, degree and age group, two periods.",
  "fact05", "Share of women in the labor force by age", index_note_chr,
  "Labor force participation rate of women, all degrees.",
  "fact06", "Why young adults' employment changed, by degree and sex",
  paste0("Note: Each arrow is a status's effect on the employment rate (minus ",
         "the change in its share), starting where the one above ended; parts ",
         "may not sum due to rounding. Latest 12 months end ", latest_chr,
         "."),
  paste("Ages 22-29. Contribution = minus the change in the status's share of",
        "the population; unemployed is a share of the population, not the",
        "unemployment rate."),
  "fact08", "Share of young adults in school, working and not working",
  paste0("Note: Open dot = same months of 2019 (0); filled dot = change by ",
         "the latest 12 months, ending ", latest_chr, ". Enrolled = in high ",
         "school or college last week. Not working = unemployed or not in the ",
         "labor force. Lines = 90% confidence intervals."),
  paste("Ages 22-29. Share enrolled in school, by sex, degree and work",
        "status. Intervals: 5th to 95th percentile of", fact08_reps_int,
        "household bootstrap replicates."),
  "fact10a", "Employment rate by age pair within 22-29 since 2016",
  paste0("Note: 11- or 12-month rolling averages of monthly rates; each ",
         "group's 2019 = 100. Shaded: NBER recession. All education levels."),
  "Employment rate by two-year age group, indexed to 2019.",
  "fact10b", "Employment rate by age pair within 22-29 in 2026",
  paste0("Note: 11- or 12-month rolling averages of monthly rates (January ",
         "2026 window: February 2025 to January 2026, no October 2025). All ",
         "education levels."),
  "Employment rate by two-year age group, indexed to January 2026.")
run_info_tbl <- tibble::tribble(
  ~item_chr, ~value_chr,
  "source", "IPUMS CPS basic monthly files, weight WTFINL",
  "latest_month", format(ym_to_date(latest_ym_int), "%Y-%m"),
  "latest_12_months", paste(format(ym_to_date(range(recent_ym_int)), "%Y-%m"),
                            collapse = " to "))

################################################################################
###                          6. Write the workbook                           ###
################################################################################

sheet_list <- list(README = readme_tbl, run_info = run_info_tbl,
                   fact01 = fact01_tbl, fact02 = fact02_tbl,
                   fact03 = fact03_tbl, fact04 = fact04_tbl,
                   fact05 = fact05_tbl, fact06 = fact06_tbl,
                   fact08 = fact08_tbl, fact10a = fact10a_tbl,
                   fact10b = fact10b_tbl)
openxlsx2::write_xlsx(lapply(sheet_list, as.data.frame), workbook_chr,
                      overwrite = TRUE,
                      creator = "Economic Innovation Group")
message("Wrote ", basename(workbook_chr), "; latest month ", latest_chr, ".")
