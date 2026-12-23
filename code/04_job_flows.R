# 04_job_flows -- monthly rates of leaving and finding work, by age, sex and degree (Fact 7)
# Author - Ben Glasner
# research title - Ten Facts about the Job Market for Twenty-Somethings
# research question - How has the employment of Americans ages 22-29 changed since 2019, for whom, and through which labor-force margins?

rm(list = ls())
options(scipen = 999)
set.seed(42)

here::i_am("code/04_job_flows.R")

# Links people from one month to the next and compares the latest 12 months
# with the same months of 2019, ages 22-29 and 30-39.
# Leaving work = share of workers not working the next month.
# Finding work = share of people not working who work the next month, mixing
#   the unemployed and those outside the labor force in the proportions the
#   transition rates imply in steady state.
# Weights: LNKFW1MWT for links, WTFINL for the employment rate. Intervals: 5th
# to 95th percentile of household bootstrap replicates (Poisson weights).

################################################################################
###                                1. Windows                                ###
################################################################################

source(here::here("code", "00_setup.R"))

n_rep_int <- 500L
state_chr <- c("E", "U", "N")
link_mish_int <- c(1L, 2L, 3L, 5L, 6L, 7L)  # interviewed again next month

# 1) Employment rate: the collected months among the latest 12, and the same
#    months of 2019. Links start in a month whose next month was collected.
latest_year_int <- max(panel_years_int)
present_ym_int <- sort(unique(unlist(lapply(
  c(latest_year_int - 1L, latest_year_int), function(year_int) {
    month_tbl <- read_panel_year(year_int, c("YEAR", "MONTH"))
    unique(month_tbl$YEAR * 12L + month_tbl$MONTH)
  }))))
recent_ym_int <- present_ym_int[present_ym_int > max(present_ym_int) - 12L]
recent_origin_ym_int <- recent_ym_int[(recent_ym_int + 1L) %in% recent_ym_int]
# Purpose: the same calendar month in 2019.
month_in_2019 <- function(ym_int) 2019L * 12L + (ym_int - 1L) %% 12L + 1L
base_ym_int <- month_in_2019(recent_ym_int)
base_origin_ym_int <- month_in_2019(recent_origin_ym_int)
# The bootstrap also draws households first seen in the months before the 2019
# destination months, so its replicates match the published intervals.
extra_origin_ym_int <- month_in_2019(recent_origin_ym_int + 1L) - 1L
origin_ym_int <- sort(unique(c(recent_origin_ym_int, base_origin_ym_int,
                               extra_origin_ym_int)))
read_ym_int <- sort(unique(c(recent_ym_int, base_ym_int, origin_ym_int,
                             origin_ym_int + 1L)))

################################################################################
###                             2. Read and link                             ###
################################################################################

# 2) Ages up to 41, because a 39-year-old can turn 40 or 41 by the next record.
panel_tbl <- lapply(unique((read_ym_int - 1L) %/% 12L), function(year_int) {
  read_panel_year(year_int, c("YEAR", "MONTH", "MISH", "CPSID", "CPSIDP",
                              "CPSIDV", "WTFINL", "LNKFW1MWT", "EMPSTAT",
                              "AGE", "SEX", "EDUC"))
}) |>
  dplyr::bind_rows() |>
  dplyr::mutate(ym_int = YEAR * 12L + MONTH) |>
  dplyr::filter(ym_int %in% read_ym_int, AGE <= 41L) |>
  dplyr::arrange(ym_int, CPSID, CPSIDP, MISH, AGE, SEX) |>
  dplyr::mutate(
    status_int = match(lf_status(EMPSTAT), state_chr),
    degree_chr = degree_group(EDUC),
    sex_chr = dplyr::if_else(SEX == 2L, "Women", "Men"),
    age_chr = dplyr::case_when(AGE <= 29L ~ "22-29", AGE <= 39L ~ "30-39",
                               TRUE ~ NA_character_),
    group_chr = paste0(sex_chr, ", ", degree_chr),
    # A household without an id is its own cluster.
    household_chr = dplyr::if_else(
      is.na(CPSID) | CPSID == 0, paste0("row", dplyr::row_number()),
      format(CPSID, scientific = FALSE, trim = TRUE)),
    universe_flag = !is.na(status_int) & !is.na(age_chr) &
      !is.na(degree_chr) & !is.na(WTFINL) & WTFINL > 0)

# 3) Link on CPSIDV (the IPUMS person id validated on age, sex and race) to
#    the next calendar month. A link needs the next rotation group, a civilian
#    status and a positive link weight.
destination_tbl <- panel_tbl |>
  dplyr::filter(!is.na(CPSIDV), CPSIDV != 0) |>
  dplyr::transmute(CPSIDV, ym_int = ym_int - 1L, dest_mish_int = MISH,
                   dest_status_int = status_int)
link_tbl <- panel_tbl |>
  dplyr::filter(universe_flag, ym_int %in% origin_ym_int,
                MISH %in% link_mish_int, !is.na(CPSIDV), CPSIDV != 0) |>
  dplyr::inner_join(destination_tbl, by = c("CPSIDV", "ym_int"),
                    relationship = "one-to-one") |>
  dplyr::filter(dest_mish_int == MISH + 1L, !is.na(dest_status_int),
                !is.na(LNKFW1MWT), LNKFW1MWT > 0)

################################################################################
###                              3. Rows to sum                              ###
################################################################################

# 4) The employment rate uses the rotation groups that can start a link.
stock_all_tbl <- dplyr::filter(panel_tbl, universe_flag,
                               ym_int %in% c(recent_ym_int, base_ym_int))
stock_tbl <- dplyr::filter(stock_all_tbl, MISH %in% link_mish_int)
flow_tbl <- dplyr::filter(link_tbl, ym_int %in% c(recent_origin_ym_int,
                                                  base_origin_ym_int))

# Purpose: stack the pooled group on the four sex x degree groups, and number
#   the cells (group x age x month).
add_cells <- function(row_tbl) {
  dplyr::bind_rows(dplyr::mutate(row_tbl, group_chr = "All"), row_tbl) |>
    dplyr::mutate(
      period_chr = dplyr::if_else(ym_int >= min(recent_ym_int), "recent",
                                  "base"),
      cell_chr = paste(group_chr, age_chr, period_chr, ym_int, sep = "|"),
      cell_int = match(cell_chr, sort(unique(cell_chr))))
}
stock_tbl <- add_cells(stock_tbl)
flow_tbl <- add_cells(flow_tbl)
stock_cell_chr <- sort(unique(stock_tbl$cell_chr))
flow_cell_chr <- sort(unique(flow_tbl$cell_chr))
household_chr <- sort(unique(c(stock_all_tbl$household_chr,
                               link_tbl$household_chr)))
stock_household_int <- match(stock_tbl$household_chr, household_chr)
flow_household_int <- match(flow_tbl$household_chr, household_chr)
stock_sum_int <- (stock_tbl$cell_int - 1L) * 2L + 1L +
  as.integer(stock_tbl$status_int == 1L)
flow_sum_int <- (flow_tbl$cell_int - 1L) * 9L +
  (flow_tbl$status_int - 1L) * 3L + flow_tbl$dest_status_int

################################################################################
###                    4. The estimator and the bootstrap                    ###
################################################################################

# Purpose: sums of weights by integer id, with zeros for empty ids.
sum_by_id <- function(w_num, id_int, n_int) {
  sum_mat <- rowsum(w_num, id_int)
  out_num <- numeric(n_int)
  out_num[as.integer(rownames(sum_mat))] <- sum_mat[, 1L]
  out_num
}
# Purpose: the mean over months of each group x age x period, by column.
mean_over_months <- function(month_mat, cell_chr) {
  spec_chr <- sub("\\|[0-9]+$", "", cell_chr)
  t(rowsum(t(month_mat), spec_chr) / as.vector(table(spec_chr)))
}
# Purpose: employment, leaving and finding rates for one set of weights
#   (the point estimate and every replicate use this one function).
estimate_rates <- function(stock_w_num, flow_w_num) {
  stock_mat <- matrix(sum_by_id(stock_w_num, stock_sum_int,
                                2L * length(stock_cell_chr)), nrow = 2L)
  employed_mat <- mean_over_months(
    stock_mat[2L, , drop = FALSE] / colSums(stock_mat), stock_cell_chr)
  # Rows of flow_mat: destination within origin (EE, EU, EN, UE, ...).
  flow_mat <- matrix(sum_by_id(flow_w_num, flow_sum_int,
                               9L * length(flow_cell_chr)), nrow = 9L)
  origin_mat <- rowsum(flow_mat, rep(1:3, each = 3L))[rep(1:3, each = 3L), ]
  prob_mat <- mean_over_months(flow_mat / origin_mat, flow_cell_chr)
  rate_mat <- apply(prob_mat, 2L, function(p_num) {
    p_mat <- matrix(p_num, nrow = 3L, byrow = TRUE)
    # Steady state of the three-state chain.
    a_mat <- t(p_mat) - diag(3L)
    a_mat[3L, ] <- 1
    pi_num <- solve(a_mat, c(0, 0, 1))
    c(leaving = p_mat[1L, 2L] + p_mat[1L, 3L],
      finding = (pi_num[2L] * p_mat[2L, 1L] + pi_num[3L] * p_mat[3L, 1L]) /
        (pi_num[2L] + pi_num[3L]))
  })
  stopifnot(identical(colnames(employed_mat), colnames(rate_mat)))
  out_mat <- 100 * rbind(employment = employed_mat[1L, ], rate_mat)
  stats::setNames(as.vector(out_mat),
                  paste(rep(colnames(out_mat), each = 3L),
                        rownames(out_mat), sep = "|"))
}

point_num <- estimate_rates(stock_tbl$WTFINL, flow_tbl$LNKFW1MWT)
stopifnot(!anyNA(point_num), length(point_num) == 60L)
rep_mat <- matrix(NA_real_, length(point_num), n_rep_int)
for (rep_int in seq_len(n_rep_int)) {
  draw_num <- stats::rpois(length(household_chr), 1)
  rep_mat[, rep_int] <- estimate_rates(
    stock_tbl$WTFINL * draw_num[stock_household_int],
    flow_tbl$LNKFW1MWT * draw_num[flow_household_int])
  if (rep_int %% 100L == 0L) message("Bootstrap: ", rep_int, " replicates.")
}

################################################################################
###                     5. Percent changes and intervals                     ###
################################################################################

draw_mat <- cbind(point_num, rep_mat)
name_tbl <- tibble::tibble(name_chr = names(point_num)) |>
  tidyr::separate(name_chr, c("group_chr", "age_chr", "period_chr",
                              "measure_chr"), sep = "\\|")
base_flag <- name_tbl$period_chr == "base"
recent_flag <- name_tbl$period_chr == "recent"
key_tbl <- dplyr::select(name_tbl[base_flag, ], group_chr, age_chr,
                         measure_chr)
stopifnot(identical(key_tbl, dplyr::select(name_tbl[recent_flag, ], group_chr,
                                           age_chr, measure_chr)))
change_mat <- 100 * (draw_mat[recent_flag, ] / draw_mat[base_flag, ] - 1)
result_tbl <- key_tbl |>
  dplyr::mutate(
    rate_2019_pct = draw_mat[base_flag, 1L],
    rate_recent_pct = draw_mat[recent_flag, 1L],
    pct_change = change_mat[, 1L],
    ci_low = apply(change_mat[, -1L], 1L, stats::quantile, probs = 0.05,
                   names = FALSE),
    ci_high = apply(change_mat[, -1L], 1L, stats::quantile, probs = 0.95,
                    names = FALSE),
    replicates_int = n_rep_int,
    window_start_chr = format(ym_to_date(min(recent_ym_int)), "%Y-%m"),
    window_end_chr = format(ym_to_date(max(recent_ym_int)), "%Y-%m")) |>
  dplyr::arrange(match(group_chr, c("All", "Women, <BA", "Women, BA+",
                                    "Men, <BA", "Men, BA+")),
                 age_chr, measure_chr)
readr::write_csv(result_tbl, file.path(path_tables, "fact07_job_flows.csv"))
message("Wrote fact07_job_flows.csv from ", nrow(link_tbl), " linked pairs.")
