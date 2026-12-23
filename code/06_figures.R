# 06_figures -- draws the ten figures
# Author - Ben Glasner
# research title - Ten Facts about the Job Market for Twenty-Somethings
# research question - How has the employment of Americans ages 22-29 changed since 2019, for whom, and through which labor-force margins?

rm(list = ls())
options(scipen = 999)
set.seed(42)

here::i_am("code/06_figures.R")

# Reads output/tables/figure_data.xlsx and fact07_job_flows.csv; writes a PNG
# and an SVG per figure to output/figures/.

################################################################################
###                           1. Settings and data                           ###
################################################################################

library(ggplot2)
source(here::here("code", "00_setup.R"))
source(here::here("code", "theme", "eig_theme.R"))

workbook_chr <- file.path(path_tables, "figure_data.xlsx")
sheet_chr <- readxl::excel_sheets(workbook_chr)
sheet_list <- lapply(stats::setNames(sheet_chr, sheet_chr), function(one_chr) {
  readxl::read_excel(workbook_chr, sheet = one_chr) |>
    dplyr::mutate(dplyr::across(dplyr::any_of("date"), as.Date))
})

theme_obj <- eig_theme_figure(eig_load_tokens())
body_family_chr <- eig_resolve_family("body", tokens = eig_load_tokens())
line_height_in <- 4.2
first_date <- as.Date("2016-01-01")
last_date <- max(sheet_list$fact01$date)
label_space_date <- last_date + 820L  # room for the labels and values
nber_tbl <- tibble::tibble(start_date = as.Date("2020-02-01"),
                           end_date = as.Date("2020-04-30"))

# Purpose: the panel label ("Women, < BA") from sex and degree columns.
panel_label <- function(sex_chr, degree_chr) {
  factor(paste0(sex_chr, ", ", sub("^<BA$", "< BA", degree_chr)),
         levels = c("Men, BA+", "Women, BA+", "Men, < BA", "Women, < BA"))
}

# Purpose: a figure's title or note from the README sheet.
readme_field <- function(fact_chr, field_chr) {
  value_chr <- sheet_list$README[[field_chr]][
    sheet_list$README$sheet_chr == fact_chr]
  stopifnot(length(value_chr) == 1L)
  value_chr
}

# Purpose: write a figure as .png (300 dpi) and .svg.
save_figure <- function(plot_obj, stem_chr, height_in) {
  ggsave(file.path(path_figures, paste0(stem_chr, ".png")), plot_obj,
         width = fig_width_in, height = height_in, dpi = 300,
         device = ragg::agg_png)
  ggsave(file.path(path_figures, paste0(stem_chr, ".svg")), plot_obj,
         width = fig_width_in, height = height_in, device = svglite::svglite)
  message("Wrote ", stem_chr, ".png and .svg")
}

################################################################################
###                   2. Index lines (Facts 1, 2, 3 and 5)                   ###
################################################################################

# 1) Color = sex (both together: col_all); grey = context; line type = degree
#    (< BA dashed) or, for ages 30-54, dotted.
# Purpose: the color, line type, width and label of each series.
line_style <- function(series_chr, focus_flag) {
  sex_chr <- dplyr::case_when(grepl("Women", series_chr) ~ "Women",
                              grepl("Men", series_chr) ~ "Men",
                              TRUE ~ "All")
  focus_col_chr <- unname(c(All = col_all, col_sex)[sex_chr])
  tibble::tibble(
    series_chr = series_chr,
    col_chr = dplyr::if_else(focus_flag, focus_col_chr, col_context),
    lty_chr = dplyr::case_when(
      grepl("30-54$", series_chr) ~ lty_age[["30-54"]],
      grepl("^<BA", series_chr) ~ lty_degree[["<BA"]],
      TRUE ~ lty_degree[["All"]]),
    lw_num = dplyr::if_else(focus_flag, 0.95, 0.75),
    label_col_chr = dplyr::if_else(focus_flag, focus_col_chr,
                                   col_context_text),
    draw_order_int = as.integer(focus_flag),
    label_chr = sub("^All$", "All 22-29", sub("<BA", "< BA", sub(
      " Women$", " women", sub(" Men$", " men", series_chr)))))
}

# 2) Facts 1 to 3 share one y-range, in whole index points.
index_range_num <- range(sheet_list$fact01$index_2019_100,
                         sheet_list$fact02$index_2019_100,
                         sheet_list$fact03$index_2019_100)
y_limits_shared_num <- c(floor(index_range_num[1L]),
                         ceiling(index_range_num[2L]))

# Purpose: one index-line figure from its sheet and its style table.
draw_index_lines <- function(fact_chr, style_tbl, subtitle_chr,
                             y_limits_num) {
  y_breaks_num <- seq(ceiling(y_limits_num[1L] / 2) * 2, y_limits_num[2L],
                      by = 2)
  plot_tbl <- sheet_list[[fact_chr]] |>
    dplyr::inner_join(style_tbl, by = "series_chr",
                      relationship = "many-to-one", unmatched = "error") |>
    dplyr::mutate(series_fct = factor(series_chr, levels = style_tbl$
                                        series_chr[order(style_tbl$
                                                           draw_order_int)]))
  label_tbl <- plot_tbl |>
    dplyr::filter(date == max(date)) |>
    dplyr::mutate(label_chr = paste0(sprintf("%.1f", index_2019_100), ", ",
                                     label_chr))
  ggplot() +
    geom_rect(data = nber_tbl,
                       aes(xmin = start_date, xmax = end_date,
                                    ymin = -Inf, ymax = Inf),
                       fill = fill_period) +
    annotate("segment", x = first_date, xend = last_date, y = 100,
                      yend = 100, color = col_annotation, linewidth = 0.3) +
    geom_line(data = plot_tbl,
                       aes(date, index_2019_100, group = series_fct,
                                    color = col_chr,
                                    linetype = lty_chr, linewidth = lw_num)) +
    geom_point(data = label_tbl,
                        aes(date, index_2019_100, color = col_chr),
                        size = 1.6) +
    ggrepel::geom_text_repel(
      data = label_tbl,
      aes(date, index_2019_100, label = label_chr,
                   color = label_col_chr),
      hjust = 0, direction = "y", nudge_x = 60, size = text_floor_mm,
      family = body_family_chr,
      xlim = c(as.numeric(last_date) + 40, NA), min.segment.length = Inf,
      box.padding = 0.15, seed = 42L) +
    scale_color_identity() +
    scale_linetype_identity() +
    scale_linewidth_identity() +
    scale_x_date(limits = c(first_date, label_space_date),
                          breaks = as.Date(paste0(seq(2016, 2026, 2),
                                                  "-01-01")),
                          date_labels = "%Y", expand = c(0.01, 0)) +
    scale_y_continuous(limits = y_limits_num,
                                breaks = y_breaks_num,
                                expand = expansion(add = 0.3)) +
    coord_cartesian(clip = "off") +
    labs(title = readme_field(fact_chr, "title_chr"),
                  subtitle = subtitle_chr, x = NULL, y = NULL,
                  caption = figure_caption(readme_field(fact_chr,
                                                       "note_chr"))) +
    theme_obj
}

index_subtitle_chr <- paste("Employment rate of 22- to 29-year-olds, indexed",
                            "to 2019 average (= 100)")
save_figure(draw_index_lines(
  "fact01", line_style(c("All", "All 30-39", "All 40-49", "All 50-59",
                         "All 60-64"), c(TRUE, rep(FALSE, 4L))),
  "Employment rate, indexed to 2019 average (= 100)", y_limits_shared_num),
  "fact01_employment_by_age", line_height_in)
save_figure(draw_index_lines(
  "fact02", line_style(c("All", "BA+", "<BA"), c(FALSE, TRUE, TRUE)),
  index_subtitle_chr, y_limits_shared_num),
  "fact02_employment_by_degree", line_height_in)
save_figure(draw_index_lines(
  "fact03", line_style(c("BA+ Women", "BA+ Men", "<BA Women", "<BA Men"),
                       rep(TRUE, 4L)),
  index_subtitle_chr, y_limits_shared_num),
  "fact03_employment_by_sex_degree", line_height_in)
fact05_range_num <- range(sheet_list$fact05$index_2019_100)
save_figure(draw_index_lines(
  "fact05", line_style(c("Women 22-29", "Women 30-54"), c(TRUE, TRUE)),
  "Labor force participation rate, indexed to 2019 average (= 100)",
  c(floor(fact05_range_num[1L]), ceiling(fact05_range_num[2L]))),
  "fact05_women_labor_force_by_age", line_height_in)

################################################################################
###                 3. Employment rate, two periods (Fact 4)                 ###
################################################################################

# 3) A slope per age group in each sex x degree panel. Each panel has its own
#    y-levels but the same 10-point span.
period_levels_chr <- c("2019", "Latest 12 months")
fact04_break_num <- 5
fact04_span_num <- 10
# Room beyond the outer gridlines, so a dot that sits on one is not clipped.
fact04_pad_num <- 0.3
age_legend_chr <- c("22-29" = "Ages 22-29 (younger)",
                    "30-54" = "Ages 30-54 (older)")
fact04_tbl <- sheet_list$fact04 |>
  dplyr::mutate(
    panel_fct = panel_label(sex_chr, degree_chr),
    period_x_num = match(period_chr, period_levels_chr),
    col_chr = unname(col_sex[sex_chr]),
    label_chr = sprintf("%.1f", employed_pct)) |>
  # The younger dots draw last, on top.
  dplyr::arrange(dplyr::desc(age_chr))
stopifnot(nrow(fact04_tbl) == 16L, !anyNA(fact04_tbl$period_x_num),
          !anyNA(fact04_tbl$col_chr),
          all(fact04_tbl$age_chr %in% names(age_legend_chr)))
# Each panel starts at the gridline at or just below its lowest value and spans
# the same number of points, so every panel has a labeled gridline at its
# bottom, middle and top, and they line up across the two columns. The 0.05
# lets a value that prints as the gridline (men BA+, 85.0) sit on it.
fact04_range_tbl <- fact04_tbl |>
  dplyr::summarise(min_num = min(employed_pct), max_num = max(employed_pct),
                   .by = panel_fct) |>
  dplyr::mutate(
    lower_num = fact04_break_num * floor((min_num + 0.05) / fact04_break_num),
    upper_num = lower_num + fact04_span_num)
stopifnot(all(fact04_range_tbl$max_num <= fact04_range_tbl$upper_num))
fact04_limit_tbl <- fact04_range_tbl |>
  dplyr::reframe(employed_pct = c(lower_num, upper_num),
                 period_x_num = 1.5, .by = panel_fct)
# Non-breaking spaces keep "BA+ = bachelor's" on one line of the note.
fact04_note_chr <- gsub("BA+ = bachelor's", "BA+\u00a0=\u00a0bachelor's",
                      readme_field("fact04", "note_chr"), fixed = TRUE)
fact04_obj <- ggplot(fact04_tbl,
                            aes(period_x_num, employed_pct)) +
  geom_blank(data = fact04_limit_tbl) +
  ggrepel::geom_label_repel(
    data = dplyr::filter(fact04_tbl, period_x_num == 1L),
    aes(label = label_chr, color = col_chr),
    nudge_x = -0.07, hjust = 1, direction = "y", xlim = c(NA, 0.93),
    ylim = c(-Inf, Inf),
    min.segment.length = Inf, box.padding = 0.08, label.padding = 0.08,
    linewidth = 0, fill = EIG_COLORS[["eig_white"]], seed = 42L,
    size = text_floor_mm, family = body_family_chr,
    show.legend = FALSE) +
  ggrepel::geom_label_repel(
    data = dplyr::filter(fact04_tbl, period_x_num == 2L),
    aes(label = label_chr, color = col_chr),
    nudge_x = 0.07, hjust = 0, direction = "y", xlim = c(2.07, NA),
    ylim = c(-Inf, Inf),
    min.segment.length = Inf, box.padding = 0.08, label.padding = 0.08,
    linewidth = 0, fill = EIG_COLORS[["eig_white"]], seed = 42L,
    size = text_floor_mm, family = body_family_chr,
    show.legend = FALSE) +
  geom_line(aes(group = age_chr, color = col_chr,
                                  linetype = age_chr,
                                  linewidth = age_chr)) +
  geom_point(aes(color = col_chr, shape = age_chr,
                                   size = age_chr), stroke = 0.5,
                      fill = EIG_COLORS[["eig_white"]]) +
  facet_wrap(~panel_fct, nrow = 2L, scales = "free_y") +
  scale_color_identity() +
  scale_linetype_manual(values = lty_age, name = NULL,
                                 breaks = names(age_legend_chr),
                                 labels = age_legend_chr) +
  # The younger group is the story, so its line is heavier.
  scale_linewidth_manual(values = c("22-29" = 0.9, "30-54" = 0.65),
                                  name = NULL, breaks = names(age_legend_chr),
                                  labels = age_legend_chr) +
  # The open dot's outline adds to its size, so these two draw equally wide.
  # They are small enough that the closest pair (women < BA, 2019) stays apart
  # at a height of 6 in; larger dots or a shorter figure make it touch.
  scale_size_manual(values = c("22-29" = 1.25, "30-54" = 0.95),
                             name = NULL, breaks = names(age_legend_chr),
                             labels = age_legend_chr) +
  scale_shape_manual(values = c("22-29" = 16, "30-54" = 21),
                              name = NULL, breaks = names(age_legend_chr),
                              labels = age_legend_chr) +
  # Black keys: color means sex, so a colored key would tie an age to a sex.
  guides(linetype = guide_legend(
    override.aes = list(color = col_annotation))) +
  scale_x_continuous(
    breaks = c(1, 2), limits = c(0.7, 2.3),
    labels = period_levels_chr) +
  # Rounding the limits keeps every span exact when a dot sits on the bottom
  # gridline; oob_keep then draws that dot instead of dropping it.
  scale_y_continuous(
    limits = function(lims_num) fact04_break_num * round(lims_num /
                                                         fact04_break_num),
    oob = scales::oob_keep, breaks = scales::breaks_width(fact04_break_num),
    expand = expansion(add = fact04_pad_num),
    labels = function(x_num) paste0(x_num, "%")) +
  labs(title = readme_field("fact04", "title_chr"),
                subtitle = "Employed share of the civilian population",
                x = NULL, y = NULL,
                caption = figure_caption(fact04_note_chr, width_int = 112L)) +
  theme_obj +
  theme(
    # Above the panels (the style default is right or below): the line types
    # have to be learned before the panels are read.
    legend.position = "top", legend.location = "plot",
    legend.justification = "left",
    legend.key.width = grid::unit(34, "pt"),
    legend.text = element_text(margin = margin(l = 4,
                                                                 r = 12)),
    panel.spacing.x = grid::unit(20, "pt"),
    # Each lower title must sit nearer its own panel than the one above.
    panel.spacing.y = grid::unit(14, "pt"),
    legend.box.spacing = grid::unit(4, "pt"),
    legend.box.margin = margin(l = -3.4),
    plot.caption = element_text(margin = margin(t = 8)),
    strip.text = element_text(face = "bold"))
save_figure(fact04_obj, "fact04_employment_young_vs_older", 6)

################################################################################
###                4. What moved the employment rate (Fact 6)                ###
################################################################################

# 4) Each status's bar is its effect on the employment rate, an arrow that
#    starts where the one above ended; the net change is drawn from 0.
# Purpose: arrow outlines for a table of bars (x_start_num, x_end_num, y_num,
#   bar_id_chr, facet columns): a shaft from x_start, then a head of at most
#   head_max_num (half the bar if shorter) whose tip is at x_end. Five
#   points per bar, with every facet column (*_fct) carried along.
arrow_polygon <- function(bar_tbl, half_h_num, head_max_num) {
  fct_chr <- grep("_fct$", names(bar_tbl), value = TRUE)
  bar_tbl <- dplyr::mutate(
    bar_tbl,
    dir_num = sign(x_end_num - x_start_num),
    head_num = pmin(head_max_num, 0.5 * abs(x_end_num - x_start_num)),
    base_num = x_end_num - dir_num * head_num)
  poly_tbl <- tibble::tibble(
    bar_id_chr = rep(bar_tbl$bar_id_chr, each = 5L),
    x_num = as.vector(rbind(bar_tbl$x_start_num, bar_tbl$base_num,
                            bar_tbl$x_end_num, bar_tbl$base_num,
                            bar_tbl$x_start_num)),
    y_num = as.vector(rbind(bar_tbl$y_num - half_h_num,
                            bar_tbl$y_num - half_h_num, bar_tbl$y_num,
                            bar_tbl$y_num + half_h_num,
                            bar_tbl$y_num + half_h_num)))
  for (fct_one_chr in fct_chr) {
    poly_tbl[[fct_one_chr]] <- rep(bar_tbl[[fct_one_chr]], each = 5L)
  }
  poly_tbl
}
fact06_half_h_num <- 0.24    # half the arrow height, in row units
fact06_head_max_num <- 0.15  # arrowhead length cap, points
fact06_degree_label_chr <- c("BA+" = "Bachelor's degree or more",
                           "<BA" = "Less than a bachelor's degree")
fact06_net_label_chr <- "Net change in\nemployment rate"

step_label_chr <- c(unemployed = "Unemployed", nilf = "Not in labor force")
step_chr <- names(step_label_chr)
n_step_int <- length(step_chr)
row_y_num <- c(stats::setNames(seq(n_step_int + 1, 2), step_chr),
               net = 0.8)
top_y_num <- n_step_int + 1
status_tbl <- sheet_list$fact06 |>
  dplyr::select(sex_chr, degree_chr,
                dplyr::all_of(paste0(step_chr, "_contribution_pp"))) |>
  tidyr::pivot_longer(-c(sex_chr, degree_chr), names_to = "row_chr",
                      values_to = "effect_pp") |>
  dplyr::mutate(row_chr = sub("_contribution_pp$", "", row_chr),
                step_int = match(row_chr, step_chr)) |>
  dplyr::arrange(sex_chr, degree_chr, step_int) |>
  dplyr::group_by(sex_chr, degree_chr) |>
  dplyr::mutate(x_end_num = cumsum(effect_pp),
                x_start_num = dplyr::lag(x_end_num, default = 0)) |>
  dplyr::ungroup()
net_tbl <- sheet_list$fact06 |>
  dplyr::transmute(sex_chr, degree_chr, row_chr = "net",
                   effect_pp = net_change_pp, step_int = n_step_int + 1L,
                   x_start_num = 0, x_end_num = net_change_pp)
bar_tbl <- dplyr::bind_rows(status_tbl, net_tbl) |>
  dplyr::mutate(
    y_num = unname(row_y_num[row_chr]),
    dir_num = sign(x_end_num - x_start_num),
    bar_id_chr = paste(sex_chr, degree_chr, row_chr),
    sex_fct = factor(sex_chr, levels = c("Men", "Women")),
    degree_fct = factor(degree_chr, levels = c("BA+", "<BA")))
# Check: each group's last status bar ends at its net change.
chain_tbl <- bar_tbl |>
  dplyr::filter(row_chr %in% c(step_chr[n_step_int], "net")) |>
  dplyr::select(sex_chr, degree_chr, row_chr, x_end_num) |>
  tidyr::pivot_wider(names_from = row_chr, values_from = x_end_num)
stopifnot(nrow(bar_tbl) == 4L * (n_step_int + 1L), !anyNA(bar_tbl$y_num),
          max(abs(chain_tbl[[step_chr[n_step_int]]] - chain_tbl$net)) <
            1e-9)
poly_tbl <- arrow_polygon(bar_tbl, fact06_half_h_num, fact06_head_max_num)
label_tbl <- bar_tbl |>
  dplyr::mutate(
    label_chr = dplyr::if_else(
      row_chr == "net", sprintf("%+.1f", effect_pp),
      paste0(sprintf("%+.1f", effect_pp),
             dplyr::if_else(effect_pp < 0, " (share ↑)",
                            " (share ↓)"))),
    label_x_num = dplyr::if_else(dir_num >= 0,
                                 pmax(x_start_num, x_end_num) + 0.1,
                                 pmin(x_start_num, x_end_num) - 0.1),
    label_hjust_num = dplyr::if_else(dir_num >= 0, 0, 1),
    label_face_chr = dplyr::if_else(row_chr == "net", "bold", "plain"))
connector_tbl <- bar_tbl |>
  dplyr::filter(row_chr != "net") |>
  dplyr::group_by(sex_chr, degree_chr) |>
  dplyr::arrange(step_int, .by_group = TRUE) |>
  dplyr::mutate(y_next_num = dplyr::coalesce(dplyr::lead(y_num),
                                             row_y_num[["net"]])) |>
  dplyr::ungroup()
# The "Lowered / Raised" header on the top (BA+) row only; the bottom
# row's y-range ends at its first row (rows keep their spacing).
header_tbl <- tidyr::expand_grid(
  sex_fct = factor(c("Men", "Women"), levels = c("Men", "Women")),
  side_chr = c("down", "up")) |>
  dplyr::mutate(degree_fct = factor("BA+", levels = c("BA+", "<BA")),
                x_num = dplyr::if_else(side_chr == "down", -0.12, 0.12),
                y_num = top_y_num + 0.75,
                hjust_num = dplyr::if_else(side_chr == "down", 1, 0),
                label_chr = dplyr::if_else(side_chr == "down",
                                           "← Lowered",
                                           "Raised →"))
range_tbl <- tibble::tibble(
  degree_fct = factor(c("BA+", "<BA", "BA+", "<BA"),
                      levels = c("BA+", "<BA")),
  sex_fct = factor("Men", levels = c("Men", "Women")),
  x_num = 0, y_num = c(top_y_num + 1, top_y_num + 0.4, 0.4, 0.4))
# x-range: room for the longest label beside the longest chain.
x_limits_num <- c(min(bar_tbl$x_end_num, bar_tbl$x_start_num, 0) - 2.3,
                  max(bar_tbl$x_end_num, bar_tbl$x_start_num, 0) + 2.3)
fact06_obj <- ggplot() +
  geom_blank(data = range_tbl, aes(x_num, y_num)) +
  geom_hline(yintercept = 1.35, color = col_context,
                      linewidth = 0.4) +
  geom_vline(xintercept = 0, color = col_annotation,
                      linewidth = 0.3) +
  geom_segment(data = connector_tbl,
                        aes(x = x_end_num, xend = x_end_num,
                                     y = y_num - fact06_half_h_num,
                                     yend = y_next_num + fact06_half_h_num),
                        color = col_context, linewidth = 0.3) +
  geom_polygon(data = poly_tbl,
                        aes(x_num, y_num, group = bar_id_chr,
                                     fill = sex_fct)) +
  geom_label(data = label_tbl,
                      aes(label_x_num, y_num, label = label_chr,
                                   hjust = label_hjust_num,
                                   color = sex_fct,
                                   fontface = label_face_chr),
                      size = text_floor_mm, family = body_family_chr,
                      fill = col_white, linewidth = 0,
                      label.padding = unit(0.06, "lines"),
                      show.legend = FALSE) +
  geom_text(data = header_tbl,
                     aes(x_num, y_num, label = label_chr,
                                  hjust = hjust_num),
                     size = text_floor_mm, family = body_family_chr,
                     color = col_context_text) +
  facet_grid(degree_fct ~ sex_fct, scales = "free_y",
                      space = "free_y", switch = "y",
                      labeller = labeller(
                        degree_fct = fact06_degree_label_chr)) +
  scale_color_manual(values = col_sex, guide = "none") +
  scale_fill_manual(values = col_sex, guide = "none") +
  scale_y_continuous(
    breaks = unname(row_y_num),
    labels = unname(c(step_label_chr, net = fact06_net_label_chr)),
    expand = c(0, 0)) +
  scale_x_continuous(limits = x_limits_num) +
  labs(
    title = readme_field("fact06", "title_chr"),
    subtitle = wrap_text(paste(
      "Change in employment rate, latest 12 months vs. the same",
      "months of 2019, percentage points"), 88L),
    x = NULL, y = NULL,
    caption = figure_caption(readme_field("fact06", "note_chr"))) +
  theme_obj +
  # No gridlines or x tick labels: every arrow carries its value; degree
  # strips outside on the left.
  theme(panel.grid.major.x = element_blank(),
                 panel.grid.major.y = element_blank(),
                 panel.grid.minor = element_blank(),
                 axis.text.x = element_blank(),
                 axis.text.y = element_text(hjust = 0,
                                                     lineheight = 0.95),
                 strip.placement = "outside",
                 strip.text.y.left = element_text(angle = 90),
                 panel.spacing.x = unit(1.2, "lines"),
                 panel.spacing.y = unit(1.0, "lines"))
save_figure(fact06_obj, "fact06_employment_change_by_status", 5.0)

################################################################################
###                   5. Leaving and finding work (Fact 7)                   ###
################################################################################

# 5) One panel per measure, each with its own axis; a row per group and age
#    with its 90 percent interval.
flow_tbl <- readr::read_csv(file.path(path_tables, "fact07_job_flows.csv"),
                            show_col_types = FALSE)
flow_panel_chr <- c(employment = "Employment rate", leaving = "Leaving work",
                    finding = "Finding work")
flow_breaks_list <- list("Employment rate" = seq(-6, 6, 2),
                         "Leaving work" = seq(-40, 60, 20),
                         "Finding work" = seq(-40, 60, 20))
flow_group_chr <- c("All" = "All", "Women, <BA" = "Women, < BA",
                    "Women, BA+" = "Women, BA+", "Men, <BA" = "Men, < BA",
                    "Men, BA+" = "Men, BA+")
flow_lty_chr <- c("22-29" = "solid", "30-39" = "11")
flow_shape_int <- c("22-29" = 16, "30-39" = 21)
flow_age_chr <- c("22-29" = "Ages 22\u221229", "30-39" = "Ages 30\u221239")
col_flow_row <- c("All" = col_all, col_sex)

# Purpose: percent labels with a sign and a true minus.
signed_percent <- function(x_num) {
  sub("^-", "\u2212", sub("^\\+0$", "0", sprintf("%+d", as.integer(x_num)))) |>
    paste0("%")
}

# 6) Rows: the two ages of a group sit closer than two groups do.
flow_plot_tbl <- flow_tbl |>
  dplyr::mutate(
    panel_chr = factor(flow_panel_chr[measure_chr],
                       levels = unname(flow_panel_chr)),
    sex_chr = sub(",.*$", "", group_chr),
    y_num = 0.65 * (age_chr == "22-29") + 1 +
      1.65 * (5L - match(group_chr, names(flow_group_chr))))
stopifnot(nrow(flow_plot_tbl) == 30L, !anyNA(flow_plot_tbl$y_num))
flow_header_y_num <- max(flow_plot_tbl$y_num) + 0.75
flow_group_tbl <- flow_plot_tbl |>
  dplyr::summarise(y_num = mean(y_num), .by = c(group_chr, sex_chr)) |>
  dplyr::arrange(y_num)
for (panel_in in names(flow_breaks_list)) {
  panel_tbl <- dplyr::filter(flow_plot_tbl, panel_chr == panel_in)
  if (min(panel_tbl$ci_low) < min(flow_breaks_list[[panel_in]]) ||
      max(panel_tbl$ci_high) > max(flow_breaks_list[[panel_in]])) {
    stop("An interval runs past the axis of the panel ", panel_in, ".")
  }
}
flow_grid_tbl <- tibble::enframe(flow_breaks_list, "panel_chr", "x_num") |>
  tidyr::unnest_longer(x_num) |>
  dplyr::mutate(panel_chr = factor(panel_chr, levels = flow_panel_chr))
flow_header_tbl <- tibble::tibble(
  panel_chr = factor(rep(flow_panel_chr, each = 2L), levels = flow_panel_chr),
  x_num = rep(c(-0.05, 0.05), 3L) *
    rep(vapply(flow_breaks_list, function(b) diff(range(b)), numeric(1L)),
        each = 2L),
  hjust_num = rep(c(1, 0), 3L),
  label_chr = c("Lower", "Higher", "Fewer left", "More left", "Fewer found",
                "More found"))

# Purpose: axis breaks, and labels at every other break, from a panel's range.
flow_breaks <- function(limits_num) {
  if (max(limits_num) < 10) seq(-6, 6, 2) else seq(-40, 60, 20)
}
flow_labels <- function(x_num) {
  step_num <- if (max(x_num, na.rm = TRUE) < 10) 4 else 40
  dplyr::if_else(x_num %% step_num == 0, signed_percent(x_num), "")
}

flow_window_chr <- format(as.Date(paste0(
  c(flow_tbl$window_start_chr[1L], flow_tbl$window_end_chr[1L]), "-01")),
  "%B %Y") |>
  paste(collapse = "\u2212")
fact07_obj <- ggplot(flow_plot_tbl) +
  geom_vline(data = dplyr::filter(flow_grid_tbl, x_num != 0),
             aes(xintercept = x_num),
             color = unname(EIG_NEUTRALS[["eig_neutral_grid"]]),
             linewidth = 0.25) +
  geom_blank(data = flow_grid_tbl, aes(x = x_num)) +
  geom_vline(xintercept = 0, color = col_annotation, linewidth = 0.3) +
  geom_segment(aes(x = ci_low, xend = ci_high, y = y_num,
                   yend = y_num, color = sex_chr, linetype = age_chr),
               linewidth = 0.6) +
  geom_point(aes(x = pct_change, y = y_num, color = sex_chr,
                 shape = age_chr),
             size = 1.9, stroke = 0.8,
             fill = unname(EIG_COLORS[["eig_white"]])) +
  geom_text(data = flow_header_tbl,
            aes(x = x_num, y = flow_header_y_num, label = label_chr,
                hjust = hjust_num),
            size = text_floor_mm, color = col_context_text,
            family = body_family_chr) +
  facet_wrap(~panel_chr, nrow = 1L, scales = "free_x") +
  coord_cartesian(clip = "off") +
  scale_color_manual(values = col_flow_row, guide = "none") +
  scale_linetype_manual(values = flow_lty_chr, name = NULL,
                        labels = flow_age_chr) +
  scale_shape_manual(values = flow_shape_int, name = NULL,
                     labels = flow_age_chr) +
  guides(linetype = guide_legend(override.aes = list(
    color = col_annotation, linewidth = 0.6)),
    shape = guide_legend()) +
  scale_x_continuous(breaks = flow_breaks, labels = flow_labels,
                     expand = expansion(add = 0)) +
  scale_y_continuous(breaks = flow_group_tbl$y_num,
                     labels = unname(flow_group_chr[flow_group_tbl$group_chr]),
                     limits = c(0.6, flow_header_y_num + 0.35),
                     expand = expansion(add = 0)) +
  labs(x = "Percent change from the 2019 rate (90% interval)", y = NULL,
       title = paste0("Change since 2019 in employment, leaving work ",
                      "and finding work"),
       subtitle = wrap_text(paste0(
         flow_window_chr, " vs. the same ",
         "months of 2019"), 92L),
       caption = figure_caption(paste0(
         "Note: Leaving work ",
         "= share of workers not working the next month, for any reason; ",
         "finding work = share of people not working who work the next ",
         "month. Intervals: ", flow_tbl$replicates_int[1L],
         " household bootstrap replicates. BA = ",
         "bachelor's degree or higher."), width_int = 112L)) +
  theme_obj +
  theme(panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_blank(),
        strip.text = element_text(size = text_floor_pt, hjust = 0,
                                  face = "bold"),
        panel.spacing.x = grid::unit(30, "pt"),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.margin = margin(10, 12, 6, 6),
        legend.position = "bottom", legend.justification = "center",
        legend.key.width = grid::unit(22, "pt"),
        legend.text = element_text(margin = margin(r = 12)),
        axis.text.y = element_text(
          color = unname(col_flow_row[flow_group_tbl$sex_chr])))

# 7) One vertical rule in the gap between
# the employment panel and the two flow panels, from the strip tops to
# the panel bottoms, added to the built gtable.
# ggplotGrob() needs a graphics device; with none open, Rscript would
# open the default one and leave Rplots.pdf in the project root.
grDevices::pdf(NULL)
fact07_gtable <- ggplotGrob(fact07_obj)
invisible(grDevices::dev.off())
panel_layout_tbl <- fact07_gtable$layout[
  grepl("^panel", fact07_gtable$layout$name), ]
panel_layout_tbl <- panel_layout_tbl[order(panel_layout_tbl$l), ]
strip_layout_tbl <- fact07_gtable$layout[
  grepl("^strip", fact07_gtable$layout$name), ]
stopifnot(nrow(panel_layout_tbl) == 3L)
fact07_gtable <- gtable::gtable_add_grob(
  fact07_gtable,
  grid::segmentsGrob(x0 = 0.5, x1 = 0.5, y0 = 0, y1 = 1,
                     gp = grid::gpar(col = col_context_text,
                                     lwd = 0.8)),
  t = min(strip_layout_tbl$t), b = max(panel_layout_tbl$b),
  l = panel_layout_tbl$r[1L] + 1L, r = panel_layout_tbl$l[2L] - 1L,
  clip = "off", name = "partition")
save_figure(fact07_gtable, "fact07_leaving_and_finding_work", 4.8)

################################################################################
###                      6. School enrollment (Fact 8)                       ###
################################################################################

# 8) The change in the share enrolled among the working, the not working and
#    all, from an open dot at 0 (2019) to a filled dot, with the change's 90
#    percent interval as a thin line.
fact08_y_num <- c("Working" = 3, "Not working" = 2, "All" = 0.9)
fact08_y_label_chr <- c("Working", "Not working", "All 22-29")
fact08_x_limits_num <- c(-14.5, 9)
fact08_gap_num <- 0.4          # change label gap from the interval, points
fact08_label_num <- 2.4        # width of a change label, points
fact08_tbl <- sheet_list$fact08 |>
  dplyr::mutate(
    y_num = unname(fact08_y_num[work_chr]),
    panel_fct = panel_label(sex_chr, degree_chr),
    col_chr = dplyr::if_else(work_chr == "All", col_context_text,
                             unname(col_sex[sex_chr])),
    dir_num = dplyr::if_else(enrolled_change_pp >= 0, 1, -1),
    # "-0.0" prints as "0.0".
    change_chr = sub("^[-+](0\\.0)$", "\\1",
                     sprintf("%+.1f", round(enrolled_change_pp, 1L))),
    change_x_num = dplyr::if_else(
      dir_num > 0, change_ci90_high_pp + fact08_gap_num,
      change_ci90_low_pp - fact08_gap_num),
    change_hjust_num = dplyr::if_else(dir_num > 0, 0, 1))
stopifnot(nrow(fact08_tbl) == 12L, !anyNA(fact08_tbl$y_num),
          !anyNA(fact08_tbl$panel_fct), !anyNA(fact08_tbl$col_chr),
          # Each interval and change label fits inside the panel.
          all(fact08_tbl$change_ci90_low_pp > fact08_x_limits_num[1L]),
          all(fact08_tbl$change_ci90_high_pp < fact08_x_limits_num[2L]),
          all(fact08_tbl$change_x_num - fact08_label_num *
                (fact08_tbl$dir_num < 0) > fact08_x_limits_num[1L]),
          all(fact08_tbl$change_x_num + fact08_label_num *
                (fact08_tbl$dir_num > 0) < fact08_x_limits_num[2L]))
fact08_obj <- ggplot(fact08_tbl) +
  geom_vline(xintercept = 0, color = col_context,
                      linewidth = 0.4) +
  geom_hline(yintercept = 1.5, color = col_context,
                      linewidth = 0.3) +
  geom_segment(aes(x = 0, xend = enrolled_change_pp,
                                     y = y_num, yend = y_num, color = col_chr),
                        linewidth = 1.4, alpha = 0.35) +
  geom_point(aes(0, y_num), shape = 21, size = 2.6,
                      stroke = 0.8, fill = col_white, color = col_context) +
  geom_segment(aes(x = change_ci90_low_pp, xend = change_ci90_high_pp,
                   y = y_num, yend = y_num, color = col_chr),
               linewidth = 0.5) +
  geom_point(aes(enrolled_change_pp, y_num,
                                   color = col_chr), size = 2.8) +
  geom_text(aes(change_x_num, y_num, label = change_chr,
                                  hjust = change_hjust_num, color = col_chr),
                     size = text_floor_mm, family = body_family_chr,
                     fontface = "bold") +
  facet_wrap(~panel_fct, ncol = 2L) +
  scale_color_identity() +
  scale_x_continuous(
    limits = fact08_x_limits_num, breaks = seq(-12, 8, 4),
    labels = function(x) sub("^\\+0$", "0", sprintf("%+d", as.integer(x)))) +
  scale_y_continuous(breaks = unname(fact08_y_num),
                              labels = fact08_y_label_chr,
                              limits = c(0.5, 3.4), expand = c(0, 0)) +
  labs(title = readme_field("fact08", "title_chr"),
                subtitle = wrap_text(paste(
                  "Change in the share enrolled in school since 2019,",
                  "percentage points; ages 22-29"), 88L),
                x = NULL, y = NULL,
                caption = figure_caption(readme_field("fact08", "note_chr"))) +
  theme_obj +
  theme(panel.grid.major.x = element_blank(),
                 panel.grid.major.y = element_blank(),
                 panel.grid.minor = element_blank(),
                 axis.text.y = element_text(hjust = 0),
                 panel.spacing.x = unit(1.5, "lines"),
                 panel.spacing.y = unit(1.2, "lines"))
save_figure(fact08_obj, "fact08_school_enrollment_by_work", 4.6)

################################################################################
###                     7. Two-year age groups (Fact 10)                     ###
################################################################################

# 9) Ages 22-23 in focus, the others in grey; the since-2016 figure also colors
#    24-25. The y-range covers at least 96 to 104, so a small spread is not
#    stretched across the panel.
# Purpose: one age-group figure; index_chr names the index column drawn.
draw_age_pairs <- function(fact_chr, index_chr, x_breaks_date, x_label_chr,
                           subtitle_chr, recession_tbl = NULL,
                           pair_col_chr = col_age_pair,
                           pair_text_col_chr = col_age_pair_text) {
  plot_tbl <- sheet_list[[fact_chr]] |>
    dplyr::mutate(line_num = .data[[index_chr]],
                  col_chr = unname(pair_col_chr[series_chr]),
                  label_col_chr = unname(pair_text_col_chr[series_chr]),
                  lw_num = dplyr::if_else(col_chr == col_context, 0.75,
                                          0.95),
                  series_fct = factor(series_chr,
                                      levels = rev(names(pair_col_chr))))
  stopifnot(!anyNA(plot_tbl$col_chr))
  first_one_date <- min(plot_tbl$date)
  last_one_date <- max(plot_tbl$date)
  span_days_int <- as.integer(last_one_date - first_one_date)
  label_end_date <- last_one_date + round(span_days_int * 0.24)
  # End dots in line order (22-23 last), so the focus dot is drawn on top.
  label_tbl <- plot_tbl |>
    dplyr::filter(date == last_one_date) |>
    dplyr::arrange(series_fct) |>
    dplyr::mutate(label_chr = paste0(sprintf("%.1f", line_num), ", Ages ",
                                     series_chr))
  y_limits_num <- c(min(floor(min(plot_tbl$line_num)), 96),
                    max(ceiling(max(plot_tbl$line_num)), 104))
  y_step_num <- if (diff(y_limits_num) > 24) {
    5
  } else if (diff(y_limits_num) > 12) {
    4
  } else {
    2
  }
  y_breaks_num <- seq(ceiling(y_limits_num[1L] / y_step_num) * y_step_num,
                      y_limits_num[2L], by = y_step_num)
  recession_layer <- if (is.null(recession_tbl)) {
    NULL
  } else {
    geom_rect(data = recession_tbl,
                       aes(xmin = start_date, xmax = end_date,
                                    ymin = -Inf, ymax = Inf),
                       fill = fill_period)
  }
  ggplot() +
    recession_layer +
    annotate("segment", x = first_one_date, xend = last_one_date,
                      y = 100, yend = 100, color = col_annotation,
                      linewidth = 0.3) +
    geom_line(data = plot_tbl,
                       aes(date, line_num, group = series_fct,
                                    color = col_chr, linewidth = lw_num)) +
    geom_point(data = label_tbl,
                        aes(date, line_num, color = col_chr),
                        size = 1.6) +
    ggrepel::geom_text_repel(
      data = label_tbl,
      aes(date, line_num, label = label_chr,
                   color = label_col_chr),
      hjust = 0, direction = "y", nudge_x = span_days_int * 0.02,
      size = text_floor_mm, family = body_family_chr,
      xlim = c(as.numeric(last_one_date) + span_days_int * 0.015, NA),
      min.segment.length = Inf, box.padding = 0.15, seed = 42L) +
    scale_color_identity() +
    scale_linewidth_identity() +
    scale_x_date(limits = c(first_one_date, label_end_date),
                          breaks = x_breaks_date, date_labels = x_label_chr,
                          expand = c(0.01, 0)) +
    scale_y_continuous(limits = y_limits_num,
                                breaks = y_breaks_num,
                                expand = expansion(add = 0.3)) +
    coord_cartesian(clip = "off") +
    labs(title = readme_field(fact_chr, "title_chr"),
                  subtitle = subtitle_chr,
                  x = NULL, y = NULL,
                  caption = figure_caption(readme_field(fact_chr,
                                                       "note_chr"))) +
    theme_obj
}
save_figure(draw_age_pairs(
  "fact10a", "index_2019_100",
  as.Date(paste0(seq(2016, 2026, 2), "-01-01")), "%Y",
  "Rolling-year average, indexed to 2019 average (= 100)", nber_tbl,
  col_age_pair_two, col_age_pair_two_text),
  "fact10a_employment_by_two_year_age_since_2016", line_height_in)
save_figure(draw_age_pairs(
  "fact10b", "index_2026_01_100",
  seq(as.Date("2026-01-01"), last_date, by = "2 months"), "%b",
  "Rolling-year average, indexed to its January 2026 value (= 100)"),
  "fact10b_employment_by_two_year_age_2026", line_height_in)
