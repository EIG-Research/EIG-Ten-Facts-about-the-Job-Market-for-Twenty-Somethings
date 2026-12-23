# eig_theme -- EIG ggplot2 theme, colors and figure text helpers (sourced by 05 and 06)
# Author - Ben Glasner
#
# Fonts resolve in order: the primary family, then a family accepted as primary
# (Source Serif 4 for Source Serif Pro), then a fallback, with a warning.

# Colors, typography and sizes ----------------------------------------------------

EIG_COLORS <- c(
  "eig_teal_900" = "#024140",
  "eig_green_700" = "#19644D",
  "eig_green_500" = "#5E9C86",
  "eig_blue_800" = "#194F8B",
  "eig_blue_200" = "#B3D6DD",
  "eig_cream_100" = "#FEECD6",
  "eig_purple_800" = "#39274F",
  "eig_gold_600" = "#E1AD28",
  "eig_cyan_700" = "#176F96",
  "eig_tan_500" = "#D6936F",
  "eig_tan_300" = "#F0B799",
  "eig_black" = "#000000",
  "eig_white" = "#FFFFFF"
)

EIG_NEUTRALS <- c(
  "eig_neutral_grid" = "#D9D9D9",
  "eig_neutral_rule_light" = "#E6E6E6",
  "eig_neutral_axis" = "#CFCFCF",
  "eig_neutral_caption" = "#444444",
  "eig_neutral_fill_band" = "#ECECEC"
)

EIG_TYPOGRAPHY <- list(
  "headline" = list(
    "primary_family" = "Source Serif Pro",
    "accept_as_primary" = c("Source Serif 4"),
    "fallback_stack" = c("Source Serif 3", "Georgia", "Times New Roman", "serif")
  ),
  "body" = list(
    "primary_family" = "Open Sans",
    "accept_as_primary" = c("OpenSans"),
    "fallback_stack" = c("Arial", "Helvetica Neue", "Helvetica", "sans-serif")
  ),
  "roles" = list(
    "chart_title" = list(
      "family" = "Source Serif Pro", "weight" = "semibold", "size_pt" = 15
    ),
    "subtitle" = list(
      "family" = "Open Sans", "weight" = "semibold", "size_pt" = 11
    ),
    "axis_legend_table_body" = list(
      "family" = "Open Sans", "weight" = "regular", "size_pt" = 9
    ),
    "notes_caption" = list(
      "family" = "Open Sans", "weight" = "regular", "size_pt" = 8
    )
  )
)

EIG_SIZING <- list(
  "figure_default" = list("width_in" = 6.5, "height_in" = 3.5),
  "text_floor_pt" = list("print" = 7, "screen" = 7.5)
)

fig_width_in <- 6.5
text_floor_pt <- 8
text_floor_mm <- text_floor_pt / ggplot2::.pt  # geom_text sizes are in mm

eig_load_tokens <- function() {
  list(EIG_COLORS = EIG_COLORS, EIG_NEUTRALS = EIG_NEUTRALS,
       EIG_TYPOGRAPHY = EIG_TYPOGRAPHY, EIG_SIZING = EIG_SIZING)
}

eig_available_fonts <- function() {
  if (requireNamespace("systemfonts", quietly = TRUE)) {
    return(unique(systemfonts::system_fonts()$family))
  }
  fc_lines <- suppressWarnings(system("fc-list : family", intern = TRUE))
  if (length(fc_lines) == 0L) {
    stop(
      "Unable to enumerate system fonts: install the 'systemfonts' package or fontconfig.",
      call. = FALSE
    )
  }
  families <- trimws(unlist(strsplit(fc_lines, ",")))
  unique(families[nzchar(families)])
}

# Generic CSS family names, and the names R graphics devices use for them.
eig_generic_families <- c("serif" = "serif", "sans-serif" = "sans", "monospace" = "mono")

eig_resolve_family <- function(role = c("headline", "body"), tokens = NULL,
                               available = NULL, warn = TRUE) {
  role <- match.arg(role)
  if (is.null(tokens)) tokens <- eig_load_tokens()
  if (is.null(available)) available <- eig_available_fonts()
  spec <- tokens$EIG_TYPOGRAPHY[[role]]
  primary_chain <- c(spec$primary_family, unlist(spec$accept_as_primary))
  fallback_chain <- unlist(spec$fallback_stack)

  # 1) The primary family or a family accepted as primary: no warning.
  primary_hits <- primary_chain[primary_chain %in% available]
  if (length(primary_hits) > 0L) {
    family <- primary_hits[[1L]]
    attr(family, "eig_primary") <- TRUE
    return(family)
  }

  # 2) The first installed fallback, or the generic family that ends the stack.
  fallback_ok_flag <- fallback_chain %in% available | fallback_chain %in% names(eig_generic_families)
  if (!any(fallback_ok_flag)) {
    stop(
      "No EIG ", role, " font is available (tried: ",
      paste(c(primary_chain, fallback_chain), collapse = ", "), ").",
      call. = FALSE
    )
  }
  family <- fallback_chain[fallback_ok_flag][[1L]]
  if (family %in% names(eig_generic_families)) family <- eig_generic_families[[family]]
  if (warn) {
    warning(
      "EIG ", role, " font: '", spec$primary_family, "' is not installed; using fallback '",
      family, "'. Install the EIG fonts (Source Serif and Open Sans).",
      call. = FALSE
    )
  }
  attr(family, "eig_primary") <- FALSE
  family
}

# Registers a family with base R's pdf() device, which ggplotGrob() measures text
# on: it knows only its own fonts, so each family is mapped to a standard one.
eig_register_base_pdf_fonts <- function(family, standard = c("Helvetica", "Times"),
                                        semibold = FALSE) {
  standard <- match.arg(standard)
  family <- as.vector(family)
  if (family %in% names(grDevices::pdfFonts())) return(invisible(family))
  metrics <- grDevices::pdfFonts()[[standard]]$metrics
  # Metrics order: plain, bold, italic, bold italic, symbol.
  if (semibold) metrics <- c(metrics[2L], metrics[2L], metrics[4L], metrics[4L], metrics[5L])
  registered <- stats::setNames(list(grDevices::Type1Font(family, metrics)), family)
  tryCatch(do.call(grDevices::pdfFonts, registered), error = function(e) NULL)
  invisible(family)
}

# A semibold alias for `family`, registered with systemfonts so devices built on it
# (ragg, svglite) draw the semibold weight. NULL when it cannot be registered, for
# example for a generic family; callers then fall back to face = "bold".
eig_semibold_family <- function(family) {
  if (!requireNamespace("systemfonts", quietly = TRUE)) return(NULL)
  alias <- paste(family, "EIG Semibold")
  if (alias %in% systemfonts::registry_fonts()$family) return(alias)
  registered_flag <- tryCatch(
    {
      systemfonts::register_variant(name = alias, family = family, weight = "semibold")
      TRUE
    },
    error = function(e) FALSE
  )
  if (registered_flag) alias else NULL
}

# Family and ggplot2 face for a typography role, honoring its token weight.
eig_role_font <- function(role_name, tokens, headline_family, body_family) {
  role <- tokens$EIG_TYPOGRAPHY$roles[[role_name]]
  is_headline_flag <- identical(role$family, tokens$EIG_TYPOGRAPHY$headline$primary_family)
  family <- if (is_headline_flag) headline_family else body_family
  standard <- if (is_headline_flag) "Times" else "Helvetica"
  eig_register_base_pdf_fonts(family, standard)
  if (identical(role$weight, "semibold")) {
    semibold_family <- eig_semibold_family(family)
    if (!is.null(semibold_family)) {
      eig_register_base_pdf_fonts(semibold_family, standard, semibold = TRUE)
      return(list(family = semibold_family, face = "plain"))
    }
    return(list(family = family, face = "bold"))
  }
  face <- if (identical(role$weight, "bold")) "bold" else "plain"
  list(family = family, face = face)
}

eig_role_size <- function(role_name, tokens) {
  tokens$EIG_TYPOGRAPHY$roles[[role_name]]$size_pt
}

# The point size of every type role for a theme. With base_size = NULL these are the token
# sizes, untouched. A number sets the body-text size (the axis_legend_table_body role) in
# points and scales the other roles by base_size over the token body size, rounded to 0.1 pt.
# No size goes below the print floor (sizing.text_floor_pt.print): a role the floor raises is
# reported in the warning, so a small panel never shrinks text below it silently.
eig_scaled_role_sizes <- function(tokens, base_size = NULL) {
  roles <- names(tokens$EIG_TYPOGRAPHY$roles)
  sizes <- vapply(roles, eig_role_size, numeric(1L), tokens = tokens)
  if (is.null(base_size)) return(sizes)
  if (!is.numeric(base_size) || length(base_size) != 1L || !is.finite(base_size) ||
      base_size <= 0) {
    stop("`base_size` must be NULL or one positive number of points.", call. = FALSE)
  }
  body_role <- "axis_legend_table_body"
  scale <- base_size / sizes[[body_role]]
  scaled <- floor(sizes * scale * 10 + 0.5) / 10
  scaled[[body_role]] <- base_size
  scaled <- eig_apply_text_floor(scaled, tokens)
  scaled
}

# Raises sizes below the print floor to it and warns once, naming each raised element.
eig_apply_text_floor <- function(sizes, tokens) {
  floor_pt <- tokens$EIG_SIZING$text_floor_pt$print
  below_flag <- sizes < floor_pt
  if (any(below_flag)) {
    warning(
      "EIG theme: base_size puts ", paste(names(sizes)[below_flag], collapse = ", "),
      " below the ", floor_pt, "pt print floor (sizing.text_floor_pt); raised to the floor.",
      call. = FALSE
    )
    sizes[below_flag] <- floor_pt
  }
  sizes
}

# `base_size` = NULL draws every text role at its token size. A number sets the body-text
# size in points and scales the title, subtitle, and caption with it (see
# eig_scaled_role_sizes); the text_floor_pt print floor still applies. Use it for small
# panels, where the default sizes crowd the plot.
eig_theme_ggplot <- function(tokens = NULL, base_size = NULL) {
  if (is.null(tokens)) tokens <- eig_load_tokens()
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required.", call. = FALSE)
  }
  role_sizes <- eig_scaled_role_sizes(tokens, base_size)
  headline_family <- eig_resolve_family("headline", tokens = tokens)
  body_family <- eig_resolve_family("body", tokens = tokens)
  # The body family is the theme's base family; the headline family is registered by
  # eig_role_font() when a role uses it. Both must be drawable on base pdf().
  eig_register_base_pdf_fonts(body_family, "Helvetica")
  title_font <- eig_role_font("chart_title", tokens, headline_family, body_family)
  subtitle_font <- eig_role_font("subtitle", tokens, headline_family, body_family)
  text_pt <- role_sizes[["axis_legend_table_body"]]
  black <- tokens$EIG_COLORS[["eig_black"]]
  white <- tokens$EIG_COLORS[["eig_white"]]

  # Titles stay in the image, flush left with the whole plot, in sentence case and
  # without a "Figure N." prefix; the document supplies the numbering. A plot with no
  # title (labs(title = NULL)) needs nothing from the theme.
  theme <- ggplot2::theme_minimal(base_size = text_pt, base_family = body_family) +
    ggplot2::theme(
      plot.title.position = "plot",
      plot.caption.position = "plot",
      text = ggplot2::element_text(family = body_family, color = black),
      plot.title = ggplot2::element_text(
        family = title_font$family,
        face = title_font$face,
        size = role_sizes[["chart_title"]],
        color = black,
        hjust = 0
      ),
      plot.subtitle = ggplot2::element_text(
        family = subtitle_font$family,
        face = subtitle_font$face,
        size = role_sizes[["subtitle"]],
        color = tokens$EIG_COLORS[["eig_teal_900"]],
        hjust = 0
      ),
      axis.title = ggplot2::element_text(size = text_pt, color = black),
      axis.text = ggplot2::element_text(size = text_pt, color = black),
      legend.title = ggplot2::element_text(size = text_pt, color = black),
      legend.text = ggplot2::element_text(size = text_pt, color = black),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(
        color = tokens$EIG_NEUTRALS[["eig_neutral_grid"]],
        linewidth = 0.3
      ),
      plot.background = ggplot2::element_rect(fill = white, color = NA),
      panel.background = ggplot2::element_rect(fill = white, color = NA),
      plot.caption = ggplot2::element_text(
        family = body_family,
        size = role_sizes[["notes_caption"]],
        color = tokens$EIG_NEUTRALS[["eig_neutral_caption"]],
        hjust = 0
      )
    )
  if (is.null(base_size)) return(theme)

  # Facet strip text is not a type role: ggplot2 inherits 0.8 times the body size, which
  # falls below the print floor for a small base_size. Hold it at the floor without a
  # warning, since the caller never asked for a size for it.
  strip_pt <- max(0.8 * text_pt, tokens$EIG_SIZING$text_floor_pt$print)
  theme + ggplot2::theme(strip.text = ggplot2::element_text(size = strip_pt, color = black))
}

# The theme at 6.5 in, with no text below 8 pt.
eig_theme_figure <- function(tokens = NULL) {
  if (is.null(tokens)) tokens <- eig_load_tokens()
  theme <- eig_theme_ggplot(tokens, base_size = text_floor_pt)
  theme + ggplot2::theme(
    strip.text = ggplot2::element_text(size = text_floor_pt),
    plot.caption = ggplot2::element_text(
      size = text_floor_pt, hjust = 0,
      color = tokens$EIG_NEUTRALS[["eig_neutral_caption"]],
      lineheight = 1.05
    ),
    legend.position = "bottom",
    legend.box = "vertical",
    legend.margin = ggplot2::margin(0, 0, 0, 0),
    legend.key.size = ggplot2::unit(0.9, "lines"),
    plot.margin = ggplot2::margin(6, 8, 6, 6)
  )
}

# Palette: one meaning per encoding -----------------------------------------------

# Color = sex; grey = context; line type = degree or age.
col_all <- unname(EIG_COLORS[["eig_teal_900"]])
col_sex <- c(
  "Women" = unname(EIG_COLORS[["eig_purple_800"]]),
  "Men" = unname(EIG_COLORS[["eig_cyan_700"]])
)
col_context <- unname(EIG_NEUTRALS[["eig_neutral_axis"]])
col_context_text <- unname(EIG_NEUTRALS[["eig_neutral_caption"]])
col_annotation <- unname(EIG_COLORS[["eig_black"]])
col_white <- unname(EIG_COLORS[["eig_white"]])
fill_period <- unname(EIG_NEUTRALS[["eig_neutral_fill_band"]])
lty_degree <- c("BA+" = "solid", "<BA" = "dashed", "All" = "solid")
lty_age <- c("22-29" = "solid", "30-54" = "11")
# Two-year age groups (Fact 10): 22-23 in focus, the others as context.
col_age_pair <- c(
  "22-23" = col_all,
  "24-25" = col_context,
  "26-27" = col_context,
  "28-29" = col_context
)
col_age_pair_text <- c(
  "22-23" = col_all,
  "24-25" = col_context_text,
  "26-27" = col_context_text,
  "28-29" = col_context_text
)
# The since-2016 figure also draws 24-25 in color.
col_age_pair_two <- replace(col_age_pair, "24-25",
                            unname(EIG_COLORS[["eig_green_500"]]))
col_age_pair_two_text <- replace(col_age_pair_text, "24-25",
                                 unname(EIG_COLORS[["eig_green_700"]]))

# Figure text ---------------------------------------------------------------------

figure_source_chr <- paste("Source: Author's analysis of IPUMS CPS basic",
                           "monthly files, 2026.")

# Purpose: wrap text to a character width.
wrap_text <- function(text_chr, width_int) {
  paste(strwrap(text_chr, width = width_int), collapse = "\n")
}

# Purpose: the caption: the note, wrapped, then the source line.
figure_caption <- function(short_note_chr, source_chr = figure_source_chr,
                          width_int = 104L) {
  paste0(wrap_text(short_note_chr, width_int), "\n", source_chr)
}
