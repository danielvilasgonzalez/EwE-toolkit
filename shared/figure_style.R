## EwE-toolkit - shared figure style. This file: shared/figure_style.R
## =================================================================
## figure_style.R
## Created by: Daniel Vilas
##
## One look for every ggplot2 figure of the toolkit (pipeline scripts, the
## builder page and the apps), following the project's figure rules:
##   - open frame: axis lines left and bottom, ticks outward, no box
##   - no grid by default; grid = "y" / "x" / "xy" adds faint major lines
##     where values must be read off a far axis (dot plots, long bars)
##   - three text sizes, by role (base_size = s):
##       titles, axis titles, facet titles, legend titles   s
##       legend text, captions, annotations                 s - 1
##       tick labels                                        s - 2
##   - titles regular weight, left-aligned to the plot; legends frameless,
##     below the plot; white background (no transparency in saved files)
##   - black text (grey #6B6B6B only for secondary text), so contrast stays
##     above 4.5:1 on white
## Colours: wm_fg_colours(n) - Okabe-Ito first (colour-blind safe), then
## qualitative palettes; continuous values: viridis; signed values: a
## diverging scale centred on the meaningful zero (wm_diverging()).
## Saving: wm_save() - white background, PLOT_DPI (default 300), size in mm
## or inches; prints the saved size so it can be checked against the use
## (one journal column 89 mm, page width 183 mm, slide 338 mm).
##
## Set options(wmed.theme = FALSE) before sourcing to keep ggplot2's default.

wm_theme <- function(base_size = 10, grid = c("none", "y", "x", "xy"), legend = "bottom", base_family = "") {
  grid <- match.arg(grid)
  s <- base_size
  g_line <- ggplot2::element_line(colour = "grey90", linewidth = 0.3)
  ggplot2::theme_classic(base_size = s, base_family = base_family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = "black"),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      axis.line = ggplot2::element_line(colour = "black", linewidth = 0.35),
      axis.ticks = ggplot2::element_line(colour = "black", linewidth = 0.35),
      axis.ticks.length = ggplot2::unit(2.5, "pt"),
      axis.title = ggplot2::element_text(size = s),
      axis.text = ggplot2::element_text(size = s - 2, colour = "black"),
      plot.title = ggplot2::element_text(size = s, face = "plain", hjust = 0),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(size = s - 1, colour = "#6B6B6B", hjust = 0),
      plot.caption = ggplot2::element_text(size = s - 1, colour = "#6B6B6B", hjust = 0),
      plot.caption.position = "plot",
      strip.background = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(size = s, face = "plain", hjust = 0),
      legend.title = ggplot2::element_text(size = s),
      legend.text = ggplot2::element_text(size = s - 1),
      legend.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_blank(),
      legend.position = legend,
      panel.grid.major.y = if (grid %in% c("y", "xy")) g_line else ggplot2::element_blank(),
      panel.grid.major.x = if (grid %in% c("x", "xy")) g_line else ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank()
    )
}

## a map: same sizes, a thin frame and no axis lines (coordinates as ticks)
wm_theme_map <- function(base_size = 10, legend = "right") {
  wm_theme(base_size, legend = legend) +
    ggplot2::theme(axis.line = ggplot2::element_blank(),
                   panel.border = ggplot2::element_rect(colour = "black", fill = NA, linewidth = 0.35))
}

## n distinct colours for groups or fleets: Okabe-Ito first (colour-blind safe), then the
## Dark2 and Set2 qualitative palettes; past 24, an HCL palette (label such series directly)
wm_fg_colours <- function(n) {
  base <- c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#CC79A7", "#56B4E9", "#F0E442", "#000000",
            "#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02", "#A6761D", "#666666",
            "#66C2A5", "#FC8D62", "#8DA0CB", "#E78AC3", "#A6D854", "#FFD92F", "#E5C494", "#B3B3B3")
  if (n <= length(base)) base[seq_len(n)] else grDevices::hcl.colors(n, "Dark 3")
}

## signed values (differences, % change, log ratios): blue-white-red centred on `midpoint`
## (0 for differences, 1 for ratios), with symmetric limits so equal changes look equal
wm_diverging <- function(name = NULL, midpoint = 0, limit = NULL, aesthetics = "fill", ...) {
  ggplot2::scale_fill_gradient2(name = name, low = "#b2182b", mid = "white", high = "#2166ac", midpoint = midpoint,
                                limits = if (!is.null(limit)) midpoint + c(-1, 1) * limit else NULL,
                                oob = scales::squish, aesthetics = aesthetics, ...)
}

## save with a white background at PLOT_DPI; width/height in mm when units = "mm"
wm_save <- function(file, plot, width, height, units = "in", dpi = get0("PLOT_DPI", ifnotfound = 300), ...) {
  ggplot2::ggsave(file, plot, width = width, height = height, units = units, dpi = dpi, bg = "white", ...)
  invisible(file)
}

if (isTRUE(getOption("wmed.theme", TRUE)) && requireNamespace("ggplot2", quietly = TRUE)) ggplot2::theme_set(wm_theme())
