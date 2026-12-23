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


## --- Fitting a figure to its size ------------------------------------------
## Plain numbers on log axes (0.001, 10, 1,000), never 1e-03
wm_lab_log <- function(x) ifelse(is.na(x), NA_character_, formatC(x, format = "fg", digits = 3, big.mark = ",", drop0trailing = TRUE))

## Wrap a long title, subtitle and caption to the width of the saved figure,
## so no text runs past the edge (characters per line from the font size:
## an average character is about half the font size wide).
.wm_wrap <- function(x, width_in, size_pt) {
  if (is.null(x) || !is.character(x) || !length(x) || is.na(x)) return(x)
  n <- max(20, floor(width_in * 72 / (0.52 * size_pt)))
  paste(vapply(strsplit(x, "\n", fixed = TRUE)[[1]], function(l) paste(strwrap(l, n), collapse = "\n"), ""), collapse = "\n")
}
wm_fit_text <- function(p, width_in) {
  th <- ggplot2::theme_get() + (if (inherits(p, "ggplot")) p$theme else NULL)
  s <- tryCatch(th$text$size, error = function(e) NULL) %||% 10
  rel <- function(el, d) { v <- tryCatch(th[[el]]$size, error = function(e) NULL); if (is.numeric(v)) v else if (inherits(v, "rel")) s * as.numeric(v) else s + d }
  wrap_labels <- function(lab) {
    lab$title <- .wm_wrap(lab$title, width_in, rel("plot.title", 0))
    lab$subtitle <- .wm_wrap(lab$subtitle, width_in, rel("plot.subtitle", -1))
    lab$caption <- .wm_wrap(lab$caption, width_in, rel("plot.caption", -1))
    lab
  }
  if (inherits(p, "patchwork") && !is.null(p$patches$annotation)) p$patches$annotation <- wrap_labels(p$patches$annotation)
  if (inherits(p, "ggplot")) p$labels <- wrap_labels(p$labels)
  p
}
## A colour bar below or above the plot gets room for its labels
wm_fit_colourbar <- function(p, width_in) {
  if (!inherits(p, "ggplot") || inherits(p, "patchwork")) return(p)
  th <- ggplot2::theme_get() + p$theme
  pos <- tryCatch(th$legend.position, error = function(e) "right")
  if (!is.character(pos) || !pos %in% c("bottom", "top")) return(p)
  b <- tryCatch(ggplot2::ggplot_build(p), error = function(e) NULL); if (is.null(b)) return(p)
  for (a in c("fill", "colour")) {
    sc <- b$plot$scales$get_scales(a)
    if (!is.null(sc) && inherits(sc, "ScaleContinuous") && !identical(sc$guide, "none") && !inherits(sc$guide, "Guide")) {
      g <- ggplot2::guide_colourbar(barwidth = grid::unit(min(4, 0.4 * width_in), "in"), barheight = grid::unit(0.14, "in"), title.vjust = 0.8)
      p <- p + do.call(ggplot2::guides, stats::setNames(list(g), a))
    } else if (!is.null(sc) && inherits(sc, "ScaleDiscrete") && !identical(sc$guide, "none") && !inherits(sc$guide, "Guide")) {
      ## a discrete legend wider than the figure: as many columns as fit
      lab <- tryCatch(as.character(sc$get_labels()), error = function(e) character(0))
      if (length(lab)) {
        s_pt <- (tryCatch(th$text$size, error = function(e) NULL) %||% 10) - 1
        per_line <- 0.92 * width_in * 72 / (0.58 * s_pt)            # characters across, with the margins
        if (sum(nchar(lab) + 6) > per_line) {
          nc <- max(1, floor(per_line / (max(nchar(lab)) + 6)))
          p <- p + do.call(ggplot2::guides, stats::setNames(list(ggplot2::guide_legend(ncol = nc, byrow = TRUE)), a))
        }
      }
    }
  }
  p
}
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

## save with a white background at PLOT_DPI; width/height in mm when units = "mm"
wm_save <- function(file, plot = ggplot2::last_plot(), width = 7, height = 5, units = "in", dpi = get0("PLOT_DPI", ifnotfound = 300), ...) {
  w_in <- switch(units, `in` = width, mm = width / 25.4, cm = width / 2.54, px = width / dpi, width)
  plot <- wm_fit_colourbar(wm_fit_text(plot, w_in), w_in)
  ggplot2::ggsave(file, plot, width = width, height = height, units = units, dpi = dpi, bg = "white", ...)
  invisible(file)
}
## ggsave() in the pipeline scripts goes through the same fitting (wrapped
## titles, room for colour bars, white background); ggplot2::ggsave() is untouched.
ggsave <- function(filename, plot = ggplot2::last_plot(), device = NULL, path = NULL, scale = 1, width = NA, height = NA,
                   units = c("in", "cm", "mm", "px"), dpi = get0("PLOT_DPI", ifnotfound = 300), limitsize = TRUE, bg = "white", ...) {
  units <- match.arg(units)
  if (is.na(width)) width <- grDevices::dev.size(units = if (units == "px") "in" else units)[1] * (if (units == "px") dpi else 1)
  w_in <- switch(units, `in` = width, mm = width / 25.4, cm = width / 2.54, px = width / dpi) * scale
  if (inherits(plot, c("ggplot", "patchwork"))) plot <- tryCatch(wm_fit_colourbar(wm_fit_text(plot, w_in), w_in), error = function(e) plot)
  ggplot2::ggsave(filename, plot, device = device, path = path, scale = scale, width = width, height = height, units = units,
                  dpi = dpi, limitsize = limitsize, bg = bg, ...)
}

if (isTRUE(getOption("wmed.theme", TRUE)) && requireNamespace("ggplot2", quietly = TRUE)) ggplot2::theme_set(wm_theme())
## the project's palettes as ggplot2's defaults: Okabe-Ito first for groups, viridis for values
if (isTRUE(getOption("wmed.theme", TRUE))) options(
  ggplot2.discrete.colour = function(...) ggplot2::scale_colour_manual(..., values = c(wm_fg_colours(24), grDevices::hcl.colors(60, "Dark 3"))),
  ggplot2.discrete.fill = function(...) ggplot2::scale_fill_manual(..., values = c(wm_fg_colours(24), grDevices::hcl.colors(60, "Dark 3"))),
  ggplot2.continuous.colour = "viridis", ggplot2.continuous.fill = "viridis")
