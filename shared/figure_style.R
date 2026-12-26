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
## qualitative palettes; continuous values: light-to-dark YlGnBu (HCL, perceptually ordered); signed values: a
## diverging scale centred on the meaningful zero (wm_diverging()).
## Saving: ggsave() / wm_save() - every figure goes through wm_finish() (below),
## so all figures share text sizes, frame and colours whatever the script set,
## and every PNG is WM_PX_WIDTH pixels wide.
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

## --- One look for every saved figure ----------------------------------------
## wm_finish() is applied by ggsave()/wm_save() to every figure, whatever the
## script set, so all figures read the same at the same size on screen:
##   - text by role, scaled to the figure's width as if it were drawn 183 mm
##     (one page) wide: titles, axis titles, facet and legend titles 10 pt;
##     subtitles, captions, legend text, labels 9 pt; tick labels 8 pt;
##     figures with many panels one step smaller, never below 7 pt
##   - labels that do not fit at 7 pt make the figure taller (never smaller
##     text); more than WM_MAX_PANELS facets are split into pages
##   - every PNG is the same number of pixels wide (WM_PX_WIDTH), so text
##     comes out the same size in every file
##   - open frame (axis lines, no box), maps framed; faint grid only where
##     the script asked for one; no grey facet strips
##   - tick labels on long category axes shrink until they no longer overlap
##   - the same colour for the same thing in every figure (wm_role_colours):
##     this model blue, reference models fixed colours, flagged values
##     vermillion, plausible grey, catch vermillion and biomass blue, fleets
##     and countries fixed; continuous values viridis; signed values
##     blue-white-red around the meaningful centre
## readable: kept for old calls; the 7 pt floor and the extra height now apply to every figure.
## base_pt: a fixed title size in points instead (plots on a web page, where
## text should be the same size on screen whatever the plot width).
WM_REF_WIDTH_IN <- 7.2                     # 183 mm, a journal page width
WM_BASE_PT <- 10                           # 10 / 9 / 8 pt at that width; never below 7 pt
if (!exists("WM_PX_WIDTH")) WM_PX_WIDTH <- 3000   # every PNG this many pixels wide (sharp when zoomed)
if (!exists("WM_MAX_PANELS")) WM_MAX_PANELS <- 30  # more facets than this: split into pages of WM_PAGE_PANELS
if (!exists("WM_PAGE_PANELS")) WM_PAGE_PANELS <- 24

## colour by role: names are matched (case-insensitive regular expressions)
## against the legend entries; used when every entry of a legend matches
wm_role_colours <- list(
  models = c("^this model.*survey" = "#56B4E9", "^this model.*(z|stanza)" = "#0072B2", "^(this model|new pipeline|model)\\b" = "#0072B2",
             "1995" = "#E69F00", "nwmed" = "#009E73", "ecobase" = "#7F7F7F", "golem|gulf of lion" = "#CC79A7",
             "port-cros" = "#882255", "^stock assessment.*fbar" = "#000000", "assessment" = "#555555",
             "^survey|medits|medias" = "#56B4E9", "literature" = "#E69F00", "^other$" = "#BBBBBB", "^none$" = "#BBBBBB",
             "^higher$" = "#D55E00", "^lower$" = "#0072B2"),
  catch_biomass = c("^catch" = "#D55E00", "^biomass" = "#0072B2", "discard" = "#E69F00", "landing" = "#882255", "effort" = "#009E73"),
  flags = c("review|outside|large|check|> ?1|above|outlier|flag|^true$|removed|^yes$" = "#D55E00",
            "^0\\.5 < f" = "#E69F00",
            "plausible|within|^ok|<= ?0\\.5|^false$|kept|^no$|typical" = "#7F7F7F"),
  countries = c("spain" = "#E69F00", "france" = "#0072B2", "italy" = "#009E73", "malta" = "#F0E442", "tunisia" = "#CC79A7",
                "algeria" = "#D55E00", "morocco" = "#56B4E9", "libya" = "#882255", "all countries" = "#000000"),
  fleets = c("bottom trawl" = "#0072B2", "midwater trawls \\(nei\\)" = "#88CCEE", "midwater trawl" = "#56B4E9",
             "^trawls.*n.?e.?i" = "#332288", "purse seine" = "#E69F00", "drifting longline" = "#882255",
             "set longline" = "#AA4499", "longline" = "#CC79A7", "hooks" = "#009E73",
             "artisanal|small.scale" = "#D55E00", "recreational" = "#F0E442", "unclassified|^other" = "#999999"))
.wm_match_role <- function(lv) {
  lv <- as.character(lv); lv <- lv[!is.na(lv)]
  if (!length(lv)) return(NULL)
  for (r in wm_role_colours) {
    col <- vapply(lv, function(x) { h <- which(vapply(names(r), function(k) grepl(k, x, ignore.case = TRUE, perl = TRUE), TRUE)); if (length(h)) r[[h[1]]] else NA_character_ }, "")
    if (!anyNA(col)) {
      ## two entries that would share a colour (e.g. two flags): keep the script's colours
      if (length(lv) > 1 && length(unique(col)) == 1) return(NULL)
      return(stats::setNames(col, lv))
    }
  }
  NULL
}
.wm_viridis <- function() scales::gradient_n_pal(grDevices::hcl.colors(256, "YlGnBu", rev = TRUE))   # light (low) to dark blue (high), perceptually ordered
.wm_div <- function() scales::gradient_n_pal(c("#2166AC", "#92C5DE", "#F7F7F7", "#F4A582", "#B2182B"))

.wm_recolour <- function(p, b) {
  p$scales <- p$scales$clone()
  for (a in c("colour", "fill")) {
    built <- tryCatch(b$plot$scales$get_scales(a), error = function(e) NULL)
    if (is.null(built)) next
    i <- which(vapply(p$scales$scales, function(s) a %in% s$aesthetics, TRUE))
    if (inherits(built, "ScaleDiscrete")) {
      pal <- .wm_match_role(built$get_limits())
      if (is.null(pal)) next
      if (length(i)) { sc <- p$scales$scales[[i[1]]]; sc$palette <- function(n) pal; sc$na.value <- "grey80" }
      else p$scales$add(ggplot2::discrete_scale(a, "manual", function(n) pal, na.value = "grey80"))
    } else if (inherits(built, "ScaleContinuous") && !inherits(built, "ScaleBinned") && length(i)) {
      sc <- p$scales$scales[[i[1]]]
      div <- .wm_is_diverging(sc)
      sc$palette <- if (div) .wm_div() else .wm_viridis()
    }
  }
  p
}

## a diverging scale: the script centred it (scale_*_gradient2, a "mid" rescaler)
## or its colours are light in the middle with two different dark ends
.wm_is_diverging <- function(sc) {
  r <- tryCatch(ggplot2:::fetch_ggproto(sc, "rescaler"), error = function(e) NULL)
  if (is.function(r) && !is.null(environment(r)$mid)) return(TRUE)
  cols <- tryCatch(sc$palette(c(0, 0.5, 1)), error = function(e) NULL)
  if (is.null(cols) || length(cols) != 3 || anyNA(cols)) return(FALSE)
  lab <- grDevices::convertColor(t(grDevices::col2rgb(cols)) / 255, from = "sRGB", to = "Lab")
  hue <- atan2(lab[, 3], lab[, 2]) * 180 / pi; chroma <- sqrt(lab[, 2]^2 + lab[, 3]^2)
  dh <- abs(((hue[1] - hue[3]) + 180) %% 360 - 180)
  lab[2, 1] > max(lab[c(1, 3), 1]) + 10 && chroma[2] < 25 && all(chroma[c(1, 3)] > 25) && dh > 90
}
## small multiples: facet titles wrapped to the panel width, and at most 3 to 4 labels on a narrow continuous x axis
.wm_fit_panels <- function(p, b, width_in, strip_pt, tick_pt, k) {
  ncol_p <- max(b$layout$layout$COL); pw <- 0.9 * width_in / ncol_p
  lab <- p$facet$params$labeller
  if (is.function(lab) && !isTRUE(attr(lab, "wm_wrapped"))) {
    n <- max(8, floor(pw * 72 / (0.6 * strip_pt)))
    rewrap <- function(v) if (is.character(v)) vapply(v, function(x) paste(strwrap(gsub("\n", " ", x, fixed = TRUE), n), collapse = "\n"), "", USE.NAMES = FALSE) else v
    new <- function(labels) lapply(lab(labels), rewrap)
    class(new) <- c("function", "labeller"); attr(new, "wm_wrapped") <- TRUE
    p$facet$params$labeller <- new
  }
  sc <- b$plot$scales$get_scales("x")
  if (!is.null(sc) && inherits(sc, "ScaleContinuous") && !inherits(sc, "ScaleContinuousDate") && !inherits(sc, "ScaleContinuousDatetime")) {
    labs <- tryCatch(b$layout$panel_params[[1]]$x$get_labels(), error = function(e) NULL)
    labs <- labs[!is.na(labs)]
    need <- sum(nchar(as.character(labs)) + 2) * 0.55 * tick_pt / 72
    if (length(labs) > 2 && need > pw) {
      i <- which(vapply(p$scales$scales, function(s) "x" %in% s$aesthetics, TRUE))
      if (length(i)) { p$scales <- p$scales$clone(); s2 <- p$scales$scales[[i[1]]]
        if (inherits(s2$breaks, "waiver")) s2$n.breaks <- 3 }
      else p <- p + ggplot2::scale_x_continuous(n.breaks = 3)
    }
  }
  p
}
.wm_el <- function(th, el) tryCatch(ggplot2::calc_element(el, th), error = function(e) NULL)
.wm_shown <- function(th, el) { e <- .wm_el(th, el); !is.null(e) && !inherits(e, "element_blank") }

wm_finish <- function(p, width_in, height_in = 0.7 * width_in, readable = TRUE, base_pt = NULL, sub_width_in = width_in) {
  .k <- function() if (is.null(base_pt)) max(0.75, width_in / WM_REF_WIDTH_IN) else base_pt / WM_BASE_PT
  if (inherits(p, "patchwork")) {
    np <- length(p$patches$plots) + 1L
    nc <- p$patches$layout$ncol %||% (if (!is.null(p$patches$layout$nrow)) ceiling(np / p$patches$layout$nrow) else ceiling(sqrt(np)))
    nr <- ceiling(np / nc); w_sub <- width_in / nc; h_sub <- height_in / nr
    ## width of each part: from widths = c(...) when given, else equal
    wd <- p$patches$layout$widths
    w_part <- if (is.numeric(wd) && length(wd) == nc && nr == 1) width_in * wd / sum(wd) else rep(w_sub, np)
    w_part <- rep_len(w_part, np)
    if (length(p$patches$plots)) p$patches$plots <- Map(function(q, w) wm_fit_colourbar(wm_finish(q, width_in, h_sub, readable, base_pt, w), w), p$patches$plots, w_part[-np])
    cl <- class(p); class(p) <- setdiff(cl, "patchwork"); p <- wm_fit_colourbar(wm_finish(p, width_in, h_sub, readable, base_pt, w_part[np]), w_part[np])
    need <- max(0, unlist(lapply(c(p$patches$plots, list(p)), function(q) attr(q, "wm_need_height")))) * nr
    class(p) <- cl
    attr(p, "wm_need_height") <- if (need > height_in) min(need, 48) else NULL
    k <- .k(); B <- WM_BASE_PT * k
    p$patches$annotation$theme <- ggplot2::theme(plot.title = ggplot2::element_text(size = B, face = "plain", hjust = 0),
                                                 plot.subtitle = ggplot2::element_text(size = B - k, colour = "#6B6B6B", hjust = 0),
                                                 plot.caption = ggplot2::element_text(size = B - k, colour = "#6B6B6B", hjust = 0))
    return(p)
  }
  if (!inherits(p, "ggplot")) return(p)
  k <- .k(); B <- WM_BASE_PT * k
  th <- ggplot2::theme_get() + p$theme
  b <- tryCatch(ggplot2::ggplot_build(p), error = function(e) NULL)
  n_pan <- if (is.null(b)) 1L else nrow(b$layout$layout)
  dense <- n_pan > 12; very_dense <- n_pan > 24
  is_map <- inherits(p$coordinates, "CoordSf")
  txt <- function(size, ...) ggplot2::element_text(size = size, ...)
  ## many small panels: facet titles and tick labels one step smaller
  floor_pt <- 0.7 * B                                    # 7 pt at page width
  tick <- max(floor_pt, if (very_dense) B - 3 * k else B - 2 * k)
  strip <- max(floor_pt + k, if (very_dense) B - 2 * k else if (dense) B - k else B)
  set <- list(text = txt(B, colour = "black"),
              plot.title = txt(B, face = "plain", hjust = 0),
              plot.subtitle = txt(B - k, colour = "#6B6B6B", hjust = 0),
              plot.caption = txt(B - k, colour = "#6B6B6B", hjust = 0),
              axis.title = txt(B), axis.text = txt(tick, colour = "black"),
              axis.text.x = txt(tick), axis.text.y = txt(tick),
              strip.text = txt(strip, hjust = 0, face = "plain"),
              strip.text.x = txt(strip, hjust = 0), strip.text.y = txt(strip),
              legend.title = txt(B), legend.text = txt(B - k))
  ## text the script hid stays hidden; tick labels of dense heatmaps keep their size
  keep <- names(set)[vapply(names(set), function(el) .wm_shown(th, el), TRUE)]
  ## long category axes: tick labels small enough not to overlap
  need_h <- 0
  if (!is.null(b)) {
    pp <- b$layout$panel_params[[1]]; lay <- b$layout$layout
    nrow_p <- max(lay$ROW); ncol_p <- max(lay$COL)
    h_in <- height_in
    for (ax in c("y", "x")) {
      lab <- tryCatch(pp[[ax]]$get_labels(), error = function(e) NULL)
      if (is.null(lab)) next
      lab <- lab[!is.na(lab)]                           # a break outside the data range has no label
      if (!length(lab)) next
      n <- length(lab)
      avail <- if (ax == "y") 0.8 * h_in * 72 / nrow_p else 0.85 * sub_width_in * 72 / ncol_p
      cap <- avail / (n * 1.2)
      if (ax == "x") {
        ## the angle of the x axis that is drawn (top or bottom)
        ang <- max(abs(c(tryCatch(ggplot2::calc_element("axis.text.x.bottom", th)$angle, error = function(e) 0),
                         if (identical(tryCatch(pp$x$position, error = function(e) NULL), "top") || any(vapply(p$scales$scales, function(s) "x" %in% s$aesthetics && identical(s$position, "top"), TRUE)))
                           tryCatch(ggplot2::calc_element("axis.text.x.top", th)$angle, error = function(e) 0))), na.rm = TRUE)
        if (!isTRUE(abs(ang) >= 45)) {
          ## upright category labels side by side: small enough to fit the panel width
          if (!is.character(lab) || suppressWarnings(!anyNA(as.numeric(lab)))) next
          cap <- tick * avail / max(1, sum((nchar(lab) + 2) * 0.55 * tick))
          if (cap >= tick) next
          for (el in c("axis.text.x", "axis.text.x.top", "axis.text.x.bottom")) set[[el]] <- txt(max(floor_pt, cap))
          ## still too wide at the smallest size: wrap each label to its slot
          if (cap < floor_pt) {
            n_ch <- max(4, floor(avail / n / (0.55 * floor_pt)) - 1)
            wrap_fun <- function(x) vapply(as.character(x), function(v) paste(strwrap(v, n_ch), collapse = "\n"), "", USE.NAMES = FALSE)
            i <- which(vapply(p$scales$scales, function(s) "x" %in% s$aesthetics, TRUE))
            if (length(i)) { p$scales <- p$scales$clone(); sx <- p$scales$scales[[i[1]]]
              if (inherits(sx$labels, "waiver")) sx$labels <- wrap_fun
              else if (is.character(sx$labels)) sx$labels <- wrap_fun(sx$labels) }
            else p <- p + ggplot2::scale_x_discrete(labels = wrap_fun)
          }
          keep <- union(keep, c("axis.text.x.top", "axis.text.x.bottom")[vapply(c("axis.text.x.top", "axis.text.x.bottom"), function(el) .wm_shown(th, el), TRUE)])
          next
        }
      }
      if (n < 12) next
      el <- paste0("axis.text.", ax)
      if (cap < tick) set[[el]] <- txt(max(floor_pt, cap))
      ## labels that do not fit at the smallest size: the figure needs more height
      if (ax == "y" && cap < floor_pt) need_h <- max(need_h, height_in * floor_pt / cap)
    }
  }
  lw <- 0.4 * k
  more <- list(plot.background = ggplot2::element_rect(fill = "white", colour = NA),
               panel.background = ggplot2::element_rect(fill = "white", colour = NA),
               strip.background = ggplot2::element_blank(),
               legend.background = ggplot2::element_blank(), legend.key = ggplot2::element_blank(),
               plot.title.position = "plot", plot.caption.position = "plot",
               axis.ticks.length = grid::unit(2.5 * k, "pt"),
               panel.grid.minor = ggplot2::element_blank())
  ## panel drawn over the data (panel.ontop, e.g. a graticule over maps): a white panel would hide every layer
  if (isTRUE(tryCatch(ggplot2::calc_element("panel.ontop", th), error = function(e) FALSE))) more$panel.background <- ggplot2::element_rect(fill = NA, colour = NA)
  if (is_map) {
    more$panel.border <- ggplot2::element_rect(colour = "black", fill = NA, linewidth = lw)
    more$axis.line <- ggplot2::element_blank()
  } else {
    more$panel.border <- ggplot2::element_blank()
    if (.wm_shown(th, "axis.line.x.bottom") || .wm_shown(th, "panel.border") || !.wm_shown(th, "axis.line")) more$axis.line <- ggplot2::element_line(colour = "black", linewidth = lw)
  }
  if (.wm_shown(th, "axis.ticks")) more$axis.ticks <- ggplot2::element_line(colour = "black", linewidth = lw)
  for (g in c("panel.grid.major.x", "panel.grid.major.y")) if (.wm_shown(th, g)) more[[g]] <- ggplot2::element_line(colour = "grey90", linewidth = 0.3 * k)
  p <- p + do.call(ggplot2::theme, c(set[intersect(names(set), keep)], more))
  ## labels drawn as text: no larger than the legend text, labels beside points no smaller than tick labels
  for (i in seq_along(p$layers)) {
    L <- p$layers[[i]]; g <- class(L$geom)[1]
    if (!g %in% c("GeomText", "GeomLabel", "GeomTextRepel", "GeomLabelRepel")) next
    s <- L$aes_params$size %||% L$geom$default_aes$size %||% 3.88
    if (!is.numeric(s)) next
    s2 <- min(s, (B - k) / ggplot2::.pt)                         # no larger than legend text
    s2 <- max(s2, (0.6 * B) / ggplot2::.pt)    # numbers on marks: at least 6 pt at page width
    L$aes_params$size <- s2
  }
  if (!is.null(b)) p <- tryCatch(.wm_recolour(p, b), error = function(e) p)
  if (!is.null(b) && n_pan > 1) p <- tryCatch(.wm_fit_panels(p, b, width_in, strip, tick, k), error = function(e) p)
  attr(p, "wm_need_height") <- if (need_h > height_in) min(need_h, 48) else NULL
  p
}

## Save one figure: wm_finish(), wrapped titles, legends that fit, white
## background, and the same pixel width for every PNG (WM_PX_WIDTH), so text is
## the same size in every file. PNGs with ragg when installed (faster, same look).
.wm_png_device <- function(filename, device) {
  if (is.null(device) && grepl("\\.png$", filename, ignore.case = TRUE) && requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else device
}
.wm_prepare <- function(plot, w_in, h_in, readable) {
  if (!inherits(plot, c("ggplot", "patchwork"))) return(plot)
  tryCatch(wm_fit_colourbar(wm_fit_text(wm_finish(plot, w_in, h_in, readable), w_in), w_in), error = function(e) {
    message("[figure_style] figure kept as drawn: ", conditionMessage(e)); plot })
}
## facets of a facet_wrap plot, in panel order (NULL when not facet_wrap)
.wm_facet_pages <- function(plot) {
  if (!inherits(plot, "ggplot") || inherits(plot, "patchwork") || !inherits(plot$facet, "FacetWrap")) return(NULL)
  b <- tryCatch(ggplot2::ggplot_build(plot), error = function(e) NULL); if (is.null(b)) return(NULL)
  lay <- b$layout$layout; vars <- names(plot$facet$params$facets)
  if (!length(vars) || !all(vars %in% names(lay)) || nrow(lay) <= WM_MAX_PANELS) return(NULL)
  lay <- lay[order(lay$PANEL), vars, drop = FALSE]
  split(lay, ceiling(seq_len(nrow(lay)) / WM_PAGE_PANELS))
}
## one file per page: name.png (page 1), name_p2.png, ...; panels keep their size
.wm_save_pages <- function(filename, plot, pages, w_in, h_in, readable, save_fun) {
  vars <- names(pages[[1]]); n_all <- sum(vapply(pages, nrow, 1L))
  nc <- plot$facet$params$ncol %||% ceiling(sqrt(n_all))
  k <- max(0.75, w_in / WM_REF_WIDTH_IN)
  row_h <- max(h_in / ceiling(n_all / nc), 0.75 * w_in / nc + 0.45 * k)   # panels about as tall as wide, plus their facet title
  keep_data <- plot$data; keep_layers <- lapply(plot$layers, function(L) L$data)
  on.exit({ for (i in seq_along(plot$layers)) plot$layers[[i]]$data <- keep_layers[[i]] }, add = TRUE)
  key <- function(d) do.call(paste, c(lapply(vars, function(v) as.character(d[[v]])), sep = "\r"))
  files <- character(0)
  for (pg in seq_along(pages)) {
    want <- key(pages[[pg]])
    flt <- function(d) if (is.data.frame(d) && all(vars %in% names(d))) d[key(d) %in% want, , drop = FALSE] else d
    q <- plot; q$data <- flt(keep_data)
    for (i in seq_along(q$layers)) q$layers[[i]]$data <- flt(keep_layers[[i]])
    q <- q + ggplot2::labs(title = paste0(plot$labels$title %||% "", if (length(plot$labels$title)) "  " else "", "(", pg, " of ", length(pages), ")"))
    hp <- ceiling(nrow(pages[[pg]]) / nc) * row_h + 1.6 * k        # + title, axis labels and legend
    f <- if (pg == 1) filename else sub("(\\.[A-Za-z]+)$", paste0("_p", pg, "\\1"), filename)
    save_fun(f, q, w_in, hp); files <- c(files, f)
  }
  message("[figure_style] ", basename(filename), ": ", n_all, " panels, saved as ", length(pages), " pages")
  invisible(files)
}
.wm_save_one <- function(filename, plot, w_in, h_in, readable, device = NULL, bg = "white", ...) {
  pages <- .wm_facet_pages(plot)
  inner <- function(f, q, w, h) {
    q2 <- .wm_prepare(q, w, h, readable)
    h2 <- attr(q2, "wm_need_height") %||% h
    if (h2 > h) q2 <- .wm_prepare(q, w, h2, readable)
    ggplot2::ggsave(f, q2, device = .wm_png_device(f, device), width = w, height = h2, units = "in",
                    dpi = WM_PX_WIDTH / w, limitsize = FALSE, bg = bg, ...)
  }
  if (!is.null(pages)) return(.wm_save_pages(filename, plot, pages, w_in, h_in, readable, inner))
  inner(filename, plot, w_in, h_in)
  invisible(filename)
}
wm_save <- function(file, plot = ggplot2::last_plot(), width = 7.2, height = 5, units = "in", readable = TRUE, ...) {
  f <- switch(units, `in` = 1, mm = 1 / 25.4, cm = 1 / 2.54, 1)
  .wm_save_one(file, plot, width * f, height * f, readable, ...)
}
## ggsave() in the scripts goes through the same steps; ggplot2::ggsave() is
## untouched. dpi is set from WM_PX_WIDTH; readable = FALSE for dense heatmaps.
ggsave <- function(filename, plot = ggplot2::last_plot(), device = NULL, path = NULL, scale = 1, width = NA, height = NA,
                   units = c("in", "cm", "mm", "px"), dpi = NULL, limitsize = FALSE, bg = "white", readable = TRUE, ...) {
  units <- match.arg(units)
  if (is.na(width)) width <- switch(units, `in` = 7.2, mm = 183, cm = 18.3, px = 2160)
  if (is.na(height)) height <- width * 0.7
  f <- switch(units, `in` = 1, mm = 1 / 25.4, cm = 1 / 2.54, px = 1 / 300)
  if (!is.null(path)) filename <- file.path(path, filename)
  .wm_save_one(filename, plot, width * f * scale, height * f * scale, readable, device = device, bg = bg, ...)
}

## Plots on an app page: renderPlot() that passes every ggplot through
## wm_finish() with titles at base_pt on screen (the same look as saved figures).
## In an app: renderPlot <- wm_render_plot   (after sourcing this file)
wm_render_plot <- function(expr, ..., env = parent.frame(), quoted = FALSE, base_pt = 14) {
  if (!quoted) expr <- substitute(expr)
  f <- shiny::exprToFunction(expr, env, quoted = TRUE)
  shiny::renderPlot({
    p <- f()
    if (inherits(p, c("ggplot", "patchwork"))) tryCatch(wm_finish(p, 10, 7, base_pt = base_pt), error = function(e) p) else p
  }, ...)
}

if (isTRUE(getOption("wmed.theme", TRUE)) && requireNamespace("ggplot2", quietly = TRUE)) ggplot2::theme_set(wm_theme())
## the project's palettes as ggplot2's defaults: Okabe-Ito first for groups, viridis for values
if (isTRUE(getOption("wmed.theme", TRUE))) options(
  ggplot2.discrete.colour = function(...) ggplot2::scale_colour_manual(..., values = c(wm_fg_colours(24), grDevices::hcl.colors(60, "Dark 3"))),
  ggplot2.discrete.fill = function(...) ggplot2::scale_fill_manual(..., values = c(wm_fg_colours(24), grDevices::hcl.colors(60, "Dark 3"))),
  ggplot2.continuous.colour = function(...) ggplot2::scale_colour_gradientn(..., colours = grDevices::hcl.colors(256, "YlGnBu", rev = TRUE)),
  ggplot2.continuous.fill = function(...) ggplot2::scale_fill_gradientn(..., colours = grDevices::hcl.colors(256, "YlGnBu", rev = TRUE)))
