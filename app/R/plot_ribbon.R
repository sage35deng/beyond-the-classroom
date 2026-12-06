#' The expectation ribbon chart (Figure 2 right)
#'
#' Ribbon = what schools in a similar setting achieve (middle 80% light, middle 50% darker, typical line), across
#' the x-axis variable. Dots = the schools in the current map view. School A: orange marker with a dashed line to
#' the typical rate at its x value. When the x axis is the peer-matching variable, A's peer window is shaded.
#'
#' @param rib `ribbon_for()` output.
#' @param pts Schools to draw: data.frame with school_id, x, y, tip.
#' @param a NULL, or list(x, y, label, gap_text, lo, hi) for school A.
#' @param x_max,x_step The variable's widest axis and its step (app-config.yml); the chart zooms in from there.
#' @noRd
ribbon_plot <- function(rib, pts, a, x_label, y_label, x_max, x_step, gradient_text, cfg) {
  t <- cfg$theme
  view <- ribbon_view(rib, pts, a, x_max, x_step)
  x_max <- view$x[2]                                       # placements below are relative to the visible width
  y_lo <- view$y[1]
  y_span <- diff(view$y)
  p <- ggplot2::ggplot() +
    ggplot2::scale_x_continuous(limits = view$x, breaks = view$x_breaks,
                                labels = function(v) paste0(v, "%"), expand = c(0.01, 0)) +
    ggplot2::scale_y_continuous(limits = view$y, breaks = view$y_breaks,
                                labels = function(v) paste0(v, "%"), expand = c(0.01, 0)) +
    ggplot2::labs(x = x_label, y = y_label) +
    theme_btc(cfg, 10)
  if (!is.null(a) && !is.null(a$lo)) {
    p <- p + ggplot2::annotate("rect", xmin = a$lo, xmax = a$hi, ymin = -Inf, ymax = Inf, fill = t$school_a,
                               alpha = 0.08) +
      ggplot2::annotate("text", x = (a$lo + a$hi) / 2, y = view$y[2] - 0.01 * y_span,
                        label = sprintf("A's peers %g–%g%%", a$lo, a$hi),
                        size = 2.8, colour = t$ink_2, vjust = 1)
  }
  if (nrow(rib) > 0) {
    p <- p +
      ggplot2::geom_ribbon(data = rib, ggplot2::aes(x = .data$v, ymin = .data$p10, ymax = .data$p90),
                           fill = t$ribbon$outer) +
      ggplot2::geom_ribbon(data = rib, ggplot2::aes(x = .data$v, ymin = .data$p25, ymax = .data$p75),
                           fill = t$ribbon$inner) +
      ggplot2::geom_line(data = rib, ggplot2::aes(x = .data$v, y = .data$p50), colour = t$ribbon$line,
                         linewidth = 0.9) +
      ggplot2::annotate("text", x = max(rib$v) + x_max * 0.012, y = utils::tail(rib$p50, 1), label = "typical",
                        hjust = 0, size = 3, colour = t$ribbon$line, fontface = "bold")
  }
  if (nzchar(gradient_text)) {
    p <- p + ggplot2::annotate("text", x = x_max, y = y_lo + 0.04 * y_span, label = gradient_text, hjust = 1, size = 3,
                               colour = t$ink_2)
  }
  if (nrow(pts) > 0) {
    p <- p + ggiraph::geom_point_interactive(
      data = pts, ggplot2::aes(x = .data$x, y = .data$y, data_id = .data$school_id, tooltip = .data$tip),
      shape = 21, size = 2.2, fill = t$ink_2, colour = "#ffffff", stroke = 0.4, alpha = 0.8
    )
  }
  if (!is.null(a) && !is.na(a$y)) {
    if (!is.na(a$typical)) {
      p <- p + ggplot2::annotate("segment", x = a$x, xend = a$x, y = a$y, yend = a$typical, colour = t$school_a,
                                 linewidth = 0.8, linetype = "32")
    }
    p <- p +
      ggplot2::annotate("point", x = a$x, y = a$y, shape = 21, size = 6.5, fill = t$school_a, colour = "#ffffff",
                        stroke = 1) +
      ggplot2::annotate("text", x = a$x, y = a$y, label = "A", colour = "#ffffff", size = 3, fontface = "bold") +
      ggplot2::annotate("label", x = min(a$x + x_max * 0.04, x_max * 0.97), y = a$y,
                        label = a$label, hjust = if (a$x > x_max * 0.6) 1 else 0, size = 2.9, colour = t$ink,
                        fill = "#ffffff", linewidth = 0, label.padding = ggplot2::unit(0.15, "lines"))
  }
  p
}

#' The part of the chart worth showing: everything drawn (ribbon, dots, A, A's peer window) with a little room,
#' rounded out to tidy steps. x starts at 0% and ends at a multiple of `x_step` (at most `x_max`); y ends at 100%
#' when results reach the top, and its step (5, 10 or 25 points) follows how much of the range is shown.
#' @return list(x = c(0, hi), y = c(lo, hi), x_breaks, y_breaks)
#' @noRd
ribbon_view <- function(rib, pts, a, x_max, x_step) {
  xs <- c(rib$v, pts$x, a$x, a$hi)
  ys <- c(rib$p10, rib$p90, pts$y, a$y, a$typical)
  xs <- xs[is.finite(xs)]
  ys <- ys[is.finite(ys)]
  x_hi <- if (length(xs)) min(x_max, max(2, ceiling((max(xs) + 1) / x_step)) * x_step) else x_max
  y_lim <- c(0, 100)
  if (length(ys)) {
    span <- (max(ys) + 3) - (min(ys) - 3)
    step <- if (span <= 30) 5 else if (span <= 60) 10 else 25
    y_lim <- c(max(0, floor((min(ys) - 3) / step) * step), min(100, ceiling((max(ys) + 3) / step) * step))
    if (diff(y_lim) < 4 * step) y_lim[1] <- max(0, y_lim[2] - 4 * step)    # at least four gaps between gridlines
  } else {
    step <- 25
  }
  list(x = c(0, x_hi), y = y_lim, x_breaks = seq(0, x_hi, x_step), y_breaks = seq(y_lim[1], y_lim[2], step))
}
