#' The region profile chart (Figure 1 right panel): one row per area, four aligned columns
#'
#'   spread of school rates | share below the threshold | gap vs similar settings | median over time
#'
#' Pure drawing function (no Shiny): takes the rows from `profile_rows()` and returns a patchwork of ggplots.
#' Each row carries an invisible full-width rectangle with `data_id = area_id`, so hovering or clicking anywhere
#' on a row works, and the map can highlight a row from outside.
#'
#' @param rows `profile_rows()` output, already sorted.
#' @param trend `area_trend()` output for the same areas, or NULL to leave out the Trend column (the default view;
#'   the panel's "Show trend" switch adds it).
#' @param ref One-row summary of the parent area (Ontario, or the region when listing cities).
#' @param ref_label "Ontario" or the region's name.
#' @param badges Short labels shown before names (region numbers), or NULL.
#' @noRd
profile_plot <- function(rows, trend, ref, ref_label, cfg, badges = NULL) {
  t <- cfg$theme
  thr <- cfg$rules$struggling_threshold
  n <- nrow(rows)
  rows$pos <- rev(seq_len(n))
  rows$label <- if (is.null(badges)) rows$name else paste0(badges, "  ", rows$short)
  tip <- sprintf(
    paste0("<div class='btc-tip'><div class='btc-tip-name'>%s</div>",
           "<div class='btc-tip-meta'>%d schools with results</div>%s</div>"),
    htmltools::htmlEscape(rows$name), rows$n,
    sprintf("Median %s &middot; middle 50%%: %s–%s<br>Below %d%%: %s &middot; gap vs similar: %s pts",
            fmt_pct(rows$p50), fmt_pct(rows$p25), fmt_pct(rows$p75), thr, fmt_pct(100 * rows$share_below, 1),
            fmt_signed(rows$gap_median))
  )
  rows$tip <- tip
  ylim <- c(0.4, n + 1.1)                     # a thin strip above the first row holds the reference labels
  ref_tag <- if (identical(ref_label, "Ontario")) "Ontario" else "Region"
  # "Ontario 87%" at the top of a dotted reference line, on whichever side has room
  ref_text <- function(x, x_max, label) {
    right <- x <= 0.6 * x_max
    ggplot2::annotate("text", x = x + ifelse(right, 1, -1) * 0.015 * x_max, y = n + 0.83, label = label,
                      hjust = ifelse(right, 0, 1), size = 2.5, colour = t$ink_2, fontface = "bold")
  }
  base <- theme_btc(cfg, 9) + ggplot2::theme(
    axis.text.y = ggplot2::element_blank(), axis.title = ggplot2::element_blank(),
    panel.grid.major.y = ggplot2::element_blank(), plot.margin = ggplot2::margin(2, 4, 2, 4),
    plot.title = ggplot2::element_text(size = 8.5, face = "bold", colour = t$ink_2),
    plot.subtitle = ggplot2::element_text(size = 7.5, colour = t$ink_3)
  )
  zebra <- rows[rows$pos %% 2 == 0, ]
  row_target <- function(xmin, xmax) {
    list(
      ggplot2::geom_rect(data = zebra, ggplot2::aes(ymin = .data$pos - 0.5, ymax = .data$pos + 0.5),
                         xmin = xmin, xmax = xmax, fill = "#f6f6f3", inherit.aes = FALSE),
      ggiraph::geom_rect_interactive(
        data = rows, ggplot2::aes(ymin = .data$pos - 0.5, ymax = .data$pos + 0.5, data_id = .data$area_id,
                                  tooltip = .data$tip),
        xmin = xmin, xmax = xmax, fill = "#ffffff", alpha = 0.001, inherit.aes = FALSE
      )
    )
  }

  # names
  p_name <- ggplot2::ggplot() + row_target(0, 1) +
    ggplot2::geom_text(data = rows, ggplot2::aes(x = 0.02, y = .data$pos + 0.13, label = .data$label),
                       hjust = 0, size = 3, colour = t$ink) +
    ggplot2::geom_text(data = rows, ggplot2::aes(x = 0.02, y = .data$pos - 0.22, label = paste(.data$n, "schools")),
                       hjust = 0, size = 2.4, colour = t$ink_3) +
    ggplot2::scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) +
    ggplot2::labs(title = if (is.null(badges)) "City" else "Region", subtitle = "click a row to drill in") +
    base + ggplot2::theme(axis.text.x = ggplot2::element_blank(), panel.grid = ggplot2::element_blank())

  # spread of school rates
  p_spread <- ggplot2::ggplot() + row_target(0, 100) +
    ggplot2::geom_vline(xintercept = ref$p50, colour = t$ink_3, linetype = "22", linewidth = 0.4) +
    ref_text(ref$p50, 100, paste(ref_tag, fmt_pct(ref$p50))) +
    ggplot2::geom_rect(data = rows, ggplot2::aes(xmin = .data$p10, xmax = .data$p90, ymin = .data$pos - 0.1,
                                                 ymax = .data$pos + 0.1), fill = t$ribbon$outer) +
    ggplot2::geom_rect(data = rows, ggplot2::aes(xmin = .data$p25, xmax = .data$p75, ymin = .data$pos - 0.17,
                                                 ymax = .data$pos + 0.17), fill = "#6da7ec") +
    ggplot2::geom_rect(data = rows, ggplot2::aes(xmin = .data$p50 - 0.7, xmax = .data$p50 + 0.7,
                                                 ymin = .data$pos - 0.26, ymax = .data$pos + 0.26),
                       fill = t$school_classes[[4]]) +
    ggplot2::scale_x_continuous(limits = c(0, 100), breaks = c(0, 50, 100), labels = function(x) paste0(x, "%"),
                                position = "top", expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) +
    ggplot2::labs(title = "Spread of schools", subtitle = "80% · 50% · median") + base

  # share below the threshold
  need_max <- max(10, ceiling(max(100 * rows$share_below, na.rm = TRUE) * 1.35))
  p_need <- ggplot2::ggplot() + row_target(0, need_max) +
    ggplot2::geom_vline(xintercept = 100 * ref$share_below, colour = t$ink_3, linetype = "22", linewidth = 0.4) +
    ref_text(100 * ref$share_below, need_max,
             paste(ref_tag, fmt_pct(100 * ref$share_below, if (ref$share_below < 0.1) 1 else 0))) +
    ggplot2::geom_rect(data = rows, ggplot2::aes(xmin = 0, xmax = pmax(100 * .data$share_below, 0.15),
                                                 ymin = .data$pos - 0.16, ymax = .data$pos + 0.16),
                       fill = t$need_bar) +
    ggplot2::geom_text(data = rows, ggplot2::aes(x = 100 * .data$share_below + need_max * 0.04, y = .data$pos,
                                                 label = fmt_pct(100 * .data$share_below)),
                       hjust = 0, size = 2.6, colour = t$ink, fontface = "bold") +
    ggplot2::scale_x_continuous(limits = c(0, need_max), expand = c(0, 0), breaks = NULL) +
    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) +
    ggplot2::labs(title = sprintf("<%d%%", thr), subtitle = "of schools") + base

  # gap vs similar settings (diverging)
  gmax <- max(6, ceiling(max(abs(rows$gap_median), na.rm = TRUE)) + 1)
  rows$gap_col <- ifelse(is.na(rows$gap_median) | rows$gap_median >= 0, t$diverging$positive, t$diverging$negative)
  p_gap <- ggplot2::ggplot() + row_target(-gmax, gmax) +
    ggplot2::geom_vline(xintercept = 0, colour = t$rule, linewidth = 0.5) +
    ggplot2::geom_rect(data = rows, ggplot2::aes(xmin = pmin(0, .data$gap_median), xmax = pmax(0, .data$gap_median),
                                                 ymin = .data$pos - 0.16, ymax = .data$pos + 0.16,
                                                 fill = .data$gap_col)) +
    ggplot2::geom_text(data = rows, ggplot2::aes(x = ifelse(.data$gap_median >= 0, -0.4, 0.4), y = .data$pos,
                                                 label = fmt_signed(.data$gap_median),
                                                 hjust = ifelse(.data$gap_median >= 0, 1, 0)),
                       size = 2.6, colour = t$ink_2) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_x_continuous(limits = c(-gmax, gmax), breaks = c(-gmax + 1, 0, gmax - 1), position = "top",
                                labels = function(x) ifelse(x > 0, paste0("+", x), as.character(x)),
                                expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) +
    ggplot2::labs(title = "vs similar¹", subtitle = "median gap, pts") + base

  if (is.null(trend)) {
    return(patchwork::wrap_plots(p_name, p_spread, p_need, p_gap, nrow = 1, widths = c(2.5, 2.3, 1, 1.25)))
  }

  # median over time (sparklines; repeated COVID years hollow)
  years <- sort(unique(trend$year))
  trend$x <- match(trend$year, years)
  rng <- range(trend$p50, na.rm = TRUE)
  trend$pos <- rows$pos[match(trend$area_id, rows$area_id)]
  trend$y <- trend$pos + (trend$p50 - mean(rng)) / max(diff(rng), 1) * 0.6
  last <- trend[trend$x == max(trend$x), ]
  p_trend <- ggplot2::ggplot() + row_target(0.6, length(years) + 0.4) +
    ggplot2::geom_path(data = trend, ggplot2::aes(x = .data$x, y = .data$y, group = .data$area_id),
                       colour = t$ink_2, linewidth = 0.45) +
    ggplot2::geom_point(data = trend[trend$carried_forward, ], ggplot2::aes(x = .data$x, y = .data$y),
                        shape = 21, fill = "#ffffff", colour = t$ink_2, size = 0.9, stroke = 0.4) +
    ggplot2::geom_point(data = last, ggplot2::aes(x = .data$x, y = .data$y), colour = t$ink, size = 1.1) +
    ggplot2::scale_x_continuous(limits = c(0.6, length(years) + 0.4), expand = c(0, 0), breaks = NULL) +
    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) +
    ggplot2::labs(title = "Trend", subtitle = sprintf("median ’%s–’%s", substr(years[1], 3, 4),
                                                      substr(utils::tail(years, 1), 8, 9))) + base

  patchwork::wrap_plots(p_name, p_spread, p_need, p_gap, p_trend, nrow = 1, widths = c(2.5, 2.3, 1, 1.25, 1.2))
}
