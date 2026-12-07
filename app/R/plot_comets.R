#' Comet strips (Figure 3): one strip per subject, plus the gap ledger on the right
#'
#' Each strip: A's income peers as stacked dots (results in the `to` year), and three comets from `from` (hollow
#' tail) to `to` (solid head): A above the dots, B below, the peer median (diamond) on the centre line. The ledger
#' repeats the numbers as plain results, "from -> to": A, the peer median and B, level with their comets.
#'
#' @param cd `comet_data()` output.
#' @param tips Tooltip HTML for the peer dots, named by school_id.
#' @param labels Subject labels, named by subject id.
#' @param focus The selected subject (its strip is highlighted).
#' @noRd
comet_plot <- function(cd, tips, labels, focus, cfg) {
  t <- cfg$theme
  n <- length(cd$strips)
  gap <- 3.3
  centre <- stats::setNames((n - seq_len(n)) * gap, names(cd$strips))
  y_lim <- c(-1.75, (n - 1) * gap + 1.75)
  colours <- c(peers = t$ink_2, a = t$school_a, b = t$school_b)
  offset <- c(peers = 0, a = 1.15, b = -1.15)
  dot_step <- 0.135                                 # vertical distance between stacked dots
  field_half <- 0.9                                 # the dot field stays within +/- this of the strip's centre

  strips <- lapply(cd$strips, function(st) {
    yc <- centre[[st$subject]]
    field <- st$field
    # Stack the dots one dot-height apart, but never taller than the strip: big peer groups (a school at 5% low
    # income has ~2,300 peers, because low income comes in 5-point steps) are squeezed into a dense silhouette
    # with smaller dots instead of spilling over the other strips.
    step <- min(dot_step, field_half / max(abs(field$k), 1))
    field$y <- yc + field$k * step
    field$size <- if (step >= dot_step) 1.55 else max(0.55, 1.55 * sqrt(step / dot_step))
    field$tip <- unname(tips[field$school_id])
    field$tip[is.na(field$tip)] <- field$name[is.na(field$tip)]
    cm <- st$comets
    cm$y <- yc + offset[cm$who]
    cm$colour <- colours[cm$who]
    list(yc = yc, field = field, comets = cm, st = st, focus = identical(st$subject, focus))
  })

  bands <- do.call(rbind, lapply(strips, function(s) {
    data.frame(subject = s$st$subject, ymin = s$yc - 1.6, ymax = s$yc + 1.6,
               fill = if (identical(s$st$subject, focus)) t$highlight_bg else t$panel)
  }))
  field <- do.call(rbind, lapply(strips, `[[`, "field"))
  comets <- do.call(rbind, lapply(strips, `[[`, "comets"))
  moving <- comets[!is.na(comets$from) & !is.na(comets$to), ]

  p <- ggplot2::ggplot() +
    ggiraph::geom_rect_interactive(
      data = bands, ggplot2::aes(xmin = -31, xmax = 101.5, ymin = .data$ymin, ymax = .data$ymax,
                                 data_id = paste0("subject:", .data$subject),
                                 tooltip = "Show this subject"),
      fill = bands$fill, colour = NA
    ) +
    ggplot2::annotate("segment", x = seq(0, 100, 25), xend = seq(0, 100, 25), y = y_lim[1], yend = y_lim[2],
                      colour = t$grid, linewidth = 0.35)

  # tapered comet bodies: zero width at the tail, widest at the head
  if (nrow(moving)) {
    poly <- do.call(rbind, lapply(seq_len(nrow(moving)), function(i) {
      m <- moving[i, ]
      w <- if (m$who == "peers") 0.12 else 0.2
      data.frame(id = i, who = m$who, x = c(m$from, m$to, m$to), y = c(m$y, m$y + w, m$y - w))
    }))
    p <- p + ggplot2::geom_polygon(data = poly, ggplot2::aes(x = .data$x, y = .data$y, group = .data$id),
                                   fill = colours[poly$who[!duplicated(poly$id)]][poly$id], alpha = 0.35,
                                   colour = NA)
  }
  # connectors from A and B down/up to the strip's centre line
  ab <- comets[comets$who != "peers" & !is.na(comets$to), ]
  if (nrow(ab)) {
    yc <- vapply(seq_len(nrow(ab)), function(i) ab$y[i] - offset[[ab$who[i]]], 0)
    p <- p + ggplot2::annotate("segment", x = ab$to, xend = ab$to, y = ab$y - sign(offset[ab$who]) * 0.22,
                               yend = yc, colour = ab$colour, linewidth = 0.4, linetype = "22")
  }
  if (nrow(field)) {
    p <- p + ggiraph::geom_point_interactive(
      data = field, ggplot2::aes(x = .data$x, y = .data$y, data_id = paste0("school:", .data$school_id),
                                 tooltip = .data$tip),
      shape = 21, size = field$size, fill = t$school_classes[[1]], colour = "#ffffff",
      stroke = ifelse(field$size < 1.55, 0.1, 0.25)
    )
  }
  # tails (hollow), then heads (solid), then labels
  tails <- comets[!is.na(comets$from), ]
  if (nrow(tails)) {
    p <- p + ggplot2::annotate("point", x = tails$from, y = tails$y, shape = 21, size = 2.1, fill = "#ffffff",
                               colour = tails$colour, stroke = 0.9)
  }
  heads <- comets[!is.na(comets$to), ]
  med <- heads[heads$who == "peers", ]
  if (nrow(med)) {
    p <- p + ggplot2::annotate("point", x = med$to, y = med$y, shape = 23, size = 2.6, fill = t$ink, colour = t$ink)
  }
  sch <- heads[heads$who != "peers", ]
  if (nrow(sch)) {
    p <- p +
      ggplot2::annotate("point", x = sch$to, y = sch$y, shape = 21, size = 5.6, fill = sch$colour,
                        colour = "#ffffff", stroke = 0.8) +
      ggplot2::annotate("text", x = sch$to, y = sch$y, label = toupper(sch$who), colour = "#ffffff", size = 2.7,
                        fontface = "bold")
    dir <- ifelse(is.na(sch$from) | sch$to >= sch$from, 1, -1)
    near <- !is.na(sch$from) & abs(sch$to - sch$from) < 3
    p <- p +
      ggplot2::annotate("text", x = sch$to + dir * 2.6, y = sch$y, label = fmt_pct(sch$to),
                        hjust = ifelse(dir > 0, 0, 1), size = 3, fontface = "bold", colour = t$ink)
    tl <- sch[!is.na(sch$from), ]
    if (nrow(tl)) {
      tdir <- dir[!is.na(sch$from)]
      tnear <- near[!is.na(sch$from)]
      p <- p + ggplot2::annotate("text", x = ifelse(tnear, tl$to - tdir * 2.6, tl$from - tdir * 1.6), y = tl$y,
                                 label = sprintf("from %s", fmt_pct(tl$from)), hjust = ifelse(tdir > 0, 1, 0),
                                 size = 2.6, colour = t$ink_3)
    }
  }
  # subject labels in the left margin
  lab <- do.call(rbind, lapply(strips, function(s) {
    data.frame(y = s$yc, label = labels[[s$st$subject]], sub = sprintf("%d → %d peers", s$st$n_from, s$st$n_to),
               focus = identical(s$st$subject, focus))
  }))
  p <- p +
    ggplot2::annotate("text", x = -29.5, y = lab$y + 0.3, label = lab$label, hjust = 0, size = 3.5,
                      fontface = "bold", colour = t$ink) +
    ggplot2::annotate("text", x = -29.5, y = lab$y - 0.25, label = lab$sub, hjust = 0, size = 2.7, colour = t$ink_3)
  if (any(lab$focus)) {
    p <- p + ggplot2::annotate("text", x = -29.5, y = lab$y[lab$focus] - 0.72, label = "SELECTED", hjust = 0,
                               size = 2.3, colour = t$point, fontface = "bold")
  }
  p <- p +
    ggplot2::scale_x_continuous(limits = c(-31, 101.5), breaks = seq(0, 100, 25), labels = function(v) paste0(v, "%"),
                                expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = y_lim, expand = c(0, 0)) +
    ggplot2::labs(x = "% of Grade 6 students at the provincial standard (Level 3 or 4)", y = NULL) +
    theme_btc(cfg, 10) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.y = ggplot2::element_blank(),
                   plot.margin = ggplot2::margin(4, 2, 4, 2))

  p + comet_ledger(strips, centre, y_lim, cd, cfg) + patchwork::plot_layout(widths = c(3.1, 1))
}

#' The ledger beside the strips: A, the peer median and B per subject, "from -> to", the `to` value bold.
#' @noRd
comet_ledger <- function(strips, centre, y_lim, cd, cfg) {
  t <- cfg$theme
  rows <- do.call(rbind, lapply(strips, function(s) {
    l <- s$st$ledger
    l$y <- s$yc + c(a = 1.15, peers = 0, b = -1.15)[l$key]       # level with each comet in the strip
    l$from_txt <- fmt_pct(l$from)
    l$to_txt <- fmt_pct(l$to)
    l[!(l$key == "b" & is.na(l$from) & is.na(l$to)), ]
  }))
  marker <- rows
  head_title <- sprintf("%s → %s · %% at standard", fmt_year_short(cd$from), fmt_year_short(cd$to))
  focus_rows <- vapply(strips, function(s) identical(s$focus, TRUE), TRUE)
  p <- ggplot2::ggplot(rows)
  if (any(focus_rows)) {
    yc <- vapply(strips[focus_rows], `[[`, 0, "yc")
    p <- p + ggplot2::annotate("rect", xmin = -0.02, xmax = 1.01, ymin = yc - 1.6, ymax = yc + 1.6,
                               fill = t$highlight_bg)
  }
  p +
    ggplot2::annotate("point", x = 0.03, y = marker$y,
                      shape = ifelse(marker$key == "peers", 23, 21), size = ifelse(marker$key == "peers", 2.6, 4.6),
                      fill = c(peers = t$ink, a = t$school_a, b = t$school_b)[marker$key],
                      colour = c(peers = t$ink, a = "#ffffff", b = "#ffffff")[marker$key]) +
    ggplot2::annotate("text", x = 0.03, y = marker$y[marker$key != "peers"],
                      label = toupper(marker$key[marker$key != "peers"]), colour = "#ffffff", size = 2.4,
                      fontface = "bold") +
    ggplot2::geom_text(ggplot2::aes(x = 0.11, y = .data$y, label = .data$label), hjust = 0, size = 2.9,
                       colour = t$ink_2) +
    ggplot2::geom_text(ggplot2::aes(x = 0.79, y = .data$y, label = paste(.data$from_txt, "→")), hjust = 1,
                       size = 2.8, colour = t$ink_3) +
    ggplot2::geom_text(ggplot2::aes(x = 1, y = .data$y, label = .data$to_txt), hjust = 1, size = 3,
                       fontface = "bold", colour = t$ink) +
    ggplot2::scale_x_continuous(limits = c(-0.02, 1.01), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = y_lim, expand = c(0, 0)) +
    ggplot2::labs(title = head_title, x = NULL, y = NULL) +
    ggplot2::theme_void(base_size = 10) +
    ggplot2::theme(plot.title = ggplot2::element_text(colour = t$ink_3, size = 8.5, hjust = 0,
                                                      margin = ggplot2::margin(b = 4)),
                   plot.margin = ggplot2::margin(4, 0, 4, 8))
}

#' "2023-2024" -> "'23-24"
#' @noRd
fmt_year_short <- function(y) paste0("’", substr(y, 3, 4), "–", substr(y, 8, 9))
