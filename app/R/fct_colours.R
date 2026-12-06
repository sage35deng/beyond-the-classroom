#' Colour scales for the map and charts, built from the theme colours in app-config.yml
#'
#' Each scale returns the fill for every value plus a legend (colours + labels), so the map and its legend can
#' never disagree.

#' Measures the map can show (also the region profile's sortable columns).
#' @noRd
MAP_MEASURES <- c(median = "Median school rate", need = "Schools below 50%", resid = "Gap vs similar settings")

#' @param values Values for each area (median %, share below 0-1, or gap in points).
#' @param measure "median", "need" or "resid".
#' @param centre For "need": Ontario's share below the threshold (0-1) in the same subject and year. Areas near it
#'   are grey; more struggling schools than Ontario shade towards red, fewer towards green.
#' @return list(fill = colour per value, colours, labels, title)
#' @noRd
area_colour_scale <- function(values, measure, theme, threshold = 50, centre = NULL) {
  ramp <- unlist(theme$region_ramp)
  na <- theme$grid
  if (measure == "need") {
    return(need_colour_scale(values, centre, theme, threshold))
  }
  if (measure == "median") {
    ext <- range(values, na.rm = TRUE)
    # 3-point classes over the observed range: regional medians sit in a narrow band
    breaks <- seq(floor(ext[1] / 3) * 3 + 3, ext[2], by = 3)
    if (length(breaks) == 0) breaks <- ext[1]
    breaks <- utils::tail(breaks, length(ramp) - 1)
    cols <- utils::tail(ramp, length(breaks) + 1)
    idx <- findInterval(round(values), breaks) + 1
    labels <- c(sprintf("< %g%%", breaks[1]),
                if (length(breaks) > 1) sprintf("%g–<%g%%", utils::head(breaks, -1), breaks[-1]),
                sprintf("≥ %g%%", utils::tail(breaks, 1)))
    title <- "Median school rate"
  } else {
    neg <- theme$diverging$negative
    pos <- theme$diverging$positive
    mid <- "#f0efec"
    cols <- c(neg, grDevices::colorRampPalette(c(neg, mid))(3)[2], mid,
              grDevices::colorRampPalette(c(mid, pos))(3)[2], pos)
    breaks <- c(-4.5, -1.5, 1.5, 4.5)                          # gap in points
    idx <- findInterval(values, breaks) + 1
    labels <- c("≤ -5 pts", "-4 to -2", "-1 to +1", "+2 to +4", "≥ +5 pts")
    title <- "Gap vs similar settings"
  }
  fill <- ifelse(is.na(values), na, cols[idx])
  list(fill = fill, colours = rev(cols), labels = rev(labels), title = title)
}

#' "Schools below 50%" relative to Ontario: grey within one step of Ontario's share, then three steps of green
#' (fewer struggling schools than Ontario) or red (more), each step more saturated.
#'
#' The step adapts to the subject and year (math has ~50% of schools below 50%, reading ~2%), so every subject
#' uses the whole scale: it is the largest of 0.5, 1, 2, 2.5, 5, 10, 20 points that is at most a third of the
#' 90th percentile of the areas' distances from Ontario. Classes no area can reach (below 0% or above 100% of
#' schools) are left out of the legend.
#' @noRd
need_colour_scale <- function(values, centre, theme, threshold = 50) {
  stopifnot(length(centre) == 1, !is.na(centre))
  dev <- round(100 * (values - centre), 1)                     # percentage points of schools vs Ontario
  spread <- stats::quantile(abs(dev), 0.9, na.rm = TRUE, names = FALSE)
  nice <- c(0.5, 1, 2, 2.5, 5, 10, 20)
  step <- if (is.na(spread)) 1 else max(nice[nice <= spread / 3], nice[1])
  cols <- need_ramp(theme)
  edges <- c(-3, -2, -1, 1, 2, 3) * step
  idx <- findInterval(dev, edges) + 1
  pts <- function(x) sprintf("%g", x)
  labels <- c(sprintf("%s pts or more below", pts(3 * step)),
              sprintf("%s–%s pts below", pts(2 * step), pts(3 * step)),
              sprintf("%s–%s pts below", pts(step), pts(2 * step)),
              sprintf("within %s pts of Ontario", pts(step)),
              sprintf("%s–%s pts above", pts(step), pts(2 * step)),
              sprintf("%s–%s pts above", pts(2 * step), pts(3 * step)),
              sprintf("%s pts or more above", pts(3 * step)))
  # drop classes that need a share below 0% or above 100% of schools
  lo <- c(-Inf, edges) / 100 + centre
  hi <- c(edges, Inf) / 100 + centre
  keep <- hi > 0 & lo < 1
  fill <- ifelse(is.na(values), theme$grid, cols[idx])
  list(fill = fill, colours = rev(cols[keep]), labels = rev(labels[keep]),
       title = sprintf("Schools below %d%%", threshold), centre = centre, step = step)
}

#' The seven "need" colours, green to grey to red: three steps of `better` (each paler towards the centre), the
#' grey `centre`, then three steps of `worse`. The steps are mixed in Lab space so they look evenly spaced.
#' @noRd
need_ramp <- function(theme) {
  pal <- theme$need_diverging
  ramp <- function(to) c(grDevices::colorRampPalette(c(pal$centre, to), space = "Lab")(4)[2:3], to)
  c(rev(ramp(pal$better)), pal$centre, ramp(pal$worse))
}

#' Schools in the "Schools below 50%" view: red below the threshold, green at or above it, palest next to it.
#'
#' The red schools are exactly the ones counted in the region's "below 50%" share. Classes are fixed (school rates
#' always span 0-100): 0-<25, 25-<40, 40-<50 | 50-<60, 60-<75, 75-100 with the default threshold of 50.
#' @return list(fill, stroke) per value (open marker for NA), plus the legend's colours and labels (high first).
#' @noRd
school_need_colours <- function(values, theme, threshold = 50) {
  ramp <- need_ramp(theme)
  cols <- c(rev(ramp[5:7]), rev(ramp[1:3]))       # full red ... pale red, then pale green ... full green
  edges <- threshold + c(-25, -10, 0, 10, 25)
  idx <- findInterval(values, edges) + 1
  b <- c(0, edges, 100)
  labels <- sprintf("%g–<%g%%", utils::head(b, -1), b[-1])
  labels[length(labels)] <- sprintf("%g–100%%", utils::tail(edges, 1))
  list(
    fill = ifelse(is.na(values), "#ffffff", cols[idx]),
    stroke = ifelse(is.na(values), "#6b6a66", "#ffffff"),
    colours = rev(cols), labels = rev(labels)
  )
}

#' Schools in the "Gap vs similar settings" view: the regions' red-to-blue colours, by the school's own gap.
#'
#' A single school's gap spreads much wider than a region's median gap, so the classes are wider than the
#' regions' (which stop at +/-5): within 5 points is the pale centre, then 5-15 and 15+ either side.
#' @return list(fill, stroke) per value (open marker for NA: no result, or too few similar schools), plus the
#'   legend's colours and labels (high first).
#' @noRd
school_gap_colours <- function(values, theme) {
  neg <- theme$diverging$negative
  pos <- theme$diverging$positive
  mid <- "#f0efec"
  cols <- c(neg, grDevices::colorRampPalette(c(neg, mid))(3)[2], mid,
            grDevices::colorRampPalette(c(mid, pos))(3)[2], pos)
  idx <- findInterval(values, c(-14.5, -4.5, 4.5, 14.5)) + 1
  labels <- c("≤ −15 pts", "−14 to −5", "−4 to +4", "+5 to +14", "≥ +15 pts")
  list(
    fill = ifelse(is.na(values), "#ffffff", cols[idx]),
    stroke = ifelse(is.na(values), "#6b6a66", ifelse(idx == 3, "#9a9993", "#ffffff")),
    colours = rev(cols), labels = rev(labels)
  )
}

#' The map's four fixed classes for a school's rate (0-<25, 25-<50, 50-<75, 75-100); NA = no result.
#' @return list(fill, stroke) per value (open marker for NA).
#' @noRd
school_class_colours <- function(values, theme, classes) {
  cols <- unlist(theme$school_classes)
  idx <- findInterval(values, unlist(classes)) + 1
  list(
    fill = ifelse(is.na(values), "#ffffff", cols[idx]),
    stroke = ifelse(is.na(values), "#6b6a66", "#ffffff")
  )
}

#' Legend labels for the four school classes.
#' @noRd
school_class_labels <- function(classes) {
  b <- unlist(classes)
  c(sprintf("0–<%g%%", b[1]), sprintf("%g–<%g%%", b[-length(b)], b[-1]), sprintf("%g–100%%", b[length(b)]))
}

#' "88%" (NA -> "–").
#' @noRd
fmt_pct <- function(x, digits = 0) ifelse(is.na(x), "–", paste0(formatC(x, format = "f", digits = digits), "%"))

#' "+4" / "-11" / "±0" points.
#' @noRd
fmt_signed <- function(x) {
  r <- round(x)
  ifelse(is.na(x), "–", ifelse(r > 0, paste0("+", r), ifelse(r < 0, paste0("−", abs(r)), "±0")))
}

#' "2024-2025" -> "2024–25"
#' @noRd
fmt_year <- function(y) paste0(substr(y, 1, 4), "–", substr(y, 8, 9))
