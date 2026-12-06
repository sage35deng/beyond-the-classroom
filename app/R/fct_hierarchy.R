#' Ontario -> region -> city (place) -> school
#'
#' Small lookups used by breadcrumbs, drill-down and search. Everything comes from the same geography the map
#' draws, so a school's city and region always agree with the map.

#' @noRd
region_of_place <- function(data, place_id) {
  data$places$region_id[match(place_id, data$places$place_id)]
}

#' Places (cities) in a region that have at least one school.
#' @noRd
places_in_region <- function(data, region_id) {
  ids <- data$places$place_id[data$places$region_id == region_id]
  ids[ids %in% data$schools$place_id]
}

#' One year's schools in an area (all of Ontario, a region, or a city).
#' @param with_results_in Optional subject: keep only schools with a result in it.
#' @noRd
schools_in_area <- function(data, year, region_id = NULL, place_id = NULL, with_results_in = NULL) {
  rows <- school_year_rows(data, year)
  if (!is.null(place_id)) {
    rows <- rows[rows$place_id %in% place_id, ]
  } else if (!is.null(region_id)) {
    rows <- rows[rows$region_id %in% region_id, ]
  }
  if (!is.null(with_results_in)) rows <- rows[!is.na(rows[[with_results_in]]), ]
  rows[order(rows$name, rows$school_id, method = "radix"), ]
}

#' The breadcrumb trail for the current location.
#' @return data.frame(level, id, label) from Ontario down to the deepest level selected.
#' @noRd
breadcrumb <- function(data, region_id = NULL, place_id = NULL) {
  out <- data.frame(level = "ontario", id = "ON", label = "Ontario")
  if (!is.null(place_id) && is.null(region_id)) region_id <- region_of_place(data, place_id)
  if (!is.null(region_id)) {
    out <- rbind(out, data.frame(level = "region", id = region_id,
                                 label = data$regions$region[match(region_id, data$regions$region_id)]))
  }
  if (!is.null(place_id)) {
    out <- rbind(out, data.frame(level = "city", id = place_id,
                                 label = data$places$name[match(place_id, data$places$place_id)]))
  }
  out
}

#' Everything known about one school in one year (school card, tooltip).
#' @return A one-row data.frame, or NULL.
#' @noRd
school_record <- function(data, school_id, year) {
  r <- school_year_rows(data, year)
  r <- r[r$school_id == school_id, ]
  if (nrow(r) == 0) return(NULL)
  r$region <- data$regions$region[match(r$region_id, data$regions$region_id)]
  r[1, ]
}

#' How far the map view is zoomed out past an area, in zoom steps
#'
#' 0 means the area just fits the view; 1 means the view is twice as wide (or tall) as it needs to be, 2 four
#' times, and so on. Measured in Web Mercator, as Leaflet draws, so it matches the zoom steps a user takes.
#'
#' @param view,area Bounding boxes `c(west, south, east, north)` in degrees: the map's visible bounds and the
#'   area's bounds.
#' @return The excess in zoom steps (negative when the view is smaller than the area), NA if either box is unusable.
#' @noRd
zoom_out_excess <- function(view, area) {
  if (length(view) != 4 || length(area) != 4 || anyNA(view) || anyNA(area)) return(NA_real_)
  merc <- function(lat) log(tan(pi / 4 + pmax(pmin(lat, 85), -85) * pi / 360))
  width <- c(view[3] - view[1], area[3] - area[1])
  height <- c(merc(view[4]) - merc(view[2]), merc(area[4]) - merc(area[2]))
  if (width[1] <= 0 || height[1] <= 0) return(NA_real_)
  ratio <- c(width[1] / max(width[2], 1e-6), height[1] / max(height[2], 1e-6))
  log2(min(ratio))
}

#' Has the user zoomed out far enough past the current area to go up a level?
#'
#' @param level `current_level(state)`: "ontario", "region" or "city".
#' @param thresholds `config$rules$zoom_out_to_go_up`, zoom steps per level, e.g. list(region = 1.25, city = 1.5).
#' @param at_min_zoom TRUE when the map cannot zoom out any further. Then half the threshold is enough, so a large
#'   region on a small screen can still be left by zooming out.
#' @noRd
zoom_out_goes_up <- function(level, view, area, thresholds, at_min_zoom = FALSE) {
  limit <- thresholds[[level]]
  if (identical(level, "ontario") || is.null(limit)) return(FALSE)
  excess <- zoom_out_excess(view, area)
  if (is.na(excess)) return(FALSE)
  excess >= if (isTRUE(at_min_zoom)) limit / 2 else limit
}
