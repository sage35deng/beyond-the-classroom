#' Map panel (Figure 1 left; Figure 2 left)
#'
#' * Ontario: regions shaded by `state$map_measure` (median / share below 50% / gap vs similar settings).
#' * Region: zoom to the region, city outlines, schools in the four fixed classes (red/green around 50% in the
#'   "Schools below 50%" view; blue/red by each school's own gap in the "Gap vs similar" view).
#' * City: zoom to the city, school A highlighted.
#' Hovering a region or city tells the other panels (shared `hover`); hovering a row elsewhere outlines the area
#' here. Clicking a region / city drills in; clicking a school pins it as A. Zooming out well past the current
#' area goes back up a level (`rules$zoom_out_to_go_up`), so zooming out of a region brings back the shaded map.
#' @noRd
mod_map_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    bslib::card(
      full_screen = TRUE, class = "btc-map-card",
      bslib::card_header(shiny::uiOutput(ns("title"), inline = TRUE)),
      bslib::card_body(padding = 0, leaflet::leafletOutput(ns("map"), height = "100%"))
    ),
    # text alternative for screen readers (outside the card, so it takes no space)
    shiny::uiOutput(ns("summary"), class = "btc-sr")
  )
}

#' @noRd
mod_map_server <- function(id, state, data, config, hover) {
  shiny::moduleServer(id, function(input, output, session) {
    theme <- config$theme
    rules <- config$rules
    regions <- data$regions
    places <- data$places
    bbox <- function(g) unname(as.numeric(sf::st_bbox(g)))
    min_zoom <- 4

    output$map <- leaflet::renderLeaflet({
      b <- bbox(regions)
      leaflet::leaflet(options = leaflet::leafletOptions(zoomSnap = 0.25, zoomDelta = 0.5, minZoom = min_zoom)) |>
        leaflet::addProviderTiles("Esri.WorldGrayCanvas", group = "base") |>
        leaflet::addMapPane("areas", zIndex = 410) |>
        leaflet::addMapPane("cities", zIndex = 420) |>
        leaflet::addMapPane("highlight", zIndex = 430) |>
        leaflet::addMapPane("schools", zIndex = 440) |>
        leaflet::fitBounds(b[1], b[2], b[3], b[4]) |>
        # report the user's own zooms (input$map_user_zoom) and hold moves while the map is hidden on another tab
        # (see inst/app/js/map_user_zoom.js)
        htmlwidgets::onRender(paste(readLines(app_sys("app/js/map_user_zoom.js"), warn = FALSE), collapse = "
"))
    })
    ready <- shiny::reactiveVal(FALSE)
    shiny::observeEvent(input$map_zoom, ready(TRUE), once = TRUE)
    proxy <- function() leaflet::leafletProxy("map", session)

    level <- shiny::reactive(current_level(state))

    # ---- regions, shaded at Ontario level, muted once the user drills in -------------------------------------
    region_values <- shiny::reactive({
      s <- area_summaries(data, "region", state$year, state$subject)
      col <- switch(state$map_measure, median = "p50", need = "share_below", resid = "gap_median")
      s[[col]][match(regions$region_id, s$area_id)]
    })
    shiny::observe({
      shiny::req(ready())
      vals <- region_values()
      ontario_need <- ontario_summary(data, state$year, state$subject)$share_below
      scale <- area_colour_scale(vals, state$map_measure, theme, rules$struggling_threshold, centre = ontario_need)
      drilled <- level() != "ontario"
      fill <- if (drilled) ifelse(regions$region_id == state$region_id, "#ffffff", theme$grid) else scale$fill
      value_txt <- switch(state$map_measure, median = fmt_pct(vals),
                          need = sprintf("%s (Ontario %s)", fmt_pct(100 * vals, 1), fmt_pct(100 * ontario_need, 1)),
                          resid = paste0(fmt_signed(vals), "%"))
      legend_sub <- fmt_year(state$year)
      if (identical(state$map_measure, "need")) {
        legend_sub <- sprintf("%s · Ontario: %s of schools<br>red = more than Ontario, green = fewer", legend_sub,
                              fmt_pct(100 * ontario_need, 1))
      }
      labels <- sprintf("<strong>%s</strong><br>%s: %s", htmltools::htmlEscape(regions$region),
                        MAP_MEASURES[[state$map_measure]], value_txt)
      p <- proxy() |>
        leaflet::clearGroup("regions") |>
        leaflet::addPolygons(
          data = regions, layerId = paste0("region:", regions$region_id), group = "regions",
          fillColor = fill, fillOpacity = if (drilled) 0.55 else 0.85, color = "#ffffff",
          weight = if (drilled) 2 else 1, opacity = 1,
          label = lapply(labels, htmltools::HTML),
          highlightOptions = leaflet::highlightOptions(weight = 3, color = theme$ink, bringToFront = FALSE),
          options = leaflet::pathOptions(pane = "areas")
        ) |>
        leaflet::removeControl("legend")
      if (!drilled) {
        p |> leaflet::addLegend("topright", colors = scale$colours, labels = scale$labels, opacity = 0.9,
                                title = paste0(scale$title, "<br><small>", legend_sub, "</small>"),
                                layerId = "legend")
      } else {
        title <- paste0(label_of(config$subjects, state$subject), "<br><small>", fmt_year(state$year),
                        " · % at Level 3 or 4</small>")
        if (identical(state$map_measure, "need")) {
          key <- school_need_colours(numeric(0), theme, rules$struggling_threshold)
          colours <- key$colours
          labels <- key$labels
          title <- paste0(title, sprintf("<br><small>red = below %d%%, green = %d%% or more</small>",
                                         rules$struggling_threshold, rules$struggling_threshold))
        } else if (identical(state$map_measure, "resid")) {
          key <- school_gap_colours(numeric(0), theme)
          colours <- key$colours
          labels <- key$labels
          title <- paste0(label_of(config$subjects, state$subject), " · gap vs similar settings<br><small>",
                          fmt_year(state$year), " · school's rate minus similar schools' typical rate<br>",
                          "blue = better, red = worse</small>")
        } else {
          colours <- unlist(rev(theme$school_classes))
          labels <- rev(school_class_labels(rules$school_classes))
        }
        none <- if (identical(state$map_measure, "resid")) "No result or too few similar schools" else "No result"
        p |> leaflet::addLegend("topright", colors = c(colours, "#ffffff"), labels = c(labels, none),
                                opacity = 0.95, layerId = "legend", title = title)
      }
    })

    # ---- city outlines inside the current region ---------------------------------------------------------------
    shiny::observe({
      shiny::req(ready())
      p <- proxy() |> leaflet::clearGroup("cities")
      if (level() == "ontario") return()
      ids <- places_in_region(data, state$region_id)
      pl <- places[places$place_id %in% ids, ]
      current <- pl$place_id %in% state$place_id
      p |> leaflet::addPolygons(
        data = pl, layerId = paste0("city:", pl$place_id), group = "cities",
        fillColor = ifelse(current, theme$highlight_bg, "#ffffff"), fillOpacity = ifelse(current, 0.5, 0.05),
        color = ifelse(current, theme$ink, "#9a9993"), weight = ifelse(current, 2, 0.8), opacity = 1,
        label = pl$name,
        highlightOptions = leaflet::highlightOptions(weight = 2.5, color = theme$ink, bringToFront = FALSE),
        options = leaflet::pathOptions(pane = "cities")
      )
    })

    # ---- schools ---------------------------------------------------------------------------------------------
    shiny::observe({
      shiny::req(ready())
      p <- proxy() |> leaflet::clearGroup("schools")
      if (level() == "ontario") return()
      rows <- schools_in_area(data, state$year, region_id = state$region_id)
      rows <- rows[!is.na(rows$latitude) & rows$has_g6_results, ]
      if (nrow(rows) == 0) return()
      # the value that colours each school follows the map's view, so drilling in keeps the same encoding
      v <- if (identical(state$map_measure, "resid")) {
        school_gaps(data, rows, state$year, state$subject, rules$peer, rules$ribbon_min_n)
      } else {
        rows[[state$subject]]
      }
      col <- switch(state$map_measure,
        need = school_need_colours(v, theme, rules$struggling_threshold),   # red = counted in the region's "<50%"
        resid = school_gap_colours(v, theme),                               # the school's own gap vs similar
        school_class_colours(v, theme, rules$school_classes)
      )
      is_a <- rows$school_id %in% state$school_a
      is_b <- rows$school_id %in% state$school_b
      in_city <- is.null(state$place_id) | rows$place_id %in% state$place_id
      tips <- school_tooltips(data, rows, state$year, config)
      p |> leaflet::addCircleMarkers(
        data = rows, lng = ~longitude, lat = ~latitude, layerId = paste0("school:", rows$school_id),
        group = "schools", radius = ifelse(is_a | is_b, 9, ifelse(in_city, 5, 3.5)),
        fillColor = ifelse(is_a, theme$school_a, ifelse(is_b, theme$school_b, col$fill)),
        fillOpacity = ifelse(in_city, 0.95, 0.45),
        color = ifelse(is_a | is_b, "#ffffff", col$stroke), weight = ifelse(is.na(v), 1.4, 1), opacity = 1,
        label = lapply(tips, htmltools::HTML),
        labelOptions = leaflet::labelOptions(className = "btc-tip-label", direction = "auto", offset = c(10, 0)),
        options = leaflet::pathOptions(pane = "schools")
      )
    })

    # ---- zoom to the current area when the level or area changes --------------------------------------------------
    area_bbox <- shiny::reactive({
      g <- if (!is.null(state$place_id)) {
        places[places$place_id == state$place_id, ]
      } else if (!is.null(state$region_id)) {
        regions[regions$region_id == state$region_id, ]
      } else {
        regions
      }
      bbox(g)
    })
    shiny::observe({
      shiny::req(ready())
      b <- area_bbox()
      proxy() |> leaflet::flyToBounds(b[1], b[2], b[3], b[4], options = list(duration = 0.6, padding = c(20, 20)))
    })

    # ---- zooming out past the current area goes up a level (city -> region -> Ontario) -----------------------------
    # Only zooms the user makes are reported (input$map_user_zoom, from map_user_zoom.js); the flights above are
    # not, so a click, a search or a shared link is never undone by the map settling.
    shiny::observeEvent(input$map_user_zoom, {
      v <- input$map_user_zoom
      view <- c(v$west, v$south, v$east, v$north)
      at_min <- isTRUE(v$at_min)
      # one big zoom-out from a city can skip its region: keep going up while the view is past the area too
      while (zoom_out_goes_up(current_level(state), view, area_bbox(), rules$zoom_out_to_go_up, at_min)) {
        go_up(state)
      }
    })

    # ---- clicks: drill in / pin a school --------------------------------------------------------------------------
    shiny::observeEvent(input$map_shape_click, {
      id <- input$map_shape_click$id
      if (is.null(id)) return()
      kind <- sub(":.*", "", id)
      val <- sub("^[^:]*:", "", id)
      if (kind == "region" && !identical(val, state$region_id)) select_region(state, val)
      if (kind == "city") select_place(state, val, region_of_place(data, val))
    })
    shiny::observeEvent(input$map_marker_click, {
      sid <- sub("^school:", "", input$map_marker_click$id)
      pid <- data$schools$place_id[match(sid, data$schools$school_id)]
      if (!is.na(pid) && !identical(pid, state$place_id)) select_place(state, pid, region_of_place(data, pid))
      pin_school(state, sid, data$schools$language[match(sid, data$schools$school_id)], config)
    })

    # ---- hover: tell others, and outline what others hover ----------------------------------------------------------
    shiny::observeEvent(input$map_shape_mouseover, {
      id <- input$map_shape_mouseover$id
      if (!is.null(id)) hover(list(type = sub(":.*", "", id), id = sub("^[^:]*:", "", id), from = "map"))
    })
    shiny::observeEvent(input$map_shape_mouseout, hover(NULL))
    hovered <- shiny::debounce(hover, 120)
    shiny::observe({
      shiny::req(ready())
      h <- hovered()
      p <- proxy() |> leaflet::clearGroup("hl")
      if (is.null(h) || identical(h$from, "map")) return()
      g <- if (h$type == "region") regions[regions$region_id == h$id, ] else places[places$place_id == h$id, ]
      if (nrow(g) == 0) return()
      p |> leaflet::addPolylines(data = sf::st_cast(sf::st_geometry(g), "MULTILINESTRING"), group = "hl",
                                 color = theme$ink, weight = 3, opacity = 1,
                                 options = leaflet::pathOptions(pane = "highlight", interactive = FALSE))
    })

    # ---- title + text summary for screen readers -----------------------------------------------------------------
    output$title <- shiny::renderUI({
      bc <- breadcrumb(data, state$region_id, state$place_id)
      hint <- switch(level(),
        ontario = "15 Discover Ontario regions · click a region to see its cities and schools",
        region = "Cities and schools · click a city or a school · zoom out to return to all regions",
        city = "Map position = school location · click a school to pin it as A · zoom out to go back"
      )
      shiny::tagList(shiny::strong(utils::tail(bc$label, 1)), shiny::span(class = "btc-sub", hint))
    })
    output$summary <- shiny::renderUI({
      if (level() != "ontario") return(NULL)
      vals <- region_values()
      ord <- order(-vals)
      shiny::p(sprintf("Map of Ontario's tourism regions by %s, %s: highest %s (%s), lowest %s (%s).",
                       tolower(MAP_MEASURES[[state$map_measure]]), fmt_year(state$year),
                       regions$region[ord[1]], format(round(vals[ord[1]], 2)),
                       regions$region[utils::tail(ord, 1)], format(round(utils::tail(vals[ord], 1), 2))))
    })
  })
}
