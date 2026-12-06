# The map reports zooms the user makes as input$map_user_zoom (inst/app/js/map_user_zoom.js): the visible bounds,
# the zoom, and whether the map is at its minimum zoom.
user_zoom <- function(b, at_min = FALSE) list(west = b[1], south = b[2], east = b[3], north = b[4], at_min = at_min)
grow <- function(b, f) {               # the same centre, f times as wide and tall
  cx <- (b[1] + b[3]) / 2
  cy <- (b[2] + b[4]) / 2
  c(cx - f * (b[3] - b[1]) / 2, cy - f * (b[4] - b[2]) / 2, cx + f * (b[3] - b[1]) / 2, cy + f * (b[4] - b[2]) / 2)
}

test_that("zooming the map out of a city or region goes back up; the map settling never does", {
  cfg <- load_app_config()
  d <- load_app_data()
  st <- new_app_state(cfg, d$years)
  ontario <- as.numeric(sf::st_bbox(d$regions))
  city <- as.numeric(sf::st_bbox(d$places[d$places$place_id == "3525005", ]))
  region <- as.numeric(sf::st_bbox(d$regions[d$regions$region_id == "3", ]))
  shiny::testServer(mod_map_server, args = list(state = st, data = d, config = cfg, hover = shiny::reactiveVal(NULL)), {
    select_place(state, "3525005", "3")                  # as if opened from a link to Hamilton
    # the map's own moves (first render, flights) arrive as map_bounds and change nothing
    session$setInputs(map_zoom = 5, map_bounds = list(west = ontario[1], south = ontario[2], east = ontario[3],
                                                      north = ontario[4]))
    expect_equal(current_level(state), "city")
    session$setInputs(map_user_zoom = user_zoom(grow(city, 2)))   # one step out: stay
    expect_equal(current_level(state), "city")
    session$setInputs(map_user_zoom = user_zoom(ontario))         # far out: straight back to Ontario
    expect_equal(current_level(state), "ontario")

    select_region(state, "3")
    session$setInputs(map_user_zoom = user_zoom(grow(region, 3)))  # ~1.6 steps out of the region
    expect_equal(current_level(state), "ontario")

    select_region(state, "3")
    session$setInputs(map_user_zoom = user_zoom(grow(region, 1.9)))           # under the threshold: stay...
    expect_equal(current_level(state), "region")
    session$setInputs(map_user_zoom = user_zoom(grow(region, 1.9), at_min = TRUE))  # ...unless it can't zoom out more
    expect_equal(current_level(state), "ontario")
  })
})
