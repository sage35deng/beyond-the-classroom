# Geography from Statistics Canada's 2021 census subdivisions (one consistent source):
#   place  = one Ontario census subdivision (municipality, reserve or unorganized area); they tile the province.
#   region = each place gets one Discover Ontario tourism region; region shapes are unions of places.
# Planar geometry in longitude/latitude (s2 off), which keeps results identical to the earlier Python build.

#' All files that make up a shapefile (so targets notices if any of them changes).
shapefile_parts <- function(shp) {
  stem <- sub("\\.shp$", "", shp)
  parts <- paste0(stem, c(".shp", ".shx", ".dbf", ".prj"))
  stopifnot("StatCan shapefile missing - see DATA-SOURCES.md" = all(file.exists(parts)))
  parts
}

#' Read Ontario's census subdivisions and give each one a region.
#' @return sf with place_id, name, kind, csd_type, census_division, cduid, region_id, method, geometry (EPSG:4326)
build_places <- function(csd_parts, cd_parts, tourism_csv, cfg) {
  sf::sf_use_s2(FALSE)
  layer_of <- function(parts) sub("\\.shp$", "", basename(parts[1]))
  read_on <- function(parts) {
    sf::st_read(parts[1], query = sprintf("SELECT * FROM \"%s\" WHERE PRUID = '35'", layer_of(parts)),
                options = "ENCODING=LATIN1", quiet = TRUE)
  }

  cd <- sf::st_drop_geometry(read_on(cd_parts))
  cd_name <- stats::setNames(english_name(cd$CDNAME), cd$CDUID)
  if (!setequal(names(cd_name), names(cfg$cd_default_region))) {
    stop("cd_default_region in config.yml does not match the census divisions in the shapefile")
  }

  tour <- readr::read_csv(tourism_csv, col_types = "cc", progress = FALSE)
  tour$region <- stringr::str_match(tour$`Tourism region`, ">R ([0-9]+[a-c]?)<")[, 2]
  tour$key <- norm_name(tour$Location)
  lookup <- vapply(split(tour$region, tour$key), mode_first, character(1))

  csd <- read_on(csd_parts)
  places <- sf::st_transform(csd, 4326)
  sf::st_geometry(places) <- polygons_only(sf::st_geometry(places))

  cduid <- substr(places$CSDUID, 1, 4)
  kinds <- unlist(cfg$place_kinds)
  kind <- ifelse(places$CSDTYPE %in% names(kinds), kinds[places$CSDTYPE], "municipality")
  name <- english_name(places$CSDNAME)
  key <- norm_name(name)
  aliases <- unlist(cfg$name_aliases)
  key <- ifelse(key %in% names(aliases), aliases[key], key)
  collisions <- unlist(cfg$name_collisions)
  cd_default <- unlist(cfg$cd_default_region)

  region <- rep(NA_character_, nrow(places))
  method <- rep(NA_character_, nrow(places))
  for (i in seq_len(nrow(places))) {
    uid <- places$CSDUID[i]
    coll <- paste(key[i], cduid[i], sep = "|")
    if (uid %in% names(cfg$special_places)) {
      region[i] <- cfg$special_places[[uid]]$region
      name[i] <- cfg$special_places[[uid]]$name
      method[i] <- "Algonquin Park (own census subdivision)"
    } else if (coll %in% names(collisions)) {
      region[i] <- collisions[[coll]]
      method[i] <- "name collision fixed"
    } else if (key[i] %in% names(lookup)) {
      region[i] <- lookup[[key[i]]]
      method[i] <- "name"
    } else if (kind[i] != "reserve") {
      region[i] <- cd_default[[cduid[i]]]
      method[i] <- "census division fallback"
    }
  }

  # reserves not named in the list: the region they share the most boundary with (planar, like the Python build)
  flat <- sf::st_set_crs(sf::st_geometry(places), NA)
  for (i in which(is.na(region))) {
    ring <- sf::st_difference(sf::st_buffer(flat[i], 0.003), flat[i])
    near <- setdiff(sf::st_intersects(ring, flat)[[1]], i)
    near <- near[!is.na(region[near]) & kind[near] != "reserve"]
    if (length(near) > 0) {
      overlap <- vapply(near, function(j) as.numeric(sf::st_area(sf::st_intersection(ring, flat[j]))), numeric(1))
      score <- tapply(overlap, region[near], sum)
      region[i] <- names(score)[which.max(score)]
      method[i] <- "bordering region"
    } else {
      region[i] <- cd_default[[cduid[i]]]
      method[i] <- "census division fallback"
    }
  }

  out <- sf::st_sf(
    place_id = places$CSDUID, name = name, kind = unname(kind), csd_type = places$CSDTYPE,
    census_division = unname(cd_name[cduid]), cduid = cduid, region_id = region, method = method,
    geometry = sf::st_geometry(places)
  )
  stopifnot(!anyNA(out$region_id))
  out
}

#' Name matches that land outside their census division's usual region (genuine splits or new collisions).
unusual_matches <- function(places, cfg) {
  cd_default <- unlist(cfg$cd_default_region)
  sf::st_drop_geometry(places) |>
    dplyr::filter(.data$method == "name", .data$region_id != cd_default[.data$cduid]) |>
    dplyr::transmute(.data$name, .data$census_division, region = .data$region_id,
                     division_default = unname(cd_default[.data$cduid]))
}

#' Simplify places for the map ONCE, as a shared topology, then merge into regions, so city and region
#' outlines coincide exactly.
#' @return list(places = sf, regions = sf), both EPSG:4326
simplify_geography <- function(places, cfg) {
  js <- geojsonsf::sf_geojson(places[, c("place_id", "name", "kind", "region_id", "census_division")])
  cmd <- sprintf("-simplify interval=%s keep-shapes", cfg$geometry$display_interval_m)
  simple <- geojsonsf::geojson_sf(rmapshaper::apply_mapshaper_commands(js, cmd, force_FC = TRUE))
  sf::st_crs(simple) <- 4326
  regions <- rmapshaper::ms_dissolve(simple, field = "region_id")
  regions$region <- unname(unlist(cfg$region_names)[regions$region_id])
  regions$short <- unname(unlist(cfg$region_short)[regions$region_id])
  regions <- regions[match(names(cfg$region_names), regions$region_id), c("region_id", "region", "short")]
  list(places = simple[match(places$place_id, simple$place_id), ], regions = regions)
}

#' Give every school-year row its place (city) and region with ONE point-in-polygon lookup.
assign_places <- function(df, places) {
  sf::sf_use_s2(FALSE)
  has <- !is.na(df$latitude) & !is.na(df$longitude)
  pts <- sf::st_as_sf(df[has, c("longitude", "latitude")], coords = c("longitude", "latitude"), crs = 4326)
  hit <- sf::st_within(pts, places)
  idx <- vapply(hit, function(i) if (length(i) > 0) i[length(i)] else NA_integer_, integer(1))
  outside <- is.na(idx)
  if (any(outside)) idx[outside] <- sf::st_nearest_feature(pts[outside, ], places)

  pid <- places$place_id
  pname <- stats::setNames(places$name, pid)
  preg <- stats::setNames(places$region_id, pid)

  df$place_id <- NA_character_
  df$place_id[has] <- pid[idx]
  df$geo_method <- NA_character_
  df$geo_method[has] <- ifelse(outside, "nearest place (shoreline)", "within place")
  df$municipality_listed <- df$municipality

  # no coordinates: the place most schools with the same listed municipality fall in
  by_text <- tapply(df$place_id[has], df$municipality_listed[has], mode_first)
  no_xy <- !has & !is.na(df$municipality_listed) & df$municipality_listed %in% names(by_text)
  df$place_id[no_xy] <- unname(by_text[df$municipality_listed[no_xy]])
  df$geo_method[no_xy & !is.na(df$place_id)] <- "listed municipality"

  df$municipality <- unname(pname[df$place_id])
  df$region_id <- unname(preg[df$place_id])

  # no address at all: region only, from the school board
  by_board <- tapply(df$region_id[!is.na(df$region_id)], df$board_number[!is.na(df$region_id)], mode_first)
  left <- is.na(df$region_id)
  df$region_id[left] <- unname(by_board[df$board_number[left]])
  df$geo_method[left & !is.na(df$region_id)] <- "board (no address; region only)"
  df$municipality[left] <- df$municipality_listed[left]
  df
}

#' Report lines about the assignment (appended to the cleaning report).
assignment_report <- function(df) {
  counts <- sort(table(df$geo_method), decreasing = TRUE)
  has <- !is.na(df$latitude)
  simplify <- function(s) gsub("[^a-z]", "", tolower(ifelse(is.na(s), "", s)))
  agree <- mean(simplify(df$municipality[has]) == simplify(df$municipality_listed[has]))
  c(
    paste0("Place/region assignment: ", paste(sprintf("%s %s", format(as.integer(counts), big.mark = ","),
                                                      names(counts)), collapse = ", "),
           sprintf(", %d unassigned", sum(is.na(df$region_id)))),
    sprintf("Polygon city matches the file's own municipality text for %.1f%% of located rows", 100 * agree)
  )
}
