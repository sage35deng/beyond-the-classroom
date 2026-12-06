#' The data-contract version this app understands. The pipeline writes `schema_version` into manifest.yml;
#' if the two differ, the app stops at start-up with a clear message instead of drawing wrong numbers.
#' @noRd
DATA_SCHEMA_VERSION <- 1L

.data_cache <- new.env(parent = emptyenv())

#' Load the data contract written by the pipeline (inst/extdata/), once per R process
#'
#' @param dir Folder holding manifest.yml and the files it lists (tests pass their own).
#' @param refresh Reload even if already cached.
#' @return A list of class `btc_data`: manifest, years (ids, oldest first), schools, measures, summaries,
#'   ribbons (data frames) and places, regions (sf, EPSG:4326).
#' @noRd
load_app_data <- function(dir = app_sys("extdata"), refresh = FALSE) {
  key <- normalizePath(dir, mustWork = FALSE)
  if (!refresh && !is.null(.data_cache[[key]])) return(.data_cache[[key]])

  manifest_path <- file.path(dir, "manifest.yml")
  if (!file.exists(manifest_path)) {
    stop("No data found in ", dir, ". Run the pipeline first (targets::tar_make() in pipeline/).", call. = FALSE)
  }
  m <- yaml::read_yaml(manifest_path)
  if (!identical(as.integer(m$schema_version), DATA_SCHEMA_VERSION)) {
    stop(sprintf("Data schema version %s, but this app expects %d. Re-run the pipeline or update the app.",
                 m$schema_version, DATA_SCHEMA_VERSION), call. = FALSE)
  }
  path_of <- function(name) {
    p <- file.path(dir, m$files[[name]]$path)
    if (!file.exists(p)) stop("Data file missing: ", p, call. = FALSE)
    if (!identical(unname(tools::md5sum(p)), m$files[[name]]$md5)) {
      stop("Data file changed since the pipeline wrote it: ", p, ". Re-run the pipeline.", call. = FALSE)
    }
    p
  }
  parquet <- function(name) as.data.frame(arrow::read_parquet(path_of(name)))
  geo <- path_of("geo")

  data <- structure(list(
    manifest = m,
    years = vapply(m$years, function(y) y$id, character(1)),
    schools = parquet("schools"),
    measures = parquet("measures"),
    summaries = parquet("summaries"),
    ribbons = parquet("ribbons"),
    places = sf::st_read(geo, layer = "places", quiet = TRUE),
    regions = sf::st_read(geo, layer = "regions", quiet = TRUE)
  ), class = "btc_data")
  .data_cache[[key]] <- data
  data
}

#' Year ids flagged as repeating earlier results (EQAO cancelled during COVID).
#' @noRd
carried_forward_years <- function(data) {
  ids <- vapply(data$manifest$years, function(y) y$id, character(1))
  flag <- vapply(data$manifest$years, function(y) isTRUE(y$carried_forward), logical(1))
  ids[flag]
}

#' @noRd
latest_year <- function(data) utils::tail(data$years, 1)

#' The year before `year` that has its own results (repeated COVID years are skipped); `year` if none.
#' @noRd
previous_year <- function(data, year) {
  earlier <- data$years[data$years < year & !data$years %in% carried_forward_years(data)]
  if (length(earlier)) utils::tail(earlier, 1) else year
}

#' Compare's default year range when the tab opens without one
#'
#' Explored an earlier year: compare it with the latest year (e.g. 2023-24 -> 2024-25).
#' Explored the latest year: start one real (not repeated) year earlier.
#' @return c(from = , to = )
#' @noRd
default_compare_range <- function(data, year) {
  latest <- latest_year(data)
  if (year < latest) c(from = year, to = latest) else c(from = previous_year(data, year), to = year)
}
