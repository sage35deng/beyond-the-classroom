# Write the data contract the app reads (app/inst/extdata/) and the human-readable reports (pipeline/reports/).

export_contract <- function(df, geo, summaries, ribbons, checks, cfg) {
  stopifnot(all(checks$pass))
  out <- cfg$paths$out_dir
  dir.create(out, showWarnings = FALSE, recursive = TRUE)

  # schools: facts that don't change by year (taken from each school's latest row)
  latest <- df |>
    dplyr::arrange(.data$school_number, dplyr::desc(.data$year)) |>
    dplyr::distinct(.data$school_number, .keep_all = TRUE)
  schools <- latest |>
    dplyr::transmute(
      school_id = .data$school_number, name = .data$school_name, board_number = .data$board_number,
      board_name = .data$board_name, school_type = .data$school_type, school_level = .data$school_level,
      language = .data$school_language, special_condition = .data$school_special_condition_code,
      grade_range = .data$grade_range, community = .data$community, municipality = .data$municipality,
      place_id = .data$place_id, region_id = .data$region_id, latitude = .data$latitude,
      longitude = .data$longitude, last_year = .data$year
    )

  # measures: one row per school x year
  keep <- unique(c(cfg$subjects, cfg$demographics, unname(unlist(cfg$columns))))
  measures <- df |>
    dplyr::transmute(
      school_id = .data$school_number, year = .data$year, place_id = .data$place_id, region_id = .data$region_id,
      geo_method = .data$geo_method, enrolment = .data$enrolment, enrolment_suppressed = .data$enrolment_suppressed,
      has_g6_results = .data$has_g6_results, eqao_carried_forward = .data$eqao_carried_forward,
      dplyr::across(dplyr::all_of(keep))
    )

  files <- c(
    schools = file.path(out, "schools.parquet"),
    measures = file.path(out, "measures.parquet"),
    summaries = file.path(out, "summaries.parquet"),
    ribbons = file.path(out, "ribbons.parquet"),
    geo = file.path(out, "geo.gpkg")
  )
  arrow::write_parquet(schools, files[["schools"]])
  arrow::write_parquet(measures, files[["measures"]])
  arrow::write_parquet(summaries, files[["summaries"]])
  arrow::write_parquet(ribbons, files[["ribbons"]])
  if (file.exists(files[["geo"]])) unlink(files[["geo"]])
  sf::st_write(geo$places, files[["geo"]], layer = "places", quiet = TRUE)
  sf::st_write(geo$regions, files[["geo"]], layer = "regions", append = TRUE, quiet = TRUE)

  years <- sort(unique(df$year))
  manifest <- list(
    schema_version = cfg$schema_version,
    built_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    built_with = R.version.string,
    sources = list(
      schools = "Ontario Ministry of Education, School information and student demographics (ont-school-demo-info.csv)",
      boundaries = "Statistics Canada, 2021 Census cartographic boundary files: census subdivisions and divisions",
      regions = "Ontario Ministry of Tourism, Tourism regions list (data.ontario.ca/dataset/tourism-regions)"
    ),
    years = lapply(years, function(y) list(id = y, label = sprintf("%s-%s", substr(y, 1, 4), substr(y, 8, 9)),
                                           carried_forward = y %in% cfg$carried_forward_years)),
    subjects = cfg$subjects,
    demographics = cfg$demographics,
    rules_used = cfg$rules,
    counts = list(schools = nrow(schools), measures = nrow(measures), places = nrow(geo$places),
                  regions = nrow(geo$regions), summaries = nrow(summaries), ribbons = nrow(ribbons)),
    files = lapply(files, function(f) list(path = basename(f), md5 = unname(tools::md5sum(f))))
  )
  manifest_file <- file.path(out, "manifest.yml")
  yaml::write_yaml(manifest, manifest_file)
  c(unname(files), manifest_file)
}

write_reports <- function(cleaning, df, places, checks, cfg) {
  dir <- cfg$paths$report_dir
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  odd <- unusual_matches(places, cfg)
  report <- c(
    cleaning$report, assignment_report(df), "",
    sprintf("Name matches outside their census division's usual region (%d; genuine splits unless listed as collisions):",
            nrow(odd)),
    sprintf("  %s (%s): region %s, division default %s", odd$name, odd$census_division, odd$region,
            odd$division_default)
  )
  files <- c(file.path(dir, "cleaning_report.txt"), file.path(dir, "checks.csv"),
             file.path(dir, "place_region_lookup.csv"))
  writeLines(report, files[1], useBytes = TRUE)
  readr::write_csv(checks, files[2])
  readr::write_csv(sf::st_drop_geometry(places)[, c("place_id", "name", "kind", "csd_type", "census_division",
                                                    "region_id", "method")], files[3])
  files
}
