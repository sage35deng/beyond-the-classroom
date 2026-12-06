# The data pipeline. Run from this folder with:   targets::tar_make()
# Only steps whose inputs changed are rebuilt (e.g. a new school CSV doesn't redo the geography).
# See the graph with:  targets::tar_visnetwork()
library(targets)

tar_option_set(packages = c("dplyr", "sf"), format = "rds")
tar_source("R")

list(
  # ---- inputs (format = "file": a change to the file reruns everything downstream) ----
  tar_target(config_file, "config.yml", format = "file"),
  tar_target(cfg, read_pipeline_config(config_file)),
  tar_target(app_config_file, cfg$paths$app_config, format = "file"),        # shared rules live here
  tar_target(rules, {
    app_config_file
    cfg$rules
  }),
  tar_target(school_csv, cfg$paths$school_csv, format = "file"),
  tar_target(tourism_csv, cfg$paths$tourism_csv, format = "file"),
  tar_target(csd_parts, shapefile_parts(cfg$paths$csd_shp), format = "file"),
  tar_target(cd_parts, shapefile_parts(cfg$paths$cd_shp), format = "file"),

  # ---- cleaning ----
  tar_target(cleaning, clean_schools(school_csv, cfg)),

  # ---- geography ----
  tar_target(places, build_places(csd_parts, cd_parts, tourism_csv, cfg)),
  tar_target(geo_display, simplify_geography(places, cfg)),
  tar_target(schools, assign_places(cleaning$data, places)),

  # ---- precompute ----
  tar_target(ribbons, compute_ribbons(schools, cfg$subjects, rules)),
  tar_target(summaries, compute_summaries(schools, ribbons, cfg$subjects, rules)),

  # ---- checks, then export (export never runs if a check fails) ----
  tar_target(checks, run_checks(schools, places, summaries, ribbons, cfg)),
  tar_target(reports, write_reports(cleaning, schools, places, checks, cfg), format = "file"),
  tar_target(contract, export_contract(schools, geo_display, summaries, ribbons, checks, cfg), format = "file")
)
