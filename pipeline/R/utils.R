# Small helpers shared by the pipeline steps.

#' Read the pipeline settings and the shared rules from the app's settings.
read_pipeline_config <- function(path) {
  cfg <- yaml::read_yaml(path)
  app <- yaml::read_yaml(file.path(dirname(path), cfg$paths$app_config))$default
  cfg$rules <- app$rules
  cfg
}

#' Normalise a place name for matching ("Township of St. Joseph" -> "st joseph").
norm_name <- function(s) {
  s <- ifelse(is.na(s), "", s)
  s <- tolower(stringi::stri_trans_general(s, "Latin-ASCII"))
  s <- gsub("&", " and ", s, fixed = TRUE)
  s <- gsub("saint ", "st ", s, fixed = TRUE)
  s <- gsub("ste.", "ste", s, fixed = TRUE)
  s <- gsub("st.", "st", s, fixed = TRUE)
  s <- gsub("\\b(the|of|municipality|township|county|district|city|town|village|united counties)\\b", " ", s,
            perl = TRUE)
  s <- gsub("[^a-z0-9]+", " ", s)
  trimws(gsub("\\s+", " ", s))
}

#' "Greater Sudbury / Grand Sudbury" -> "Greater Sudbury"; "Akwesasne (Part) 59" -> "Akwesasne 59".
english_name <- function(s) {
  s <- sub(" / .*$", "", s)
  s <- gsub("\\(Part\\)", "", s)
  trimws(gsub("\\s+", " ", s))
}

#' Most common value; ties go to the first in plain (C-locale) sort order, so results never depend on locale.
mode_first <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_character_)
  counts <- table(x)
  top <- names(counts)[counts == max(counts)]
  sort(top, method = "radix")[1]
}

#' Python-style str.title(): capitalise the first letter after any non-letter ("l'orignal" -> "L'Orignal").
title_case <- function(s) {
  gsub("(?<!\\p{L})(\\p{Ll})", "\\U\\1", tolower(s), perl = TRUE)
}

#' Keep only polygon parts and repair invalid rings.
polygons_only <- function(g) {
  g <- sf::st_make_valid(g)
  suppressWarnings(sf::st_collection_extract(g, "POLYGON"))
}

#' Quantiles used everywhere (R type 7 = linear interpolation, the same rule as d3.quantile).
q5 <- function(v) {
  v <- v[!is.na(v)]
  if (length(v) == 0) return(c(p10 = NA, p25 = NA, p50 = NA, p75 = NA, p90 = NA))
  stats::setNames(stats::quantile(v, c(.1, .25, .5, .75, .9), names = FALSE, type = 7),
                  c("p10", "p25", "p50", "p75", "p90"))
}

#' Round half up (as JavaScript's Math.round), used to look up a low-income value in the ribbon table.
round_half_up <- function(x) floor(x + 0.5)
