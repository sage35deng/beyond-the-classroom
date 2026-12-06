# One-off parity check for M1: does the R pipeline reproduce the (verified) Python pipeline's outputs?
# Needs the Python outputs in ../data/processed/ (schools_clean.csv, place_region_lookup.csv).
# Run from pipeline/:  Rscript tests/compare_python.R
library(targets)
r <- tar_read(schools)
py <- readr::read_csv("../data/processed/schools_clean.csv", col_types = readr::cols(.default = "c"), progress = FALSE)

key <- function(d) paste(d$year, d$school_number)
py <- py[match(key(r), key(py)), ]
stopifnot("same rows" = nrow(py) == nrow(r), !anyNA(py$year))

num <- function(x) suppressWarnings(as.numeric(x))
same_chr <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
same_num <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - num(b)) < 1e-9)
same_lgl <- function(a, b) a == (toupper(b) == "TRUE")

pct <- unname(unlist(yaml::read_yaml("config.yml")$columns))
checks <- c(
  stats::setNames(lapply(pct, function(c) same_num(r[[c]], py[[c]])), pct),
  list(
    enrolment = same_num(r$enrolment, py$enrolment),
    latitude = same_num(r$latitude, py$latitude),
    longitude = same_num(r$longitude, py$longitude),
    municipality_listed = same_chr(r$municipality_listed, py$municipality_listed),
    municipality = same_chr(r$municipality, py$municipality),
    community = same_chr(r$community, py$community),
    place_id = same_chr(r$place_id, py$place_id),
    region_id = same_chr(r$region_id, py$region_id),
    has_g6_results = same_lgl(r$has_g6_results, py$has_g6_results),
    eqao_carried_forward = same_lgl(r$eqao_carried_forward, py$eqao_carried_forward),
    enrolment_suppressed = same_lgl(r$enrolment_suppressed, py$enrolment_suppressed)
  )
)
res <- data.frame(column = names(checks), rows_differing = vapply(checks, function(x) sum(!x), integer(1)))
print(res[order(-res$rows_differing), ], row.names = FALSE)

for (col in c("community", "municipality", "place_id")) {
  bad <- which(!checks[[col]])
  if (length(bad)) {
    cat("\nDifferences in", col, "(first 8):\n")
    print(utils::head(unique(data.frame(r = r[[col]][bad], python = py[[col]][bad])), 8), row.names = FALSE)
  }
}

pl_r <- readr::read_csv("reports/place_region_lookup.csv", col_types = "c", progress = FALSE)
pl_py <- readr::read_csv("../data/processed/place_region_lookup.csv", col_types = "c", progress = FALSE)
pl_py <- pl_py[match(pl_r$place_id, pl_py$csduid), ]
cat(sprintf("\nPlaces: %d in R, %d matched in Python; region differs for %d; name differs for %d\n",
            nrow(pl_r), sum(!is.na(pl_py$csduid)), sum(pl_r$region_id != pl_py$region_id, na.rm = TRUE),
            sum(pl_r$name != pl_py$name, na.rm = TRUE)))
