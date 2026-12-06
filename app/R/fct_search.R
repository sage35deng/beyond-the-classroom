#' Search across regions, cities and schools
#'
#' `build_search_index()` runs once at start-up; `search_index()` answers a query. Matching ignores case and
#' accents ("ecole" finds "École ..."). Names that START with the query come first, then names that contain it;
#' within each group regions come before cities before schools, then alphabetical.

#' @return data.frame(type, id, label, detail, region_id, place_id, key) where `key` is the normalised label.
#' @noRd
build_search_index <- function(data) {
  regions <- data.frame(
    type = "region", id = data$regions$region_id, label = data$regions$region, detail = "Region",
    region_id = data$regions$region_id, place_id = NA_character_
  )
  with_schools <- data$places$place_id %in% data$schools$place_id
  pl <- data$places[with_schools, ]
  cities <- data.frame(
    type = "city", id = pl$place_id, label = pl$name,
    detail = data$regions$region[match(pl$region_id, data$regions$region_id)],
    region_id = pl$region_id, place_id = pl$place_id
  )
  s <- data$schools
  schools <- data.frame(
    type = "school", id = s$school_id, label = s$name,
    detail = paste(s$community, s$board_name, sep = " · "),
    region_id = s$region_id, place_id = s$place_id
  )
  idx <- rbind(regions, cities, schools)
  idx$key <- search_key(idx$label)
  idx
}

#' @param limit Maximum results.
#' @return The matching rows of the index, best first.
#' @noRd
search_index <- function(index, query, limit = 20) {
  q <- search_key(query)
  if (!nzchar(q)) return(index[0, ])
  words <- strsplit(q, " ", fixed = TRUE)[[1]]
  hit <- Reduce(`&`, lapply(words, function(w) grepl(w, index$key, fixed = TRUE)))
  res <- index[hit, ]
  starts <- startsWith(res$key, q)
  type_rank <- match(res$type, c("region", "city", "school"))
  res <- res[order(!starts, type_rank, res$key, res$id, method = "radix"), ]
  utils::head(res, limit)
}

#' Lower case, accents removed, punctuation to spaces.
#' @noRd
search_key <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- tolower(gsub("[^A-Za-z0-9]+", " ", x))
  trimws(gsub("\\s+", " ", x))
}
