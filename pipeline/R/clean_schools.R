# Clean the Ontario school demographic file. Every rule here is counted in the cleaning report.
#
# Rules:
#   * "NA" / blank -> missing. Enrolment "SP" (suppressed, small school) -> missing + flag.
#   * The proportion year (2023-2024) stores percentages as 0-1; values <= 1 are multiplied by 100.
#   * Other years mix the two scales cell by cell in the EQAO result columns (mostly French schools in 2019-20,
#     2021-22 and 2022-23: "0.93" next to "100" in the same row). A result in (0, 1] is a proportion: in the
#     clean years no result is ever exactly 1 or between 0 and 1, so these cells are multiplied by 100 too.
#   * Municipality names gained ", City of" / ", Township of" suffixes (some truncated) from 2021-2022 on;
#     suffixes are stripped and each school keeps its modal pre-2021 name (this also fixes Hamilton city being
#     labelled "Hamilton, Township of").
#   * Missing coordinates are filled from the same school in another year.
#   * EQAO results for 2019-20 and 2020-21 repeat 2018-19 (testing cancelled): flagged, not changed.

#' @return list(data = cleaned tibble, report = character vector of report lines)
clean_schools <- function(path, cfg) {
  report <- character(0)
  log <- function(...) report <<- c(report, paste0(...))

  raw <- readr::read_csv(path, col_types = readr::cols(.default = "c"), na = character(), trim_ws = TRUE,
                         progress = FALSE)
  log(sprintf("Loaded %s rows x %d cols from %s", format(nrow(raw), big.mark = ","), ncol(raw), basename(path)))
  ren <- unlist(cfg$columns)
  df <- dplyr::rename(raw, !!!stats::setNames(names(ren), ren))
  df[] <- lapply(df, function(x) replace(x, x %in% c("NA", ""), NA))
  pct <- unname(ren)

  # enrolment
  df$enrolment_suppressed <- df$enrolment %in% "SP"
  log(sprintf("Enrolment 'SP' (suppressed) -> missing: %s rows", format(sum(df$enrolment_suppressed), big.mark = ",")))
  df$enrolment <- suppressWarnings(as.numeric(df$enrolment))

  # numbers + proportion-year fix
  for (col in c(pct, "latitude", "longitude")) df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
  in_year <- df$year == cfg$proportion_year
  block <- as.matrix(df[in_year, pct])
  fix <- !is.na(block) & block <= 1
  log(sprintf("%s proportions rescaled x100: %s cells (%d cells already on 0-100 scale left unchanged)",
              cfg$proportion_year, format(sum(fix), big.mark = ","), sum(block > 1, na.rm = TRUE)))
  block[fix] <- block[fix] * 100
  df[in_year, pct] <- as.data.frame(round(block, 1))
  results <- grep(cfg$result_columns, pct, value = TRUE)
  for (yr in setdiff(sort(unique(df$year)), cfg$proportion_year)) {
    rows <- df$year == yr
    block <- as.matrix(df[rows, results])
    fix <- !is.na(block) & block > 0 & block <= 1
    if (!any(fix)) next
    lang <- table(df$school_language[rows][rowSums(fix) > 0])
    log(sprintf("%s EQAO results stored as proportions rescaled x100: %s cells in %d rows (%s)", yr,
                format(sum(fix), big.mark = ","), sum(rowSums(fix) > 0),
                paste(names(lang), lang, collapse = ", ")))
    block[fix] <- block[fix] * 100
    df[rows, results] <- as.data.frame(round(block, 1))
  }
  log(sprintf("Percentages outside 0-100 after fix: %d", sum(df[pct] < 0 | df[pct] > 100, na.rm = TRUE)))

  # municipality names
  suffix <- ",\\s*(City|Town|Tw|Twp|Township|Municipa|Municipality|County|Regional|Village|United)[^,]*$"
  m <- sub(suffix, "", df$municipality, perl = TRUE)
  typos <- unlist(cfg$municipality_typos)
  m <- ifelse(m %in% names(typos), typos[m], m)
  df$municipality_raw <- df$municipality
  pre <- df$year < "2021-2022"
  modal_pre <- tapply(m[pre], df$school_number[pre], mode_first)
  modal_all <- tapply(m, df$school_number, mode_first)
  canon <- dplyr::coalesce(unname(modal_pre[df$school_number]), unname(modal_all[df$school_number]), m)
  log(sprintf("Municipality names standardised: %s rows changed; %d raw spellings -> %d municipalities",
              format(sum(canon != df$municipality_raw | is.na(df$municipality_raw), na.rm = TRUE), big.mark = ","),
              dplyr::n_distinct(df$municipality_raw, na.rm = TRUE), dplyr::n_distinct(canon, na.rm = TRUE)))
  df$municipality <- canon
  community <- gsub("\\bSte\\b(?!\\.)", "Ste.", title_case(df$city), perl = TRUE)
  df$community <- dplyr::coalesce(community, df$municipality)

  # coordinates
  miss <- is.na(df$latitude)
  df <- df |>
    dplyr::group_by(.data$school_number) |>
    dplyr::mutate(
      latitude = dplyr::coalesce(.data$latitude, stats::median(.data$latitude, na.rm = TRUE)),
      longitude = dplyr::coalesce(.data$longitude, stats::median(.data$longitude, na.rm = TRUE))
    ) |>
    dplyr::ungroup()
  df$latitude[is.nan(df$latitude)] <- NA
  df$longitude[is.nan(df$longitude)] <- NA
  log(sprintf("Missing coordinates: %d rows; %d filled from other years", sum(miss), sum(miss & !is.na(df$latitude))))

  # flags
  g6 <- c("g6_reading", "g6_writing", "g6_math")
  df$has_g6_results <- rowSums(!is.na(df[g6])) > 0
  prev <- df[df$year == "2018-2019", c("school_number", "g6_math")]
  for (yr in cfg$carried_forward_years) {
    cur <- df[df$year == yr, c("school_number", "g6_math")]
    both <- stats::na.omit(merge(prev, cur, by = "school_number"))
    log(sprintf("%s: %.0f%% of Grade 6 math rates identical to 2018-2019 -> flagged eqao_carried_forward",
                yr, 100 * mean(both$g6_math.x == both$g6_math.y)))
  }
  df$eqao_carried_forward <- df$year %in% cfg$carried_forward_years
  log(sprintf("Rows with any Grade 6 EQAO result: %s (all elementary: %s)",
              format(sum(df$has_g6_results), big.mark = ","),
              all(df$school_level[df$has_g6_results] == "Elementary")))

  list(data = df, report = report)
}
