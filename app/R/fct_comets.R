#' Comet strips data (Figure 3): A, B and A's income peers across a year range
#'
#' The peer group is fixed by A's matching-variable value in `from` (e.g. A's 2023-24 value +/- 5),
#' then looked up in both years, so the peer median's comet shows how the SAME kind of school moved.
#'
#' @param subjects Subject ids, one strip each.
#' @param a,b School ids (b may be NULL).
#' @return list(from, to, lo, hi, base, strips = list per subject of:
#'   subject, n_from, n_to, field (school_id, name, value, x, y offset), comets (who, from, to),
#'   ledger (key, label, from, to)). NULL when A has no matching-variable value in `from`.
#' @noRd
comet_data <- function(data, from, to, subjects, a, b, languages, rule) {
  first <- tryCatch(peer_group(data, from, subjects[1], a, languages, rule, base_year = from), error = function(e) NULL)
  if (is.null(first)) return(NULL)
  rows_from <- school_year_rows(data, from)
  rows_to <- school_year_rows(data, to)
  value_of <- function(rows, id, subject) {
    if (is.null(id)) return(NA_real_)
    v <- rows[[subject]][rows$school_id == id]
    if (length(v) == 0) NA_real_ else v[1]
  }
  strips <- lapply(subjects, function(s) {
    pf <- peer_group(data, from, s, a, languages, rule, base_year = from)
    pt <- peer_group(data, to, s, a, languages, rule, base_year = from)
    a_from <- value_of(rows_from, a, s)
    a_to <- value_of(rows_to, a, s)
    b_from <- value_of(rows_from, b, s)
    b_to <- value_of(rows_to, b, s)
    field <- data.frame(school_id = pt$valid$school_id, name = pt$valid$name,
                        city = pt$valid$municipality, value = pt$valid[[s]])
    field <- field[!field$school_id %in% b, , drop = FALSE]
    field <- cbind(field, dot_stack(field$value))
    comets <- data.frame(who = c("peers", "a", "b"), from = c(pf$median, a_from, b_from),
                         to = c(pt$median, a_to, b_to))
    if (is.null(b)) comets <- comets[comets$who != "b", ]
    ledger <- data.frame(
      key = c("peers", "a", "b", "ab"),
      label = c("Peer median", "A − peers", "B − peers", "A − B"),
      from = c(pf$median, a_from - pf$median, b_from - pf$median, a_from - b_from),
      to = c(pt$median, a_to - pt$median, b_to - pt$median, a_to - b_to)
    )
    list(subject = s, n_from = pf$n_valid, n_to = pt$n_valid, small = pt$small, field = field, comets = comets,
         ledger = ledger)
  })
  names(strips) <- subjects
  list(from = from, to = to, lo = first$lo, hi = first$hi, base = first$base, strips = strips)
}

#' Stack dots that share a bin, alternating above and below the strip's centre line
#'
#' @param values Results (0-100).
#' @param bin Bin width in points; each bin's dots sit at the bin centre.
#' @return data.frame(x, k): x = bin centre, k = stacking slot (0, 1, -1, 2, -2, ...), in input order.
#' @noRd
dot_stack <- function(values, bin = 2) {
  if (length(values) == 0) return(data.frame(x = numeric(0), k = numeric(0)))
  x <- (floor(values / bin) + 0.5) * bin
  x <- pmin(x, 100)
  ord <- order(x, values)
  k <- numeric(length(values))
  rank_in_bin <- stats::ave(seq_along(ord), x[ord], FUN = seq_along) - 1
  k[ord] <- ifelse(rank_in_bin %% 2 == 1, (rank_in_bin + 1) / 2, -rank_in_bin / 2)
  data.frame(x = x, k = k)
}

#' Plain-language summary of the comets, for screen readers and the table view
#' @noRd
comet_summary <- function(cd, subject_labels, fmt_year_fn = fmt_year) {
  if (is.null(cd)) return("")
  lines <- vapply(cd$strips, function(st) {
    l <- st$ledger
    get <- function(key, col) l[[col]][l$key == key]
    txt <- sprintf("%s: peer median %s to %s; A minus peers %s to %s", subject_labels[[st$subject]],
                   fmt_pct(get("peers", "from")), fmt_pct(get("peers", "to")),
                   fmt_signed(get("a", "from")), fmt_signed(get("a", "to")))
    if (!is.na(get("b", "to")) || !is.na(get("b", "from"))) {
      txt <- paste0(txt, sprintf("; B minus peers %s to %s; A minus B %s to %s", fmt_signed(get("b", "from")),
                                 fmt_signed(get("b", "to")), fmt_signed(get("ab", "from")),
                                 fmt_signed(get("ab", "to"))))
    }
    paste0(txt, ".")
  }, "")
  paste(sprintf("Comparison from %s to %s.", fmt_year_fn(cd$from), fmt_year_fn(cd$to)), paste(lines, collapse = " "))
}
