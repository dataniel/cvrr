# The key figures of several years in a filing
#
# A larger company files the table "Hoved- og n\u00f8gletal" of its management's
# review: five years of its main amounts and ratios. This year and last are the
# facts of the statements. The three years before them are nowhere else in the
# filing, and make a short run of filings three years longer.
#
# The year of a figure is told in two ways: by the period of the fact, or by a
# dimension that says "two years ago" on a fact of this year. Some tell it
# wrong: 32 of 4,304 filings, by 23 companies, have the earlier years in 2002,
# 2001 and 2000, or in 1900, whatever the year of the report. Taken in the order
# they are in they are the figures of the printed tables, so that is how they
# are read here, and `redated` says so.

.KEY_YEARS_AGO <- c(CurrentYear = 0L, PreviousYear = 1L, TwoYearsAgo = 2L, ThreeYearsAgo = 3L,
                    FourYearsAgo = 4L)

# One row per filing, basis, key figure and year.
.xbrl_key_figures <- function(x, basis = c("parent", "consolidated")) {
  cols <- c("file", "cvr", "period_start", "period_end", "contextid", "elementid", "label", "value", "fact",
            "startdate", "enddate", "instant", "dimensions", "dim_RetrospectiveInformation", "basis", "unit",
            "statement")
  k <- which(startsWith(as.character(x$statement), "KeyFiguresAndFinancialRatios"))
  d <- as.data.frame(lapply(stats::setNames(cols, cols), function(v) if (is.null(x[[v]])) rep(NA, length(k)) else x[[v]][k]))
  # A figure by class, or by anything else than whose it is and when, is no
  # line of the table.
  other <- gsub("[[:alnum:]_-]+:(ConsolidatedSolo|RetrospectiveInformation|IdentificationOfKeyFigureOrFinancialRatio)Dimension;?",
                "", ifelse(is.na(d$dimensions), "", d$dimensions))
  d <- d[!nzchar(trimws(other)) & d$basis %in% basis, , drop = FALSE]
  names_at <- which(d$elementid %in% "NameOfKeyFigureOrFinancialRatio" & !is.na(d$fact))
  generic <- startsWith(d$elementid, "ValueOfKeyFigureOrFinancialRatio")
  d$label[generic] <- d$fact[names_at][match(paste(d$file, d$contextid)[generic], paste(d$file, d$contextid)[names_at])]
  d <- d[!is.na(d$value) & !(generic & is.na(d$label)), , drop = FALSE]
  if (!nrow(d)) return(.xbrl_key_skeleton())
  d$end <- .year_of(d$period_end)
  ago <- unname(.KEY_YEARS_AGO[d$dim_RetrospectiveInformation])
  d$year <- ifelse(is.na(ago), .fact_year(d), d$end - ago)
  d$said_year <- d$year
  # The years no report has: put in their order, where no other says when it is.
  of <- paste(d$file, d$basis)
  odd <- d$year < d$end - 10L
  said <- of %in% of[d$year <= d$end - 2L & !odd]
  keep <- !(odd & said) & d$year <= d$end
  d <- d[keep, , drop = FALSE]
  d$redated <- odd[keep]
  for (g in split(which(d$redated), of[keep][d$redated])) {
    rank <- match(d$year[g], sort(unique(d$year[g]), decreasing = TRUE))
    d$year[g] <- d$end[g] - 1L - rank
  }
  # In the table are the figures given for a year before last, or as one of
  # several years, and the ratios. The rest are only the two years of the
  # statements over again.
  row <- paste(d$file, d$basis, d$elementid, d$label)
  currency <- sub("^.*:", "", ifelse(is.na(d$unit), "", d$unit))
  d$currency <- ifelse(grepl("^[A-Z]{3}$", currency), currency, NA_character_)
  d$measure <- ifelse(!is.na(d$currency), "amount",
                      ifelse(grepl("NumberOfEmployees", d$elementid), "number", "ratio"))
  told <- row %in% row[d$year <= d$end - 2L | !is.na(d$dim_RetrospectiveInformation)] |
    (d$measure == "ratio" | startsWith(d$elementid, "ValueOfKeyFigure"))
  d <- d[told, , drop = FALSE]
  if (!nrow(d)) return(.xbrl_key_skeleton())
  # One figure for a year: the one the table gives, where the statements give
  # it too. Where three years are given one and the same wrong date, 1900, which
  # is which cannot be told.
  d <- d[order(is.na(d$dim_RetrospectiveInformation)), , drop = FALSE]
  key <- paste(d$file, d$basis, d$elementid, d$label, d$year)
  several <- key %in% key[duplicated(key) & !duplicated(paste(key, d$value))]
  d <- d[!duplicated(key) & !(d$redated & several), , drop = FALSE]
  if (!nrow(d)) return(.xbrl_key_skeleton())
  d <- d[order(d$file, d$basis, match(paste(d$elementid, d$label), unique(paste(d$elementid, d$label))), -d$year), , drop = FALSE]
  names <- .filing_names(x)
  of <- paste(d$file, d$basis)
  id <- match(of, unique(of))
  line <- stats::ave(match(paste(of, d$elementid, d$label), unique(paste(of, d$elementid, d$label))), id,
                     FUN = function(v) v - min(v) + 1L)
  data.frame(id = id, cvr = as.character(d$cvr), name = unname(names[d$file]), period_start = as.Date(d$period_start),
             period_end = as.Date(d$period_end), basis = d$basis, section = NA_character_, line = line,
             label = d$label, element = ifelse(startsWith(d$elementid, "ValueOfKeyFigure"), NA_character_, d$elementid),
             measure = d$measure, year = as.integer(d$year), value = d$value, redated = d$redated,
             said_year = as.integer(d$said_year), currency = d$currency, fact = as.character(d$fact),
             table = 1L, page = NA_integer_, file = d$file, stringsAsFactors = FALSE)
}

.year_of <- function(v) data.table::year(as.Date(v))

# The year a fact is for: that of the day it stands at, or of the last day of
# its period.
.fact_year <- function(d) {
  at <- .year_of(d$instant)
  ifelse(is.na(at), .year_of(d$enddate), at)
}

# What the table of a filing cannot mean, for xbrl_screen(): years that no
# report has, and years where every main amount is nought though the company
# had some. Of 187 filings with key figures 32 had the first (23 companies) and
# 46 the second (19 companies). Of 10 and 13 of them the printed report was at
# hand, and its table had the right years and amounts every time.
.key_findings <- function(d) {
  k <- .xbrl_key_figures(d, unique(d$basis))
  if (!nrow(k)) return(NULL)
  out <- list()
  one <- function(i, finding, detail) {
    f <- k[i[!duplicated(k$id[i])], c("file", "basis"), drop = FALSE]
    .finding(f, "plausibility", finding, NA_real_, "low", detail)
  }
  years <- function(i, col) vapply(split(k[[col]][i], factor(k$id[i], unique(k$id[i]))), function(y)
    paste(sort(unique(y), decreasing = TRUE), collapse = ", "), "", USE.NAMES = FALSE)
  odd <- which(k$redated)
  if (length(odd)) out$dated <- one(odd, "key figures dated to other years",
                                    paste0("dated ", years(odd, "said_year"), " for ", years(odd, "year")))
  nought <- which(.key_nought(k))
  if (length(nought)) out$nought <- one(nought, "key figures filed as nought",
                                        paste("assets, equity and result of 0 for", years(nought, "year")))
  do.call(rbind, unname(out))
}

# The noughts of a year in which the assets, the equity and the result all are
# nought, in a table where another year has some.
.key_nought <- function(k) {
  main <- which(k$element %in% c("Assets", "Equity", "ProfitLoss"))
  of <- paste(k$id, k$year)
  none <- names(which(tapply(k$value[main] == 0, of[main], function(z) length(z) >= 2L && all(z))))
  k$value == 0 & k$measure == "amount" & of %in% none & k$id %in% k$id[main][k$value[main] != 0]
}

.xbrl_key_skeleton <- function() {
  data.frame(id = integer(), cvr = character(), name = character(), period_start = as.Date(character()),
             period_end = as.Date(character()), basis = character(), section = character(), line = integer(),
             label = character(), element = character(), measure = character(), year = integer(),
             value = numeric(), redated = logical(), said_year = integer(), currency = character(), fact = character(),
             table = integer(), page = integer(), file = character(), stringsAsFactors = FALSE)
}

# Do they hold? This year and last are the amounts of the statements; an
# earlier year is what that year's own filing has, where it was read too; and
# the ratios and the change in cash follow from the amounts beside them.
.xbrl_key_agrees <- function(d, x) {
  d$agrees <- rep(NA, nrow(d))
  if (!nrow(d)) return(d)
  # The last digit given: of a ratio as it is written, "35.1", and of the
  # amounts thousands or a million where most amounts of the year are. This
  # year's may be in kroner, as in the statements, and the rest in thousands.
  power <- function(v) {
    v <- abs(v[v != 0])
    if (!length(v)) return(1)
    k <- integer(length(v))
    for (i in 1:6) k[k == i - 1L & v %% 10^i == 0] <- i
    10^min(sort(k)[(length(k) + 1L) %/% 2L], if (length(k) < 4L) 3L else 6L)
  }
  amount <- d$measure == "amount"
  d$step <- 10^-nchar(sub("^[^.]*\\.?", "", ifelse(is.na(d$fact), "", d$fact)))
  if (any(amount)) d$step[amount] <- stats::ave(d$value[amount], d$id[amount], d$year[amount], FUN = power)
  wanted <- unique(c(stats::na.omit(d$element), unlist(.PDF_KEY_RATIOS)))
  s <- which(x$elementid %in% wanted & !is.na(x$value) & x$cvr %in% d$cvr &
               !startsWith(as.character(x$statement), "KeyFigures") & !is.na(x$statement))
  dims <- if (is.null(x$dimensions)) rep(NA_character_, length(s)) else x$dimensions[s]
  s <- s[!nzchar(trimws(gsub("[[:alnum:]_-]+:ConsolidatedSoloDimension;?", "", ifelse(is.na(dims), "", dims))))]
  st <- data.frame(cvr = as.character(x$cvr[s]), file = x$file[s], basis = x$basis[s], element = x$elementid[s],
                   value = x$value[s], stringsAsFactors = FALSE)
  st$year <- .fact_year(list(instant = x$instant[s], enddate = x$enddate[s]))
  st$end <- .year_of(x$period_end[s])
  st <- unique(st[!is.na(st$year), , drop = FALSE])
  end <- .year_of(d$period_end)
  same <- function(value, step, v) any(abs(abs(v) - abs(value)) <= 1.01 * step)
  look <- function(i, keys, key) {
    at <- split(seq_along(keys), keys)[key]
    vapply(seq_along(i), function(j) if (is.null(at[[j]])) NA else same(d$value[i[j]], d$step[i[j]], st$value[at[[j]]]), NA)
  }
  own <- which(!is.na(d$element) & d$year >= end - 1L)
  here <- st$year >= st$end - 1L
  if (length(own) && any(here)) {
    keys <- ifelse(here, paste(st$file, st$basis, st$element, st$year), NA)
    d$agrees[own] <- look(own, keys, paste(d$file, d$basis, d$element, d$year)[own])
  }
  # A year before: that year's own filing. Another amount there is a figure
  # restated since, and no mistake.
  old <- which(!is.na(d$element) & d$year < end)
  d$restated <- rep(NA, nrow(d))
  if (length(old)) {
    keys <- ifelse(st$year == st$end, paste(st$cvr, st$basis, st$element, st$year), NA)
    then <- look(old, keys, paste(d$cvr, d$basis, d$element, d$year)[old])
    d$agrees[old][then %in% TRUE & is.na(d$agrees[old])] <- TRUE
    d$restated[old] <- !then
  }
  accounts <- data.frame(id = d$id[match(paste(st$file, st$basis), paste(d$file, d$basis))], part = rep("statement", nrow(st)),
                         element = st$element, year = st$year, value = st$value, unit = rep(1, nrow(st)))
  accounts <- accounts[!is.na(accounts$id), , drop = FALSE]
  # Group and parent are a table each.
  d$table <- d$id
  d <- .pdf_key_work_out(d, accounts)
  d$table <- 1L
  d
}

# In the columns of pdf_extract(a, "key_figures"), and with `whole` those
# .pdf_combine_key() needs to put the two together.
.xbrl_extract_key <- function(x, basis, whole = FALSE) {
  d <- .xbrl_key_figures(x, basis)
  # A year filed as nought all over is a year not given.
  d <- .xbrl_key_agrees(d[!.key_nought(d), , drop = FALSE], x)
  out <- data.frame(d[c("cvr", "name", "period_start", "period_end", "basis", "section", "label", "element",
                        "measure", "year", "value")], statement_line = rep(NA_character_, nrow(d)),
                    verified = d$agrees %in% TRUE, d[c("table", "page", "file", "currency", "redated")],
                    restated = if (nrow(d)) d$restated else logical(), stringsAsFactors = FALSE)
  if (whole) out <- cbind(out, d[c("agrees", "step")], row = sprintf("filed %d.%d", d$id, d$line))
  one <- !duplicated(d$id)
  st <- d[one, c("cvr", "name", "period_start", "period_end", "basis"), drop = FALSE]
  count <- function(on) as.integer(table(factor(d$id[on], levels = d$id[one])))
  st$key_figures <- count(rep(TRUE, nrow(d)))
  st$verified <- count(d$agrees %in% TRUE)
  st$disagree <- count(d$agrees %in% FALSE)
  st$detail <- vapply(split(seq_len(nrow(d)), factor(d$id, levels = d$id[one])), function(i) {
    k <- d[i, , drop = FALSE]
    k$statement_line <- rep("the statements", nrow(k))
    .pdf_key_check(k)$detail
  }, "", USE.NAMES = FALSE)
  st$file <- d$file[one]
  attr(out, "status") <- st
  out
}

# The printed and the filed key figures of a report put together
#
# A row is in both under one name, or under two and with the same figures: the
# filing says "Forrentning af egenkapitalen" where the print has "ROE i %". Of
# 222 filed rows with no printed row of their name, in 330 public reports
# (2026), 128 had the figures of a printed one in three years or more. So the
# rows are paired by their figures, and the name decides where few years are
# given. Of a figure in both the filed one is kept, to the krone.
.pdf_combine_key <- function(p, q) {
  p$source <- rep("pdf", nrow(p))
  q$source <- rep("xbrl", nrow(q))
  p$redated <- rep(FALSE, nrow(p))
  p$restated <- rep(NA, nrow(p))
  cols <- names(p)
  report <- function(d) paste(d$cvr, d$period_end)
  both <- intersect(report(p), report(q))
  p_of <- split(seq_len(nrow(p)), factor(report(p), both))
  q_of <- split(seq_len(nrow(q)), factor(report(q), both))
  drop <- rep(FALSE, nrow(p))
  used <- rep(FALSE, nrow(q))
  for (r in both) {
    a <- p[p_of[[r]], , drop = FALSE]
    b <- q[q_of[[r]], , drop = FALSE]
    pair <- .pdf_key_pairs(a, b)
    for (m in seq_len(nrow(pair))) {
      i <- p_of[[r]][a$row == pair$p[m]]
      j <- q_of[[r]][b$row == pair$q[m]]
      k <- match(q$year[j], p$year[i])
      # The figure of a year in both, and one that is not the same in the two:
      # the one that proved itself, else what was filed.
      on <- !is.na(k)
      same <- on
      same[on] <- .pdf_key_same(p$value[i[k[on]]], p$step[i[k[on]]], q$value[j[on]], q$step[j[on]], p$measure[i[1]])
      own <- on & !same & p$agrees[i[pmax(k, 1L, na.rm = TRUE)]] %in% TRUE
      take <- i[k[same]]
      said <- p$agrees[take]
      filed <- q$agrees[j[same]]
      p$agrees[take] <- ifelse(said %in% FALSE | filed %in% FALSE, FALSE, TRUE)
      if (p$measure[i[1]] == "amount") p$value[take] <- q$value[j[same]]
      p$source[take] <- "both"
      p$restated[take] <- q$restated[j[same]]
      p$redated[take] <- q$redated[j[same]]
      if (!is.na(q$element[j[1]])) p$element[i] <- q$element[j[1]]
      p$basis[i] <- q$basis[j[1]]
      drop[i[k[on & !same & !own]]] <- TRUE
      used[j[same | own]] <- TRUE
      # What is taken from the filing alone stands in the row as printed.
      for (v in c("label", "section", "table", "page", "row")) q[[v]][j] <- p[[v]][i[1]]
    }
    # A row of a table that is the group's is the group's.
    i <- p_of[[r]]
    tab <- paste(p$page[i], p$table[i])
    whose <- tapply(p$basis[i], tab, function(z) { z <- unique(z[!is.na(z)]); if (length(z) == 1) z else NA_character_ })
    p$basis[i] <- ifelse(is.na(p$basis[i]), whose[tab], p$basis[i])
    # One of the same name with other figures, that nothing vouches for, was
    # misread or is not what its name says.
    left <- i[!p$row[i] %in% p$row[i][p$source[i] == "both"] & !p$agrees[i] %in% TRUE]
    drop[left[.pdf_key_name(p[left, , drop = FALSE]) %in% .pdf_key_name(b)]] <- TRUE
  }
  out <- rbind(p[!drop, cols, drop = FALSE], q[!used, cols, drop = FALSE])
  out$verified <- out$agrees %in% TRUE
  at <- match(paste(out$cvr, out$period_end, out$row), unique(paste(p$cvr, p$period_end, p$row)))
  out[order(out$cvr, out$period_end, is.na(at), at, out$basis, out$row, -out$year), , drop = FALSE]
}

# What a row is called in both: its element, or its name without its spelling.
.pdf_key_name <- function(d) {
  paste(d$measure == "amount", ifelse(is.na(d$element), .pdf_label_key(d$label), d$element))
}

# Is a printed and a filed figure the same? Within the last digit of the one
# with the fewest, and whatever the sign: costs are printed as either. A ratio
# may be filed as 0.35 and printed as 35.
.pdf_key_same <- function(v, step, w, wstep, measure) {
  v <- abs(v)
  w <- abs(w)
  room <- 1.01 * pmax(step, wstep, na.rm = TRUE)
  abs(v - w) <= room | (measure != "amount" & abs(v - 100 * w) <= 1.01 * pmax(step, 100 * wstep, na.rm = TRUE))
}

# Which printed row each filed row of a report is: the pair with the most
# figures the same first, each row once. Two rows with one name need one
# figure the same, and not to differ in most; two without need three, and no
# more than one that differs.
.pdf_key_pairs <- function(a, b) {
  none <- data.frame(p = character(), q = character())
  pr <- unique(a$row)
  qr <- unique(b$row)
  pn <- .pdf_key_name(a)[match(pr, a$row)]
  qn <- .pdf_key_name(b)[match(qr, b$row)]
  # Every figure of the print beside every one of the filing for its year.
  m <- merge(data.frame(p = match(a$row, pr), year = a$year, v = a$value, s = a$step, amount = a$measure == "amount"),
             data.frame(q = match(b$row, qr), year = b$year, w = b$value, t = b$step, amount = b$measure == "amount"),
             by = c("year", "amount"))
  if (!nrow(m)) return(none)
  same <- .pdf_key_same(m$v, m$s, m$w, m$t, ifelse(m$amount, "amount", "ratio"))
  # Nought is the same in many rows.
  at <- paste(m$p, m$q)
  n <- rowsum(cbind(same = same & m$v != 0, not = !same, nought = same & m$v == 0) + 0L, at, reorder = FALSE)
  id <- match(rownames(n), at)
  d <- data.frame(p = m$p[id], q = m$q[id], n)
  d$name <- pn[d$p] == qn[d$q]
  d <- d[(d$name & (d$same >= 1 | d$nought >= 2) & d$same + d$nought >= d$not) | (d$same >= 3 & d$not <= 1), , drop = FALSE]
  d <- d[order(-(d$same + d$name), d$not, d$p, d$q), , drop = FALSE]
  keep <- logical(nrow(d))
  for (i in seq_len(nrow(d))) keep[i] <- !any(keep & (d$p == d$p[i] | d$q == d$q[i]))
  data.frame(p = pr[d$p[keep]], q = qr[d$q[keep]])
}
