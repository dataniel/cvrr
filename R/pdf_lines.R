# From printed accounts to data
#
# pdf_verify() keeps every figure as it stands on the page: one row per
# figure, in the column it was printed in, as often as it was printed. Data to
# analyse wants each fact once: what it is, for which period, how sure it is.
# A column says the period, or the budget beside it, or a class of assets; a
# figure is in the statement and again in its note, and last year's is in this
# year's report as well as in last year's. Here each column is given its
# meaning, each fact is kept once from the best place it stands, and where it
# stands in two places that is one more way it is verified.

# What a column is, from the words over it: a period, a budget, a variance, a
# per cent, or a part of the whole such as a class of assets or a reserve.
.PDF_PER_CENT <- "%|procent|percent|indeks|index"
.PDF_VARIANCE <- paste0("afvig|varians|variance|difference|forskel|\u00e6ndring|change|udvikling|",
                        "\\+ ?/ ?-|\u0394")
.PDF_BUDGET <- "budget|forecast|prognose|estimat|\\bplan\\b|forvent|expected"
.PDF_GROUP <- "koncern|group|consolidated"
.PDF_WHOLE <- "^\\W*(i ?alt|total|sum|ialt)\\W*$"
# Words over a column that say nothing of what it is: the unit, the year, and
# whose it is.
.PDF_NOT_MEMBER <- paste0(
  "\\b(t\\.? ?kr|tkr|tdkk|t\\.? ?dkk|kr|dkk|eur|mio|mia|1\\.000|1 000|tusinde|",
  "koncern(en)?|moder(selskab(et)?)?|group|parent|note|realiseret|faktisk|actual|",
  "regnskab|\u00e5r|year|20[0-9]{2}(/[0-9]{2,4})?|[0-9]{1,2}[./-][0-9]{1,2}[./-]?[0-9]{0,4}|",
  "([0-9]+ ?)?(mdr|m\u00e5neder|m\u00e5neders|months?|mths|uger|weeks))\\b")
.PDF_QUARTER <- "(?:^|\\W)(?:([1-4])\\.? ?(?:kvt|kvartal|quarter|qtr)|q([1-4]))(?:\\W|$)"
.PDF_MONTH_NAMES <- c(jan = 1, feb = 2, mar = 3, apr = 4, maj = 5, may = 5, jun = 6, jul = 7,
                      aug = 8, sep = 9, okt = 10, oct = 10, nov = 11, dec = 12, des = 12)
# A month as a word of its own, and not the start of one: "separat" is none.
.PDF_MONTH_WORD <- paste0("\\b(jan(uar|uary)?|feb(ruar|ruary)?|mar(ts|ch)?|apr(il)?|maj|may|jun[ie]?|",
                         "jul[iy]?|aug(ust)?|sep(t|tember)?|o[kc]t(ober)?|nov(ember)?|de[cs](ember)?)\\b\\.?")
# A line that is a balance at the start of the period, or at its end.
.PDF_AT_START <- paste0("primo|\\bpr\\.? 1\\.? ?(jan|januar)|\\b1\\.? ?(jan|januar)\\b|begyndelse|",
                        "beginning|opening|at 1 |start of")
.PDF_AT_END <- paste0("ultimo|31\\.? ?(dec|december)|31[./]12|slut|end of|closing|at 31")

# The first of the month m months after the month of d.
# The date a line names, as "31-12-2023", "1.1.2023" or "1. maj 2022".
.pdf_label_date <- function(low) {
  out <- rep(as.Date(NA), length(low))
  num <- regmatches(low, regexec("\\b([0-9]{1,2})[-./]([0-9]{1,2})[-./]((19|20)?[0-9]{2})\\b", low))
  words <- regmatches(low, regexec(paste0("\\b([0-9]{1,2})\\.? ?", .PDF_MONTH_WORD, " ?((19|20)[0-9]{2})\\b"), low))
  for (i in which(lengths(num) > 0 | lengths(words) > 0)) {
    if (length(num[[i]])) {
      y <- as.integer(num[[i]][4])
      d <- c(as.integer(num[[i]][2]), as.integer(num[[i]][3]), if (y < 100) 2000L + y else y)
    } else {
      w <- words[[i]]
      m <- .PDF_MONTH_NAMES[substr(gsub("[^a-z\u00e6\u00f8\u00e5]", "", w[3]), 1, 3)]
      d <- c(as.integer(w[2]), as.integer(m), as.integer(w[length(w) - 1L]))
    }
    if (!anyNA(d)) out[i] <- as.Date(sprintf("%04d-%02d-%02d", d[3], d[2], d[1]), format = "%Y-%m-%d")
  }
  out
}

# The same day so many years later; the end of a month stays the end of one,
# so that the year to the end of February is that in a leap year too.
.pdf_years_later <- function(d, y) {
  d <- as.Date(d)
  y <- rep_len(as.integer(y), length(d))
  out <- rep(as.Date(NA), length(d))
  ok <- !is.na(d) & !is.na(y)
  if (!any(ok)) return(out)
  lt <- as.POSIXlt(d[ok])
  first <- as.Date(sprintf("%04d-%02d-01", lt$year + 1900L + y[ok], lt$mon + 1L))
  last <- as.Date(.pdf_months_later(first, 1L), origin = "1970-01-01") - 1
  month_end <- as.integer(format(d[ok] + 1, "%d")) == 1L
  out[ok] <- pmin(first + lt$mday - 1L, last)
  out[ok][month_end] <- last[month_end]
  out
}

.pdf_months_later <- function(d, m) {
  d <- as.Date(d)
  m <- rep_len(as.integer(m), length(d))
  out <- rep(NA_real_, length(d))
  ok <- !is.na(d) & !is.na(m)
  if (!any(ok)) return(out)
  lt <- as.POSIXlt(d[ok])
  mo <- lt$mon + m[ok]
  out[ok] <- as.numeric(as.Date(sprintf("%04d-%02d-01", lt$year + 1900L + mo %/% 12L, mo %% 12L + 1L)))
  out
}

# The meaning of each column of a report, as columns: scenario, member, basis,
# and the period it is for. `start` and `end` are the report's period.
# The parent and the group each with an income statement and a balance sheet,
# and nothing over them to say which is which. The parent owns the companies
# it has shares in, and the group has them line by line: so the statement with
# shares in subsidiaries, or the income from them, is the parent's.
.PDF_SUBSIDIARIES <- paste0("kapitalandele i (tilknyttede|datter)|(investments?|shares?|income) (in|from) ",
                            "(investments? in )?(subsidiar|group (enterprise|undertaking|compan))")
.pdf_two_statements <- function(a, basis) {
  st <- a$part %in% "statement" & a$statement %in% c("income", "assets", "liabilities") & basis == "parent"
  if (!any(st)) return(basis)
  where <- paste(a$file, a$page)
  for (id in unique(a$id[st])) {
    split_assets <- NULL
    for (kind in c("income", "assets")) {
      g <- which(st & a$id %in% id & a$statement == kind)
      tables <- split(g, factor(where[g], unique(where[g][order(a$file[g], a$page[g])])))
      if (length(tables) < 2) next
      # Two tables are two statements where they have lines in common.
      labs <- lapply(tables, function(i) unique(.pdf_label_key(a$label[i])))
      if (length(Reduce(intersect, labs)) < 3) next
      sub <- vapply(tables, function(i) any(grepl(.PDF_SUBSIDIARIES, tolower(a$label[i]))), TRUE)
      if (sum(sub) == 0 || sum(sub) == length(tables)) next
      for (k in which(!sub)) basis[tables[[k]]] <- "consolidated"
      if (kind == "assets") split_assets <- tables
    }
    if (is.null(split_assets)) next
    # The liabilities have nothing of their own to tell: they go with the
    # assets on their page, or else in the order the two were printed.
    g <- which(st & a$id %in% id & a$statement == "liabilities")
    tables <- split(g, factor(where[g], unique(where[g][order(a$file[g], a$page[g])])))
    of_assets <- vapply(split_assets, function(i) basis[i[1]], "")
    pages <- vapply(split_assets, function(i) where[i[1]], "")
    for (k in seq_along(tables)) {
      same <- match(where[tables[[k]][1]], pages)
      if (is.na(same) && length(tables) == length(split_assets)) same <- k
      if (!is.na(same)) basis[tables[[k]]] <- of_assets[same]
    }
  }
  basis
}

.pdf_column_meaning <- function(header, year, start, end) {
  n <- length(header)
  h <- tolower(ifelse(is.na(header), "", header))
  # A report whose period was not found is the calendar year over its column.
  y0 <- suppressWarnings(as.integer(year))
  end <- as.Date(ifelse(is.na(end) & !is.na(y0), as.Date(paste0(y0, "-12-31")), end), origin = "1970-01-01")
  start <- as.Date(ifelse(is.na(start), end - 364, start), origin = "1970-01-01")
  scenario <- ifelse(grepl(.PDF_PER_CENT, h), "per cent",
              ifelse(grepl(.PDF_VARIANCE, h), "variance",
              ifelse(grepl(.PDF_BUDGET, h), "budget", "actual")))
  basis <- ifelse(grepl(.PDF_GROUP, h), "consolidated", "parent")
  # A part of the whole, as a reserve or a class of assets, has words left
  # when the unit, the year and the period are taken off.
  rest <- gsub(.PDF_NOT_MEMBER, " ", h, perl = TRUE)
  rest <- gsub(.PDF_QUARTER, " ", rest, perl = TRUE)
  rest <- gsub(.PDF_MONTH_WORD, " ", rest)
  rest <- gsub(paste(.PDF_PER_CENT, .PDF_VARIANCE, .PDF_BUDGET, sep = "|"), " ", rest)
  rest <- trimws(gsub("[^[:alpha:]\u00e6\u00f8\u00e5 ]+", " ", rest))
  rest <- gsub(" +", " ", rest)
  member <- ifelse(nchar(rest) >= 3 & !grepl(.PDF_WHOLE, rest), rest, NA_character_)
  member[grepl(.PDF_WHOLE, trimws(gsub(.PDF_NOT_MEMBER, " ", h, perl = TRUE)))] <- NA
  # A budget or a variance is a scenario of the whole, and no part of it.
  member[scenario != "actual"] <- NA

  ps <- start
  pe <- end
  y <- as.integer(format(end, "%Y"))
  has_year <- !is.na(year)
  shift <- ifelse(has_year, year - y, 0L)
  # A year of the report's own length, so many years before or after it.
  ps <- .pdf_years_later(start, shift)
  pe <- .pdf_years_later(end, shift)
  q <- regmatches(h, regexec(.PDF_QUARTER, h, perl = TRUE))
  q <- vapply(q, function(m) if (length(m)) as.integer(max(m[-1], na.rm = TRUE)) else NA_integer_, 1L)
  mon <- regmatches(h, regexpr(.PDF_MONTH_WORD, h))
  m <- rep(NA_integer_, n)
  m[grepl(.PDF_MONTH_WORD, h)] <- .PDF_MONTH_NAMES[substr(mon, 1, 3)]
  for (i in which(!is.na(q))) {
    ps[i] <- as.Date(.pdf_months_later(ps[i], 3L * (q[i] - 1L)), origin = "1970-01-01")
    pe[i] <- as.Date(.pdf_months_later(ps[i], 3L), origin = "1970-01-01") - 1
  }
  for (i in which(is.na(q) & !is.na(m))) {
    # The month of that name within the year.
    first <- as.Date(.pdf_months_later(rep(ps[i], 12), 0:11), origin = "1970-01-01")
    k <- which(as.integer(format(first, "%m")) == m[i])[1]
    ps[i] <- first[k]
    pe[i] <- as.Date(.pdf_months_later(first[k], 1L), origin = "1970-01-01") - 1
  }
  data.frame(scenario = scenario, member = member, basis = basis,
             period_start = ps, period_end = pe, stringsAsFactors = FALSE)
}

#' Printed accounts as tidy data: each fact once, and how sure it is
#'
#' Takes what [pdf_verify()] returned and makes data of it: one row
#' per fact, with what it is, for which period, and whether it is verified.
#' A figure printed in several places is one row, from the best of them, and
#' standing in two places verifies it.
#'
#' @section The columns of a report:
#' Each column is given its meaning by the words over it. `scenario` is
#' `"actual"`, `"budget"` (budget, forecast, prognose), `"variance"`
#' (afvigelse, ændring) or `"per cent"`. A column whose words are neither a
#' period nor a scenario is a part of the whole, such as a class of assets in
#' the fixed asset note or a reserve in the statement of changes in equity,
#' and its words are `member`; `NA` is the whole. `basis` is
#' `"consolidated"` where the column says koncern or group, and else
#' `"parent"`. The period is the report's, moved by the year over the column
#' (2022 beside 2023 is the year before), or the quarter or month it names,
#' as internal accounts often have.
#'
#' A balance is at a point in time, and `period_start` is then `NA`. A line
#' of a balance at the start of the period, as cash or equity "primo", is a
#' balance at the end of the period before: cash at 1 January 2023 is cash at
#' 31 December 2022, and so it stands with it.
#'
#' @section Each fact once:
#' A fact is a company, basis, scenario, period, statement, element and
#' member; a line with no element is known by its name within its note. Of
#' the places it is printed the one kept is, in this order: verified; in the
#' report for its own year rather than as last year's figure in the next;
#' in a statement rather than a note; on a page with its text rather than a
#' scanned one. `sources` counts the places.
#'
#' Places that give another amount are not always the same fact. A note that
#' tells a part of its line, as the depreciation on tangible assets under the
#' line for all, is a fact of its own, and so are two lines of one table that
#' are one element, as debt to banks over and under a year where the report
#' does not say which. Two places of one kind that disagree, as the report for
#' a year and the next one's figures for it, are one fact restated or misread
#' in one of them: `conflict` is `TRUE` where such a place is verified itself.
#' The figure kept is the report's own, as filed then.
#'
#' @section Verified:
#' `verified` is `TRUE` where the figure adds up with the others in its table
#' (`reconciled`), stands with the same amount in another place
#' (`confirmed`), or is the amount in the filing (`as_filed`), and the filing
#' does not give another. A figure in a report in thousands and the same in
#' kroner are one amount where they differ by the rounding.
#'
#' It vouches for the amount, not for the name: `element` is told by the
#' line's words (see [pdf_verify()]). Held against the filings of 341
#' public reports, 94 to 96 of 100 verified amounts in the statements are in
#' the filing for that company and date, the rest mostly subtotals the filing
#' does not tag, against 65 to 73 of those not verified; and 96 to 97 of 100
#' verified lines with an element the filing has are that element's amount.
#'
#' @param x What [pdf_verify()] returned.
#' @param scenario The scenarios to keep. By default all; per cent columns are
#'   no amounts and are left out unless asked for.
#' @param .places For use within the package: each place a fact stands, once
#'   in each report, with what is known of the fact, so that a report can be
#'   set out as it was printed.
#'
#' @return A tibble of class `cvrr_pdf_lines`, one row per fact: the key
#'   (`cvr`, `name`, `period_start`, `period_end`), `basis`, `scenario`,
#'   `statement` (`"income"`, `"assets"`, `"liabilities"`, `"cash flow"`,
#'   `"equity"`), `part` (`"statement"` or `"note"`), `level` (0 for the
#'   statement, 1 for a note to it, 2 for a note to a line of that note),
#'   `note`, `heading` (of the note), `explains` (the line of the statement or
#'   note a note belongs to), `line` (its place in its table), `role`
#'   (`"line"` or `"sum"`), `element`, `label`, `member`, `value`, and
#'   the trust: `verified`, `reconciled`, `confirmed`, `as_filed`, `corrected`,
#'   `ocr`, `sources`, `conflict`; then where it is from: `report_end` (the
#'   period end of the report it was read in), `page` and `file`.
#'
#' @seealso [pdf_panel()] for one row per company and year with named
#'   variables, as [xbrl_panel()] gives for the filings.
#' @examples
#' \dontrun{
#' a <- pdf_verify(pdf_text("internt"))
#' l <- pdf_lines(a)
#' # Staff costs, actual and budget, over the years
#' l[l$element %in% "EmployeeBenefitsExpense", c("period_end", "scenario", "value", "verified")]
#' # Only what is verified
#' l[l$verified, ]
#' }
#' @keywords internal
pdf_lines <- function(x, scenario = c("actual", "budget", "variance"), .places = FALSE) {
  need <- c("reports", "accounts")
  if (!is.list(x) || !all(need %in% names(x)))
    cli::cli_abort("{.arg x} must be what {.fn pdf_verify} returned.")
  scenario <- match.arg(scenario, c("actual", "budget", "variance", "per cent"), several.ok = TRUE)
  a <- as.data.frame(x$accounts)
  if (!nrow(a)) return(.pdf_lines_skeleton(.places))
  if (!"as_filed" %in% names(a)) a$as_filed <- NA
  if (!"element" %in% names(a)) a$element <- NA_character_

  # The meaning of every column. A column that follows from others by a sum or
  # a difference says more than its words: a difference of two is a variance.
  meaning <- .pdf_column_meaning(a$header, a$year, a$period_start, a$period_end)
  for (t in .pdf_column_tables(a)) for (tie in .pdf_column_ties(t)) {
    own <- t$idx[, tie$k]
    own <- own[!is.na(own)]
    if (tie$kind == "difference") meaning$scenario[own][meaning$scenario[own] == "actual"] <- "variance"
    if (tie$kind %in% c("per cent", "index")) meaning$scenario[own] <- "per cent"
    if (tie$kind == "sum") meaning$member[own] <- NA
  }
  # A statement with nothing over its two columns, as the liabilities on the
  # page after the assets: this year and the year before, as they stand.
  bare <- paste(a$id, a$file, a$page, a$statement)
  is_bare <- a$part == "statement" & ave(is.na(a$header) & is.na(a$year), bare, FUN = all) &
    ave(a$column, bare, FUN = function(z) length(unique(z))) == 2
  second <- is_bare & a$column == ave(a$column, bare, FUN = max)
  meaning$period_start[second] <- .pdf_years_later(meaning$period_start[second], -1L)
  meaning$period_end[second] <- .pdf_years_later(meaning$period_end[second], -1L)
  # Columns of one table that the words over them do not tell apart, as the
  # classes of a note with no heading over them, are told apart by their place.
  tab <- paste(a$id, a$file, a$page, a$statement, a$part, a$note, a$heading, a$explains)
  what_col <- paste(meaning$scenario, meaning$member, meaning$basis, meaning$period_start, meaning$period_end)
  cols <- unique(data.frame(tab = tab, column = a$column, what = what_col, stringsAsFactors = FALSE))
  # The first keeps its meaning: of group and parent each under its year,
  # with nothing over them to say which, the first is the one read before.
  cols <- cols[order(cols$tab, cols$column), ]
  twice <- cols[duplicated(cols[c("tab", "what")]), ]
  hit <- paste(tab, a$column) %in% paste(twice$tab, twice$column)
  meaning$member[hit] <- ifelse(is.na(a$header[hit]) | !nzchar(a$header[hit]),
                                paste("column", a$column[hit]), a$header[hit])
  meaning$basis <- .pdf_two_statements(a, meaning$basis)
  a$scenario <- meaning$scenario
  a$member <- meaning$member
  a$basis <- meaning$basis
  a$report_end <- a$period_end
  a$period_start <- meaning$period_start
  a$period_end <- meaning$period_end

  # A balance is at a point in time; one at the start is the end of the period
  # before.
  # A space that recognition put before a point: "31 . december".
  low <- gsub("\\s+([.,])", "\\1", tolower(a$label))
  # And a comma it read for the point after a day: "31, december".
  low <- gsub("(\\b\\d{1,2}),\\s*(jan|feb|mar|apr|maj|may|jun|jul|aug|sep|okt|oct|nov|dec)", "\\1. \\2", low)
  # The words, or the date in the line: "Egenkapital 01-01-2023", or the
  # first of May where the year starts then.
  on <- .pdf_label_date(low)
  dated_start <- !is.na(on) & !is.na(a$period_start) & (on == a$period_start | on == a$period_start - 1)
  dated_end <- !is.na(on) & on == a$period_end
  at_start <- (grepl(.PDF_AT_START, low) & !grepl(.PDF_AT_END, low) & !dated_end) | dated_start
  balance <- a$statement %in% c("assets", "liabilities") | at_start | grepl(.PDF_AT_END, low) | dated_end
  a$period_end[at_start] <- a$period_start[at_start] - 1
  a$period_start[balance] <- as.Date(NA)

  a <- a[a$scenario %in% scenario & !is.na(a$value) & !is.na(a$period_end), , drop = FALSE]
  if (!nrow(a)) return(.pdf_lines_skeleton(.places))

  # One fact: who, what, when. A line with no element is known by its name in
  # its own note.
  who <- ifelse(is.na(a$cvr), paste0("name:", a$name), a$cvr)
  what <- ifelse(is.na(a$element),
                 paste("label", a$part, a$note, a$heading, .pdf_label_key(a$label)),
                 paste("element", a$element))
  group <- ifelse(a$statement %in% c("assets", "liabilities"), "balance", a$statement)
  key <- paste(who, a$basis, a$scenario, a$period_start, a$period_end, group, what, a$member, sep = "\r")

  # A figure in thousands and one in kroner are one amount within the rounding.
  same <- function(v, u, w, uw) abs(v - w) <= pmax(1.01, ifelse(u > 1 | uw > 1, 0.501 * pmax(u, uw), 0))
  own_year <- a$period_end == a$report_end
  rank <- order(key, !a$reconciled %in% TRUE, !a$as_filed %in% TRUE, !own_year,
                a$part != "statement", a$level, a$ocr %in% TRUE, a$file, a$page, a$line)
  a <- a[rank, , drop = FALSE]
  key <- key[rank]
  # A note that gives another amount than its line is not the line told
  # again: the depreciation on tangible assets alone, under the line for all.
  # It is a fact of its own. Places of one kind that disagree, as the report
  # for the year and the next one's figures for last year, are one fact that
  # was restated or misread in one of them.
  b <- match(key, key)
  agree <- same(a$value, a$unit, a$value[b], a$unit[b])
  key <- ifelse(agree | a$part == a$part[b], key, paste(key, a$part, sep = "\r"))
  # Two lines of one table with one element, as depreciation on each kind of
  # asset, are two lines.
  b <- match(key, key)
  agree <- same(a$value, a$unit, a$value[b], a$unit[b])
  here <- a$file == a$file[b] & a$page == a$page[b] & a$column == a$column[b]
  key <- ifelse(agree | !here, key, paste(key, .pdf_label_key(a$label), a$line, sep = "\r"))
  b <- match(key, key)
  agree <- same(a$value, a$unit, a$value[b], a$unit[b])
  # Places, not the same place read twice.
  place <- paste(a$file, a$page, a$line)
  n_places <- tapply(place, key, function(p) length(unique(p)))
  n_agree <- tapply(place[agree], key[agree], function(p) length(unique(p)))
  against <- tapply(!agree & (a$reconciled %in% TRUE | a$as_filed %in% TRUE), key, any)
  # Each fact once; or, for setting out one report as it was printed, each
  # place, once in each report, with what is known of the fact.
  # In its report a line stands where the statement has it, before a note.
  if (.places) {
    o <- order(paste(key, a$id), a$part != "statement", a$level, a$line)
    first <- rep(FALSE, nrow(a))
    first[o[!duplicated(paste(key, a$id)[o])]] <- TRUE
  } else first <- !duplicated(key)
  ok_here <- agree[first]
  a <- a[first, , drop = FALSE]
  k <- key[first]
  a$sources <- as.integer(n_places[k])
  a$confirmed <- as.integer(n_agree[k]) > 1
  if (.places) a$confirmed <- a$confirmed & ok_here
  a$conflict <- unname(against[k])
  a$verified <- (a$reconciled %in% TRUE | a$confirmed | a$as_filed %in% TRUE) & !a$as_filed %in% FALSE

  out <- a[c("cvr", "name", "period_start", "period_end", "basis", "scenario", "statement",
             "part", "level", "note", "heading", "explains", "line", "role", "element", "label",
             "member", "value", "verified", "reconciled",
             "confirmed", "as_filed", "corrected", "ocr", "sources", "conflict", "report_end",
             "page", "file", if (.places) "id")]
  out <- out[order(out$cvr, out$name, out$basis, out$scenario, out$period_end,
                   match(out$statement, c("income", "assets", "liabilities", "cash flow", "equity")),
                   out$part != "statement", out$level, out$note, out$heading, out$line), , drop = FALSE]
  rownames(out) <- NULL
  out <- tibble::as_tibble(out)
  class(out) <- c("cvrr_pdf_lines", class(out))
  out
}

.pdf_lines_skeleton <- function(places = FALSE) {
  out <- tibble::tibble(cvr = character(), name = character(), period_start = as.Date(character()),
                        period_end = as.Date(character()), basis = character(), scenario = character(),
                        statement = character(), part = character(), level = integer(), note = character(),
                        heading = character(), explains = character(), line = integer(), role = character(),
                        element = character(), label = character(), member = character(),
                        value = numeric(), verified = logical(), reconciled = logical(),
                        confirmed = logical(), as_filed = logical(), corrected = logical(),
                        ocr = logical(), sources = integer(), conflict = logical(),
                        report_end = as.Date(character()), page = integer(), file = character())
  if (places) out$id <- integer()
  class(out) <- c("cvrr_pdf_lines", class(out))
  out
}

#' @export
print.cvrr_pdf_lines <- function(x, ...) {
  head <- sprintf("%s facts  \u00b7  %s verified  \u00b7  %s compan%s",
                  format(nrow(x), big.mark = ","), format(sum(x$verified), big.mark = ","),
                  length(unique(x$cvr)), if (length(unique(x$cvr)) == 1) "y" else "ies")
  cat(cli::rule(left = cli::style_bold("cvrr printed accounts"), right = head), "\n", sep = "")
  NextMethod()
}

#' Printed accounts as a panel: one row per company and year
#'
#' The same panel as [xbrl_panel()] gives for the filings, from printed
#' accounts: one row per company, period, basis and scenario, with the
#' statement figures as named variables (`revenue`, `gross_profit`,
#' `staff_costs`, `operating_profit`, `profit`, `assets`, `equity`, `cash`,
#' `bank_debt`, `cf_operating`, ...). The two can be bound together, so that a
#' company's internal accounts stand beside its filings and other companies'.
#'
#' Each variable is read from the elements [pdf_lines()] gives the lines, in
#' the order [xbrl_panel()] reads them, from the statement first and its
#' notes after. A variable no line is named as is `NA`. The signs are those of
#' [xbrl_panel()]: costs are positive amounts, and `tax`, `net_financials` and
#' `ebitda` are worked out as there.
#'
#' A report prints what a company has, so one with no long term debt prints
#' no line of it. Where the balance sheet adds up and one figure of an
#' identity is missing (assets as non-current and current assets; non-current
#' assets as intangible, tangible and financial; the total of liabilities as
#' equity, provisions, long term and short term debt), the others say what it
#' is: nought where the rest leaves nothing, or the rest where it stands
#' printed in the balance sheet as a line that was not named. `derived` names
#' the variables filled so, and they are not counted in `figures` or
#' `verified`. Held against 149 public reports, the 98 the filings could tell
#' were all right. The income statement is not filled: an item the panel has
#' no variable for would go into the remainder.
#'
#' A year read only as last year's figures in the next year's report is a row
#' too, with `comparative = TRUE`. Budget and variance are rows of their own,
#' by `scenario`.
#'
#' @section How far to trust a row:
#' `income_reconciled`, `balance_reconciled` and `cashflow_reconciled` say
#' whether every figure of that statement in the row is verified (see
#' [pdf_lines()]), and are `NA` where the row has none. `verified` counts the
#' variables that are, and `figures` those that are there.
#'
#' @inheritParams pdf_lines
#' @param basis `"parent"` (default), `"consolidated"`, or both.
#'
#' @return A tibble of class `cvrr_panel`, as [xbrl_panel()], with `scenario`,
#'   `comparative`, `verified`, `figures` and `source = "pdf"`.
#' @seealso [pdf_lines()] for every fact, [xbrl_panel()] for the filings.
#' @examples
#' \dontrun{
#' a <- pdf_verify(pdf_text("internt"), xbrl = read_reports("materiale/xbrl"))
#' p <- pdf_panel(a)
#' p[c("name", "period_end", "scenario", "revenue", "gross_profit", "profit", "equity")]
#'
#' # Beside the filings
#' both <- dplyr::bind_rows(pdf = p, xbrl = xbrl_panel(read_xbrl("materiale/xbrl")), .id = "from")
#' }
#' @keywords internal
pdf_panel <- function(x, basis = "parent", scenario = c("actual", "budget", "variance")) {
  basis <- match.arg(basis, c("parent", "consolidated"), several.ok = TRUE)
  scenario <- match.arg(scenario, c("actual", "budget", "variance"), several.ok = TRUE)
  l <- pdf_lines(x, scenario)
  l <- l[l$basis %in% basis & is.na(l$member), , drop = FALSE]
  st <- c(income = "income", balance = "balance", cashflow = "cash flow")
  l$group <- ifelse(l$statement %in% c("assets", "liabilities"), "balance", l$statement)
  # Each period once: a balance is at the end of it, a flow over it.
  ends <- unique(l[l$group %in% c("income", "cash flow") & !is.na(l$period_start) |
                     l$group == "balance", c("cvr", "name", "basis", "scenario", "period_end")])
  if (!nrow(ends)) return(.pdf_panel_skeleton())
  ends <- ends[!duplicated(ends[c("cvr", "name", "basis", "scenario", "period_end")]), , drop = FALSE]
  row <- paste(ends$cvr, ends$name, ends$basis, ends$scenario, ends$period_end, sep = "\r")
  lk <- paste(l$cvr, l$name, l$basis, l$scenario, l$period_end, sep = "\r")
  out <- data.frame(cvr = ends$cvr, name = ends$name, period_start = as.Date(NA),
                    period_end = ends$period_end, basis = ends$basis, scenario = ends$scenario,
                    stringsAsFactors = FALSE)
  # The start of the period, where a flow has one.
  flow <- l[!is.na(l$period_start), , drop = FALSE]
  fk <- paste(flow$cvr, flow$name, flow$basis, flow$scenario, flow$period_end, sep = "\r")
  out$period_start <- flow$period_start[match(row, fk)]

  verified <- figures <- integer(nrow(out))
  for (v in names(.PANEL_VARS)) {
    spec <- .PANEL_VARS[[v]]
    s <- st[[spec$st]]
    val <- rep(NA_real_, nrow(out))
    ok <- rep(NA, nrow(out))
    # From the statement first, its notes after; the first element wins.
    for (part in c("note", "statement")) for (e in rev(spec$el)) {
      m <- l[l$group == s & l$part == part & l$element %in% e &
               (s == "balance" | !is.na(l$period_start)), , drop = FALSE]
      if (!nrow(m)) next
      mk <- paste(m$cvr, m$name, m$basis, m$scenario, m$period_end, sep = "\r")
      hit <- match(row, mk)
      val[!is.na(hit)] <- m$value[hit[!is.na(hit)]]
      ok[!is.na(hit)] <- m$verified[hit[!is.na(hit)]]
    }
    if (isTRUE(spec$cost)) val <- abs(val)
    out[[v]] <- val
    figures <- figures + !is.na(val)
    verified <- verified + (ok %in% TRUE & !is.na(val))
  }
  out$tax <- ifelse(!is.na(out$profit_before_tax) & !is.na(out$profit),
                    out$profit_before_tax - out$profit, out$tax_reported)
  out$net_financials <- out$profit_before_tax - out$operating_profit
  out$ebitda <- out$operating_profit + ifelse(is.na(out$depreciation), 0, out$depreciation)
  out$ebitda[is.na(out$operating_profit)] <- NA
  out$tax_reported <- NULL

  # How far to trust it: all of a statement's figures in the row verified?
  trust <- function(g) {
    d <- l[l$group == g & (g == "balance" | !is.na(l$period_start)), , drop = FALSE]
    dk <- paste(d$cvr, d$name, d$basis, d$scenario, d$period_end, sep = "\r")
    r <- tapply(d$verified, dk, all)
    unname(r[row])
  }
  out$income_reconciled <- trust("income")
  out$balance_reconciled <- trust("balance")
  out$cashflow_reconciled <- trust("cash flow")
  # What the balance sheet leaves no room for, and what it prints unnamed.
  bal <- l[l$group == "balance", , drop = FALSE]
  out <- .pdf_panel_fill(out, split(bal$value, factor(paste(bal$cvr, bal$name, bal$basis, bal$scenario,
                                                              bal$period_end, sep = "\r"), levels = row)))
  out$verified <- verified
  out$figures <- figures
  # Read only as last year's figures in the next report.
  own <- unique(paste(l$cvr, l$name, l$basis, l$scenario, l$report_end, sep = "\r"))
  out$comparative <- !row %in% own
  files <- tapply(l$file, lk, function(f) paste(unique(basename(f)), collapse = "; "))
  out$source <- "pdf"
  out$file <- unname(files[row])
  out <- .key_first(tibble::as_tibble(out))
  out <- out[order(out$cvr, out$name, out$period_end, out$basis, out$scenario), , drop = FALSE]
  attr(out, "variables") <- .PANEL_VARS
  class(out) <- c("cvrr_panel", class(out))
  out
}

.pdf_panel_skeleton <- function() {
  out <- .panel_skeleton()
  out$file <- NULL
  out$derived <- character()
  out$name <- character()
  out$scenario <- character()
  out <- tibble::as_tibble(.key_first(out))
  class(out) <- c("cvrr_panel", class(out))
  out
}

# Figures of the balance sheet that follow from the others
#
# A report prints what a company has. One with no long term debt prints no
# line of it, and the panel has the variable as missing, as it would have one
# that was not read. The balance sheet tells the two apart: where it adds up
# and one figure of an identity is missing, the others say what it is.
#
# Only what cannot be wrong is filled in, and so only the balance sheet. Held
# against the filings of 149 public reports read in 2026 (pdf_panel() beside
# xbrl_panel()):
#
# * a remainder within the rounding is nought: the item is not there. 86 such,
#   and the 83 the filing has are all right; long term debt alone was missing
#   from 66 rows before, and 58 of those were nought in the filing.
# * a remainder that is more is filled in only where it stands printed in the
#   year's balance sheet: a line that is there and was not named, as
#   "Hens\u00e6ttelser" with no element. 15 such, all of them right.
#
# Where a report was read in thousands it is not in, a filled figure is right
# in the report's own unit and as wrong as the rest; "unit" in pdf_review()
# names those reports. After filling, long term debt is missing from 38 rows,
# intangible assets from 12 (43 before): where two figures are missing, or the
# balance sheet does not add up, nothing can be told.
# * the income statement is not filled. Its identities hold only for the lines
#   the panel names, and an item it has no variable for went into the
#   remainder: operating profit and finance expenses came out wrong in 2 of 3.
#
# A remainder below nought means the identity lacks a term (subordinated loan
# capital, minority interests) and nothing is filled. Each row says what was
# filled in `derived`, and a filled figure is never counted as read.
.PDF_FILL <- list(
  c("assets", "noncurrent_assets", "current_assets"),
  c("noncurrent_assets", "intangible_assets", "tangible_assets", "financial_assets"),
  c("assets", "equity", "provisions", "longterm_debt", "shortterm_debt"))

.pdf_panel_fill <- function(out, printed) {
  derived <- vector("list", nrow(out))
  ok <- out$balance_reconciled %in% TRUE
  # Twice: a figure filled by one identity may leave one missing in the next.
  for (pass in 1:2) for (vars in .PDF_FILL) {
    if (!all(vars %in% names(out))) next
    M <- as.matrix(as.data.frame(out)[vars])
    miss <- is.na(M)
    for (i in which(ok & rowSums(miss) == 1)) {
      j <- which(miss[i, ])
      v <- if (j == 1) sum(M[i, -1]) else M[i, 1] - sum(M[i, -c(1, j)])
      known <- M[i, -j]
      # Each printed amount is rounded to the krone, or to the thousand.
      room <- if (all(known %% 1000 == 0)) 500 * length(vars) + 1 else 0.5 * length(vars) + 1
      if (abs(v) <= room) v <- 0 else {
        if (v < 0) next
        seen <- printed[[i]]
        if (!any(abs(abs(seen) - v) <= room, na.rm = TRUE)) next
        v <- seen[which.min(abs(abs(seen) - v))]
        v <- abs(v)
      }
      out[[vars[j]]][i] <- v
      derived[[i]] <- c(derived[[i]], vars[j])
    }
  }
  out$derived <- vapply(derived, function(d) if (length(d)) paste(d, collapse = "; ") else NA_character_, "")
  out
}

