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
# Not "Udviklingsprojekter" or "Reserve for udviklingsomkostninger", which are
# parts of the whole, nor the temporary differences of a deferred tax note.
.PDF_VARIANCE <- paste0("afvig|varians|variance|\u00e6ndring|\\bchange|udvikling\\b|\\+ ?/ ?-|\u0394|",
                        "(?<!midlertidig )(?<!midlertidige )(?<!temporary )(difference|forskel)")
.PDF_BUDGET <- "budget|forecast|prognose|estimat|\\bplan\\b|forvent|expected"
.PDF_GROUP <- "koncern|group|consolidated"
# In a report in two languages, in both: "I alt Total".
.PDF_WHOLE <- "^\\W*((i ?alt|total|sum|ialt)\\b\\W*)+$"
.PDF_WHOLE_EQUITY <- "^\\W*((i ?alt|ialt|total|sum|egenkapital|equity)\\b\\W*)+$"
# Words over a column that say nothing of what it is: the unit, the year, and
# whose it is.
.PDF_NOT_MEMBER <- paste0(
  "\\b(t\\.? ?kr|tkr|tdkk|t\\.? ?dkk|kr|dkk|eur|mio|mia|1\\.000|1 000|tusinde|",
  "koncern(en)?|moder(selskab(et)?)?|group|parent|note|realiseret|faktisk|actual|",
  "regnskab|\u00e5r|year|20[0-9]{2}(/[0-9]{2,4})?|[0-9]{1,2}[./-][0-9]{1,2}[./-]?[0-9]{0,4}|",
  "([0-9]+ ?)?(mdr|m\u00e5neder|m\u00e5neders|months?|mths|uger|weeks))\\b")
.PDF_QUARTER <- "(?:^|\\W)(?:([1-4])\\.? ?(?:kvt|kvartal|quarter|qtr)|q([1-4]))(?:\\W|$)"

# The parent and the group each with an income statement and a balance sheet,
# and nothing over them to say which is which. The parent owns the companies
# it has shares in, and the group has them line by line: so the statement with
# shares in subsidiaries, or the income from them, is the parent's.
.PDF_SUBSIDIARIES <- paste0("kapitalandele i (tilknyttede|datter)|(investments?|shares?|income) (in|from) ",
                            "(investments? in )?(subsidiar|group (enterprise|undertaking|compan))")
.pdf_two_statements <- function(a, basis) {
  st <- a$part %in% "statement" & a$statement %in% c("income", "assets", "liabilities") & basis == "parent"
  if (!any(st)) return(.pdf_whose(a, basis))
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
  .pdf_whose(a, basis)
}

# Whose the cash flow, the changes in equity and the notes are, in a report
# with the accounts of both and no word over the columns to say so. What they
# end in is an amount of one of the two balance sheets: the cash, the equity,
# the line a note explains. In all of the 10 public reports with both (2026)
# the one cash flow ended in the group's cash, and it had been read as the
# parent's; of their statements of changes in equity one was the parent's.
#
# The equity of the parent is also a column of the group's statement, on the
# way to the total with the minority: with both amounts in it, it is the
# group's. A cash flow that ends in neither is the group's, for the parent may
# leave its own out where the group has one (section 86(4) of the act).
.pdf_whose <- function(a, basis) {
  st <- a$part %in% "statement"
  main <- st & a$statement %in% c("income", "assets", "liabilities")
  both <- unique(a$id[main & basis == "consolidated"])
  if (!length(both)) return(basis)
  over <- tolower(ifelse(is.na(a$header), "", a$header))
  said <- ifelse(grepl(.PDF_GROUP, over), "consolidated", ifelse(grepl("moder|parent", over), "parent", NA))
  low <- tolower(a$label)
  of <- c("consolidated", "parent")
  now <- function(i) {
    y <- a$year[i]
    i[if (all(is.na(y))) a$column[i] == min(a$column[i]) else y %in% max(y, na.rm = TRUE)]
  }
  # Is an amount of i one of j, within the rounding of either?
  meet <- function(i, j) {
    i <- i[!is.na(a$value[i]) & a$value[i] != 0]
    j <- j[!is.na(a$value[j]) & a$value[j] != 0]
    any(outer(i, j, function(p, q) abs(abs(a$value[p]) - abs(a$value[q])) <= ifelse(a$unit[p] == 1000 | a$unit[q] == 1000, 501, 1.01)))
  }
  # The one of the two whose lines `held` the amounts of i are in, or NA.
  hits <- function(i, held) {
    hit <- vapply(held, function(j) length(i) > 0 && length(j) > 0 && meet(i, j), NA)
    if (sum(hit) == 1L) of[hit] else NA_character_
  }
  for (id in both) {
    mine <- which(a$id == id)
    sheet <- mine[main[mine]]
    this <- lapply(of, function(b) unlist(lapply(split(sheet[basis[sheet] == b], a$statement[sheet[basis[sheet] == b]]), now)))
    sets <- unique(basis[sheet[order(a$page[sheet], a$column[sheet])]])
    end_in <- list(
      `cash flow` = lapply(this, function(j) j[a$statement[j] == "assets" & .says("likvid|cash|kasse|bank", low[j])]),
      equity = lapply(this, function(j) j[a$statement[j] == "liabilities" & (a$element[j] %in% "Equity" | .says(.PDF_TIE$equity, low[j]))]))
    for (kind in names(end_in)) {
      g <- mine[a$statement[mine] == kind]
      tab <- g[st[g]]
      held <- end_in[[kind]]
      if (length(tab)) {
        tab <- split(tab, cumsum(.pdf_new_table(a$line[tab])))
        whose <- vapply(tab, function(i) {
          word <- unique(said[i][!is.na(said[i])])
          if (length(word) == 2L) return("")
          if (length(word) == 1L) return(word)
          end <- i[a$line[i] == max(a$line[i])]
          if (kind == "cash flow") return(hits(now(end), held))
          b <- hits(end, held)
          if (is.na(b) && meet(end, held[[1]]) && !meet(held[[1]], held[[2]])) b <- "consolidated"
          b
        }, "")
        # What the amounts do not tell, the order of the two sets does.
        for (k in which(is.na(whose))) {
          left <- setdiff(sets, whose)
          whose[k] <- if (kind == "cash flow" && length(tab) == 1L) "consolidated" else if (length(left)) left[1] else sets[1]
        }
        for (k in which(nzchar(whose))) basis[tab[[k]]] <- whose[k]
      }
      # The notes to it are to the same one.
      b <- unique(basis[unlist(tab)])
      if (length(b) == 1L) basis[g[!st[g] & is.na(said[g])]] <- b
    }
    # A note to a line that is another amount in each of the two.
    g <- mine[!st[mine] & a$statement[mine] %in% c("income", "assets", "liabilities") & !is.na(a$explains[mine])]
    for (i in split(g, .group_id(a[g, c("file", "page", "statement", "heading", "note", "explains")]))) {
      if (any(!is.na(said[i]))) next
      lines <- .pdf_explained(a$explains[i[1]])
      b <- hits(now(i), lapply(this, function(j) j[a$statement[j] == a$statement[i[1]] & a$label[j] %in% lines]))
      if (!is.na(b)) basis[i] <- b
    }
  }
  basis
}

# The meaning of each column of a report, as columns: scenario, member, basis,
# and the period it is for. `start` and `end` are the report's period.
.pdf_column_meaning <- function(header, year, start, end) {
  n <- length(header)
  # A column has a figure on every line, and its heading is read once.
  id <- paste(header, year, start, end, sep = "\r")
  if (anyDuplicated(id)) {
    k <- which(!duplicated(id))
    out <- .pdf_column_meaning(header[k], year[k], start[k], end[k])[match(id, id[k]), , drop = FALSE]
    rownames(out) <- NULL
    return(out)
  }
  h <- tolower(ifelse(is.na(header), "", header))
  # A report whose period was not found is the calendar year over its column.
  y0 <- suppressWarnings(as.integer(year))
  end <- as.Date(ifelse(is.na(end) & !is.na(y0), as.Date(paste0(y0, "-12-31")), end), origin = "1970-01-01")
  start <- as.Date(ifelse(is.na(start), end - 364, start), origin = "1970-01-01")
  scenario <- ifelse(grepl(.PDF_PER_CENT, h), "per cent",
              ifelse(grepl(.PDF_VARIANCE, h, perl = TRUE), "variance",
              ifelse(grepl(.PDF_BUDGET, h), "budget", "actual")))
  basis <- ifelse(grepl(.PDF_GROUP, h), "consolidated", "parent")
  # A part of the whole, as a reserve or a class of assets, has words left
  # when the unit, the year and the period are taken off.
  rest <- gsub(.PDF_NOT_MEMBER, " ", h, perl = TRUE)
  rest <- gsub(.PDF_QUARTER, " ", rest, perl = TRUE)
  rest <- gsub(.PDF_MONTH_WORD, " ", rest)
  rest <- gsub(paste(.PDF_PER_CENT, .PDF_VARIANCE, .PDF_BUDGET, sep = "|"), " ", rest, perl = TRUE)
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
#' `"consolidated"` where the column says koncern or group, or where a report
#' has two income statements or balance sheets and only the other one has
#' shares in subsidiaries, and else `"parent"`. The period is the report's,
#' moved by the year over the column (2022 beside 2023 is the year before), or
#' the quarter or month it names, as internal accounts often have.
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
  scenario <- .one_of(scenario, c("actual", "budget", "variance", "per cent"),
                      several = TRUE, arg = "scenario")
  .pdf_facts_once(.pdf_facts(x, scenario), .places)
}

# Every figure with its meaning, and the fact each is: figures that are one
# fact have the same `key`, and the best place of it stands first. NULL where
# there are none.
.pdf_facts <- function(x, scenario) {
  a <- as.data.frame(x$accounts)
  if (!nrow(a)) return(NULL)
  if (!"as_filed" %in% names(a)) a$as_filed <- NA
  if (!"element" %in% names(a)) a$element <- NA_character_
  if (!"under" %in% names(a)) a$under <- rep(NA_character_, nrow(a))

  # The meaning of every column. A column that follows from others by a sum or
  # a difference says more than its words: a difference of two is a variance.
  meaning <- .pdf_column_meaning(a$header, a$year, a$period_start, a$period_end)
  for (t in .pdf_column_tables(a)) {
    # The changes in equity have the reserves over the columns, and no variance.
    if (t$equity) next
    for (tie in .pdf_column_ties(t)) {
      own <- t$idx[, tie$k]
      own <- own[!is.na(own)]
      if (tie$kind == "difference") meaning$scenario[own][meaning$scenario[own] == "actual"] <- "variance"
      if (tie$kind %in% c("per cent", "index")) meaning$scenario[own] <- "per cent"
      if (tie$kind == "sum") meaning$member[own] <- NA
    }
  }
  whole <- .pdf_equity_whole(a)
  meaning$member[whole %in% TRUE] <- NA
  part <- which(whole %in% FALSE & is.na(meaning$member))
  own <- .pdf_over_words(a$header[part])
  meaning$member[part] <- ifelse(grepl("[[:alpha:]]{2}", own), own, paste("column", a$column[part]))
  # A statement with nothing over its two columns, as the liabilities on the
  # page after the assets: this year and the year before, as they stand.
  bare <- .group_id(a[c("id", "file", "page", "statement")])
  headed <- tabulate(bare[!is.na(a$header) | !is.na(a$year)], max(bare)) > 0
  o <- order(a$column)
  o <- o[!duplicated(.group_id(list(bare[o], a$column[o])))]
  columns <- tabulate(bare[o], max(bare))
  widest <- integer(max(bare))
  widest[bare[o]] <- a$column[o]
  second <- a$part == "statement" & !headed[bare] & columns[bare] == 2 & a$column == widest[bare]
  meaning$period_start[second] <- .pdf_years_later(meaning$period_start[second], -1L)
  meaning$period_end[second] <- .pdf_years_later(meaning$period_end[second], -1L)
  # Columns of one table that the words over them do not tell apart, as the
  # classes of a note with no heading over them, are told apart by their place.
  tab <- .group_id(a[c("id", "file", "page", "statement", "part", "note", "heading", "explains")])
  says <- .group_id(meaning[c("scenario", "member", "basis", "period_start", "period_end")])
  column <- .group_id(list(tab, a$column))
  # The first keeps its meaning: of group and parent each under its year,
  # with nothing over them to say which, the first is the one read before.
  o <- which(!duplicated(.group_id(list(column, says))))
  o <- o[order(tab[o], a$column[o])]
  hit <- column %in% column[o[duplicated(.group_id(list(tab[o], says[o])))]]
  meaning$member[hit] <- ifelse(is.na(a$header[hit]) | !nzchar(a$header[hit]),
                                paste("column", a$column[hit]), a$header[hit])
  # What was read before the accounts said whose each figure is does not.
  meaning$basis <- if (is.null(a$basis)) .pdf_two_statements(a, meaning$basis) else a$basis
  a$scenario <- meaning$scenario
  a$member <- meaning$member
  a$basis <- meaning$basis
  a$report_end <- a$period_end
  a$period_start <- meaning$period_start
  a$period_end <- meaning$period_end

  # A balance is at a point in time; one at the start is the end of the period
  # before.
  names <- unique(a$label)
  # A space that recognition put before a point: "31 . december".
  low <- gsub("\\s+([.,])", "\\1", tolower(names))
  # And a comma it read for the point after a day: "31, december".
  low <- gsub("(\\b\\d{1,2}),\\s*(jan|feb|mar|apr|maj|may|jun|jul|aug|sep|okt|oct|nov|dec)", "\\1. \\2", low)
  at <- .pdf_balance_at(low[match(a$label, names)], a$period_start, a$period_end)
  at_start <- at == "start"
  balance <- a$statement %in% c("assets", "liabilities") | nzchar(at)
  years <- .pdf_equity_years(a, at)
  a$period_end[at_start] <- a$period_start[at_start] - 1
  a$period_start[balance] <- as.Date(NA)
  a$period_start[years$row] <- years$period_start
  a$period_end[years$row] <- years$period_end

  a <- a[a$scenario %in% scenario & !is.na(a$value) & !is.na(a$period_end), , drop = FALSE]
  if (!nrow(a)) return(NULL)

  # One fact: who, what, when. A line with no element is known by its name in
  # its own note. A key is a number for each fact.
  who <- ifelse(is.na(a$cvr), paste0("name:", a$name), a$cvr)
  names <- unique(a$label)
  name <- .pdf_label_key(names)[match(a$label, names)]
  own <- function(v) ifelse(is.na(a$element), v, "")
  group <- ifelse(a$statement %in% c("assets", "liabilities"), "balance", a$statement)
  key <- .group_id(list(who, a$basis, a$scenario, a$period_start, a$period_end, group, a$element,
                        own(name), own(a$part), own(a$note), own(a$heading), a$member))

  # A figure in thousands and one in kroner are one amount within the rounding.
  same <- function(v, u, w, uw) abs(v - w) <= pmax(1.01, ifelse(u > 1 | uw > 1, 0.501 * pmax(u, uw), 0))
  own_year <- a$period_end == a$report_end
  rank <- order(key, !a$reconciled %in% TRUE, !a$as_filed %in% TRUE, !own_year,
                a$part != "statement", a$level, a$ocr %in% TRUE, a$file, a$page, a$line, method = "radix")
  a <- a[rank, , drop = FALSE]
  key <- key[rank]
  name <- name[rank]
  # A note that gives another amount than its line is not the line told
  # again: the depreciation on tangible assets alone, under the line for all.
  # It is a fact of its own. Places of one kind that disagree, as the report
  # for the year and the next one's figures for last year, are one fact that
  # was restated or misread in one of them.
  b <- match(key, key)
  agree <- same(a$value, a$unit, a$value[b], a$unit[b])
  key <- .group_id(list(key, ifelse(agree | a$part == a$part[b], "", a$part)))
  # Two lines of one table with one element, as depreciation on each kind of
  # asset, are two lines.
  b <- match(key, key)
  agree <- same(a$value, a$unit, a$value[b], a$unit[b])
  two <- !agree & a$file == a$file[b] & a$page == a$page[b] & a$column == a$column[b]
  key <- .group_id(list(key, ifelse(two, name, ""), ifelse(two, a$line, 0L)))
  b <- match(key, key)
  agree <- same(a$value, a$unit, a$value[b], a$unit[b])
  # Places, not the same place read twice.
  place <- .group_id(list(key, a$file, a$page, a$line))
  count <- function(i) tabulate(key[i][!duplicated(place[i])], max(key))
  list(a = a, key = key, agree = agree, n_places = count(seq_along(key)), n_agree = count(which(agree)),
       against = tabulate(key[!agree & (a$reconciled %in% TRUE | a$as_filed %in% TRUE)], max(key)) > 0)
}

# Which column of the changes in equity is the whole, TRUE, and which are parts
# of it, FALSE; NA in a table with none that is seen to be. It is the others
# together, on every line, wherever it stands and whatever is over it: the unit
# alone may be all that was read over the capital, and "I alt" is the owners'
# share where a column for the minority and one for all follow it. In 186 of
# 192 public ones (2026) the last column is told in this way. Else the words tell.
.pdf_over_words <- function(header) {
  low <- tolower(ifelse(is.na(header), "", header))
  gsub(" +", " ", trimws(gsub(.PDF_NOT_MEMBER, " ", low, perl = TRUE)))
}
.pdf_equity_whole <- function(a) {
  out <- rep(NA, nrow(a))
  k <- which(a$statement %in% "equity" & !is.na(a$value))
  for (g in split(k, .group_id(a[k, c("id", "file", "page", "part", "heading", "explains")]))) {
    co <- sort(unique(a$column[g]))
    n <- length(co)
    if (n < 2L) next
    ln <- unique(a$line[g])
    at <- cbind(match(a$line[g], ln), match(a$column[g], co))
    V <- matrix(0, length(ln), n)
    V[at] <- a$value[g]
    unit <- max(a$unit[g])
    whole <- 0L
    # The columns not yet taken into a sum: a sum stands in their place.
    parts <- 1L
    for (j in seq_len(n)[-1L]) {
      S <- V[, parts, drop = FALSE]
      live <- V[, j] != 0 | rowSums(S != 0) > 0
      holds <- abs(rowSums(S) - V[, j]) <= unit * max(1.01, 0.5 * length(parts) + 0.01)
      if (length(parts) > 1L && sum(live) >= 2L && mean(holds[live]) >= 0.75 &&
          any(holds & rowSums(S != 0) > 1L)) {
        parts <- j
        whole <- j
      } else parts <- c(parts, j)
    }
    if (!whole) {
      said <- which(grepl(.PDF_WHOLE_EQUITY, .pdf_over_words(a$header[g][match(seq_len(n), at[, 2L])])))
      if (!length(said)) next
      whole <- max(said)
    }
    out[g] <- at[, 2L] == whole
  }
  out
}

# A statement of changes in equity may run over two years or three, one below
# the other: the equity at the start of last year, what moved it, the equity in
# between, what moved it this year, and the end. In 44 of 192 public ones (2026)
# it does, and in 28 of those the last line has no name. So the years are
# counted from the end: each equity above it is a year before the one below,
# and what stands between two of them moved in the year between.
#
# Or last year has a table of its own below this year's: that ends in what this
# year began with, so it was read as a note to that line. It is counted from
# there: 7 public reports (2026) have one.
#
# `at` is what .pdf_balance_at() says of each row. An equity at the start of
# this year may stand twice, as reported and as put right: what is between them
# is no year. Returns the rows of such statements with the period of each.
.pdf_equity_years <- function(a, at) {
  none <- list(row = integer(), period_start = as.Date(character()), period_end = as.Date(character()))
  equity <- a$statement %in% "equity" & !is.na(a$period_start) & !is.na(a$period_end)
  k <- which(equity & a$part %in% "statement")
  if (!length(k)) return(none)
  line <- function(i, label) paste(a$id[i], a$file[i], label[i], sep = "\r")
  notes <- which(equity & a$part %in% "note")
  notes <- notes[line(notes, a$explains) %in% line(k[at[k] == "start"], a$label)]
  k <- c(k, notes)
  older <- a$part[k] %in% "note"
  who <- .group_id(list(a$id[k], a$file[k], ifelse(older, paste(a$page[k], a$heading[k], a$explains[k]), "")))
  back <- rep(NA_integer_, length(k))
  still <- rep(FALSE, length(k))
  for (g in split(seq_along(k), paste(who, stats::ave(a$line[k], who, FUN = function(l) cumsum(.pdf_new_table(l)))))) {
    ln <- unique(a$line[k[g]])
    i <- k[g][match(ln, a$line[k[g]])]
    n <- length(ln)
    low <- tolower(a$label[i])
    equity <- a$element[i] %in% "Equity"
    # The equity at a date: said so, a sum with no name, or the first line.
    whole <- nzchar(at[i]) | (equity & (a$role[i] %in% "sum" | seq_len(n) == 1L)) |
      grepl("^\\W*(korrigeret )?(egenkapital|equity|saldo|balance)\\b.*[0-9]", low)
    last <- older[g[1L]]
    if (!whole[n] || (last && !whole[1L])) next
    below <- if (last || at[i[n]] == "start") 1L else 0L
    years <- rep(below, n)
    for (j in rev(seq_len(n - 1L))) {
      if (!whole[j]) years[j] <- below else {
        below <- if (at[i[j]] == "start") 1L else below + 1L
        years[j] <- below
      }
    }
    # What puts the start of the year right is no movement of the year before.
    first <- which(at[i] == "start")
    if (length(first)) {
      between <- !whole & seq_len(n) > min(first) & seq_len(n) < max(first)
      years[between] <- 0L
    }
    m <- match(a$line[k[g]], ln)
    back[g] <- years[m]
    still[g] <- whole[m]
  }
  on <- which(!is.na(back))
  if (!length(on)) return(none)
  row <- k[on]
  back <- back[on]
  still <- still[on]
  start <- as.Date(a$period_start[row])
  end <- as.Date(a$period_end[row])
  before <- .pdf_years_later(start - 1, 1L - back)
  list(row = row,
       period_start = as.Date(ifelse(still, NA, .pdf_years_later(start, -back)), origin = "1970-01-01"),
       period_end = as.Date(ifelse(still, ifelse(back == 0L, end, before), .pdf_years_later(end, -back)), origin = "1970-01-01"))
}

# Each fact of .pdf_facts() once; or, for setting out one report as it was
# printed, each place, once in each report, with what is known of the fact.
.pdf_facts_once <- function(f, .places = FALSE) {
  if (is.null(f)) return(.pdf_lines_skeleton(.places))
  a <- f$a
  key <- f$key
  agree <- f$agree
  # In its report a line stands where the statement has it, before a note.
  if (.places) {
    in_report <- .group_id(list(key, a$id))
    o <- order(in_report, a$part != "statement", a$level, a$line)
    first <- rep(FALSE, nrow(a))
    first[o[!duplicated(in_report[o])]] <- TRUE
  } else first <- !duplicated(key)
  ok_here <- agree[first]
  a <- a[first, , drop = FALSE]
  k <- key[first]
  a$sources <- f$n_places[k]
  a$confirmed <- f$n_agree[k] > 1
  if (.places) a$confirmed <- a$confirmed & ok_here
  a$conflict <- f$against[k]
  a$verified <- (a$reconciled %in% TRUE | a$confirmed | a$as_filed %in% TRUE) & !a$as_filed %in% FALSE

  out <- a[c("cvr", "name", "period_start", "period_end", "basis", "scenario", "statement",
             "part", "level", "note", "heading", "explains", "line", "role", "element", "label",
             "member", "value", "verified", "reconciled",
             "confirmed", "as_filed", "corrected", "ocr", "sources", "conflict", "report_end",
             "page", "file", if (.places) c("id", "under"))]
  out <- out[order(out$cvr, out$name, out$basis, out$scenario, out$period_end,
                   match(out$statement, c("income", "assets", "liabilities", "cash flow", "equity")),
                   out$part != "statement", out$level, out$note, out$heading, out$line, method = "radix"), , drop = FALSE]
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
  if (places) {
    out$id <- integer()
    out$under <- character()
  }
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
#' [xbrl_panel()]: costs are positive amounts, and below nought where the
#' statement adds them, as a gain on a sale printed with the depreciation;
#' `tax`, `net_financials` and `ebitda` are worked out as there.
#'
#' A report prints what a company has, so one with no long term debt prints
#' no line of it. Where the balance sheet adds up and one figure of an
#' identity is missing (assets as non-current and current assets; non-current
#' assets as intangible, tangible and financial; the total of liabilities as
#' equity, provisions, long term and short term debt), the others say what it
#' is: nought where the rest leaves nothing, or the rest where it stands
#' printed in the balance sheet as a line that was not named.
#'
#' And a report may print the parts of a line and not the line, as wages and
#' pensions with no staff costs, or go from the external expenses to the staff
#' costs with no gross profit between. Where the details of the income
#' statement come to the result and each has its place in the standard levels
#' (see [pdf_extract()]), such a variable is the sum of its level, and a result
#' is what the groups down to it come to. A gross profit the report does print
#' is left as the report has it, though it may be without the other operating
#' income: `level_1` in [pdf_extract()] is the one that is the same for all.
#'
#' `derived` names the variables filled in these two ways, and they are not
#' counted in `figures` or `verified`. Over 330 public reports read in 2026 it
#' was 351 figures of the balance sheet, of which the filings had 298 and 297
#' were the same, and 99 of the income statement, of which the filings had 50
#' and 45 were the same.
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
#' @param .facts For use within the package: the facts of `x` for these
#'   scenarios, where the caller has them already.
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
pdf_panel <- function(x, basis = "parent", scenario = c("actual", "budget", "variance"), .facts = NULL) {
  basis <- .one_of(basis, c("parent", "consolidated"), several = TRUE, arg = "basis")
  scenario <- .one_of(scenario, c("actual", "budget", "variance"),
                      several = TRUE, arg = "scenario")
  if (!is.list(x) || !all(c("reports", "accounts") %in% names(x)))
    cli::cli_abort("{.arg x} must be what {.fn pdf_verify} returned.")
  facts <- if (is.null(.facts)) .pdf_facts(x, scenario) else .facts
  l <- .pdf_facts_once(facts)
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
  held <- list()
  for (v in names(.PANEL_VARS)) {
    spec <- .PANEL_VARS[[v]]
    s <- st[[spec$st]]
    val <- rep(NA_real_, nrow(out))
    ok <- rep(NA, nrow(out))
    added <- rep(FALSE, nrow(out))
    # From the statement first, its notes after; the first element wins.
    for (part in c("note", "statement")) for (e in rev(spec$el)) {
      m <- l[l$group == s & l$part == part & l$element %in% e &
               (s == "balance" | !is.na(l$period_start)), , drop = FALSE]
      if (!nrow(m)) next
      mk <- paste(m$cvr, m$name, m$basis, m$scenario, m$period_end, sep = "\r")
      hit <- match(row, mk)
      val[!is.na(hit)] <- m$value[hit[!is.na(hit)]]
      ok[!is.na(hit)] <- m$verified[hit[!is.na(hit)]]
      # In a statement that adds up a cost is below nought. One above it is
      # an income, as in .cost_amounts(). A note has the sign of its line.
      added[!is.na(hit)] <- (part == "statement" & m$reconciled %in% TRUE & m$value > 0)[hit[!is.na(hit)]]
    }
    if (isTRUE(spec$cost)) val <- ifelse(added, -1, 1) * abs(val)
    out[[v]] <- val
    figures <- figures + !is.na(val)
    verified <- verified + (ok %in% TRUE & !is.na(val))
    held[[v]] <- ifelse(is.na(val), NA, ok %in% TRUE)
  }
  # What the income statement prints only the parts of.
  derived <- vector("list", nrow(out))
  if (!is.null(x$checks)) {
    places <- .pdf_facts_once(facts, .places = TRUE)
    for (sc in intersect(scenario, unique(out$scenario))) {
      d <- .pdf_detail_of(x, places[places$scenario == sc, , drop = FALSE], "income", comparative = TRUE)
      p <- .pdf_panel_parts(out, d)
      for (v in names(p)) {
        out[[v]][p[[v]]$row] <- p[[v]]$value
        # Of the figures it is the sum of, and so as sure as they are.
        held[[v]][p[[v]]$row] <- p[[v]]$verified
        for (i in p[[v]]$row) derived[[i]] <- c(derived[[i]], v)
      }
    }
  }
  out$tax <- ifelse(!is.na(out$profit_before_tax) & !is.na(out$profit),
                    out$profit_before_tax - out$profit, out$tax_reported)
  out$net_financials <- out$profit_before_tax - out$operating_profit
  out$ebitda <- out$operating_profit + ifelse(is.na(out$depreciation), 0, out$depreciation)
  out$ebitda[is.na(out$operating_profit)] <- NA
  out$tax_reported <- NULL

  # How far to trust it: all of a statement's figures in the row verified?
  # The figures in the row, and not every line and note there is: a note that
  # sets out a part of its line only does not make the line wrong.
  trust <- function(s) {
    vars <- names(.PANEL_VARS)[vapply(.PANEL_VARS, function(z) z$st == s, NA)]
    m <- do.call(cbind, held[vars])
    ifelse(rowSums(!is.na(m)) == 0, NA, rowSums(!m, na.rm = TRUE) == 0)
  }
  out$income_reconciled <- trust("income")
  out$balance_reconciled <- trust("balance")
  out$cashflow_reconciled <- trust("cashflow")
  # What the balance sheet leaves no room for, and what it prints unnamed.
  bal <- l[l$group == "balance", , drop = FALSE]
  out <- .pdf_panel_fill(out, split(bal$value, factor(paste(bal$cvr, bal$name, bal$basis, bal$scenario,
                                                              bal$period_end, sep = "\r"), levels = row)), derived)
  out$verified <- verified
  out$figures <- figures
  # Read only as last year's figures in the next report.
  own <- unique(paste(l$cvr, l$name, l$basis, l$scenario, l$report_end, sep = "\r"))
  out$comparative <- !row %in% own
  files <- tapply(l$file, lk, function(f) paste(unique(basename(f)), collapse = "; "))
  out$source <- "pdf"
  out$file <- as.vector(files[row])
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

# Variables of the income statement a report prints only the parts of
#
# An income statement with the wages, the pensions and the premises in it, and
# no line of staff costs or of external expenses, has the variables all the
# same: they are the sums of the standard levels (utils_levels.R), the same for
# every report. So has one with no line of the gross profit, or of the result
# before financial items: they are what the groups before them come to.
#
# Only where the details come to the result for the year and each of them has
# its place, so that nothing is left out of the sums, and only where no line
# has the name. Over 330 public reports 99 figures were filled in so, most of
# them results the report does not print. The filings had 50 of them, and 45
# were the same; of the other five two were last year's figures, changed since,
# one was filed in thousands, one is off by the rounding, and one filing has
# its revenue as the gross profit.
#
# For each variable the rows of `out` it is known for, and the amounts.
.pdf_panel_parts <- function(out, d) {
  key <- function(z) paste(z$cvr, z$name, z$basis, z$period_end, sep = "\r")
  s <- d$status[d$status$adds_up %in% TRUE, , drop = FALSE]
  l <- d$lines[d$lines$kind %in% "detail" & key(d$lines) %in% key(s), , drop = FALSE]
  l <- l[!key(l) %in% key(l[is.na(l$level_1), , drop = FALSE]), , drop = FALSE]
  if (!nrow(l)) return(list())
  row <- match(paste(key(l), l$scenario), paste(key(out), out$scenario))
  l <- l[!is.na(row), , drop = FALSE]
  row <- row[!is.na(row)]
  parts <- list()
  add <- function(v, i, sign = 1) {
    if (!length(i)) return()
    at <- sort(unique(row[i]))
    value <- sign * as.vector(tapply(l$value[i], row[i], sum))
    verified <- as.vector(tapply(l$verified[i] %in% TRUE, row[i], all))
    # A cost that came out as an income is not what the variable says it is.
    new <- is.na(out[[v]][at]) & (value >= 0 | !v %in% names(.PANEL_LEVELS))
    if (any(new)) parts[[v]] <<- list(row = at[new], value = value[new], verified = verified[new])
  }
  for (v in names(.PANEL_LEVELS))
    add(v, which(l$level_2 %in% .PANEL_LEVELS[[v]]), if (isTRUE(.PANEL_VARS[[v]]$cost)) -1 else 1)
  # A result is what the groups down to it come to.
  groups <- c(gross_profit = .LEVEL_GROSS, operating_profit = .LEVEL_OPERATING, profit_before_tax = .LEVEL_FINANCIAL)
  for (k in seq_along(groups)) add(names(groups)[k], which(l$level_1 %in% groups[seq_len(k)]))
  parts
}

# Figures of the balance sheet that follow from the others
#
# A report prints what a company has. One with no long term debt prints no
# line of it, and the panel has the variable as missing, as it would have one
# that was not read. The balance sheet tells the two apart: where it adds up
# and one figure of an identity is missing, the others say what it is.
#
# * A remainder within the rounding is nought: the item is not there.
# * A remainder that is more is filled in only where it stands printed in the
#   year's balance sheet: a line that is there and was not named, as
#   "Hens\u00e6ttelser" with no element.
#
# Over 330 public reports read in 2026 351 figures were filled in so, most of
# them the long term debt, the provisions and the intangible assets a company
# does not have. The filings had 298 of them and 297 were the same; the last
# was moved from tangible to intangible assets in the report of the next year.
#
# A remainder below nought means the identity lacks a term (subordinated loan
# capital, minority interests) and nothing is filled; nor is it where two
# figures are missing or the balance sheet does not add up. Where a report was
# read in thousands it is not in, a filled figure is right in the report's own
# unit and as wrong as the rest: "unit" in pdf_review() names those reports.
#
# The income statement is not filled this way. Its identities hold only for
# the lines the panel has a variable for, and any other went into the
# remainder: operating profit and finance expenses came out wrong in 2 of 3.
# .pdf_panel_parts() above adds up the lines themselves, each by its level.
#
# Each row says what was filled in `derived`, and a filled figure is never
# counted as read.
.PDF_FILL <- list(
  c("assets", "noncurrent_assets", "current_assets"),
  c("noncurrent_assets", "intangible_assets", "tangible_assets", "financial_assets"),
  c("assets", "equity", "provisions", "longterm_debt", "shortterm_debt"))

.pdf_panel_fill <- function(out, printed, derived = vector("list", nrow(out))) {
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

