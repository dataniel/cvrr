#' The register as it stood on a date
#'
#' Every company in the register as it stood on one day: the name, address,
#' legal form, industry and status in force, whether the company was
#' registered, and its employment that year.
#'
#' A spell is in force on a date when it began on or before it and has not
#' ended before it. Where the register holds two spells of the same kind
#' that both cover the date, the one that began last wins. Employment is
#' matched by calendar year: the year of the date.
#'
#' Roles and owners are not read: a company has many people at once, and
#' they are in [cvr_register_roles()] and [cvr_register_owners()].
#'
#' @param register A register from [cvr_register()]. Only the tables in it
#'   are read, so `register["industries"]` adds only the industry.
#' @param date A single date.
#'
#' @return A tibble with one row per company: `cvr`, `date`, `registered`
#'   (one of its life spans covers the date), and the columns of the tables.
#'   Where no spell covers the date, a column is `NA`.
#'
#' @examples
#' \dontrun{
#' register <- cvr_register(cvr_register_fetch(postcode = 3900:3999))
#'
#' # Every company as it stood at the end of 2023
#' cvr_register_at(register, "2023-12-31")
#' }
#'
#' @seealso [cvr_register_join()] for a date of its own on each row of your
#'   data, and [cvr_register_years()] for whole years.
#' @family cvr_register
#' @export
cvr_register_at <- function(register, date) {
  .check_register(register)
  if (is.data.frame(date) || length(date) != 1)
    cli::cli_abort(c(
      "{.arg date} must be a single date.",
      "i" = "To read the register on each row's own date, as for a panel, use {.fn cvr_register_join}."
    ))
  d <- .parse_date(date, "date")
  cvr <- sort(unique(unlist(lapply(unclass(register), `[[`, "cvr"),
                            use.names = FALSE)))
  when <- rep(d, length(cvr))
  cols <- .register_state(register, cvr, as.numeric(when))
  tibble::as_tibble(c(list(cvr = cvr, date = when), cols))
}

#' Companies registered in a year
#'
#' The register for a year: every company that was registered at some
#' point in it, or the ones registered on its first or its last day, one row
#' per company and year. Each row says when in the year the company existed,
#' whether it was there all year, whether it was founded or ceased in it, and
#' how the register stood for it.
#'
#' @section The year:
#' A year is 1 January to 31 December. That is the window [cvr_query()]
#' uses for the annual reports of a year -- the accounting periods that end
#' in it -- and the year every function after it reads from `period_end`.
#' So `year = 2025` here and the reports of 2025 belong to the same year.
#'
#' @section Which companies:
#' `when` decides who is counted and on which day the register is read:
#'
#' * `"during"` (default): every company registered on at least one day of
#'   the year -- the population for business demography, where a company
#'   founded in May and one closed in March both count. The register is
#'   read on the last day of the year the company existed.
#' * `"start"`: the companies registered on 1 January (*primo*), read on
#'   that day.
#' * `"end"`: the companies registered on 31 December (*ultimo*), read on
#'   that day.
#'
#' A company is registered while one of its life spans runs (the
#' `lifespans` table of [cvr_register()]). The register is read as in
#' [cvr_register_at()]. For the companies that filed, each over its own
#' accounting period, use [cvr_register_join()] on the filings instead.
#'
#' @param register A register from [cvr_register()].
#' @param year The years, such as `2025` or `2015:2024`.
#' @param when Which companies, and the day the register is read:
#'   `"during"`, `"start"` or `"end"` of the year. See the section above.
#'
#' @return A tibble with one row per company and year: `cvr`, `year`, then
#'   * `first_day`, `last_day`: the first and the last day of the year the
#'     company was registered,
#'   * `days`: the number of days it was registered,
#'   * `active_all_year`: registered every day of the year,
#'   * `new`: founded in the year -- its first life span began in it,
#'   * `ceased`: registered in the year, and not on its last day,
#'
#'   and the register's columns, as in [cvr_register_at()].
#'
#' @examples
#' \dontrun{
#' register <- cvr_register(cvr_register_fetch(postcode = 3900:3999, year = 2025))
#'
#' y <- cvr_register_years(register, 2025)
#' table(new = y$new, ceased = y$ceased)
#'
#' # The register at the start and at the end of the year
#' nrow(cvr_register_years(register, 2025, when = "start"))
#' nrow(cvr_register_years(register, 2025, when = "end"))
#' }
#'
#' @seealso [cvr_register_at()] for one date, [cvr_register_join()] for
#'   periods of your own, and the `year` of [cvr_register_fetch()] to fetch
#'   only the companies of a year.
#' @family cvr_register
#' @export
cvr_register_years <- function(register, year,
                               when = c("during", "start", "end")) {
  .check_register(register)
  .need_lifespans(register)
  if (is.data.frame(year))
    cli::cli_abort(c(
      "{.arg year} must be years, such as {.code 2025} or {.code 2015:2024}.",
      "i" = "To measure filings over their own accounting periods, use {.fn cvr_register_join}."
    ))
  when <- match.arg(when)
  years <- .years_arg(year)
  L <- register$lifespans
  state <- register[setdiff(names(register), "lifespans")]

  ids <- sort(unique(as.character(L$cvr)))
  jan <- as.numeric(as.Date(sprintf("%d-01-01", years)))
  dec <- as.numeric(as.Date(sprintf("%d-12-31", years)))
  n <- length(ids)
  id <- rep(ids, each = length(years))
  y <- rep(years, n)
  S <- rep(jan, n)
  E <- rep(dec, n)
  a <- .activity(L, id, S, E)

  k <- switch(when,
    during = which(a$days > 0),
    start  = which(a$days > 0 & as.numeric(a$first_day) == S),
    end    = which(a$days > 0 & as.numeric(a$last_day) == E))
  a <- lapply(a, `[`, k)
  day <- switch(when,
    during = as.numeric(a$last_day),
    start = S[k], end = E[k])
  tibble::as_tibble(c(list(cvr = id[k], year = y[k]), a,
                      .register_state(state, id[k], day)))
}

#' The register beside your own data
#'
#' Adds the register to a data frame with a CVR number and a period or a
#' date on each row -- a panel from [xbrl_panel()], the hits from
#' [cvr_hits()], or a list of your own -- row for row and in the same order.
#' It is how the register meets the accounts: each row is read as the
#' register stood for that company on that row's own day.
#'
#' @section Which day:
#' A row's period is its accounting period, which need not be a calendar
#' year: one from 1 July 2024 to 30 June 2025 is a report of 2025. `when`
#' decides the day the register is read and what `registered` asks:
#'
#' * `"end"` (default): the last day of the period. `registered` says the
#'   company was registered on it.
#' * `"start"`: the first day of the period, likewise.
#' * `"during"`: the last day of the period the company was registered.
#'   `registered` says it was registered on at least one day of it.
#'
#' No row is dropped. Where the company was not registered on the days
#' `when` asks for, `registered` is `FALSE` and the register's columns are
#' `NA`: a name or an address that outlived the company is not read. A filing
#' outside every life span the register knows is worth a look: it is either a
#' register gap or the wrong CVR number.
#'
#' @section Without a start:
#' With `when = "end"`, `x` needs only a CVR number and a date, and `end`
#' can name any date column. The columns that describe the period --
#' `first_day`, `last_day`, `days`, `active_all_year`, `new` and `ceased` --
#' are then left out, since there is no period to describe.
#'
#' @param x A data frame with a CVR number and a period or a date on each
#'   row.
#' @param register A register from [cvr_register()].
#' @param when The day each row is read on: the `"end"` of its period, its
#'   `"start"`, or the last day `"during"` it the company was registered. See
#'   the section above.
#' @param cvr,start,end The columns of `x` holding the CVR number and the
#'   period. By default the first of `cvr` and `cvrnummer`, of
#'   `period_start` and `startdato`, and of `period_end` and `slutdato` that
#'   it has -- the names in a panel and in the hits.
#'
#' @return `x` with `registered`, the columns of [cvr_register_years()] that
#'   describe the period (`first_day`, `last_day`, `days`, `active_all_year`,
#'   `new`, `ceased`), each measured over the row's own period, and the
#'   register's columns, as in [cvr_register_at()]. A column whose name `x`
#'   already uses -- a panel has its own `name` and `form` -- is added with a
#'   `register_` prefix, so the two can be compared.
#'
#' @examples
#' \dontrun{
#' register <- cvr_register(cvr_register_fetch(postcode = 3900:3999))
#'
#' # The register on the day each accounting year ended
#' p <- xbrl_panel(read_xbrl("materiale/xbrl")) |>
#'   cvr_register_join(register)
#' table(p$industry_code, p$registered)
#' table(filing = p$form, register = p$form_code, useNA = "ifany")
#'
#' # The register on dates of your own
#' visits |>
#'   cvr_register_join(register, end = "visit_date")
#' }
#'
#' @seealso [cvr_register_at()] for every company on one date, and
#'   [cvr_register_filings()] for the companies that should have filed.
#' @family cvr_register
#' @export
cvr_register_join <- function(x, register, when = c("end", "start", "during"),
                              cvr = NULL, start = NULL, end = NULL) {
  if (!is.data.frame(x))
    cli::cli_abort(c(
      "{.arg x} must be a data frame with a CVR number and a date on each row, such as a panel from {.fn xbrl_panel}.",
      "i" = if (inherits(x, "cvr_register"))
        "The register comes second: {.code cvr_register_join(x, register)}."
      else "For every company on one date, use {.fn cvr_register_at}."
    ))
  .check_register(register)
  .need_lifespans(register)
  when <- match.arg(when)

  cvr <- .pick_col(x, cvr, c("cvr", "cvrnummer"), "cvr", "x")
  end <- .pick_col(x, end, c("period_end", "slutdato"), "end", "x")
  start <- if (is.null(start)) {
    intersect(c("period_start", "startdato"), names(x))[1]
  } else {
    .pick_col(x, start, character(), "start", "x")
  }
  if (is.na(start) && when != "end")
    cli::cli_abort(c(
      "With {.code when = \"{when}\"}, {.arg x} needs the first day of each period.",
      "i" = "Name its column with {.arg start}; {.field period_start} and {.field startdato} are found by themselves."
    ))

  id <- clean_cvr(x[[cvr]])
  E <- as.numeric(.as_day(x[[end]], end))
  L <- register$lifespans
  state <- register[setdiff(names(register), "lifespans")]

  if (is.na(start)) {
    registered <- !is.na(.spell_at(L, id, E))
    registered[is.na(id) | is.na(E)] <- NA
    a <- list()
  } else {
    S <- as.numeric(.as_day(x[[start]], start))
    a <- .activity(L, id, S, E)
    registered <- switch(when,
      during = a$days > 0,
      start  = a$days > 0 & as.numeric(a$first_day) == S,
      end    = a$days > 0 & as.numeric(a$last_day) == E)
  }
  day <- switch(when,
    during = as.numeric(a$last_day),
    start = S, end = E)
  # The register describes the company on a day it was registered; a name
  # or an address that outlived the company is not read.
  day[!registered %in% TRUE] <- NA
  cols <- c(list(registered = registered), a, .register_state(state, id, day))
  .add_columns(x, cols)
}

.need_lifespans <- function(register) {
  if (!"lifespans" %in% names(register))
    cli::cli_abort(c(
      "{.arg register} has no {.field lifespans} table.",
      "i" = "Whether a company was registered is read from its life spans; pass the whole register from {.fn cvr_register}."
    ))
}

# The register's columns for each (cvr, day): the spell in force from each
# table, `registered` from the life spans, employment by the day's year.
.register_state <- function(register, cvr, day) {
  cols <- list()
  for (t in intersect(names(register), setdiff(.REGISTER_ALL, .REGISTER_PEOPLE))) {
    tab <- register[[t]]
    if (t == "employment") {
      i <- .match_year(tab, cvr, day)
      for (v in c("employees", "fte", "employees_interval", "fte_interval"))
        cols[[v]] <- tab[[v]][i]
      next
    }
    i <- .spell_at(tab, cvr, day)
    if (t == "lifespans") {
      cols$registered <- !is.na(i)
      cols$registered[is.na(day)] <- NA
      next
    }
    for (v in setdiff(names(tab), c("cvr", "valid_from", "valid_to")))
      cols[[v]] <- tab[[v]][i]
  }
  cols
}

# Add columns to a data frame of the user's, row for row. A name it already
# uses gets a register_ prefix rather than replacing its column.
.add_columns <- function(at, cols) {
  for (v in names(cols)) {
    nm <- if (v %in% names(at)) paste0("register_", v) else v
    at[[nm]] <- cols[[v]]
  }
  at
}

# For each (cvr, day), the row of `tab` whose spell covers the day; NA where
# none does. An interval join: every spell is an interval, every query a
# point, and foverlaps() finds them all in one sorted pass. Keyed by start,
# the last match is the spell that began last.
.spell_at <- function(tab, cvr, day) {
  out <- rep(NA_integer_, length(cvr))
  s <- as.numeric(tab$valid_from)
  e <- as.numeric(tab$valid_to)
  s[is.na(s)] <- -1e7                   # no start: in force from the start
  e[is.na(e)] <- 1e7                    # no end: still in force
  keep <- which(s <= e)                 # an end before its start is no spell
  q <- which(!is.na(cvr) & !is.na(day))
  if (!length(keep) || !length(q)) return(out)

  y <- data.table::data.table(cvr = as.character(tab$cvr[keep]),
                              s = s[keep], e = e[keep], row = keep)
  data.table::setkeyv(y, c("cvr", "s", "e"))
  x <- data.table::data.table(cvr = cvr[q], s = day[q], e = day[q])
  hit <- data.table::foverlaps(x, y, by.x = c("cvr", "s", "e"),
                               type = "within", mult = "last",
                               which = TRUE, nomatch = NA)
  out[q] <- y$row[hit]
  out
}

# For each (cvr, day), the employment row of that calendar year. The key is a
# number, cvr * 10000 + year: building 200,000 year strings with format() and
# paste() took three seconds, the arithmetic takes none.
.match_year <- function(tab, cvr, day) {
  year <- as.POSIXlt(as.Date(day))$year + 1900
  key <- suppressWarnings(as.numeric(tab$cvr)) * 1e4 + tab$year
  # a year reported twice: the later row
  last <- length(key) + 1L - match(key, rev(key))
  i <- last[match(suppressWarnings(as.numeric(cvr)) * 1e4 + year, key,
                  incomparables = NA)]
  i
}

# The column of `d` to use: the one named, or the first of `candidates` it
# has. `of` is the argument `d` was passed as, for the messages.
.pick_col <- function(d, given, candidates, arg, of = "year") {
  if (!is.null(given)) {
    if (!is.character(given) || length(given) != 1 || !given %in% names(d))
      cli::cli_abort("{.arg {arg}} must name a column of {.arg {of}}.")
    return(given)
  }
  hit <- intersect(candidates, names(d))
  if (!length(hit))
    cli::cli_abort(c(
      "{.arg {of}} has none of the columns {.field {candidates}}.",
      "i" = "Name the column with {.arg {arg}}."
    ))
  hit[[1]]
}

# Dates from a column: Date, or text that starts "YYYY-MM-DD", as the hits'
# dates do ("2024-12-31T00:00:00.000Z").
.as_day <- function(x, col) {
  if (inherits(x, "Date")) return(x)
  d <- .reg_date(as.character(x))
  if (all(is.na(d)) && any(!is.na(x)))
    cli::cli_abort("Column {.field {col}} must hold dates.")
  d
}

# For each (cvr, period), how the company's life spans fall in it: one
# interval join of the periods against the spans, then one pass over the
# overlaps sorted by period. A period no span reaches has `days` 0; a row
# without a valid period is NA throughout.
.activity <- function(L, cvr, S, E) {
  n <- length(cvr)
  first <- last <- rep(NA_real_, n)
  days <- rep(NA_integer_, n)
  new <- rep(NA, n)
  ok <- which(!is.na(cvr) & !is.na(S) & !is.na(E) & S <= E)
  days[ok] <- 0L
  new[ok] <- FALSE

  from <- as.numeric(L$valid_from)
  to <- as.numeric(L$valid_to)
  to[is.na(to)] <- .OPEN
  keep <- which(!is.na(from) & from <= to)
  if (length(ok) && length(keep)) {
    y <- data.table::data.table(cvr = as.character(L$cvr[keep]),
                                s = from[keep], e = to[keep], row = keep)
    data.table::setkeyv(y, c("cvr", "s", "e"))
    x <- data.table::data.table(cvr = cvr[ok], s = S[ok], e = E[ok], id = ok)
    m <- data.table::foverlaps(x, y, by.x = c("cvr", "s", "e"), type = "any",
                               which = TRUE, nomatch = NULL)
    if (nrow(m)) {
      xi <- x$id[m$xid]
      yi <- y$row[m$yid]
      lo <- pmax(from[yi], S[xi])
      hi <- pmin(to[yi], E[xi])
      o <- order(xi, lo)
      xi <- xi[o]; yi <- yi[o]; lo <- lo[o]; hi <- hi[o]
      g <- c(TRUE, xi[-1] != xi[-length(xi)])
      u <- xi[g]
      first[u] <- lo[g]
      days[u] <- as.integer(rowsum(hi - lo + 1, xi, reorder = FALSE)[, 1])
      # Founded in the period: the company's first life span began in it.
      born <- L$spell[yi] == 1L & from[yi] >= S[xi]
      new[u] <- rowsum(as.integer(born), xi, reorder = FALSE)[, 1] > 0
      o <- order(xi, hi)
      endrow <- c(g[-1], TRUE)              # g is the same after either sort
      last[xi[o][endrow]] <- hi[o][endrow]
    }
  }
  list(
    first_day = as.Date(first),
    last_day = as.Date(last),
    days = days,
    active_all_year = days == E - S + 1,
    new = new,
    ceased = days > 0 & last < E
  )
}

# Years as whole numbers, sorted, each once.
.years_arg <- function(year) {
  y <- suppressWarnings(as.numeric(year))
  if (!length(y) || anyNA(y) || any(y != round(y)) || any(y < 1000 | y > 9999))
    cli::cli_abort("{.arg year} must be years, such as {.code 2025} or {.code 2015:2024}.")
  sort(unique(as.integer(y)))
}
