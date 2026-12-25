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
#'   Where no spell covers the date, a column is `NA`. Beside the industry
#'   code come `industry_section` and `industry_group`, and beside the
#'   employment `size_class`: the groupings of the standard tables,
#'   described in [cvr_register_demography()].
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
#' @section An area:
#' A fetch by postcode finds every company that has *ever* had an address
#' there, so that one that moved away is not lost. Counted by its life spans
#' alone, such a company is in the area every year it exists: one that moved
#' from Nuuk to Aarhus in 2019 is still Greenlandic in 2024. With
#' `postcode`, a company counts only while it is registered with an address
#' at one of the postcodes, and everything above -- who is counted, `days`,
#' `active_all_year`, the day the register is read -- is about its time
#' there. A company's first known address is taken to hold from its
#' founding, since the register can date it some days later.
#'
#' @section Coming and going:
#' The companies on 31 December are those on 1 January, plus the ones that
#' came after it, less the ones that left before the end. `entry` and `exit`
#' say how, and the count adds up exactly, year by year:
#'
#' ```r
#' y <- cvr_register_years(register, 2020:2024, postcode = 3900:3999)
#' table(y$year, y$entry)   # founded, moved_in, reregistered
#' table(y$year, y$exit)    # ceased, moved_out
#' ```
#'
#' `entry` is `NA` for a company that was there on 1 January, and is read on
#' the day it came: registered elsewhere the day before, it `moved_in`;
#' otherwise it was `founded`, or `reregistered` when a life span after its
#' first began. `exit` is `NA` for a company there on 31 December, and is
#' read on the day after it left: still registered, it `moved_out`;
#' otherwise it `ceased`. A company that came and left in the same year has
#' both.
#'
#' `new` and `ceased` are about the company, not the population: founded in
#' the year, and registered in it but nowhere on 31 December. They differ
#' from `entry` and `exit` for a company that moved, and for one founded on
#' 1 January, which is new but was there on 1 January, and so has no
#' `entry`.
#'
#' @param register A register from [cvr_register()].
#' @param year The years, such as `2025` or `2015:2024`.
#' @param when Which companies, and the day the register is read:
#'   `"during"`, `"start"` or `"end"` of the year. See the section above.
#' @param postcode Optional postcodes, such as `3900:3999` for Greenland: a
#'   company counts only while its address is at one of them. `NULL` counts
#'   every company in the register. See the section *An area*.
#'
#' @return A tibble with one row per company and year: `cvr`, `year`, then
#'   * `first_day`, `last_day`: the first and the last day of the year the
#'     company was registered,
#'   * `days`: the number of days it was registered,
#'   * `active_all_year`: registered every day of the year,
#'   * `new`: founded in the year -- its first life span began in it,
#'   * `ceased`: registered in the year, and nowhere on its last day,
#'   * `entry`: how it came after 1 January -- `"founded"`, `"moved_in"` or
#'     `"reregistered"` -- or `NA`,
#'   * `exit`: how it left before 31 December -- `"ceased"` or
#'     `"moved_out"` -- or `NA`,
#'   * `age`: the year less the year the company was founded, 0 in its first
#'     year, and `age_class`: `0`, `1-2`, `3-5`, `6-10` or `11+`, the classes
#'     of the OECD's DynEmp project,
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
#'
#' # Only the years each company was in Greenland, and how they came and went
#' g <- cvr_register_years(register, 2025, postcode = 3900:3999)
#' table(g$entry, useNA = "ifany")
#' table(g$exit, useNA = "ifany")
#' }
#'
#' @seealso [cvr_register_at()] for one date, [cvr_register_join()] for
#'   periods of your own, and the `year` of [cvr_register_fetch()] to fetch
#'   only the companies of a year.
#' @family cvr_register
#' @export
cvr_register_years <- function(register, year,
                               when = c("during", "start", "end"),
                               postcode = NULL) {
  .check_register(register)
  .need_lifespans(register)
  if (is.data.frame(year))
    cli::cli_abort(c(
      "{.arg year} must be years, such as {.code 2025} or {.code 2015:2024}.",
      "i" = "To measure filings over their own accounting periods, use {.fn cvr_register_join}."
    ))
  when <- .one_of(when, c("during", "start", "end"), arg = "when")
  years <- .years_arg(year)
  L <- register$lifespans
  A <- if (is.null(postcode)) L else
    .area_spells(register, .whole_numbers(postcode, "postcode"))
  state <- register[setdiff(names(register), "lifespans")]

  ids <- sort(unique(as.character(A$cvr)))
  jan <- as.numeric(as.Date(sprintf("%d-01-01", years)))
  dec <- as.numeric(as.Date(sprintf("%d-12-31", years)))
  n <- length(ids)
  id <- rep(ids, each = length(years))
  y <- rep(years, n)
  S <- rep(jan, n)
  E <- rep(dec, n)
  a <- .activity(L, id, S, E, A)

  k <- switch(when,
    during = which(a$days > 0),
    start  = which(a$days > 0 & as.numeric(a$first_day) == S),
    end    = which(a$days > 0 & as.numeric(a$last_day) == E))
  a <- lapply(a, `[`, k)
  day <- switch(when,
    during = as.numeric(a$last_day),
    start = S[k], end = E[k])
  age <- .age(L, id[k], y[k])
  tibble::as_tibble(c(list(cvr = id[k], year = y[k]), a,
                      list(age = age, age_class = .age_class(age)),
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
#' `first_day`, `last_day`, `days`, `active_all_year`, `new`, `ceased`,
#' `entry` and `exit` -- are then left out, since there is no period to
#' describe.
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
#'   `new`, `ceased`, `entry`, `exit`), each measured over the row's own
#'   period, `age` and `age_class` in the year the period ends, and the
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
  when <- .one_of(when, c("end", "start", "during"), arg = "when")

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
  # Age at the end of the row's period, whether or not it was registered then.
  age <- .age(L, id, format(as.Date(E), "%Y"))
  cols <- c(list(registered = registered), a,
            list(age = age, age_class = .age_class(age)),
            .register_state(state, id, day))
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
      cols$size_class <- .size_class(cols$employees, cols$employees_interval)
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
    if (t == "industries" && !is.null(cols$industry_code)) {
      cols$industry_section <- .industry_section(cols$industry_code)
      cols$industry_group <- .industry_group(cols$industry_section)
    }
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

# For each (cvr, period), how the company was in the population over it.
# `A` holds the spells in which the company counts -- its life spans, or
# with a postcode the part of them it spent there -- and gives `first_day`,
# `last_day`, `days` and `active_all_year`. `new` and `ceased` are about the
# company and read from its life spans `L`; `entry` and `exit` are about the
# population and say how the company came into it after the first day of the
# period and left it before the last. One interval join of the periods
# against the spells, then one pass over the overlaps sorted by period. A
# period no spell reaches has `days` 0; a row without a valid period is NA
# throughout.
.activity <- function(L, cvr, S, E, A = L) {
  n <- length(cvr)
  first <- last <- rep(NA_real_, n)
  days <- rep(NA_integer_, n)
  ok <- which(!is.na(cvr) & !is.na(S) & !is.na(E) & S <= E)
  days[ok] <- 0L

  from <- as.numeric(A$valid_from)
  to <- as.numeric(A$valid_to)
  to[is.na(to)] <- .OPEN
  keep <- which(!is.na(from) & from <= to)
  if (length(ok) && length(keep)) {
    y <- data.table::data.table(cvr = as.character(A$cvr[keep]),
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
      xi <- xi[o]; hi <- hi[o]; lo <- lo[o]
      g <- c(TRUE, xi[-1] != xi[-length(xi)])
      u <- xi[g]
      first[u] <- lo[g]
      days[u] <- as.integer(rowsum(hi - lo + 1, xi, reorder = FALSE)[, 1])
      o <- order(xi, hi)
      endrow <- c(g[-1], TRUE)              # g is the same after either sort
      last[xi[o][endrow]] <- hi[o][endrow]
    }
  }

  # The company: founded in the period -- its first life span began in it --
  # and ceased in it: counted in the period, and registered nowhere on its
  # last day. A company that moved away and lives on has not ceased.
  new <- rep(NA, n)
  if (length(ok)) {
    born <- .founded(L)[cvr[ok]]
    new[ok] <- !is.na(born) & born >= S[ok] & born <= E[ok]
  }
  ceased <- days > 0 & is.na(.spell_at(L, cvr, E))

  # The population: came into it after the first day, or left it before the
  # last. Each is read on the day it happened: registered the day before it
  # came in, the company moved in; registered the day after it left, it
  # moved out. Otherwise it was founded, came back (a life span after its
  # first), or ceased.
  entry <- exit <- rep(NA_character_, n)
  came <- which(days > 0 & first > S)
  if (length(came)) {
    before <- .spell_at(L, cvr[came], first[came] - 1)
    span <- .spell_at(L, cvr[came], first[came])
    entry[came] <- ifelse(!is.na(before), "moved_in",
                          ifelse(.spell_no(L)[span] %in% 1L, "founded",
                                 "reregistered"))
  }
  left <- which(days > 0 & last < E)
  if (length(left)) {
    after <- .spell_at(L, cvr[left], last[left] + 1)
    exit[left] <- ifelse(!is.na(after), "moved_out", "ceased")
  }

  list(
    first_day = as.Date(first),
    last_day = as.Date(last),
    days = days,
    active_all_year = days == E - S + 1,
    new = new,
    ceased = ceased,
    entry = entry,
    exit = exit
  )
}

# The day each company was founded, the start of its first life span, named
# by CVR number.
.founded <- function(L) {
  s <- as.numeric(L$valid_from)
  id <- as.character(L$cvr)
  keep <- !is.na(s) & !is.na(id)
  f <- suppressWarnings(tapply(s[keep], id[keep], min))
  stats::setNames(as.vector(f), names(f))
}

# The number of each life span among the company's own, 1 for the first.
# Tables saved by an earlier version may lack the column.
.spell_no <- function(L) {
  if (!is.null(L$spell)) return(L$spell)
  s <- as.numeric(L$valid_from)
  stats::ave(s, as.character(L$cvr), FUN = function(v) rank(v, ties.method = "first"))
}

# The spells in which a company was registered with an address at one of
# `postcode`: its life spans cut to its address spells there, merged where
# they touch. A company's first known address is taken to hold from its
# founding: the register can date the first address after the life span
# begins, and the days between are no move.
.area_spells <- function(register, postcode) {
  if (!"addresses" %in% names(register))
    cli::cli_abort(c(
      "{.arg register} has no {.field addresses} table.",
      "i" = "With {.arg postcode}, where a company was is read from its addresses; pass the whole register from {.fn cvr_register}."
    ))
  ad <- register$addresses
  id <- as.character(ad$cvr)
  s <- as.numeric(ad$valid_from)
  e <- as.numeric(ad$valid_to)
  o <- order(id, s, na.last = TRUE)
  id <- id[o]; s <- s[o]; e <- e[o]; pc <- ad$postcode[o]
  s[!duplicated(id) | is.na(s)] <- -.OPEN
  e[is.na(e)] <- .OPEN
  keep <- which(!is.na(id) & pc %in% postcode & s <= e)

  L <- register$lifespans
  ls <- as.numeric(L$valid_from)
  le <- as.numeric(L$valid_to)
  le[is.na(le)] <- .OPEN
  lk <- which(!is.na(L$cvr) & !is.na(ls) & ls <= le)
  if (!length(keep) || !length(lk))
    return(data.table::data.table(cvr = character(), spell = integer(),
                                  valid_from = as.Date(character()),
                                  valid_to = as.Date(character())))

  y <- data.table::data.table(cvr = id[keep], s = s[keep], e = e[keep])
  data.table::setkeyv(y, c("cvr", "s", "e"))
  x <- data.table::data.table(cvr = as.character(L$cvr[lk]),
                              s = ls[lk], e = le[lk])
  m <- data.table::foverlaps(x, y, by.x = c("cvr", "s", "e"), type = "any",
                             nomatch = NULL)
  hi <- pmin(m$e, m$i.e)
  hi[hi >= .OPEN] <- NA
  d <- data.table::data.table(cvr = m$cvr,
                              valid_from = as.Date(pmax(m$s, m$i.s)),
                              valid_to = as.Date(hi))
  data.table::setorderv(d, c("cvr", "valid_from"))
  .merge_spells(d)
}

# Years as whole numbers, sorted, each once.
.years_arg <- function(year) {
  y <- suppressWarnings(as.numeric(year))
  if (!length(y) || anyNA(y) || any(y != round(y)) || any(y < 1000 | y > 9999))
    cli::cli_abort("{.arg year} must be years, such as {.code 2025} or {.code 2015:2024}.")
  sort(unique(as.integer(y)))
}
