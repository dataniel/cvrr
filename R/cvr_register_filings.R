#' The register and the annual reports, company by company and year
#'
#' One row per company and year for every company registered at some point
#' in the year: how the register stood for it, whether it filed an annual
#' report for the year, and whether it was expected to. It is the frame of a
#' statistic built on the annual reports -- the population from the register,
#' the response from the filings -- and the figures are joined to it from a
#' panel on `cvr` and `period_end`.
#'
#' @section The year:
#' A year is 1 January to 31 December. A report belongs to the year its
#' accounting period ends in -- the window [cvr_query()] uses -- so a company
#' with an accounting year from 1 July to 30 June files its report of 2025
#' when the period ends on 30 June 2025. The register is read on the last
#' day of the year the company was registered, as in [cvr_register_years()].
#'
#' @section What was filed:
#' `filed` says whether `filings` holds a report whose period ends in the
#' year. `reports` counts the distinct periods that do: two are a short
#' period and a full one in the same year, as when a company changes its
#' accounting year. `period_start`, `period_end` and `period_months` describe
#' the last of them. `long_period` is a report of more than a year that runs
#' over 31 December: a first year or a change of accounting year, which covers
#' the year without ending in it.
#'
#' `filings` must hold the reports of the years asked about, for the
#' companies in `register`: [cvr_query()] for those CVR numbers, with
#' `enddate_from` and `enddate_to` spanning the years. A company whose reports
#' were not fetched looks exactly like one that did not file. A year with no
#' reports at all is warned about, because that is almost always a fetch that
#' did not cover it. Reports from companies the register does not have in the
#' year are counted in the coverage as `outside`.
#'
#' @section Who is expected to file:
#' `expected` is `TRUE` for a company that
#'
#' * was registered on every day of the year,
#' * had one of the legal forms in `form` on 31 December,
#' * was not in one of `exempt_status` on 31 December, and
#' * was not a Greenlandic company in a year before 2018 (`before_cvr`).
#'
#' The default `form` is the codes the register uses for the forms that must
#' always file under the Danish Financial Statements Act: 60 *aktieselskab*
#' (A/S), 70 *kommanditaktieselskab/partnerselskab* (P/S), 80
#' *anpartsselskab* (ApS) and 81 *iværksætterselskab* (IVS). Others file only
#' in some cases -- a K/S or I/S whose fully liable partners are all
#' companies, a commercial foundation, a cooperative with limited liability
#' above a size -- and their codes are added where those cases are known to
#' hold. `table(register$forms$form_code, register$forms$form)` shows the
#' codes and what the register calls them.
#'
#' A company in bankruptcy stays registered until its estate is wound up,
#' which can take years, and the estate does not file annual reports. Without
#' `exempt_status` every such year would count as a missing report. A
#' company being compulsorily dissolved is not exempt: that is what follows
#' from not filing.
#'
#' Greenland's register was folded into CVR on 3 January 2018, and reports
#' from before then are not reachable under a CVR number. A company whose
#' address on the day the register is read is in Greenland (postcode 3900 to
#' 3999, or country `GL`) has `before_cvr` `TRUE` for the years before 2018.
#' Without the `addresses` table, `before_cvr` is `NA` and nothing is
#' excluded on it.
#'
#' @section Missing is not the same as late:
#' `missing` is an expected report that is not in `filings`. Two columns say
#' why one may still be in order:
#'
#' * `long_first_year`: the company was founded after 30 June of the year
#'   before. A first accounting period can run up to 18 months, so its first
#'   report may end in the year after.
#' * `overdue`: `as_of` is after 31 May of the year after, the latest deadline
#'   for a report of the year (five months after an accounting year that ends
#'   on 31 December). Before that, a missing report may simply not be due yet.
#'
#' `long_period` explains a missing report too, and [cvr_missing_filings()]
#' returns the missing rows alone.
#'
#' @param register A list of tables from [cvr_register_tables()], with
#'   `lifespans` among them; `forms` unless `form` is `NULL`, `statuses`
#'   unless `exempt_status` is `NULL`, and `addresses` for `before_cvr`.
#'   The other tables add their columns, as in [cvr_register_at()].
#' @param filings The annual reports: the hits from [cvr_hits()] (one row per
#'   document; repeated rows are fine), a panel from [xbrl_panel()], or any
#'   data frame with a CVR number and the end of the accounting period on each
#'   row.
#' @param year The years, such as `2024` or `2020:2024`.
#' @param form Legal-form codes (`form_code` in the register) that must file.
#'   `NULL` expects every company registered all year, whatever its form.
#' @param exempt_status Statuses that lift the duty to file, as the register
#'   writes them; matched without regard to case. `NULL` exempts none.
#' @param as_of The date the filings were fetched, for `overdue`. Default
#'   today; set it when the filings were fetched earlier.
#' @param cvr,start,end The columns of `filings` holding the CVR number and
#'   the accounting period. By default the first of `cvr` and `cvrnummer`, of
#'   `period_start` and `startdato`, and of `period_end` and `slutdato` that
#'   it has. Without a start column, `period_start`, `period_months` and
#'   `long_period` are `NA`.
#'
#' @return A tibble with one row per company and year: the columns of
#'   [cvr_register_years()] -- `cvr`, `year`, `first_day`, `last_day`,
#'   `days`, `active_all_year`, `new`, `ceased` and the register's columns --
#'   then `founded` (the day the first life span began), `filed`, `reports`,
#'   `period_start`, `period_end`, `period_months`, `long_period`,
#'   `expected`, `exempt`, `before_cvr`, `long_first_year`, `due` (31 May of
#'   the year after), `overdue` and `missing`. The count per year is in
#'   `attr(x, "coverage")`: `registered`, `expected`, `filed` (of the
#'   expected), `missing`, `missing_overdue`, `filed_all` (every company that
#'   filed, expected or not) and `outside`.
#'
#' @examples
#' \dontrun{
#' register <- cvr_register_query(postcode = 3900:3999, year = 2020:2024) |>
#'   cvr_register_search() |>
#'   cvr_register_tables()
#'
#' # The reports of the same companies and years, 1000 CVR numbers at a time
#' ids <- unique(register$lifespans$cvr)
#' hits <- lapply(split(ids, ceiling(seq_along(ids) / 1000)), function(b) {
#'   cvr_query(b, "2020-01-01", "2024-12-31") |>
#'     cvr_search(contact = "you@example.com", scroll = TRUE) |>
#'     cvr_hits()
#' })
#' hits <- do.call(rbind, hits)
#'
#' f <- cvr_register_filings(register, hits, 2020:2024)
#' attr(f, "coverage")
#'
#' # Response by legal form and municipality
#' e <- f[f$expected, ]
#' tapply(e$filed, list(e$form, e$municipality), mean)
#'
#' # The figures beside the frame: a panel row is a company and a period end
#' p <- xbrl_panel(read_xbrl("materiale/xbrl"))
#' f <- merge(f, p, by = c("cvr", "period_end"), all.x = TRUE,
#'            suffixes = c("", "_filing"))
#' }
#'
#' @seealso [cvr_missing_filings()] for the missing rows alone,
#'   [cvr_register_years()] for the register of a year, and [cvr_query()]
#'   for the filings.
#' @family cvr_register
#' @export
cvr_register_filings <- function(register, filings, year,
                                 form = c(60L, 70L, 80L, 81L),
                                 exempt_status = "UNDER KONKURS",
                                 as_of = Sys.Date(),
                                 cvr = NULL, start = NULL, end = NULL) {
  if (!is.list(register) || is.data.frame(register) ||
      !all(names(register) %in% .REGISTER_ALL))
    cli::cli_abort("{.arg register} must be a list of tables from {.fn cvr_register_tables}.")
  need <- c("lifespans", if (!is.null(form)) "forms",
            if (length(exempt_status)) "statuses")
  lacking <- setdiff(need, names(register))
  if (length(lacking))
    cli::cli_abort(c(
      "{.arg register} has no {.field {lacking}} table{?s}.",
      "i" = "Build the tables with {.arg tables} including {.val {need}}; or set {.code form = NULL} to expect every form, {.code exempt_status = NULL} to exempt none."
    ))
  if (!is.data.frame(filings))
    cli::cli_abort("{.arg filings} must be a data frame of annual reports, such as the hits from {.fn cvr_hits}.")
  if (!is.null(form)) form <- .whole_numbers(form, "form")
  if (!is.null(exempt_status) &&
      (!is.character(exempt_status) || anyNA(exempt_status)))
    cli::cli_abort("{.arg exempt_status} must be statuses as text, or {.code NULL}.")
  years <- .years_arg(year)
  as_of <- .parse_date(as_of, "as_of")

  # ---- the filings: one row per company, year and period ------------------
  cvr <- .pick_col(filings, cvr, c("cvr", "cvrnummer"), "cvr", "filings")
  end <- .pick_col(filings, end, c("period_end", "slutdato"), "end", "filings")
  start <- if (is.null(start)) {
    intersect(c("period_start", "startdato"), names(filings))[1]
  } else {
    .pick_col(filings, start, character(), "start", "filings")
  }
  f <- data.frame(
    id = clean_cvr(filings[[cvr]]),
    s = if (!is.na(start)) as.numeric(.as_day(filings[[start]], start)) else NA_real_,
    e = as.numeric(.as_day(filings[[end]], end))
  )
  f <- unique(f[!is.na(f$id) & !is.na(f$e), ])
  f$y <- as.integer(format(as.Date(f$e), "%Y"))

  empty <- setdiff(years, f$y)
  if (length(empty))
    cli::cli_warn(c(
      "{.arg filings} has no report ending in {cli::qty(length(empty))}{?the year/the years} {empty}.",
      "i" = "Every company would be missing. Fetch the reports with {.fn cvr_query} for the years asked about."
    ))

  # The last report ending in each company's year, and how many there were.
  fy <- f[f$y %in% years, ]
  fy <- fy[order(fy$id, fy$y, fy$e, fy$s), ]
  fk <- paste(fy$id, fy$y)
  agg <- fy[!duplicated(fk, fromLast = TRUE), ]
  agg$reports <- tabulate(match(fk, paste(agg$id, agg$y)), nrow(agg))
  agg$ps <- agg$s
  agg$pe <- agg$e

  # ---- the register's companies of the years ------------------------------
  out <- cvr_register_years(register, years)
  key <- paste(out$cvr, out$year)
  i <- match(key, paste(agg$id, agg$y))

  L <- register$lifespans
  first <- suppressWarnings(tapply(as.numeric(L$valid_from),
                                   as.character(L$cvr), min, na.rm = TRUE))
  first <- stats::setNames(as.vector(first), names(first))
  first[!is.finite(first)] <- NA
  founded <- as.Date(unname(first[out$cvr]))

  dec31 <- as.numeric(as.Date(sprintf("%d-12-31", out$year)))
  ps <- as.Date(agg$ps[i])
  pe <- as.Date(agg$pe[i])
  long_period <- if (is.na(start)) {
    rep(NA, nrow(out))
  } else {
    .long_period(out$cvr, dec31, f$id, f$s, f$e)
  }

  exempt <- if (length(exempt_status)) {
    toupper(trimws(out$status)) %in% toupper(trimws(exempt_status))
  } else {
    rep(FALSE, nrow(out))
  }
  before_cvr <- if ("addresses" %in% names(register)) {
    gl <- (out$postcode %in% 3900:3999) | (out$country %in% "GL")
    out$year < .GER_FOLDED & gl
  } else {
    rep(NA, nrow(out))
  }

  expected <- out$active_all_year %in% TRUE & !exempt & !(before_cvr %in% TRUE)
  if (!is.null(form)) expected <- expected & out$form_code %in% form
  filed <- !is.na(i)
  due <- .due(out$year)

  out$founded <- founded
  out$filed <- filed
  out$reports <- ifelse(filed, agg$reports[i], 0L)
  out$period_start <- ps
  out$period_end <- pe
  out$period_months <- round(as.numeric(pe - ps + 1) / 30.4375)
  out$long_period <- long_period
  out$expected <- expected
  out$exempt <- exempt
  out$before_cvr <- before_cvr
  out$long_first_year <- founded > as.Date(sprintf("%d-06-30", out$year - 1L)) &
    !is.na(founded)
  out$due <- due
  out$overdue <- as_of > due
  out$missing <- expected & !filed

  # Reports of a year from companies not among the register's rows for it.
  outside <- fy$y[!fk %in% key]
  attr(out, "coverage") <- .coverage(out, years, outside)
  out
}

#' Companies that should have filed an annual report and did not
#'
#' The missing reports from [cvr_register_filings()]: the companies that
#' were expected to file for a year and have no report ending in it. It is
#' the fault no check of a filing can find, because the filing is not there
#' to check. Who is expected, and what may still explain a missing report,
#' is described there.
#'
#' The rows that remain once the explanations are taken out -- the deadline
#' passed, no first year that may run past the year, no long period over New
#' Year -- are the companies that did not file. The register's `status` on 31
#' December often says what followed: a company that does not file is in time
#' compulsorily dissolved (*tvangsopløst*).
#'
#' @inheritParams cvr_register_filings
#' @param ... Passed to [cvr_register_filings()]: `form`, `exempt_status`,
#'   `as_of`, `cvr`, `start`, `end`.
#'
#' @return The rows of [cvr_register_filings()] with `missing` `TRUE`, and
#'   its `coverage` attribute.
#'
#' @examples
#' \dontrun{
#' m <- cvr_missing_filings(register, hits, 2020:2024)
#' attr(m, "coverage")
#' m[m$overdue & !m$long_first_year & !m$long_period %in% TRUE,
#'   c("cvr", "year", "name", "form", "status")]
#' }
#'
#' @seealso [cvr_register_filings()]
#' @family cvr_register
#' @export
cvr_missing_filings <- function(register, filings, year, ...) {
  x <- cvr_register_filings(register, filings, year, ...)
  out <- x[x$missing, ]
  attr(out, "coverage") <- attr(x, "coverage")
  out
}

# The year Greenland's register (GER) was folded into CVR, on 3 January:
# reports from before then are not reachable under a CVR number.
.GER_FOLDED <- 2018L

# The latest deadline for a report whose period ends in `year`: five months
# after 31 December.
.due <- function(year) as.Date(sprintf("%d-05-31", as.integer(year) + 1L))

# Per year: the companies registered, expected, filing among the expected,
# missing, missing past the deadline, every filer, and the reports from
# companies outside the register's rows.
.coverage <- function(x, years, outside_year) {
  n <- function(keep) tabulate(match(x$year[keep], years), length(years))
  tibble::tibble(
    year = years,
    registered = n(rep(TRUE, nrow(x))),
    expected = n(x$expected),
    filed = n(x$expected & x$filed),
    missing = n(x$missing),
    missing_overdue = n(x$missing & x$overdue),
    filed_all = n(x$filed),
    outside = tabulate(match(outside_year, years), length(years))
  )
}

# For each (cvr, day), whether a filing of the company runs over the day and is
# longer than a year: the report that covers the year without ending in it.
.long_period <- function(cvr, day, f_id, f_start, f_end) {
  long <- !is.na(f_id) & !is.na(f_start) & !is.na(f_end) &
    f_end - f_start > 366
  out <- rep(FALSE, length(cvr))
  if (!any(long)) return(out)
  f_id <- f_id[long]; f_start <- f_start[long]; f_end <- f_end[long]
  for (i in which(cvr %in% f_id)) {
    k <- f_id == cvr[i]
    out[i] <- any(f_start[k] <= day[i] & f_end[k] > day[i])
  }
  out
}
