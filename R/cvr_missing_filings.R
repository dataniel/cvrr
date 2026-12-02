#' Companies that should have filed an annual report and did not
#'
#' Sets the register beside the annual reports: for each year, the companies
#' that were obliged to file a report for it, and that the filings do not
#' have. It is the fault no check of a filing can find, because the filing is
#' not there to check.
#'
#' @section Who is expected to file:
#' A company is expected to file for a year when it was registered on every
#' day of it (its life spans, as in [cvr_register_years()]) and its legal form
#' on 31 December is one of `form`. A company that was founded or ceased
#' during the year is not expected: its first report may end in a later year,
#' and a company that is wound up does not always file a last one.
#'
#' The default `form` is the codes the register uses for the forms that must
#' always file under the Danish Financial Statements Act: 60 *aktieselskab*
#' (A/S), 70 *kommanditaktieselskab/partnerselskab* (P/S), 80
#' *anpartsselskab* (ApS) and 81 *iværksætterselskab* (IVS). Others file only
#' in some cases -- a K/S or I/S whose fully liable partners are all
#' companies, a commercial foundation, a cooperative with limited liability
#' above a size -- and their codes are added to `form` where those cases are
#' known to hold. `table(register$forms$form_code, register$forms$form)`
#' shows the codes and what the register calls them.
#'
#' @section What counts as filed:
#' A report of a year is one whose accounting period ends in it, 1 January to
#' 31 December -- the window [cvr_query()] uses. A company with an accounting
#' year from 1 July to 30 June files a report of 2025 when its period ends on
#' 30 June 2025.
#'
#' `filings` must therefore hold the reports of the years asked about, for the
#' companies in `register`: [cvr_query()] for those CVR numbers, with
#' `enddate_from` and `enddate_to` spanning the years. A company whose reports
#' were not fetched looks exactly like one that did not file. A year with no
#' filings at all is warned about, because that is almost always a fetch that
#' did not cover it.
#'
#' Greenland's register was folded into CVR on 3 January 2018, and reports from
#' before then are not reachable under a CVR number: for a Greenlandic company,
#' a year before 2018 is missing by construction.
#'
#' @section Missing is not the same as late:
#' Three columns say why a missing report may be in order:
#'
#' * `long_first_year`: the company was founded after 30 June of the year
#'   before. A first accounting period can run up to 18 months, so its first
#'   report may end in the year after.
#' * `long_period`: a filed report runs over 31 December of the year and is
#'   longer than a year -- a first year, or a change of accounting year. The
#'   year is covered, only not by a report that ends in it.
#' * `overdue`: `as_of` is after 31 May of the year after, the latest deadline
#'   for a report of the year (five months after an accounting year that ends
#'   on 31 December). Before that, a missing report may simply not be due yet.
#'
#' The rest -- registered all year, a form that must file, no long period, the
#' deadline passed -- are the companies that did not file. The register's
#' `status` on 31 December often says what followed: a company that does not
#' file is in time compulsorily dissolved (*tvangsopløst*).
#'
#' @param register A list of tables from [cvr_register_tables()], with
#'   `lifespans` among them, and `forms` unless `form` is `NULL`.
#' @param filings The annual reports: the hits from [cvr_hits()] (one row per
#'   document; repeated rows are fine), a panel from [xbrl_panel()], or any
#'   data frame with a CVR number and the end of the accounting period on each
#'   row.
#' @param year The years to check, such as `2024` or `2020:2024`.
#' @param form Legal-form codes (`form_code` in the register) that must file.
#'   `NULL` expects every company registered all year, whatever its form.
#' @param as_of The date the filings were fetched, for `overdue`. Default
#'   today.
#' @param cvr,start,end The columns of `filings` holding the CVR number and
#'   the accounting period. By default the first of `cvr` and `cvrnummer`, of
#'   `period_start` and `startdato`, and of `period_end` and `slutdato` that
#'   it has. Without a start column, `long_period` is `NA`.
#'
#' @return A tibble with one row per company and year without a report: `cvr`,
#'   `year`, `founded` (the day the first life span began), `long_first_year`,
#'   `long_period`, `due` (31 May of the year after), `overdue`, and the
#'   register's columns on 31 December, as in [cvr_register_at()]. The count
#'   per year -- `expected`, `filed`, `missing` and `missing_overdue` -- is in
#'   `attr(x, "coverage")`.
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
#' m <- cvr_missing_filings(register, hits, 2020:2024)
#' attr(m, "coverage")
#' m[m$overdue & !m$long_first_year & !m$long_period %in% TRUE,
#'   c("cvr", "year", "name", "form", "status")]
#' }
#'
#' @seealso [cvr_register_years()] for the companies of a year, and
#'   [cvr_query()] for the filings.
#' @family cvr_register
#' @export
cvr_missing_filings <- function(register, filings, year,
                                form = c(60L, 70L, 80L, 81L),
                                as_of = Sys.Date(),
                                cvr = NULL, start = NULL, end = NULL) {
  if (!is.list(register) || is.data.frame(register) ||
      !all(names(register) %in% .REGISTER_ALL))
    cli::cli_abort("{.arg register} must be a list of tables from {.fn cvr_register_tables}.")
  need <- c("lifespans", if (!is.null(form)) "forms")
  lacking <- setdiff(need, names(register))
  if (length(lacking))
    cli::cli_abort(c(
      "{.arg register} has no {.field {lacking}} table{?s}.",
      "i" = "Build the tables with {.arg tables} including {.val {need}}, or set {.code form = NULL} to expect every company."
    ))
  if (!is.data.frame(filings))
    cli::cli_abort("{.arg filings} must be a data frame of annual reports, such as the hits from {.fn cvr_hits}.")
  if (!is.null(form)) form <- .whole_numbers(form, "form")
  years <- .years_arg(year)
  as_of <- .parse_date(as_of, "as_of")

  # The filings: one key per company and year of period end.
  cvr <- .pick_col(filings, cvr, c("cvr", "cvrnummer"), "cvr", "filings")
  end <- .pick_col(filings, end, c("period_end", "slutdato"), "end", "filings")
  if (is.null(start)) {
    start <- intersect(c("period_start", "startdato"), names(filings))[1]
  } else {
    start <- .pick_col(filings, start, character(), "start", "filings")
  }
  f_id <- clean_cvr(filings[[cvr]])
  f_end <- .as_day(filings[[end]], end)
  f_start <- if (!is.na(start)) .as_day(filings[[start]], start) else NULL
  f_year <- as.integer(format(f_end, "%Y"))
  filed_key <- unique(paste(f_id, f_year))

  empty <- setdiff(years, f_year)
  if (length(empty))
    cli::cli_warn(c(
      "{.arg filings} has no report ending in {cli::qty(length(empty))}{?the year/the years} {empty}.",
      "i" = "Every company would be missing. Fetch the reports with {.fn cvr_query} for the years asked about."
    ))

  # The companies expected to file: registered all year, a form that files.
  y <- cvr_register_years(register, years)
  y <- y[y$active_all_year %in% TRUE, ]
  if (!is.null(form)) y <- y[y$form_code %in% form, ]
  filed <- paste(y$cvr, y$year) %in% filed_key

  coverage <- .coverage(y$year[!filed], y$year, years,
                        as_of > .due(years))

  m <- y[!filed, ]
  L <- register$lifespans
  first <- suppressWarnings(tapply(as.numeric(L$valid_from),
                                   as.character(L$cvr), min, na.rm = TRUE))
  first <- stats::setNames(as.vector(first), names(first))
  first[!is.finite(first)] <- NA
  founded <- as.Date(unname(first[m$cvr]))
  long_first <- founded > as.Date(sprintf("%d-06-30", m$year - 1L))

  dec31 <- as.numeric(as.Date(sprintf("%d-12-31", m$year)))
  long_period <- if (is.null(f_start)) {
    rep(NA, nrow(m))
  } else {
    .long_period(m$cvr, dec31, f_id, as.numeric(f_start), as.numeric(f_end))
  }
  due <- .due(m$year)

  drop <- c("cvr", "year", "first_day", "last_day", "days",
            "active_all_year", "new", "ceased")
  out <- tibble::as_tibble(c(
    list(cvr = m$cvr, year = m$year, founded = founded,
         long_first_year = long_first %in% TRUE, long_period = long_period,
         due = due, overdue = as_of > due),
    m[setdiff(names(m), drop)]
  ))
  attr(out, "coverage") <- coverage
  out
}

# The latest deadline for a report whose period ends in `year`: five months
# after 31 December.
.due <- function(year) as.Date(sprintf("%d-05-31", as.integer(year) + 1L))

# Per year: the companies expected, how many filed, how many did not, and how
# many of those were past the deadline.
.coverage <- function(missing_year, expected_year, years, overdue) {
  exp <- tabulate(match(expected_year, years), length(years))
  mis <- tabulate(match(missing_year, years), length(years))
  tibble::tibble(year = years, expected = exp, filed = exp - mis,
                 missing = mis, missing_overdue = ifelse(overdue, mis, 0L))
}

# For each (cvr, day), whether a filing of the company runs over the day and is
# longer than a year: the report that covers the year without ending in it.
.long_period <- function(cvr, day, f_id, f_start, f_end) {
  long <- !is.na(f_id) & !is.na(f_start) & !is.na(f_end) &
    f_end - f_start > 366
  out <- rep(FALSE, length(cvr))
  if (!any(long)) return(out)
  f_id <- f_id[long]; f_start <- f_start[long]; f_end <- f_end[long]
  for (i in seq_along(cvr)) {
    k <- f_id == cvr[i]
    out[i] <- any(f_start[k] <= day[i] & f_end[k] > day[i])
  }
  out
}
