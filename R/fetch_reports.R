# The reports themselves, in the formats wanted
#
# The daily call: from CVR numbers and years, or from hits found earlier, to
# files in a folder. The search and the record of it are in find_reports.R,
# the transfer in cvr_search.R.

#' Fetch annual reports
#'
#' From a list of CVR numbers and years to the annual reports in a folder, in
#' one call. It searches Erhvervsstyrelsens distribution service, downloads
#' what it finds in the format you want, and keeps a record of everything it
#' found, ready for [read_reports()].
#'
#' @section In one call, or in two:
#' With CVR numbers it searches and downloads. To look before you download,
#' search with [find_reports()] and give the hits in place of the CVR numbers.
#' The hits are kept in the folder, so another format can be fetched later
#' without a new search:
#'
#' ```r
#' fetch_reports(c("12345678", "87654321"), 2020:2024, "materiale")
#'
#' hits <- read_hits("materiale")            # another day
#' fetch_reports(hits, type = "pdf")         # the same reports, as printed
#' fetch_reports(hits, 2024, type = "all")   # one year, every format
#' ```
#'
#' @section Formats:
#' * `"xbrl"` is the filing as data, an XML file, and what [read_reports()]
#'   reads best.
#' * `"pdf"` is the report as printed. [pdf_text()] reads it.
#' * `"xhtml"` is what listed companies file; there is no parser for it here.
#' * `"all"` is all three.
#'
#' Not every report exists in every format, and the function says how many lack
#' the ones asked for. With `fallback = TRUE` the formats are an order of
#' preference, and each report comes in the first it is published in:
#' `type = c("xbrl", "pdf"), fallback = TRUE` is the XBRL, and the PDF only
#' for the reports that have none.
#'
#' @section What is decided for you:
#' * The CVR numbers are cleaned with [clean_cvr()] and split into the
#'   batches of 1000 the service allows, and every hit is fetched, however
#'   many there are.
#' * Only annual reports are downloaded. A filing can also hold the minutes of
#'   the general meeting or an account of why a report was filed again; those
#'   are in the hits, but are not downloaded.
#' * A file is named by company and the end of the accounting period,
#'   `12345678_2024-12-31.xml`. A report filed again for the same period gets
#'   `_2`, in the order the reports were published.
#' * A file that is already there is not downloaded again. An interrupted run,
#'   or one where some downloads failed, is finished by running the same call
#'   once more.
#' * A download that fails for a passing reason is tried again, and what
#'   arrives is looked at: a page that says the document is not there is not
#'   kept as a report.
#'
#' @param cvr CVR numbers, any number of them; or hits from [find_reports()],
#'   [read_hits()], [cvr_hits()] or an earlier call.
#' @param year The years the accounting periods end in, such as `2024` or
#'   `2020:2024`. With hits it is optional, and keeps those years.
#' @param path Folder to download to. Created if it does not exist. With hits
#'   that were kept in a folder, that folder by default. With CVR numbers and
#'   `NULL`, nothing is downloaded, as with [find_reports()].
#' @param type Formats to download: `"xbrl"` (default), `"pdf"`, `"xhtml"`,
#'   several of them, or `"all"`.
#' @param contact Your email address, for the search. By default the option
#'   `cvrr.contact` or the environment variable `CVR_CONTACT`; see
#'   [find_reports()]. Not used with hits.
#' @param sleep Seconds from the start of one download to the start of the
#'   next, at least 1.
#' @param fallback Are the formats in `type` an order of preference, one for
#'   each report? `FALSE` (default) downloads every one of them.
#'
#' @return The hits, as from [find_reports()]: one row per document found,
#'   *also* those in a format that was not downloaded, with `path` and
#'   `downloaded`. They are saved as `hits.rds` in the folder as well, and a
#'   later call with the same `path` adds to that file.
#'
#' @examples
#' \dontrun{
#' fetch_reports(c("12345678", "87654321"), 2020:2024, "materiale",
#'               contact = "you@example.com")
#' d <- read_reports("materiale")
#'
#' # Every report in the best format it has
#' fetch_reports("12345678", 2015:2024, "materiale",
#'               type = c("xbrl", "pdf"), fallback = TRUE)
#'
#' # Search first, choose, and download
#' hits <- find_reports("12345678", 2020:2024, "materiale")
#' fetch_reports(hits[hits$period_end >= "2023-01-01", ], type = "pdf")
#' }
#'
#' @seealso [find_reports()] to look first, and [read_reports()] for the next
#'   step. [cvr_query()], [cvr_search()], [cvr_hits()] and [cvr_download()]
#'   are the steps one by one.
#' @family reports
#' @importFrom cli cli_abort cli_alert_warning
#' @export
fetch_reports <- function(cvr, year = NULL, path = NULL, type = "xbrl",
                          contact = NULL, sleep = 3, fallback = FALSE) {
  # Everything that can be wrong with the call is found before the search: a
  # large one takes minutes.
  type <- .report_types(type)
  .check_folder(path)
  if (!is.numeric(sleep) || length(sleep) != 1 || is.na(sleep) || sleep < 1)
    cli::cli_abort("{.arg sleep} must be at least 1 second to keep the load on the API polite.")
  if (!isTRUE(fallback) && !isFALSE(fallback))
    cli::cli_abort("{.arg fallback} must be {.code TRUE} or {.code FALSE}.")

  if (is.data.frame(cvr)) {
    hits <- .hits_given(cvr, year, path)
    if (is.null(path)) path <- .hits_folder(cvr)
    known <- .read_hits(path)
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
    # Saved before the downloads as well as after, so that a run stopped
    # halfway still leaves the record of what was found.
    hits <- .save_hits(.name_reports(hits, known), path, known)
  } else {
    if (is.null(year))
      cli::cli_abort("{.arg year} must be years, such as {.code 2025} or {.code 2015:2024}.")
    hits <- find_reports(cvr, year, path, contact)
    if (!nrow(hits) || is.null(path)) return(hits)
  }

  want <- .wanted_documents(hits, type, fallback)
  if (any(want)) {
    .download_documents(hits[want, ], path, hits$file[want], sleep, "skip")
    hits <- .save_hits(hits, path)
  }
  hits
}

# Hits as they were given, checked, and cut to the years.
.hits_given <- function(hits, year, path, call = parent.frame()) {
  gone <- setdiff(c("cvrnummer", "slutdato", "dokumenturl"), names(hits))
  if (length(gone))
    cli::cli_abort(c(
      "{cli::qty(length(gone))}The hits lack the column{?s} {.field {gone}}.",
      "i" = "Give CVR numbers as a vector, or hits from {.fn find_reports}, {.fn read_hits} or {.fn cvr_hits}."),
      call = call)
  if (is.null(path) && is.null(.hits_folder(hits)))
    cli::cli_abort("{.arg path} must say where to download the hits to.", call = call)
  if (!nrow(hits))
    cli::cli_abort("The hits are empty -- there are no documents to download.", call = call)
  hits <- .tidy_hits(tibble::as_tibble(hits))
  if (is.null(year)) return(hits)
  years <- .years_arg(year)
  hits <- hits[as.integer(format(hits$period_end, "%Y")) %in% years, ]
  if (!nrow(hits))
    cli::cli_abort("None of the hits are for {.or {years}}.", call = call)
  hits
}

# The folder hits were kept in, or NULL where they were in none or in several.
.hits_folder <- function(hits) {
  if (!"path" %in% names(hits)) return(NULL)
  at <- unique(dirname(hits$path[!is.na(hits$path)]))
  if (length(at) == 1) at
}

# Which documents to have: the annual reports in the formats asked for, or
# with `fallback` each report in the first of them it is published in. The
# reports that are in none of them are counted out loud.
.wanted_documents <- function(hits, type, fallback) {
  report <- paste(hits$cvr, hits$period_end)
  rank <- match(hits$format, type)
  want <- hits$annual_report & !is.na(rank)
  if (fallback && any(want)) {
    best <- tapply(rank[want], report[want], min)
    want <- want & rank == best[report]
    want[is.na(want)] <- FALSE
  }
  without <- setdiff(report[hits$annual_report], report[want])
  if (length(without)) {
    other <- hits$format[hits$annual_report & report %in% without]
    other <- intersect(names(.REPORT_TYPES), other)
    asked <- .type_name(type)
    have <- .type_name(other)
    cli::cli_alert_warning(c(
      "{length(without)} report{?s} {?is/are} not there as {.or {asked}}",
      if (length(other)) ", only as {.or {have}}: {.code type = \"{other[1]}\"} fetches {cli::qty(length(without))}{?it/them}",
      "."))
  }
  want
}
