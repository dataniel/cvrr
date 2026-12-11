#' Fetch annual reports
#'
#' From a list of CVR numbers and years to the annual reports in a folder, in
#' one call. It searches Erhvervsstyrelsens distribution service, downloads
#' what it finds, and keeps a record of everything it found, ready for
#' [read_reports()].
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
#'
#' @section The hits:
#' The function returns the hits, one row per document found, *also* those in
#' a format that was not downloaded. They are saved as `hits.rds` in `path` as
#' well, and a later call with the same `path` adds to that file.
#'
#' Without `path` nothing is downloaded and nothing is saved. Look at the
#' hits, filter them, save them, and give them back in place of the CVR
#' numbers to download them without searching again.
#'
#' @section Formats:
#' `"xml"` is XBRL, the only format [read_reports()] can read. `"pdf"` is the
#' report as printed. `"xhtml"` is what listed companies file; there is no
#' parser for it here. Not every report exists in every format, and the
#' function says how many lack the ones asked for.
#'
#' @param cvr CVR numbers, any number of them; or hits from an earlier call,
#'   or from [cvr_hits()], to download.
#' @param year The years the accounting periods end in, such as `2024` or
#'   `2020:2024`. Not used with hits.
#' @param path Folder to download to. Created if it does not exist. `NULL`
#'   (default) searches only.
#' @param type Formats to download: `"xml"` (default), `"pdf"`, `"xhtml"`, or
#'   several of them.
#' @param contact Your email address. Erhvervsstyrelsen asks that requests
#'   identify their sender; see [cvr_search()]. Not used with hits.
#' @param sleep Seconds between downloads, at least 1.
#'
#' @return A tibble with one row per document found, as from [cvr_hits()],
#'   with `file`, the name the document has or would have. With `path` also
#'   `path`, where that is, and `downloaded`, whether it is there.
#'
#' @examples
#' \dontrun{
#' fetch_reports(c("12345678", "87654321"), 2020:2024, "materiale",
#'               contact = "you@example.com")
#' d <- read_reports("materiale")
#'
#' # Both the figures and the printed report
#' fetch_reports("12345678", 2024, "materiale", type = c("xml", "pdf"),
#'               contact = "you@example.com")
#'
#' # Search first, download later
#' hits <- fetch_reports("12345678", 2020:2024, contact = "you@example.com")
#' hits <- hits[hits$slutdato >= "2023-01-01", ]
#' fetch_reports(hits, path = "materiale", type = "pdf")
#' }
#'
#' @seealso [read_reports()] for the next step. [cvr_query()],
#'   [cvr_search()], [cvr_hits()] and [cvr_download()] are the steps one by
#'   one.
#' @family reports
#' @importFrom cli cli_abort cli_alert_info cli_alert_success cli_alert_warning
#' @export
fetch_reports <- function(cvr, year = NULL, path = NULL, type = "xml",
                          contact = NULL, sleep = 3) {
  # Everything that can be wrong with the call is found before the search: a
  # large one takes minutes.
  unknown <- setdiff(type, names(.REPORT_TYPES))
  if (!is.character(type) || !length(type) || length(unknown))
    cli::cli_abort(c(
      "{.arg type} must be one or more of {.val {names(.REPORT_TYPES)}}.",
      "x" = if (length(unknown)) "Not a format: {.val {unknown}}."))
  if (!is.null(path) && (!is.character(path) || length(path) != 1 ||
                         is.na(path) || !nzchar(path)))
    cli::cli_abort("{.arg path} must be one folder, or {.code NULL} to search only.")
  if (!is.numeric(sleep) || length(sleep) != 1 || is.na(sleep) || sleep < 1)
    cli::cli_abort("{.arg sleep} must be at least 1 second to keep the load on the API polite.")
  known <- if (!is.null(path)) .read_hits(path)

  if (is.data.frame(cvr)) {
    gone <- setdiff(c("cvrnummer", "slutdato", "dokumenturl"), names(cvr))
    if (length(gone))
      cli::cli_abort(c(
        "{cli::qty(length(gone))}The hits lack the column{?s} {.field {gone}}.",
        "i" = "Give CVR numbers as a vector, or hits from {.fn fetch_reports} or {.fn cvr_hits}."))
    if (!is.null(year))
      cli::cli_abort(c(
        "{.arg year} is for a search, and {.arg cvr} is hits already found.",
        "i" = "Filter the hits on {.field slutdato} instead."))
    if (is.null(path))
      cli::cli_abort("{.arg path} must say where to download the hits to.")
    if (!nrow(cvr))
      cli::cli_abort("The hits are empty -- there are no documents to download.")
    hits <- tibble::as_tibble(cvr)
  } else {
    if (is.null(year))
      cli::cli_abort("{.arg year} must be years, such as {.code 2025} or {.code 2015:2024}.")
    hits <- .search_reports(cvr, .years_arg(year), contact)
    if (!nrow(hits)) return(hits)
  }

  hits$cvrnummer <- as.character(hits$cvrnummer)
  hits <- .name_reports(hits, known)
  if (is.null(path)) return(hits)

  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  # Saved before the downloads as well as after, so that a run stopped halfway
  # still leaves the record of what was found.
  hits <- .save_hits(hits, known, path)

  format <- .document_format(hits)
  annual <- .is_annual_report(hits)
  want <- annual & format %in% type
  report <- paste(hits$cvrnummer, hits$slutdato)
  without <- setdiff(report[annual], report[want])
  if (length(without)) {
    other <- sort(unique(stats::na.omit(format[annual & report %in% without])))
    cli::cli_alert_warning(
      "{length(without)} report{?s} {?is/are} not there as {.or {type}}, only as {.or {other}}.")
  }
  if (any(want)) {
    .download_documents(hits[want, ], path, hits$file[want], sleep, "skip")
    hits <- .save_hits(hits, known, path)
  }
  hits
}

# The formats a report is published in, by the mime type the service gives.
.REPORT_TYPES <- c(xml = "application/xml", pdf = "application/pdf",
                   xhtml = "application/xhtml+xml")

.HITS_FILE <- "hits.rds"

# Each document's format, NA for one not among .REPORT_TYPES. The address
# settles it where the mime type is missing.
.document_format <- function(hits) {
  ext <- tolower(tools::file_ext(sub("[?#].*$", "", hits$dokumenturl)))
  by_ext <- ifelse(ext %in% names(.REPORT_TYPES), ext, NA_character_)
  if (!"dokumentmimetype" %in% names(hits)) return(by_ext)
  mime <- hits$dokumentmimetype
  ifelse(is.na(mime), by_ext,
         names(.REPORT_TYPES)[match(mime, .REPORT_TYPES)])
}

# A filing also holds minutes and explanations, in the same list and mostly in
# the same format as the report.
.is_annual_report <- function(hits) {
  if (!"dokumenttype" %in% names(hits)) return(rep(TRUE, nrow(hits)))
  is.na(hits$dokumenttype) | toupper(hits$dokumenttype) == "AARSRAPPORT"
}

.search_reports <- function(cvr, years, contact) {
  cvr <- clean_cvr(cvr)
  blank <- is.na(cvr) | !nzchar(cvr)
  if (any(blank))
    cli::cli_warn("{sum(blank)} empty CVR number{?s} left out.")
  cvr <- unique(cvr[!blank])
  if (!length(cvr))
    cli::cli_abort("{.arg cvr} holds no CVR numbers.")
  .check_cvr(cvr)

  n <- length(cvr)
  span <- paste(unique(range(years)), collapse = "-")
  cli::cli_alert_info("Searching for the annual reports of {n} compan{?y/ies}, {span}.")
  batches <- split(cvr, ceiling(seq_along(cvr) / 1000))
  found <- vector("list", length(batches))
  for (i in seq_along(batches)) {
    if (i > 1) Sys.sleep(1)
    q <- cvr_query(batches[[i]], sprintf("%d-01-01", min(years)),
                   sprintf("%d-12-31", max(years)))
    r <- suppressMessages(cvr_search(q, contact = contact, scroll = TRUE))
    if (length(r$hits$hits)) found[[i]] <- suppressMessages(cvr_hits(r))
  }
  hits <- tibble::as_tibble(data.table::rbindlist(found, fill = TRUE))
  # The query spans the years; the ones in between that were not asked for go.
  if (nrow(hits))
    hits <- hits[as.integer(substr(hits$slutdato, 1, 4)) %in% years, ]
  if (!nrow(hits)) {
    cli::cli_warn("No annual reports were found for {cli::qty(n)}{?this/these} compan{?y/ies}, {span}.")
    return(hits)
  }

  a <- hits[.is_annual_report(hits), ]
  reports <- nrow(unique(a[c("cvrnummer", "slutdato")]))
  with <- length(unique(a$cvrnummer))
  f <- table(.document_format(a))
  f <- paste(f, names(f), collapse = ", ")
  cli::cli_alert_success(
    "Found {reports} annual report{?s} from {with} of {n} compan{?y/ies} ({f}).")
  hits
}

# The file each document has in the folder: company, period and format.
#
# The name has to be the same the next time, or "already there" would be said
# of the wrong file. So reports for the same period are numbered by when they
# were published and not in the order the service returned them, formats are
# numbered apart, and a document the folder already knows keeps its name.
.name_reports <- function(hits, known = NULL) {
  if (!"file" %in% names(hits)) hits$file <- NA_character_
  if (!is.null(known)) {
    i <- match(hits$dokumenturl, known$dokumenturl)
    taken <- is.na(i) & hits$file %in% known$file
    hits$file[taken] <- NA
    hits$file[!is.na(i)] <- known$file[i[!is.na(i)]]
  }
  new <- which(is.na(hits$file))
  if (!length(new)) return(hits)

  stem <- paste(hits$cvrnummer, substr(hits$slutdato, 1, 10), sep = "_")
  other <- !.is_annual_report(hits)
  stem[other] <- paste(stem[other], tolower(hits$dokumenttype[other]), sep = "_")
  stem <- gsub('[/\\\\:*?"<>|]+', "-", stem)
  ext <- .document_format(hits)
  raw <- tools::file_ext(sub("[?#].*$", "", hits$dokumenturl))
  ext <- ifelse(is.na(ext), raw, ext)
  ext <- ifelse(nzchar(ext), paste0(".", ext), "")

  when <- if ("offentliggoerelsestidspunkt" %in% names(hits))
    as.character(hits$offentliggoerelsestidspunkt) else rep(NA_character_, nrow(hits))
  used <- new.env(hash = TRUE)
  for (f in c(known$file, hits$file[!is.na(hits$file)])) used[[f]] <- TRUE
  for (i in new[order(when[new], hits$dokumenturl[new])]) {
    k <- 1L
    f <- paste0(stem[i], ext[i])
    while (!is.null(used[[f]])) {
      k <- k + 1L
      f <- paste0(stem[i], "_", k, ext[i])
    }
    used[[f]] <- TRUE
    hits$file[i] <- f
  }
  hits
}

# The record of an earlier call in the same folder, or NULL. `strict` for a
# caller about to write to it: a file of that name that is something else is
# not overwritten.
.read_hits <- function(path, strict = TRUE) {
  f <- file.path(path, .HITS_FILE)
  if (!file.exists(f)) return(NULL)
  h <- tryCatch(readRDS(f), error = function(e) NULL)
  if (is.data.frame(h) &&
      all(c("cvrnummer", "slutdato", "dokumenturl", "file") %in% names(h)))
    return(tibble::as_tibble(h))
  if (strict)
    cli::cli_abort(c(
      "{.file {f}} is not a record from {.fn fetch_reports}, and would be overwritten.",
      "i" = "Move it, or choose another {.arg path}."))
  NULL
}

# Writes the folder's record, this call's hits and the earlier ones, and
# returns this call's. Whether a document is there is read off the disk.
.save_hits <- function(hits, known, path) {
  hits$path <- file.path(path, hits$file)
  hits$downloaded <- file.exists(hits$path)
  all <- hits
  if (!is.null(known)) {
    known <- known[!known$dokumenturl %in% hits$dokumenturl, ]
    known$path <- file.path(path, known$file)
    known$downloaded <- file.exists(known$path)
    all <- tibble::as_tibble(data.table::rbindlist(list(known, hits), fill = TRUE))
  }
  saveRDS(all, file.path(path, .HITS_FILE))
  hits
}
