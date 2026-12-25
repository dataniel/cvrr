# What has been published, found, kept and seen again
#
# A search and a download are two questions. What is there is asked once, of a
# service that asks to be used sparingly; which of it to have, and in which
# format, is asked as often as the work changes. So the answer to the first is
# a thing of its own, the hits: it is saved in the folder the reports go to,
# read again in another session, shown as reports and not as documents, and
# handed to fetch_reports() with the format wanted.

#' Find annual reports
#'
#' What the companies have published, and in which formats, without
#' downloading any of it. Look at the hits, keep them, and choose from them:
#' [fetch_reports()] takes them in place of CVR numbers, and searches no more.
#'
#' @section See them again:
#' With `path` the hits are saved as `hits.rds` in that folder, the one the
#' reports are downloaded to. [read_hits()] reads them in a later session, and
#' says which documents have come since. A later search with the same `path`
#' adds to them.
#'
#' @section One row per document:
#' A report is published in several formats, and each is a row, with its
#' `format`. Printed, the hits are shown as reports; `summary()` gives the same
#' as a tibble, one row per report, with `"downloaded"`, `"available"` or `NA`
#' for each format. A filing can also hold the minutes of the general meeting
#' or an account of why a report was filed again: those rows have
#' `annual_report = FALSE`, and [fetch_reports()] leaves them.
#'
#' @section Your address:
#' Erhvervsstyrelsen asks that requests identify their sender, so a search
#' needs your email address. Say it once, as `CVR_CONTACT=you@example.com` in
#' `.Renviron` or as `options(cvrr.contact = "you@example.com")`, or in each
#' call with `contact`.
#'
#' @param cvr CVR numbers, any number of them. They are cleaned with
#'   [clean_cvr()].
#' @param year The years the accounting periods end in, such as `2024` or
#'   `2020:2024`.
#' @param path Folder to keep the hits in. `NULL` (default) saves nothing.
#' @param contact Your email address. By default the option `cvrr.contact`, or
#'   else the environment variable `CVR_CONTACT`. See the section.
#'
#' @return A tibble of class `cvrr_hits` with one row per document: `cvr`,
#'   `period_start`, `period_end`, `format` (`"xbrl"`, `"pdf"` or `"xhtml"`),
#'   `published`, `annual_report`, `file` (the name the document has or would
#'   have), and the fields as the service gives them, such as `dokumenturl`.
#'   With `path` also `path`, where the document is or would be, and
#'   `downloaded`, whether it is there. The companies asked for are in
#'   `attr(, "asked")`.
#'
#' @examples
#' \dontrun{
#' hits <- find_reports(c("12345678", "87654321"), 2020:2024, "materiale")
#' hits                                  # which reports, in which formats
#'
#' # The reports that are not published as XBRL
#' s <- summary(hits)
#' s[is.na(s$xbrl), ]
#'
#' fetch_reports(hits)                   # the XBRL
#' fetch_reports(hits, type = "pdf")     # and the printed reports
#'
#' # In another session
#' hits <- read_hits("materiale")
#' fetch_reports(hits[hits$period_end >= "2023-01-01", ], type = "xhtml")
#' }
#'
#' @seealso [fetch_reports()] to download them.
#' @family reports
#' @importFrom cli cli_abort cli_alert_info cli_alert_success cli_warn
#' @export
find_reports <- function(cvr, year, path = NULL, contact = NULL) {
  .check_folder(path)
  if (is.data.frame(cvr))
    cli::cli_abort(c(
      "{.arg cvr} is a table, and must be CVR numbers.",
      "i" = "Hits are downloaded with {.fn fetch_reports}, which needs no new search."))
  if (missing(year) || is.null(year))
    cli::cli_abort("{.arg year} must be years, such as {.code 2025} or {.code 2015:2024}.")
  years <- .years_arg(year)
  known <- if (!is.null(path)) .read_hits(path)
  hits <- .search_reports(cvr, years, .contact(contact))
  if (!nrow(hits)) return(hits)
  hits <- .name_reports(hits, known)
  if (is.null(path)) return(hits)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  .save_hits(hits, path, known)
}

#' See the hits of an earlier search again
#'
#' [find_reports()] and [fetch_reports()] keep what they found in the folder
#' they were given. This reads it, all the searches in that folder together,
#' and looks at which documents are there now.
#'
#' @param path The folder, or the `hits.rds` in it.
#'
#' @return The hits, as from [find_reports()].
#'
#' @examples
#' \dontrun{
#' hits <- read_hits("materiale")
#' hits
#' fetch_reports(hits, type = "pdf")
#' }
#'
#' @seealso [find_reports()], [fetch_reports()].
#' @family reports
#' @importFrom cli cli_abort
#' @export
read_hits <- function(path) {
  if (!is.character(path) || length(path) != 1 || is.na(path) || !nzchar(path))
    cli::cli_abort("{.arg path} must be one folder.")
  if (!dir.exists(path) && basename(path) == .HITS_FILE) path <- dirname(path)
  if (!dir.exists(path))
    cli::cli_abort("There is no folder {.path {path}}.")
  hits <- .read_hits(path)
  if (is.null(hits))
    cli::cli_abort(c(
      "No hits are kept in {.path {path}}.",
      "i" = "{.fn find_reports} and {.fn fetch_reports} keep them in the folder given as {.arg path}."))
  .place_hits(hits, path)
}

# The formats a report is published in, by the mime type the service gives,
# and the ending each file has. A filing in XBRL is an XML file: the service
# says the one, and people the other.
.REPORT_TYPES <- c(xbrl = "application/xml", pdf = "application/pdf",
                   xhtml = "application/xhtml+xml")
.REPORT_EXT <- c(xbrl = "xml", pdf = "pdf", xhtml = "xhtml")

.HITS_FILE <- "hits.rds"

# The formats asked for, by any name they go by.
.report_types <- function(type, call = parent.frame()) {
  known <- names(.REPORT_TYPES)
  if (!is.character(type) || !length(type) || anyNA(type))
    cli::cli_abort("{.arg type} must be one or more of {.val {known}}, or {.val all}.",
                   call = call)
  t <- tolower(trimws(type))
  t[t == "xml"] <- "xbrl"
  if ("all" %in% t) return(known)
  unknown <- type[!t %in% known]
  if (length(unknown))
    cli::cli_abort(c(
      "{.arg type} must be one or more of {.val {known}}, or {.val all}.",
      "x" = "Not a format: {.val {unknown}}."), call = call)
  unique(t)
}

# A format as it is written in a sentence.
.type_name <- function(type) toupper(type)

.check_folder <- function(path, call = parent.frame()) {
  if (!is.null(path) && (!is.character(path) || length(path) != 1 ||
                         is.na(path) || !nzchar(path)))
    cli::cli_abort("{.arg path} must be one folder.", call = call)
}

# The sender of a request: said in the call, or once and for all.
.contact <- function(contact = NULL, call = parent.frame()) {
  if (is.null(contact)) contact <- getOption("cvrr.contact")
  if (is.null(contact)) contact <- Sys.getenv("CVR_CONTACT")
  if (!is.character(contact) || length(contact) != 1 || is.na(contact) ||
      !nzchar(trimws(contact)))
    cli::cli_abort(c(
      "A search needs {.arg contact}, your email address.",
      "i" = "Erhvervsstyrelsen asks that requests identify their sender.",
      "i" = "Say it once with {.code CVR_CONTACT=you@example.com} in {.file .Renviron}, or give {.arg contact}."),
      call = call)
  contact
}

# Each document's format, NA for one not among .REPORT_TYPES. The address
# settles it where the mime type is missing.
.document_format <- function(hits) {
  ext <- tolower(tools::file_ext(sub("[?#].*$", "", hits$dokumenturl)))
  by_ext <- names(.REPORT_EXT)[match(ext, .REPORT_EXT)]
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

# The key every other table opens with, and what a choice is made by, before
# the fields as the service names them. Those stay: they are what is
# documented by Erhvervsstyrelsen, and what cvr_download() reads.
.tidy_hits <- function(hits) {
  day <- function(v) as.Date(substr(as.character(v), 1, 10), optional = TRUE)
  has <- function(v) if (v %in% names(hits)) hits[[v]] else rep(NA_character_, nrow(hits))
  hits$cvrnummer <- as.character(hits$cvrnummer)
  first <- list(
    cvr = hits$cvrnummer,
    period_start = day(has("startdato")),
    period_end = day(hits$slutdato),
    format = .document_format(hits),
    published = day(has("offentliggoerelsestidspunkt")),
    annual_report = .is_annual_report(hits))
  asked <- attr(hits, "asked")
  rest <- as.list(hits)[setdiff(names(hits), names(first))]
  out <- tibble::as_tibble(c(first, rest))
  attr(out, "asked") <- asked
  class(out) <- c("cvrr_hits", class(out))
  out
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
  hits <- .tidy_hits(hits)

  a <- hits[hits$annual_report, ]
  # Who was asked for and how many reports each had, so that a company with
  # none can be named later: it has no row here to be missing from.
  attr(hits, "asked") <- tibble::tibble(
    cvr = cvr, from = min(years), to = max(years),
    reports = tabulate(match(unique(a[c("cvr", "period_end")])$cvr, cvr), n))
  reports <- nrow(unique(a[c("cvr", "period_end")]))
  with <- length(unique(a$cvr))
  f <- table(factor(a$format, names(.REPORT_TYPES)))
  f <- f[f > 0]
  f <- paste(f, .type_name(names(f)), collapse = ", ")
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
  ext <- unname(.REPORT_EXT[.document_format(hits)])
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
    return(.tidy_hits(tibble::as_tibble(h)))
  if (strict)
    cli::cli_abort(c(
      "{.file {f}} is not a record from {.fn find_reports}, and would be overwritten.",
      "i" = "Move it, or choose another {.arg path}."))
  NULL
}

# Where each document is or would be. Whether it is there is read off the
# disk, for files come and go between sessions, and a folder is moved.
.place_hits <- function(hits, path) {
  hits$path <- file.path(path, hits$file)
  hits$downloaded <- file.exists(hits$path)
  hits
}

# Writes the folder's record, this call's hits and the earlier ones, and
# returns this call's.
.save_hits <- function(hits, path, known = .read_hits(path)) {
  hits <- .place_hits(hits, path)
  all <- hits
  if (!is.null(known)) {
    asked <- unique(rbind(attr(known, "asked"), attr(hits, "asked")))
    known <- known[!known$dokumenturl %in% hits$dokumenturl, ]
    all <- tibble::as_tibble(data.table::rbindlist(
      list(.place_hits(known, path), hits), fill = TRUE))
    attr(all, "asked") <- asked
    all <- .tidy_hits(all)
  }
  saveRDS(all, file.path(path, .HITS_FILE))
  hits
}

#' @export
summary.cvrr_hits <- function(object, ...) {
  a <- as.data.frame(object)[object$annual_report %in% TRUE, , drop = FALSE]
  key <- paste(a$cvr, a$period_end)
  k <- unique(key)
  out <- a[match(k, key), c("cvr", "period_start", "period_end")]
  # The latest, for a report filed again is the later one.
  out$published <- as.Date(as.vector(tapply(
    as.numeric(a$published), factor(key, k), function(v)
      if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE))), origin = "1970-01-01")
  # A document in a format is a filing of it, so the most of one format is how
  # often the report was filed.
  per <- table(factor(key, k), factor(a$format, names(.REPORT_TYPES)))
  out$filings <- pmax(1L, as.integer(apply(per, 1, max)))
  here <- if ("downloaded" %in% names(a)) a$downloaded %in% TRUE else rep(FALSE, nrow(a))
  for (f in names(.REPORT_TYPES)) {
    out[[f]] <- ifelse(k %in% key[here & a$format %in% f], "downloaded",
                       ifelse(k %in% key[a$format %in% f], "available", NA_character_))
  }
  out <- out[order(out$cvr, out$period_end), , drop = FALSE]
  tibble::as_tibble(out)
}

#' @export
print.cvrr_hits <- function(x, ...) {
  if (!all(c("cvr", "period_end", "format", "annual_report") %in% names(x)))
    return(NextMethod())
  s <- summary(x)
  years <- range(as.integer(format(s$period_end, "%Y")), -Inf, Inf, finite = TRUE)
  some <- function(n, one, more) paste(format(n, big.mark = ","), if (n == 1) one else more)
  right <- paste(c(some(nrow(s), "report", "reports"),
                   some(length(unique(s$cvr)), "company", "companies"),
                   if (nrow(s)) paste(unique(years), collapse = "-")), collapse = "  \u00b7  ")
  cat(cli::rule(left = cli::style_bold("Annual reports found"), right = right), "\n", sep = "")

  if (nrow(s) && nrow(s) <= 12L) {
    show <- data.frame(cvr = s$cvr, year_end = format(s$period_end),
                       published = format(s$published))
    for (f in names(.REPORT_TYPES)) show[[f]] <- ifelse(is.na(s[[f]]), "-", s[[f]])
    if (any(s$filings > 1))
      show$note <- ifelse(s$filings > 1, paste("filed", s$filings, "times"), "")
    print(show, row.names = FALSE, right = FALSE)
  } else if (nrow(s)) {
    y <- format(s$period_end, "%Y")
    show <- data.frame(year_end = sort(unique(y)))
    show$reports <- as.vector(table(y))
    for (f in names(.REPORT_TYPES)) {
      there <- as.vector(tapply(!is.na(s[[f]]), y, sum))
      have <- as.vector(tapply(s[[f]] %in% "downloaded", y, sum))
      show[[f]] <- if (any(have > 0)) paste(have, "of", there) else there
    }
    print(show, row.names = FALSE)
    if (any(s$xbrl %in% "downloaded" | s$pdf %in% "downloaded" | s$xhtml %in% "downloaded"))
      cat(cli::col_grey("Downloaded of those published. "), "\n", sep = "")
  }

  # Asked for, and with no report in any search. Not the companies a filter
  # took out of the table: they had one.
  asked <- attr(x, "asked")
  none <- setdiff(asked$cvr[asked$reports == 0], asked$cvr[asked$reports > 0])
  if (length(none))
    cat("No report: ", paste(utils::head(none, 5), collapse = ", "),
        if (length(none) > 5) paste(" and", length(none) - 5, "more"), "\n", sep = "")

  # What there is still to have, most useful first.
  folder <- if ("path" %in% names(x)) unique(dirname(x$path))
  left <- names(.REPORT_TYPES)[vapply(names(.REPORT_TYPES), function(f)
    any(s[[f]] %in% "available"), NA)]
  nxt <- if (!length(left) && length(folder) == 1)
    sprintf("read_reports(\"%s\")", folder) else if (length(left))
      sprintf("fetch_reports(x%s, type = \"%s\")",
              if (length(folder) == 1) "" else ", path = \"folder\"", left[1])
  if (length(nxt)) cat(cli::col_grey(paste0("Next: ", nxt)), "\n", sep = "")
  cat(cli::col_grey("One row per document in x, one per report in summary(x)."), "\n", sep = "")
  invisible(x)
}
