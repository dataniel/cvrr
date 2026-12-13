# Step 1 of 3: the text of the PDFs
#
# Reading accounts out of PDFs is three steps: the text, the statements in it
# checked, and what is wanted taken out. The first is by far the slowest where
# pages are scanned, and it never changes, so it is a step of its own, to be
# kept and used again.

#' The text of PDFs, scanned pages recognised
#'
#' @description
#' The first of three steps: `pdf_text()` reads the words of every page and
#' their places, [pdf_verify()] finds the statements in them and checks them,
#' and [pdf_extract()] takes out the income statement, the balance sheet, the
#' cash flow, the fixed assets or the equity, tidy and verified.
#'
#' A page that is a picture, scanned or pasted in, is recognised with the
#' package tesseract, on the machine: nothing leaves it. That takes time, a
#' few seconds a page, so keep what `pdf_text()` gives with [saveRDS()] and
#' start from it the next time.
#'
#' @param path PDF files, or folders of them. Accounts in several documents,
#'   as the statements in one and the notes in another, go in one folder for
#'   each company, with the year in the file name where the document does not
#'   say.
#' @param cores Processes to read with. A single file has its pages shared
#'   between them.
#' @param ocr Recognise pages that are pictures? Needs the package tesseract,
#'   with Danish (`tesseract::tesseract_download("dan")`) or English.
#'
#' @return An object of class `cvrr_pdf_text`: `files`, one row per file with
#'   `pages`, `scanned` (pages recognised) and `state` (`"ok"`, `"scanned"`
#'   where its pictures could not be read, or `"not a pdf"`), and `pages`,
#'   the words of each page by file.
#'
#' @seealso [pdf_verify()], the next step.
#' @examples
#' \dontrun{
#' t <- pdf_text("internt", cores = 4)
#' saveRDS(t, "internt-tekst.rds")      # scanned pages are recognised once
#' a <- pdf_verify(t)
#' pdf_extract(a, "income")
#' }
#' @export
pdf_text <- function(path, cores = 1, ocr = TRUE) {
  call <- environment()
  if (!isTRUE(ocr) && !isFALSE(ocr)) cli::cli_abort("{.arg ocr} must be {.code TRUE} or {.code FALSE}.")
  files <- .pdf_files(path, call)
  cores <- .check_cores(cores, call)
  cache <- if (ocr) .pdf_ocr_cache()
  if (is.null(cache)) cache <- FALSE
  # One file alone: its pages are shared between the processes instead.
  if (ocr && cores > 1L && length(files) == 1L) {
    old <- options(cvrr.ocr_cores = cores)
    on.exit({ options(old); .pdf_ocr_close() }, add = TRUE)
  }
  pages <- .run_portions(rep(1L, length(files)), function(i) files[i], .pdf_text_file,
                         ocr = ocr, cache = cache, label = "Reading PDFs", cores = cores)
  names(pages) <- NULL
  n <- vapply(pages, function(p) if (is.null(p)) 0L else length(p), 1L)
  scanned <- vapply(pages, function(p) length(attr(p, "ocr")), 1L)
  words <- vapply(pages, function(p) if (is.null(p)) 0L else sum(vapply(p, nrow, 1L)), 1L)
  state <- ifelse(n == 0, "not a pdf", ifelse(words < 20 * n, "scanned", "ok"))
  if (any(state == "not a pdf"))
    cli::cli_warn("{sum(state == 'not a pdf')} file{?s} could not be read as PDF: {.file {basename(files[state == 'not a pdf'])}}.")
  if (any(state == "scanned"))
    cli::cli_warn(c(
      "{sum(state == 'scanned')} file{?s} {?is/are} scanned and {?has/have} no text to read: {.file {basename(files[state == 'scanned'])}}.",
      "i" = if (ocr && !.pdf_can_ocr())
        "Install the package {.pkg tesseract} to read them; nothing leaves the machine."
      else "The figures are a picture that could not be read. They are left out."))
  names(pages) <- files
  out <- list(files = tibble::tibble(file = files, pages = n, scanned = scanned, state = state),
              pages = pages)
  class(out) <- "cvrr_pdf_text"
  out
}

# One file, in a process of its own.
.pdf_text_file <- function(f, ocr = TRUE, cache = NULL) {
  if (!isFALSE(cache) && !is.null(cache)) {
    old <- options(cvrr.ocr_cache = cache)
    on.exit(options(old), add = TRUE)
  }
  .pdf_words(f, ocr, focus = FALSE)
}

#' @export
print.cvrr_pdf_text <- function(x, ...) {
  f <- x$files
  cat(sprintf("%d PDF file%s, %d page%s, %d recognised from pictures.\n", nrow(f), if (nrow(f) == 1) "" else "s",
              sum(f$pages), if (sum(f$pages) == 1) "" else "s", sum(f$scanned)))
  bad <- f$state != "ok"
  if (any(bad)) cli::cli_alert_warning("Not read: {.file {basename(f$file[bad])}}.")
  cli::cli_text(cli::col_grey("Next: {.code pdf_verify(x)}."))
  invisible(x)
}
