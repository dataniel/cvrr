# What failed, and why, so that it can be put right
#
# pdf_verify() asks some thirty things of each report, and a report is
# unverified if one that counts says no. That is the right rule for data, and
# a poor guide to work: a report can fail because a page was a bad scan,
# because a statement was not found at all, because one note in thirty is a
# krone out, or because the accounts do not hold together. Each asks for
# something else. So each no is given its cause, how much it matters, and where
# to look, and the list is ranked so that what is quickest to settle, and what
# matters most, comes first.

#' What failed in the printed accounts, why, and where to look
#'
#' @description
#' One row for each check of [pdf_verify()] that said no, with its cause, how
#' much it is off by, and the file and pages to open; ranked so that the
#' reports nearest to verified, and the largest differences, come first. A
#' report fails for one of a few reasons, and each asks for something else:
#'
#' * `"not found"`: a statement was not found, or a scanned report was read for
#'   its income statement only. Nothing was checked, so nothing is wrong yet:
#'   look at the report to see if it has one.
#' * `"unit"`: two figures a thousand apart, as total assets of 8.548.130.000
#'   held against the 8.548.130 filed. One of them was read in thousands that
#'   is in kroner, or the other way round: the reading is wrong, not the
#'   accounts, and the size of the difference means nothing.
#' * `"scan"`: the figures the check is about were recognised from a picture.
#'   A digit read wrong looks like any other, so the first thing to suspect is
#'   the reading, not the accounts. [pdf_text()] with RapidOCR may read it
#'   better.
#' * `"small"`: off by less than half a per cent of the total assets. A note
#'   that is a rounding out, or a line of a few kroner missed: the report is
#'   right in what matters, and one look settles it.
#' * `"material"`: off by more than that. Either a figure was misread or put on
#'   the wrong line, or the accounts do not hold together. Both are worth the
#'   look.
#' * `"unknown size"`: the check could not say by how much, as a statement
#'   that does not add up somewhere in its lines.
#'
#' Half a per cent of the total assets is the bound because it is about the
#' smallest an auditor would call material in accounts of this size; with no
#' balance sheet read, the size is not known.
#'
#' @param x What [pdf_verify()] returned.
#' @param advice Include the checks that do not count against a report (see
#'   the checks in [pdf_verify()])? `FALSE` by default: those are for looking
#'   into, not for putting right.
#'
#' @return A tibble with one row per check that said no: `cvr`, `name`,
#'   `period_end`, `check`, `counts` (does it make the report unverified?),
#'   `cause`, `diff` (what it is off by, in the report's currency, `NA` where
#'   that is not known), `share` (`diff` over the total assets), `detail` (as
#'   in `checks`), `others` (how many other checks that count said no for the
#'   same report), `ocr` and `corrected` (were the figures recognised from a
#'   picture, and how many of them did the sums put right), `file` and `pages`
#'   (where the figures are). Its attribute `"reports"` has one row per report
#'   with its `why`: `"verified"` or the cause that most explains it.
#'
#' @seealso [pdf_verify()], whose `checks` this sorts; [pdf_write()], which
#'   puts it in a sheet of its own.
#' @examples
#' \dontrun{
#' a <- pdf_verify(pdf_text("internt"))
#' r <- pdf_review(a)
#' table(r$cause)
#' # The reports that one look would settle
#' r[r$cause == "small" & r$others == 0, ]
#' }
#' @export
pdf_review <- function(x, advice = FALSE) {
  if (!isTRUE(advice) && !isFALSE(advice)) cli::cli_abort("{.arg advice} must be {.code TRUE} or {.code FALSE}.")
  x <- .checked_pdfs(x)
  .pdf_review(x$reports, x$accounts, x$movements, x$tax, x$checks, advice, x$key_figures)
}

# Half a per cent of the total assets: below it a difference is "small".
.PDF_SMALL <- 0.005

# Which statements each check is about, for the pages to open and for whether
# its figures were recognised from a picture.
.PDF_CHECK_PARTS <- list(
  "income statement adds up" = "income", "balance sheet adds up" = c("assets", "liabilities"),
  "assets equal liabilities" = c("assets", "liabilities"), "cash flow adds up" = "cash flow",
  "cash as in the balance sheet" = c("cash flow", "assets"),
  "equity as in the balance sheet" = c("equity", "liabilities"),
  "result carried over" = c("income", "cash flow", "equity"), "notes add up" = "notes",
  "notes add up in themselves" = "notes", "columns agree" = c("income", "assets", "liabilities", "notes"),
  "assets in the balance sheet" = c("movements", "assets"), "result as filed" = "income",
  "gross profit as filed" = "income", "assets as filed" = "assets", "period as filed" = character(),
  "gross profit is specified" = "income", "depreciation agrees" = c("movements", "income"),
  "last year as reported then" = c("income", "assets", "liabilities"),
  "taxable income adds up" = "tax", "tax at the rate" = "tax", "tax depreciation agrees" = "tax",
  "depreciation in the computation agrees" = c("tax", "income"),
  "deferred tax as in the balance sheet" = c("tax", "liabilities"),
  "change in deferred tax agrees" = c("income", "liabilities"),
  "purchases as in the fixed asset note" = c("cash flow", "movements"),
  "depreciation in the cash flow agrees" = c("cash flow", "income"),
  "inventories as in the balance sheet" = c("cash flow", "assets"),
  "debt as in the balance sheet" = c("cash flow", "liabilities"),
  "capital as in the balance sheet" = c("cash flow", "liabilities"),
  "dividend as proposed" = c("cash flow", "liabilities"),
  "equity carried forward" = c("income", "liabilities", "cash flow", "equity"),
  "key figures as in the statements" = "key figures")

.pdf_review <- function(reports, accounts, movements, tax, checks, advice = FALSE, key = NULL) {
  checks$counts <- !checks$check %in% .PDF_ADVICE
  no <- checks[checks$ok %in% FALSE & (advice | checks$counts), , drop = FALSE]
  if (!"diff" %in% names(no)) no$diff <- NA_real_
  if (!"share" %in% names(no)) no$share <- NA_real_
  if (!"unit_off" %in% names(no)) no$unit_off <- FALSE
  # Split once: a run of 1,322 reports asks this of every one.
  acc <- split(seq_len(nrow(accounts)), accounts$id)
  mov <- split(seq_len(nrow(movements)), movements$id)
  tx <- if (!is.null(tax) && nrow(tax)) split(seq_len(nrow(tax)), tax$id) else list()
  ky <- which(key$agrees %in% FALSE)
  ky <- split(ky, key$id[ky])
  where <- lapply(seq_len(nrow(no)), function(k) {
    id <- as.character(no$id[k])
    parts <- .PDF_CHECK_PARTS[[no$check[k]]]
    a <- accounts[if (is.null(acc[[id]])) integer() else acc[[id]], , drop = FALSE]
    pick <- a[(a$part %in% "statement" & a$statement %in% parts) |
                (a$part %in% "note" & "notes" %in% parts), , drop = FALSE]
    # A note is the ones the detail names, where it names any.
    said <- if (is.na(no$detail[k])) "" else no$detail[k]
    if ("notes" %in% parts && nrow(pick)) {
      named <- vapply(seq_len(nrow(pick)), function(i) pick$part[i] == "statement" ||
                        (!is.na(pick$explains[i]) && grepl(pick$explains[i], said, fixed = TRUE)) ||
                        (!is.na(pick$heading[i]) && grepl(pick$heading[i], said, fixed = TRUE)), NA)
      if (any(named & pick$part == "note")) pick <- pick[named, , drop = FALSE]
    }
    pages <- pick[c("file", "page")]
    if ("movements" %in% parts && !is.null(mov[[id]]))
      pages <- rbind(pages, movements[mov[[id]], c("file", "page")])
    if ("tax" %in% parts && !is.null(tx[[id]]))
      pages <- rbind(pages, tax[tx[[id]], c("file", "page")])
    if ("key figures" %in% parts && !is.null(ky[[id]]))
      pages <- rbind(pages, key[ky[[id]], c("file", "page")])
    pages <- unique(pages[!is.na(pages$page), , drop = FALSE])
    list(ocr = any(pick$ocr %in% TRUE),
         corrected = sum(pick$corrected %in% TRUE),
         file = if (nrow(pages)) pages$file[1] else no$file[k],
         pages = if (nrow(pages)) paste(sort(unique(pages$page[pages$file == pages$file[1]])), collapse = ", ")
                 else NA_character_)
  })
  no$ocr <- vapply(where, `[[`, NA, "ocr")
  no$corrected <- vapply(where, `[[`, 1L, "corrected")
  no$file <- vapply(where, function(w) as.character(w$file), "")
  no$pages <- vapply(where, `[[`, "", "pages")
  not_read <- grepl("no [a-z ]+ (was|were) found", no$detail) |
    no$id %in% reports$id[reports$income %in% "not read"]
  no$cause <- ifelse(not_read, "not found",
              ifelse(no$unit_off %in% TRUE, "unit",
              ifelse(no$ocr, "scan",
              ifelse(is.na(no$share), "unknown size",
              ifelse(no$share < .PDF_SMALL, "small", "material")))))
  counted <- no[no$counts, , drop = FALSE]
  no$others <- vapply(seq_len(nrow(no)), function(k)
    sum(counted$id == no$id[k]) - as.integer(no$counts[k]), 1L)

  # The report's own why: the cause that most explains it, in this order. A
  # statement not found is no error yet; a unit read wrong or a scan is to be
  # suspected before the accounts; one material difference outweighs any
  # number of small ones. A unit read wrong comes early in the list: one
  # word over a column, and the report is right.
  order_of <- c("not found", "unit", "scan", "material", "unknown size", "small")
  reports$why <- vapply(reports$id, function(i) {
    if (isTRUE(reports$verified[reports$id == i])) return("verified")
    c <- counted$cause[counted$id == i]
    if (!length(c)) return(if (isTRUE(reports$income[reports$id == i] %in% c("not found", "not read")))
      "not found" else "unknown size")
    order_of[min(match(c, order_of))]
  }, "")
  # Ranked: the reports nearest to verified first, and in each the largest.
  rank <- match(reports$why, c("small", "unit", "unknown size", "material", "scan", "not found", "verified"))
  no <- no[order(rank[match(no$id, reports$id)], no$others, !no$counts, -abs(ifelse(is.na(no$share), 0, no$share)),
                 -abs(ifelse(is.na(no$diff), 0, no$diff)), no$id), , drop = FALSE]
  out <- tibble::as_tibble(no[c("cvr", "name", "period_end", "check", "counts", "cause", "diff", "share",
                                "detail", "others", "ocr", "corrected", "file", "pages")])
  attr(out, "reports") <- tibble::as_tibble(reports[c("id", "cvr", "name", "period_end", "verified", "why", "file")])
  out
}
