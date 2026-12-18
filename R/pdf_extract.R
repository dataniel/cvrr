# Step 3 of 3: what is wanted, tidy and verified
#
# Each statement is taken out the same way: one row per figure, as far down as
# the notes go, and only what has proved itself - a statement whose details add
# up to its total, a class of fixed assets that moves from its start to its
# end and ends in the balance sheet.

#' The income statement, balance sheet, cash flow, fixed assets or equity,
#' tidy and verified
#'
#' @description
#' The last of three steps: [pdf_text()] reads the PDFs, [pdf_verify()] finds
#' the statements and checks them, and `pdf_extract()` takes one of them out,
#' one row per figure.
#'
#' * `"income"`, `"balance"` and `"cash_flow"`: each line of the statement,
#'   replaced by the lines of its note where they add up to it, and those by
#'   theirs, so that the details come to the result for the year, to the total
#'   of assets and of liabilities, or to the cash at the end of the year less
#'   that at its start.
#' * `"fixed_assets"`: the intangible and tangible fixed assets, class by
#'   class, from cost and depreciation at the start through additions,
#'   disposals and depreciation to the end and the carrying amount.
#' * `"equity"`: each reserve and the total from the start through the year
#'   to the end.
#'
#' @section Verified:
#' With `verified = TRUE`, the default, only what has proved itself is given:
#' a statement whose details come to its total (and for the balance sheet,
#' assets equal to liabilities); a class of fixed assets whose every layer
#' comes from its start to its end, whose carrying amount is the line in the
#' balance sheet, and whose start is the line a year before; equity whose
#' every reserve comes from its start to its end and whose total is that of
#' the balance sheet. A note that does not come to its line is not taken: the
#' line stands as printed. A note to a line of the income statement that ends
#' in the line without adding up to it is taken, with a residual for the rest
#' (see [pdf_detail()]); its lines are `verified = FALSE`. With
#' `verified = FALSE` all of it is given, with `verified` on each row.
#'
#' @section With the filings:
#' Given `xbrl`, the printed and the filed are put together. For a report
#' that has both, each line of the filing is set out with the lines of the PDF
#' that make it, where they come to it: the PDF's specifications under the
#' filing's lines, and lines the filing has no element for, as ships among
#' the fixed assets, where they come to the line the filing has for them. A
#' line of the filing that the PDF does not come to is taken from the filing.
#' A report that is only filed is taken from the filing, one that is only
#' printed from the PDF. `source` on each row says which: `"xbrl"`, `"pdf"`,
#' or `"both"` where the two have the same line and agree. Only what is
#' verified on either side is used. [pdf_compare()] shows where they differ.
#'
#' What passed and what failed for each report is in `attr(, "status")`, and
#' printing what [pdf_verify()] returned gives it for all the statements.
#'
#' @param x What [pdf_verify()] returned.
#' @param what `"income"`, `"balance"`, `"cash_flow"`, `"fixed_assets"` or
#'   `"equity"`.
#' @param verified Only what has proved itself? See the section.
#' @param scenario For the statements: `"actual"` (default), `"budget"` or
#'   `"variance"`, where the columns of internal accounts give them.
#' @param comparative For the statements: also the earlier years printed
#'   beside a report's own, where no report of their own was read?
#' @param xbrl The filings of the same companies, as [read_reports()] returned
#'   them, to put together with the PDFs. See the section.
#'
#' @return A tibble, with the status of each report in `attr(, "status")`.
#'
#' For the statements: `cvr`, `name`, `period_start`, `period_end`, `basis`
#' (`"parent"` or `"consolidated"`), `scenario`, `statement` (`"income"`,
#' `"assets"`, `"liabilities"` or `"cash flow"`), `kind` (`"detail"`;
#' `"total"` for the result or the total of a side; `"opening"` and
#' `"closing"` for the cash at the start and the end), `depth`,
#' `statement_line` (the line of the statement), `detail_1` (the line of its
#' note), `detail_2` (of the note to that), and so on as deep as any goes,
#' `label`, `element` (the XBRL element, where the name tells), `value`,
#' `residual` (the rest of a line its note in the income statement does not
#' come to, labelled `"Residual"`),
#' `verified`, `confirmed` (the same amount stands in two places), `note`,
#' `page`, `file` and `currency` (as the report says, see `reports` in
#' [pdf_verify()]). The details add up to the total; costs are negative.
#'
#' For fixed assets and equity: `cvr`, `name`, `period_start`, `period_end`,
#' `what`, `category` (`"intangible"`, `"tangible"`, `"equity"`), `class`
#' (the element of the class, or the reserve; `NA` for the total of equity),
#' `heading`, `layer` (`"cost"`, `"depreciation"`, `"revaluation"`,
#' `"carrying"`, `"equity"`), `item` (`"opening"`, `"additions"`,
#' `"disposals"`, `"transfers"`, `"charge"`, `"reversals"`, ...,
#' `"closing"`; for equity `"movement"` between), `label`, `value` (signed, so
#' that the opening and what moved come to the closing), `adds_up`,
#' `in_balance`, `verified`, `page`, `file` and `currency`.
#'
#' @seealso [pdf_text()] and [pdf_verify()], the steps before; [pdf_write()]
#'   for all of it in a workbook.
#' @examples
#' \dontrun{
#' a <- pdf_verify(pdf_text("internt"))
#' income <- pdf_extract(a, "income")
#' attr(income, "status")                 # what passed, and why not
#'
#' # The details at the level of the note
#' aggregate(value ~ name + period_end + statement_line + detail_1,
#'           data = income[income$kind == "detail", ], sum, na.action = na.pass)
#'
#' pdf_extract(a, "balance")
#' pdf_extract(a, "cash_flow")
#' fixed <- pdf_extract(a, "fixed_assets")
#' fixed[fixed$item == "additions", c("name", "period_end", "class", "value")]
#' pdf_extract(a, "equity")
#' }
#' @export
pdf_extract <- function(x, what = c("income", "balance", "cash_flow", "fixed_assets", "equity"),
                        verified = TRUE, scenario = "actual", comparative = FALSE, xbrl = NULL) {
  if (!inherits(x, "cvrr_pdf_accounts") &&
      !(is.list(x) && all(c("reports", "accounts", "checks") %in% names(x))))
    cli::cli_abort("{.arg x} must be what {.fn pdf_verify} returned.")
  what <- match.arg(what)
  if (!isTRUE(verified) && !isFALSE(verified))
    cli::cli_abort("{.arg verified} must be {.code TRUE} or {.code FALSE}.")

  if (what %in% c("income", "balance", "cash_flow")) {
    d <- pdf_detail(x, what, scenario, comparative)
    out <- d$lines
    status <- d$status
    if (verified) {
      ok <- status[status$adds_up %in% TRUE, c("cvr", "name", "period_end", "basis")]
      keep <- paste(out$cvr, out$name, out$period_end, out$basis) %in%
        paste(ok$cvr, ok$name, ok$period_end, ok$basis)
      out <- out[keep, , drop = FALSE]
    }
  } else {
    m <- pdf_movements(x)
    out <- m$lines[m$lines$what == if (what == "fixed_assets") "fixed assets" else "equity", , drop = FALSE]
    status <- m$status
    status <- if (what == "fixed_assets")
      status[c("cvr", "name", "period_start", "period_end", "fixed_classes", "fixed_adds_up",
               "fixed_in_balance", "file", "copies")] else
      status[c("cvr", "name", "period_start", "period_end", "reserves", "equity_adds_up",
               "equity_in_balance", "file", "copies")]
    if (verified && nrow(out)) {
      # A class, or the equity of a report, is taken whole or not at all.
      unit <- if (what == "fixed_assets") paste(out$file, out$period_end, out$class, out$heading) else
        paste(out$file, out$period_end)
      whole <- tapply(out$verified %in% TRUE, unit, all)
      out <- out[whole[unit], , drop = FALSE]
    }
  }
  if (!is.null(xbrl)) {
    if (what %in% c("income", "balance", "cash_flow")) {
      q <- xbrl_extract(xbrl, what, verified = TRUE)
      out <- .pdf_combine(out, q, what)
      if (is.null(out)) out <- q[0, , drop = FALSE]
      status <- .pdf_combine_status(out, status, attr(q, "status"))
    } else if (what == "fixed_assets") {
      q <- xbrl_extract(xbrl, "fixed_assets", verified = TRUE)
      out <- .pdf_combine_fixed(out, q)
    }
    out <- out[order(out$cvr, out$period_end), , drop = FALSE]
  }
  # The currency each report says it is in; a figure from the filing alone
  # has none from the print.
  if ("currency" %in% names(x$reports)) {
    r <- x$reports
    out$currency <- r$currency[match(paste(out$cvr, out$period_end), paste(r$cvr, r$period_end))]
  }
  rownames(out) <- NULL
  out <- tibble::as_tibble(out)
  attr(out, "status") <- tibble::as_tibble(status)
  out
}

# Per report, where the combined figures came from.
.pdf_combine_status <- function(out, ps, qs) {
  if (is.null(out) || !nrow(out)) return(ps)
  k <- paste(out$cvr, out$period_end, out$basis)
  d <- out$kind == "detail"
  # The name as printed where there is one; a filing may spell it otherwise.
  st <- out[!duplicated(k), c("cvr", "name", "period_end", "basis")]
  kk <- paste(st$cvr, st$period_end, st$basis)
  st$from_pdf <- vapply(kk, function(z) sum(d & k == z & out$source == "pdf"), 1L)
  st$from_xbrl <- vapply(kk, function(z) sum(d & k == z & out$source == "xbrl"), 1L)
  st$from_both <- vapply(kk, function(z) sum(d & k == z & out$source == "both"), 1L)
  st$total <- vapply(kk, function(z) { t <- out$value[k == z & out$kind %in% c("total")]; if (length(t)) t[1] else NA_real_ }, 1)
  st$adds_up <- vapply(kk, function(z) {
    t <- out[k == z & out$kind == "total", , drop = FALSE]
    if (!nrow(t)) return(NA)
    all(vapply(unique(t$statement), function(sd) abs(sum(out$value[d & k == z & out$statement == sd]) - t$value[t$statement == sd][1]) <=
      max(1.01, 0.0005 * abs(t$value[t$statement == sd][1])), NA))
  }, NA)
  rownames(st) <- NULL
  st
}

# Fixed assets: a class from the PDF where it is verified there, else from the
# filing; a class in one of them only, from that one.
.pdf_combine_fixed <- function(p, q) {
  p$source <- rep("pdf", nrow(p))
  q$source <- rep("xbrl", nrow(q))
  q$element <- NULL
  if (!nrow(q)) return(p)
  have <- paste(p$cvr, p$period_end, p$class)
  q <- q[!paste(q$cvr, q$period_end, q$class) %in% have, , drop = FALSE]
  .pdf_bind(list(p, q))
}
