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
#' comes from its start to its end and whose carrying amount is the line in
#' the balance sheet; equity whose every reserve comes from its start to its
#' end and whose total is that of the balance sheet. A note that does not come
#' to its line is not taken: the line stands as printed. With
#' `verified = FALSE` all of it is given, with `verified` on each row.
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
#' `verified`, `confirmed` (the same amount stands in two places), `note`,
#' `page` and `file`. The details add up to the total; costs are negative.
#'
#' For fixed assets and equity: `cvr`, `name`, `period_start`, `period_end`,
#' `what`, `category` (`"intangible"`, `"tangible"`, `"equity"`), `class`
#' (the element of the class, or the reserve; `NA` for the total of equity),
#' `heading`, `layer` (`"cost"`, `"depreciation"`, `"revaluation"`,
#' `"carrying"`, `"equity"`), `item` (`"opening"`, `"additions"`,
#' `"disposals"`, `"transfers"`, `"charge"`, `"reversals"`, ...,
#' `"closing"`; for equity `"movement"` between), `label`, `value` (signed, so
#' that the opening and what moved come to the closing), `adds_up`,
#' `in_balance`, `verified`, `page` and `file`.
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
                        verified = TRUE, scenario = "actual", comparative = FALSE) {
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
               "fixed_in_balance", "file")] else
      status[c("cvr", "name", "period_start", "period_end", "reserves", "equity_adds_up",
               "equity_in_balance", "file")]
    if (verified && nrow(out)) {
      # A class, or the equity of a report, is taken whole or not at all.
      unit <- if (what == "fixed_assets") paste(out$file, out$period_end, out$class, out$heading) else
        paste(out$file, out$period_end)
      whole <- tapply(out$verified %in% TRUE, unit, all)
      out <- out[whole[unit], , drop = FALSE]
    }
  }
  rownames(out) <- NULL
  out <- tibble::as_tibble(out)
  attr(out, "status") <- tibble::as_tibble(status)
  out
}
