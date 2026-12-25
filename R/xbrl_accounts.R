#' A pile of filings as the tables an analysis reads
#'
#' Takes the fact table from [read_xbrl()] and divides it: who the company is,
#' where it is, how the report was audited, what its statements say, what its
#' fixed asset note shows, whether any of it adds up, and what management
#' wrote. One named list of tibbles, every one of them opening with the same
#' key, so that moving between them needs no looking.
#'
#' @section The key comes first, and is the same everywhere:
#' `cvr`, `name`, `period_start`, `period_end`, in that order, at the front of
#' every table, and `file` at the back of it -- the key is what a reader joins
#' and groups on, and the file name is what a figure is traced back to. `name`
#' is repeated rather than left to a join: R keeps one copy of each distinct
#' string and a pointer per row, so 127,000 balance sheet lines cost about a
#' megabyte for never having to fetch a company's name in order to read its
#' figures.
#'
#' @section Why nine tables and not one:
#' The company row is 40 columns wide and they answer different questions.
#' `development` runs to 486 characters in the median filing, so keeping the
#' prose beside the accounting class means every glance at the class drags a
#' paragraph with it. And the verdicts are not attributes of a company at all;
#' they are what the checks concluded about one filing.
#'
#' \describe{
#'   \item{`company`}{Who this is: legal form, when it was founded, accounting
#'     class, employees, currency.}
#'   \item{`location`}{Where it is: street, postcode, city, country and the
#'     registered office it states.}
#'   \item{`audit`}{How the report came to be, and how far to trust its
#'     tagging: who audited it and with what opinion, who submitted it, when it
#'     was approved, and which tool wrote the XBRL. With `persons`, the names
#'     that signed it.}
#'   \item{`checks`}{What the checks concluded, one row per filing.}
#'   \item{`income_statement`}{One row per line, in statement order, as
#'     reported. See [xbrl_lines()].}
#'   \item{`balance`}{One row per line, with the lines the filer left out
#'     derived and marked in `source`. See [xbrl_lines()].}
#'   \item{`cash_flow`}{One row per line of the cash flow statement, as
#'     reported, and no rows for a filing without one. Class B may leave the
#'     statement out, and a parent company
#'     that presents group accounts usually has one only on
#'     `basis = "consolidated"`. See [check_cashflow()].}
#'   \item{`movements`}{The fixed asset note, one row per movement per asset
#'     class. See [xbrl_movements()].}
#'   \item{`prose`}{What management wrote: the activity, the year's
#'     development, events after the reporting period, mortgages and contingent
#'     liabilities.}
#' }
#'
#' `what` builds only the tables named, and skips the work they do not need.
#' The checks are the expensive part, and they are run for `checks` and for
#' the statements: `what = "company"` runs none of them.
#'
#' @section Whether it adds up:
#' `income_statement`, `balance` and `cash_flow` carry `reconciled` on every
#' row, so the commonest filter -- give me only the lines that add up -- needs
#' no join. `movements` carries four verdicts of its own. And `checks` gathers
#' the per-filing conclusions in one place, at the grain the question is asked:
#'
#' * `balance_reconciled` -- the balance sheet's debit side equals its credit
#'   side, from [check_statement()].
#' * `income_reconciled` -- every step of the income statement's cascade
#'   arrives at its subtotal, from [check_cascade()].
#' * `cashflow_reconciled` -- the activities sum to the change in cash, the
#'   change rolls the cash forward, and the closing cash is the balance
#'   sheet's, from [check_cashflow()].
#' * `cashflow_debt_backed` -- every krone the cash flow statement says was
#'   borrowed shows up as long-term debt in the balance sheet. It is `FALSE`
#'   for Greenland Airports' 2025 group accounts, whose internal arithmetic is
#'   perfect, and that is why it is a column of its own.
#' * `movements_reconciled` -- every block of the fixed asset note that could
#'   be checked rolls forward. [xbrl_movements()] says what is tried before a
#'   block is said not to.
#' * `movements_cover` -- the notes together account for the fixed assets the
#'   balance sheet carries, if need be with classes the note leaves out taken
#'   from the balance sheet. `movements_missing` then names them.
#'
#' They are six columns because a filing can pass any of them and fail the
#' rest: a balance sheet that closes says nothing about whether the income
#' statement does, and a fixed asset schedule that rolls forward perfectly for
#' land and buildings says nothing about the machinery it never mentions. `NA`
#' means there was nothing of that kind to check, which is not the same as
#' failing.
#'
#' Four more sum them up:
#'
#' * `all_passed` -- `TRUE` where the filing failed none of the six and every
#'   statement it presents could be checked, `FALSE` where it failed at least
#'   one, and `NA` where it failed none but has a statement that could not be
#'   checked. A filing *without* a cash flow statement or a fixed asset note is
#'   not held back by it.
#' * `failed_checks` -- the names of the checks it failed, `NA` if none. Use it
#'   to set one aside: `movements_cover` alone means an incomplete note, not a
#'   wrong figure.
#' * `movements_missing` -- the classes the balance sheet has and the note does
#'   not, such as `"Ships"`. Where `movements_cover` is `TRUE` they are in
#'   `movements` with figures from the rest of the report, which
#'   [xbrl_movements()] describes, and `is.na(movements_missing)` keeps the
#'   notes that are whole as filed. Where it is `FALSE` they do not account for
#'   the difference.
#' * `has_cash_flow` -- whether the filing has a cash flow statement, which
#'   tells an `NA` in `cashflow_reconciled` for want of a statement from one
#'   for want of figures to check it by.
#'
#' Each is a summary of something you can go and look at: `check_cascade()` on
#' one filing's facts gives the income statement's steps one row each, and
#' `movements` gives the note's blocks one row per movement.
#'
#' Figures are allowed to miss by what rounding explains: half a unit of the
#' precision the filing states, for each figure that goes into the sum, and
#' never less than one krone. A filing that states thousands but gives its
#' amounts to the krone is held to the krone.
#'
#' @section Between the statements:
#' Each statement can add up and still not belong with the others. These
#' columns of `checks` compare them. They are **not** part of `all_passed`,
#' because a difference often has an explanation the filing gives only in
#' words. The amount is there too, so you can draw the line yourself. `NA` is
#' a filing that lacks one of the figures.
#'
#' * `equity_explained` -- opening equity plus the result for the year, and the
#'   dividends, capital changes and adjustments the filing tags, is the closing
#'   equity. `equity_explained_by` says what it took: `"profit"`, or
#'   `"profit, DividendPaid"`. It looks in the statement of changes in equity,
#'   in the distribution of the result, in last year's proposed dividend, and
#'   at the change in paid-in capital in the balance sheet. `equity_gap` is the change in equity that the
#'   result does not account for, and 0 where it is explained. Up to four
#'   tagged amounts are combined to close the gap, so the explanation is the
#'   shortest that fits and not proof that it is the filer's.
#' * `depreciation_matches_note` -- the depreciation in the income statement is
#'   the year's charge in the fixed asset note. `depreciation_gap` is the note
#'   less the income statement; below zero, the note leaves something out, such
#'   as an impairment or a gain or loss on a sale booked with the depreciation.
#'   `NA` too where the note is short and leaves out assets the balance sheet
#'   has: the rest may be there, and the two cannot be compared.
#' * `subtotals_add_up` -- no subtotal in the balance sheet is less than the
#'   lines below it, and no line is stated with two amounts. `subtotal_gap` is
#'   the largest difference. [read_reports()] lists them in `subtotals`.
#' * `notes_add_up` -- the notes that itemise a line of the income statement,
#'   such as staff costs, finance items and tax, come to that line. `notes_gap`
#'   is the largest difference. A part may have either sign, because filers
#'   write a refund or a deduction both ways. In 4,304 filings 1,892 have such
#'   a note, and 18 of them do not add up.
#' * `distribution_adds_up` -- the dividends, the reserves and what is carried
#'   forward come to the result for the year. `distribution_gap` is what is
#'   missing: often an extraordinary dividend that only the text mentions. Of
#'   1,856 distributions 8 do not add up.
#'
#' @section The income statement as a sum:
#' `value` in `income_statement` is the figure as the filer wrote it, and
#' costs are mostly written as positive amounts. `contribution` is the same
#' figure with the sign it has in the result: income positive, costs negative,
#' and 0 for subtotals and for lines that only itemise another. So
#' `sum(contribution)` over a filing is its result for the year. The signs are
#' the ones [check_cascade()] found to make the statement add up. Where it
#' found none, or found some of the costs only in the notes, the column is `NA`
#' for the whole filing.
#'
#' @section As tagged, or put right:
#' The tables are cut from the facts as they are given. Straight from
#' [read_xbrl()] that is every figure as the filer tagged it. From
#' [xbrl_validate()] it is the standardised figures -- a comparative in the
#' wrong unit put back, a cash flow sign reversed where the statement adds up
#' only that way -- and the checks validation ran are read rather than run
#' again. [xbrl_panel()] standardises by default, so to set a line here beside
#' a figure there, validate first and give both the same facts.
#'
#' @param x A tibble from [read_xbrl()], or from [xbrl_validate()].
#' @param what Which tables to build. Any of `"company"`, `"audit"`,
#'   `"location"`, `"checks"`, `"income_statement"`, `"balance"`,
#'   `"cash_flow"`, `"movements"` and `"prose"`; all nine by default.
#' @param basis `"parent"` (default) or `"consolidated"`, for the statements
#'   and the note. An untagged figure is the parent's -- see [add_taxonomy()].
#' @param persons Include the names of the auditor, the boards and the chairman
#'   in `audit`. Personal data, so off by default -- see [xbrl_company()].
#' @param taxonomy Passed to [xbrl_lines()]. `NULL` uses the packaged tables.
#'
#' @return A list of tibbles of class `cvrr_accounts`, named by `what` and in
#'   that order. The filings that could not be read are carried through in
#'   `attr(a, "failed")`.
#'
#' @examples
#' \dontrun{
#' x <- read_xbrl("materiale/xbrl")
#' a <- xbrl_accounts(x)
#' a
#'
#' a$balance
#' subset(a$income_statement, reconciled)
#'
#' # the tables join on the key they share
#' merge(a$checks, a$audit)
#'
#' # just the one table, and only the work it needs
#' xbrl_accounts(x, what = "company")
#' }
#'
#' @seealso [read_xbrl()] for what goes in, [xbrl_lines()], [xbrl_company()]
#'   and [xbrl_movements()] for the tables one at a time, [check_cascade()],
#'   [check_statement()] and [check_cashflow()] for the detail behind
#'   `reconciled`.
#' @family taxonomy
#'
#' @importFrom cli cli_abort cli_alert_success
#' @importFrom cli cli_alert_info
#' @importFrom tibble tibble
#' @export
xbrl_accounts <- function(x, what = NULL,
                          basis = c("parent", "consolidated"),
                          persons = FALSE, taxonomy = NULL) {
  x <- .facts(x)
  basis <- .one_of(basis, c("parent", "consolidated"), arg = "basis")
  all_of <- c("company", "location", "audit", "checks",
              "income_statement", "balance", "cash_flow", "movements", "prose")
  what <- .one_of(what, all_of, several = TRUE)

  if (!"file" %in% names(x))
    cli::cli_abort(c(
      "{.arg x} has no {.field file} column.",
      "i" = "It comes from {.fn read_xbrl}."))

  # One line saying how big the job is, then one line per table saying how it
  # went. The count belongs in the opening line and nowhere else -- read_xbrl()
  # has already said it once, and repeating it on every step buries the part
  # that differs.
  #
  # And what a stage reports when it finishes is how well the figures held up,
  # not how many seconds it took. A corpus takes minutes either way; whether
  # the statements reconcile is the thing worth reading.
  n <- length(unique(x$file))
  cli::cli_alert_info("{length(what)} table{?s} from {n} filing{?s}.")

  # No spinner around the stage. The functions below run a progress bar over
  # the filings, which is what actually moves, and two of them drawing on the
  # same line means neither is readable. So the stage says nothing until it is
  # finished, and then says how it went.
  step <- function(lab, expr) {
    r <- force(expr)
    # Computed first: a leading dot inside cli's braces is a literal, so
    # `{.stage_note(r)}` is read as markup rather than as a call.
    note <- .stage_note(r)
    cli::cli_alert_success("{lab} -- {note}")
    r
  }

  # The checks are the expensive part, so they run only for a table that asks
  # for them.
  #
  # Facts from xbrl_validate() carry the checks already run, and they are read
  # rather than run again -- as xbrl_lines() below reads the lines. That also
  # keeps the two together: the verdict on a statement is then the verdict on
  # the lines shown, both from the standardised figures.
  w <- .validated(x)
  none <- stats::setNames(logical(), character())
  mine <- x[x$basis %in% basis, , drop = FALSE]
  cascade <- statement <- NULL
  ok_income <- ok_balance <- none
  if (any(c("checks", "income_statement") %in% what)) {
    cascade <- w$cascade %||% .or_null(
      suppressWarnings(suppressMessages(check_cascade(mine))),
      "The income statement check")
    if (!is.null(cascade)) ok_income <- .reconciles(x, "income", basis, cascade)
  }
  if (any(c("checks", "balance") %in% what)) {
    statement <- w$statement %||% .or_null(
      suppressMessages(check_statement(
        mine[mine$statement %in% .BALANCE_STATEMENTS, , drop = FALSE])),
      "The balance sheet check")
    if (!is.null(statement)) ok_balance <- .reconciles(x, "balance", basis, statement)
  }
  ok_cash <- if (any(c("checks", "cash_flow") %in% what))
    .cashflow_verdicts(x, basis, w$cashflow) else
      list(reconciled = none, debt = none)

  # The tables first and the checks last, which gather the others' verdicts.
  # `out[what]` puts them back in the order asked for.
  out <- list()
  if ("income_statement" %in% what)
    out$income_statement <- step("Income statement", .with_verdict(
      xbrl_lines(x, "income", basis = basis, taxonomy = taxonomy), ok_income))
  if ("income_statement" %in% what) {
    out$income_statement$contribution <-
      .contributions(out$income_statement, cascade, basis)
    out$income_statement <- .key_first(out$income_statement)
  }
  if ("balance" %in% what)
    out$balance <- step("Balance sheet", .with_verdict(
      xbrl_lines(x, "balance", basis = basis, taxonomy = taxonomy), ok_balance))
  if ("cash_flow" %in% what)
    out$cash_flow <- step("Cash flow statement", .with_verdict(
      xbrl_lines(x, "cashflow", basis = basis, taxonomy = taxonomy),
      ok_cash$reconciled))

  mv <- if (any(c("checks", "movements") %in% what))
    step("Fixed asset note", w$movements[[basis]] %||% xbrl_movements(x, basis = basis))
  if ("movements" %in% what) out$movements <- mv

  if (any(c("company", "location", "audit", "prose", "checks") %in% what)) {
    d <- step("Company", (if (!persons) w$company) %||% xbrl_company(x, persons = persons))
    d$income_reconciled  <- unname(ok_income[d$file])
    d$balance_reconciled <- unname(ok_balance[d$file])
    d$cashflow_reconciled  <- unname(ok_cash$reconciled[d$file])
    d$cashflow_debt_backed <- unname(ok_cash$debt[d$file])

    # Two verdicts from the note, because it answers two questions. Does every
    # block that could be checked close, and do the notes account for the fixed
    # assets the balance sheet carries? A note can do the first and not the
    # second: a schedule that rolls forward perfectly for land and buildings
    # says nothing about the machinery it never mentions.
    d$movements_reconciled <- unname(.by_file(mv$reconciled, mv$file)[d$file])
    d$movements_cover <-
      unname(.by_file(mv$covers_fixed_assets, mv$file)[d$file])
    lacks <- .missing_classes(x, d$file[!is.na(d$movements_cover)], basis, mv,
                              d$file[d$movements_cover %in% FALSE])
    d$movements_missing <- unname(lacks[d$file])
    d$has_cash_flow <- d$file %in% .cash_flow_files(mine)
    d <- .with_overall(d)
    if ("checks" %in% what) {
      cc <- w$cross[[basis]] %||% .cross_checks(x, basis, d$file, statement, mv)
      cc <- cc[match(d$file, cc$file), , drop = FALSE]
      for (v in .CROSS_CHECKS) d[[v]] <- cc[[v]]
    }

    grouped <- unlist(.COMPANY_GROUPS, use.names = FALSE)
    if ("company" %in% what)
      out$company <- .key_first(d[setdiff(names(d), grouped)])
    if ("location" %in% what) out$location <- .company_group(d, "location")
    if ("audit" %in% what)  out$audit  <- .company_group(d, "audit")
    if ("prose" %in% what)  out$prose  <- .company_group(d, "prose")
    if ("checks" %in% what) out$checks <- .company_group(d, "checks")
  }

  out <- out[what]
  ends <- x$period_end[!is.na(x$period_end)]
  attr(out, "failed")  <- attr(x, "failed")
  attr(out, "filings") <- length(unique(x$file))
  attr(out, "years")   <- if (length(ends)) range(ends) else NULL
  class(out) <- c("cvrr_accounts", "list")
  out
}

#' @export
print.cvrr_accounts <- function(x, ...) {
  n <- attr(x, "filings")
  yrs <- attr(x, "years")
  span <- if (is.null(yrs) || any(is.na(yrs))) NULL else
    paste(unique(format(yrs, "%Y")), collapse = "-")
  head <- paste(c(paste(format(n, big.mark = ","),
                        if (isTRUE(n == 1)) "filing" else "filings"), span),
                collapse = "  \u00b7  ")
  # cli::rule() rather than cli_rule(): a print method writes to stdout, and
  # the cli_* functions are messages, which go to stderr and are not captured
  # with the rest of the output.
  cat(cli::rule(left = cli::style_bold("cvrr accounts"), right = head), "\n",
      sep = "")

  # Padded before it is coloured: ANSI codes count as characters to sprintf,
  # so a coloured string cannot be given a width.
  nms  <- names(x)
  rows <- vapply(x, nrow, integer(1))
  fig  <- format(rows, big.mark = ",")
  w    <- max(nchar(nms))
  for (i in seq_along(nms)) {
    note <- .verdict_note(x[[nms[i]]])
    cat("  ", cli::col_cyan(formatC(nms[i], width = -w)), "  ",
        cli::style_bold(formatC(fig[i], width = max(nchar(fig)))), " ",
        cli::col_grey("rows"),
        if (nzchar(note)) paste0("   ", cli::col_grey(note)) else "", "\n",
        sep = "")
  }

  # Printed, not warned: a print method's output belongs on stdout, where it
  # can be captured with the rest of what it wrote.
  failed <- attr(x, "failed")
  if (length(failed))
    cat("  ", cli::col_yellow("!"), " ",
        format(length(failed), big.mark = ","),
        if (length(failed) == 1) " filing" else " filings",
        " could not be read ",
        cli::col_grey("attr(x, \"failed\")"), "\n", sep = "")
  invisible(x)
}
