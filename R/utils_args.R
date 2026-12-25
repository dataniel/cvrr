# What a call may say, and what it may be given
#
# The same thing went by several names: the cash flow was "cash_flow" in one
# function, "cashflow" in another and "cash flow" in a column, and the income
# statement "income" in the call and "income_statement" in the result. A name
# from one place was refused in the next, or worse: xbrl_lines() took any name
# it did not know for one of the taxonomy's own, and answered
# "income_statement" with an empty table. So the names are settled here, once.
#
# The same goes for the data. read_reports() returns the facts among the
# tables cut from them, and it is that object people have in hand. Every
# function that reads facts takes it.

# The facts, from what was given: the facts, or what read_reports() returned.
.facts <- function(x) if (inherits(x, "cvrr_reports")) x$facts else x

# The panel in the same way, for the functions that work on that.
.panel_of <- function(p) if (inherits(p, "cvrr_reports")) p$panel else p

# One of `choices`, or with `several` any of them, by any name it goes by.
#
# In place of match.arg(), which says "'arg' should be one of" whatever the
# argument is called and in the language of the computer. As there, NULL or
# all of the choices is the first of them, or with `several` every one, and
# the beginning of a name will do.
.one_of <- function(given, choices, several = FALSE, arg = "what",
                    call = parent.frame()) {
  if (is.null(given) || identical(given, choices))
    return(if (several) choices else choices[1])
  if (!is.character(given) || !length(given) || anyNA(given) ||
      (!several && length(given) != 1))
    cli::cli_abort(
      if (several) "{.arg {arg}} must be one or more of {.val {choices}}."
      else "{.arg {arg}} must be one of {.or {.val {choices}}}.", call = call)
  known <- .plain_name(choices)
  key <- .plain_name(given)
  i <- match(key, known)
  i[is.na(i)] <- match(.same_name(key[is.na(i)]), .same_name(known))
  i[is.na(i)] <- pmatch(key[is.na(i)], known, duplicates.ok = TRUE)
  if (anyNA(i)) {
    wrong <- given[is.na(i)]
    cli::cli_abort(c(
      if (several) "{.arg {arg}} must be one or more of {.val {choices}}."
      else "{.arg {arg}} must be one of {.or {.val {choices}}}.",
      "x" = "Not one of them: {.val {wrong}}."), call = call)
  }
  unique(choices[i])
}

# "cash_flow", "cash flow", "CashFlow" and "cashflow" are one name.
.plain_name <- function(s) gsub("[^a-z0-9]+", "", tolower(s))

# And these are others for the same thing.
.SAME_NAME <- c(
  incomestatement = "income", profitandloss = "income",
  balancesheet = "balance",
  cash = "cashflow", cashflows = "cashflow", cashflowstatement = "cashflow",
  movements = "fixedassets", fixedasset = "fixedassets",
  changesinequity = "equity", statementofchangesinequity = "equity",
  group = "consolidated", solo = "parent", company = "parent")

.same_name <- function(key) {
  i <- match(key, names(.SAME_NAME))
  ifelse(is.na(i), key, unname(.SAME_NAME[i]))
}

# The checked accounts, from any step on the way there: what pdf_verify()
# returned, what pdf_text() returned, or the PDFs themselves. Reading is the
# slow step, and what was read here is not in the caller's hands afterwards,
# so that is said.
.checked_pdfs <- function(x, call = parent.frame()) {
  if (inherits(x, "cvrr_pdf_accounts") ||
      (is.list(x) && all(c("reports", "accounts", "checks") %in% names(x)))) return(x)
  if (inherits(x, "cvrr_reports") || is.data.frame(x))
    cli::cli_abort(c("{.arg x} must be printed accounts: what {.fn pdf_verify} returned, or PDF files.",
                     "i" = "For filings, {.fn xbrl_extract} gives the same tables."), call = call)
  if (!inherits(x, "cvrr_pdf_text") && !(is.character(x) && length(x) && !anyNA(x)))
    cli::cli_abort("{.arg x} must be what {.fn pdf_verify} returned, or PDF files.", call = call)
  if (is.character(x))
    cli::cli_alert_info("Reading the PDFs first. {.code a <- pdf_verify(...)} keeps them for the next question.")
  pdf_verify(x)
}
