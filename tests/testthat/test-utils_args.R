# What a call may say, and what it may be given.

test_that("a choice is taken by any name it goes by", {
  what <- c("income", "balance", "cash_flow", "fixed_assets")
  one <- function(x) .one_of(x, what)
  expect_equal(one("cash_flow"), "cash_flow")
  for (s in c("cashflow", "cash flow", "Cash Flow", "cash", "cash_flow_statement"))
    expect_equal(one(s), "cash_flow")
  for (s in c("income", "income_statement", "Income statement", "inc"))
    expect_equal(one(s), "income")
  expect_equal(one("balance_sheet"), "balance")
  expect_equal(one("movements"), "fixed_assets")

  # The other way round, where the long name is the one in use.
  tables <- c("company", "income_statement", "balance", "cash_flow", "movements")
  expect_equal(.one_of(c("income", "cashflow", "fixed_assets"), tables, several = TRUE),
               c("income_statement", "cash_flow", "movements"))
  # "company" is a table here, and not another word for the parent.
  expect_equal(.one_of("company", tables), "company")
  expect_equal(.one_of("group", c("parent", "consolidated")), "consolidated")
})

test_that("nothing given is the first, or with several every one", {
  what <- c("a", "b", "c")
  expect_equal(.one_of(what, what), "a")
  expect_equal(.one_of(NULL, what), "a")
  expect_equal(.one_of(what, what, several = TRUE), what)
  expect_equal(.one_of(NULL, what, several = TRUE), what)
  expect_equal(.one_of(c("c", "a", "c"), what, several = TRUE), c("c", "a"))
})

test_that("a name that is none of them is named, beside those that are", {
  f <- function(when = c("end", "start")) .one_of(when, c("end", "start"), arg = "when")
  e <- tryCatch(f("midway"), error = identity)
  said <- cli::ansi_strip(conditionMessage(e))
  expect_match(said, "`when` must be one of \"end\" or \"start\"")
  expect_match(said, "midway")
  # Said about the function that was called, not the helper.
  expect_equal(as.character(e$call)[1], "f")
  expect_error(f(1), "must be one of")
  expect_error(f(NA_character_), "must be one of")
  expect_error(f(c("start", "end")), "must be one of")
  expect_error(.one_of("x", c("a", "b"), several = TRUE), "one or more of")
})

test_that("a statement goes by its short name, its long name and the taxonomy's", {
  expect_equal(.statement_names("income_statement"), .statement_names("income"))
  expect_equal(.statement_names("cash flow"), "CashFlowStatement")
  expect_equal(.statement_names("balance_sheet"), .BALANCE_STATEMENTS)
  expect_equal(.statement_names("CashFlowStatement"), "CashFlowStatement")
  # One the package has no name for is taken where the facts have it.
  expect_error(.statement_names("BalanceSheetOfTomorrow"), "BalanceSheetOfTomorrow")
  expect_equal(.statement_names("BalanceSheetOfTomorrow", also = "BalanceSheetOfTomorrow"),
               "BalanceSheetOfTomorrow")
  # A statement of the facts' own is not taken for another word for ours.
  expect_equal(.statement_names("Balance", also = c("Balance", "Other")), "Balance")
  expect_equal(.statement_names("Balance"), .BALANCE_STATEMENTS)
  expect_error(.statement_names("resultat"), "\"balance\", \"income\", \"cashflow\", or \"equity\"")
  expect_error(.statement_names(character()), "must be")
})

test_that("an unknown statement is an error and not a table with no rows", {
  x <- tibble::tibble(file = "a.xml", statement = "BalanceSheetAccountForm")
  expect_error(xbrl_lines(x, "resultat"), "Not one of them: \"resultat\"")
  expect_error(check_cascade(x, statement = "resultat"), "resultat")
})

test_that("the facts are found in what read_reports() returned", {
  facts <- tibble::tibble(a = 1)
  d <- structure(list(facts = facts, panel = "p"),
                 class = c("cvrr_reports", "cvrr_accounts", "list"))
  expect_identical(.facts(d), facts)
  expect_identical(.facts(facts), facts)
  expect_identical(.panel_of(d), "p")
  expect_identical(.panel_of(facts), facts)
})

test_that("printed accounts are asked for where filings are given", {
  d <- structure(list(facts = 1), class = "cvrr_reports")
  expect_error(pdf_extract(d), "xbrl_extract")
  expect_error(pdf_extract(1), "pdf_verify")
  expect_error(pdf_review(tibble::tibble(a = 1)), "printed accounts")
  # The rest of the call is looked at before a folder is read.
  expect_error(pdf_extract("no folder", "turnover"), "turnover")
  expect_error(pdf_write("no folder", "out.csv"), ".xlsx")
})
