# A filing with a note on staff costs and a distribution, as given.
noted <- function(..., year = 2023) {
  f <- withr::local_tempfile(fileext = ".xml", .local_envir = parent.frame())
  write_filing(f, "10000001", year)
  if (...length()) add_facts(f, ...)
  suppressMessages(read_xbrl(f))
}
wages <- function(v) list("WagesAndSalaries", v, "y")
pensions <- function(v) list("PostemploymentBenefitExpense", v, "y")
dividend <- function(v) list("ProposedDividendRecognisedInEquity", v, "y")
carried <- function(v) list("TransferredToFromRetainedEarnings", v, "y")

test_that("a note is held against the line it itemises", {
  n <- .check_notes(noted(wages(250), pensions(50)))
  expect_equal(n$elementid, "EmployeeBenefitsExpense")
  expect_true(n$adds_up)
  n <- .check_notes(noted(wages(240), pensions(50)))
  expect_false(n$adds_up)
  expect_equal(n$residual, 10)
  expect_equal(n$specified, 290)
})

test_that("a part may be written with either sign", {
  # The whole note as costs, and an amount carried to the balance sheet.
  expect_true(.check_notes(noted(wages(-250), pensions(-50)))$adds_up)
  expect_true(.check_notes(noted(wages(320),
    list("EmployeeExpensesTransferredToAssets", 20, "y")))$adds_up)
  # The sign is free, not the amount.
  expect_false(.check_notes(noted(wages(-250), pensions(-40)))$adds_up)
})

test_that("a distribution comes to the result, or is not one", {
  n <- .check_notes(noted(dividend(100), carried(330)))
  expect_equal(n$statement, "ProposedDistributionOfResults")
  expect_true(n$adds_up)
  # More paid out than earned, and the rest taken from the reserves.
  expect_true(.check_notes(noted(dividend(500), carried(70)))$adds_up)
  n <- .check_notes(noted(dividend(100), carried(230)))
  expect_false(n$adds_up)
  expect_equal(n$residual, 100)
  # No dividend, and nothing on where the result went.
  expect_equal(nrow(.check_notes(noted(dividend(0)))), 0)
  expect_equal(nrow(.check_notes(noted())), 0)
})

test_that("many parts are added as they stand", {
  expect_equal(.nearest_sum(c(1, 2, 4), 5), 5)
  expect_equal(.nearest_sum(c(1, 2, 4), -5), -5)
  expect_equal(.nearest_sum(rep(1, 11), 9), 11)
})

test_that("the verdicts reach the checks, the panel and the list of subtotals", {
  dir <- withr::local_tempdir()
  good <- file.path(dir, "a.xml")
  bad <- file.path(dir, "b.xml")
  write_filing(good, "10000001")
  add_facts(good, wages(250), pensions(50), dividend(100), carried(330))
  write_filing(bad, "10000002")
  add_facts(bad, wages(200), pensions(50), dividend(100), carried(230))
  d <- suppressMessages(read_reports(dir))
  expect_equal(d$panel$notes_add_up, c(TRUE, FALSE))
  expect_equal(d$panel$notes_gap, c(0, 50))
  expect_equal(d$checks$distribution_adds_up, c(TRUE, FALSE))
  expect_equal(d$checks$distribution_gap, c(0, 100))
  s <- d$subtotals[d$subtotals$cvr == "10000002" & d$subtotals$verdict == "does not add up", ]
  expect_setequal(s$statement, c("notes", "distribution of the result"))
  expect_equal(d$findings$finding[d$findings$check == "notes"],
               c("the distribution is not the result", "a note that does not add up"))
  # It is a lead, not a failed statement.
  expect_true(all(d$panel$all_passed))
})
