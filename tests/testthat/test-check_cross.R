# One filing's facts, as .equity_bridge() and .depreciation_tie() read them.
facts <- function(..., decimals = "0") {
  rows <- list(...)
  d <- do.call(rbind, lapply(rows, function(r) data.frame(
    elementid = r[[1]], value = r[[2]], when = r[[3]],
    class = if (length(r) > 3) r[[4]] else NA_character_)))
  end <- as.Date("2023-12-31")
  prev <- as.Date("2022-12-31")
  tibble::tibble(
    file = "a.xml", elementid = d$elementid, value = d$value,
    decimals = decimals, basis = "parent",
    period_start = as.Date("2023-01-01"), period_end = end, prev_end = prev,
    instant = as.Date(ifelse(d$when == "end", end, ifelse(d$when == "open", prev, NA))),
    enddate = as.Date(ifelse(d$when == "year", end, NA)),
    dimensions = ifelse(is.na(d$class), NA, "fsa:ClassesOfEquityDimension"),
    explicit_member = ifelse(is.na(d$class), NA, paste0("fsa:", d$class)),
    is_line = is.na(d$class))
}
year <- function(closing, ...) .equity_bridge(facts(
  list("Equity", 1000, "open"), list("Equity", closing, "end"),
  list("ProfitLoss", 200, "year"), ...))

test_that("equity is explained by the result, and by what else is tagged", {
  expect_equal(year(1200)$by, "profit")
  expect_true(year(1202)$ok)
  expect_false(year(1203)$ok)
  expect_equal(year(1100, list("DividendPaid", 100, "year"))$by,
               "profit, DividendPaid")
  # A dividend lowers equity, whatever sign it was written with.
  expect_true(year(1100, list("DividendPaid", -100, "year"))$ok)
  expect_false(year(1300, list("DividendPaid", 100, "year"))$ok)
  # Last year's proposal, paid this year.
  expect_equal(
    year(1150, list("ProposedDividendRecognisedInEquity", 50, "open"))$by,
    "profit, dividend proposed last year")
})

test_that("what moved equity is found where small filings leave it", {
  # Paid in, and seen only in the balance sheet.
  r <- year(1700, list("ContributedCapital", 50, "open"),
            list("ContributedCapital", 550, "end"))
  expect_equal(r$by, "profit, change in ContributedCapital")
  # Paid out during the year, and seen only in the distribution of the result.
  r <- year(1100, list("ProfitLoss", 100, "year",
                       "ProposedExtraordinaryDividendRecognisedInEquityMember"))
  expect_equal(r$by, "profit, extraordinary dividend in the distribution of the result")
  # Retained earnings are what is to be explained, and explain nothing.
  expect_false(year(1700, list("RetainedEarnings", 0, "open"),
                    list("RetainedEarnings", 500, "end"))$ok)
})

test_that("a movement tagged per class of equity is summed over the classes", {
  r <- year(1700, list("IncreaseOfCapital", 100, "year", "ContributedCapitalMember"),
            list("IncreaseOfCapital", 400, "year", "SharePremiumMember"))
  expect_true(r$ok)
  expect_equal(r$by, "profit, IncreaseOfCapital")
})

test_that("an unexplained change in equity says how much", {
  r <- year(1700)
  expect_false(r$ok)
  expect_equal(r$gap, 500)
  expect_true(is.na(r$by))
  # Without an opening balance there is nothing to judge.
  expect_equal(nrow(.equity_bridge(facts(list("Equity", 1200, "end"),
                                         list("ProfitLoss", 200, "year")))), 0)
})

test_that("depreciation is held against the note, its classes summed", {
  el <- "DepreciationAmortisationExpenseAndImpairmentLossesOfPropertyPlantAndEquipmentAndIntangibleAssetsRecognisedInProfitOrLoss"
  note <- function(value, class) tibble::tibble(
    file = "a.xml", category = "tangible", class = class, layer = "depreciation",
    item = "charge", value = value)
  tie <- function(n, ...) .depreciation_tie(facts(list(el, 300, "year"), ...), n)
  expect_true(tie(note(c(100, 200), c("A", "B")))$ok)
  # The undivided figure is not added to its own classes.
  expect_true(tie(note(c(300, 100, 200), c(NA, "A", "B")))$ok)
  short <- tie(note(250, NA))
  expect_false(short$ok)
  expect_equal(short$gap, -50)
  # An impairment beside the depreciation is part of the same line.
  expect_true(tie(note(250, NA), list("ImpairmentLossesOfPropertyPlantAndEquipment", 50, "year"))$ok)
  # A note known to leave a class out cannot be held to the whole.
  part <- note(250, "A")
  part$covers_balance <- NA
  part$covers_fixed_assets <- FALSE
  expect_equal(nrow(tie(part) %||% data.frame()), 0)
  # Intangibles the note does not mention may be the rest.
  expect_null(tie(note(250, NA), list("IntangibleAssets", 900, "end")) |>
                (\(z) if (nrow(z)) z)())
  expect_equal(nrow(.depreciation_tie(facts(list(el, 300, "year")), NULL)), 0)
})

test_that("rounding is judged by the figure, not by the attribute alone", {
  expect_equal(.room(5, "0", 10), 5)
  expect_equal(.room("decimals", c("-3", "-3", "-3"), c(1000, 2000, 3000)), 1500)
  # Stated in thousands, given to the krone.
  expect_equal(.room("decimals", c("-3", "-3"), c(1234, 5678)), 1)
  expect_equal(.room("decimals", rep("0", 6), 1:6), 3)
  expect_equal(.room("decimals", NULL, 1), 1)
  expect_error(check_statement(tibble::tibble(), tol = "loose"), "decimals")
})

test_that("read_reports() compares the statements, outside all_passed", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "a.xml")
  write_filing(f, "11111111")
  # A comparative: opening equity 100, which the result of 430 takes to 530.
  s <- readLines(f)
  s <- append(s, after = grep('context id="i"', s), paste0(
    '<xbrli:context id="o"><xbrli:period><xbrli:instant>2022-12-31',
    '</xbrli:instant></xbrli:period></xbrli:context>'))
  s <- append(s, after = length(s) - 1L, c(
    '<fsa:Equity contextRef="o" unitRef="DKK" decimals="0">100</fsa:Equity>',
    '<gsd:PredingReportingPeriodStartDate contextRef="y">2022-01-01</gsd:PredingReportingPeriodStartDate>',
    '<gsd:PredingReportingPeriodEndDate contextRef="y">2022-12-31</gsd:PredingReportingPeriodEndDate>'))
  writeLines(s, f)
  d <- suppressMessages(read_reports(dir))
  expect_true(d$panel$all_passed)
  expect_false(d$panel$equity_explained)
  expect_equal(d$panel$equity_gap, -130)
  expect_true(d$panel$subtotals_add_up)
  expect_true(is.na(d$panel$depreciation_matches_note))
  expect_equal(d$checks$equity_gap, -130)
})

test_that("a balance sheet subtotal smaller than its lines is listed", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "a.xml")
  write_filing(f, "11111111")
  s <- readLines(f)
  s <- append(s, after = length(s) - 1L, c(
    '<fsa:NoncurrentAssets contextRef="i" unitRef="DKK" decimals="0">700</fsa:NoncurrentAssets>',
    '<fsa:CurrentAssets contextRef="i" unitRef="DKK" decimals="0">450</fsa:CurrentAssets>'))
  writeLines(s, f)
  d <- suppressMessages(read_reports(dir))
  expect_false(d$panel$subtotals_add_up)
  expect_equal(d$panel$subtotal_gap, -150)
  expect_equal(d$subtotals$elementid, "Assets")
  expect_equal(d$subtotals$verdict, "over-specified")
  expect_equal(d$subtotals$cvr, "11111111")
})

test_that("contribution sums to the result for the year", {
  d <- suppressMessages(read_reports(withr::local_tempdir() |> (\(dir) {
    write_filing(file.path(dir, "a.xml"), "11111111")
    # No signs reach this result, so nothing is claimed.
    write_filing(file.path(dir, "b.xml"), "22222222", profit = 9999)
    dir
  })()))
  i <- d$income_statement[d$income_statement$cvr == "11111111", ]
  v <- stats::setNames(i$contribution, i$elementid)
  expect_equal(sum(v), 430)
  expect_equal(v[["EmployeeBenefitsExpense"]], -300)
  expect_equal(v[["TaxExpense"]], -50)
  expect_equal(v[["ProfitLoss"]], 0)
  expect_true(all(is.na(d$income_statement$contribution[d$income_statement$cvr == "22222222"])))
})

test_that("a line stated twice is read the same whatever else is read", {
  dir <- withr::local_tempdir()
  for (i in 1:3) write_filing(file.path(dir, paste0(i, ".xml")), strrep(i, 8))
  f <- file.path(dir, "2.xml")
  s <- readLines(f)
  writeLines(append(s, after = length(s) - 1L,
    '<fsa:ProfitLoss contextRef="y" unitRef="DKK" decimals="0">77</fsa:ProfitLoss>'), f)
  first <- function(p) {
    x <- suppressMessages(read_xbrl(p))
    x$value[x$cvr == "22222222" & x$elementid == "ProfitLoss"]
  }
  expect_equal(first(dir), first(f))
  expect_equal(first(f)[1], 430)
})

test_that("the sum stops at the result, not at the minority's share of it", {
  lines <- tibble::tibble(
    file = "a", code = c("1.010", "1.060", "1.100", "1.110"),
    elementid = c("GrossResult", "TaxExpense", "ProfitLoss",
                  "ProfitLossAttributableToMinorityInterest"),
    value = c(100, 20, 80, 0))
  cascade <- structure(tibble::tibble(), signs = data.frame(
    file = "a", basis = "parent", statement = "s",
    elementid = c("GrossResult", "TaxExpense", "ProfitLoss"),
    sign = c(1, -1, -1), total = 0, room = 1))
  expect_equal(.contributions(lines, cascade, "parent"), c(100, -20, 0, 0))
})

test_that("a comparative in thousands is allowed its rounding", {
  d <- facts(list("Equity", 472000, "open"), list("Equity", 390377, "end"),
             list("ProfitLoss", -81188, "year"), decimals = c("-3", "0", "0"))
  expect_true(.equity_bridge(d)$ok)
  d$decimals <- "0"
  expect_false(.equity_bridge(d)$ok)
})
