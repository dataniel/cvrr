# The company row and the facts .implausible() reads, one filing a year.
company <- function(year = 2023, ...) {
  d <- data.frame(
    file = paste0(year, ".xml"), cvr = "10000001", form = "ApS",
    period_end = as.Date(paste0(year, "-12-31")), currency = "DKK", employees = 3,
    reporting_class = "Regnskabsklasse B",
    approved = as.Date(paste0(year + 1, "-04-01")),
    general_meeting = as.Date(paste0(year + 1, "-05-01")))
  more <- list(...)
  for (v in names(more)) d[[v]] <- more[[v]]
  d
}
figures <- function(..., year = 2023, basis = "parent") {
  v <- c(...)
  code <- c(Assets = "1", LiabilitiesAndEquity = "2", Equity = "2.1",
            ContributedCapital = "2.1.1", ShorttermDebtToBanks = "2.2")
  data.frame(
    file = paste0(year, ".xml"), basis = basis, elementid = names(v), label = names(v),
    statement = ifelse(names(v) %in% names(code), .BALANCE_STATEMENTS[1], "IncomeStatement"),
    code = ifelse(names(v) %in% names(code), code[names(v)], "9"), value = unname(v),
    is_line = TRUE, abstract = FALSE, decimals = "0", period = as.Date(paste0(year, "-12-31")),
    period_end = as.Date(paste0(year, "-12-31")))
}
says <- function(d, comp = company()) .implausible(d, comp)$finding
sound <- c(Assets = 1e6, Equity = 2e5, ContributedCapital = 5e4, ProfitLoss = 1e4,
           EmployeeBenefitsExpense = 3e5)

test_that("an ordinary filing has nothing", {
  expect_null(.implausible(figures(sound), company()))
  expect_null(.implausible(figures(sound), company()[0, ]))
})

test_that("a date is held against the year", {
  expect_equal(says(figures(sound), company(approved = as.Date("2023-04-01"))),
               "approved before the year ended")
  expect_equal(says(figures(sound), company(general_meeting = as.Date("2025-02-01"))),
               "approved more than a year late")
  expect_null(says(figures(sound), company(general_meeting = as.Date("2024-09-01"))))
})

test_that("the share capital is held against the least the law has allowed", {
  low <- replace(sound, "ContributedCapital", 25000)
  expect_equal(says(figures(low)), "share capital below the legal minimum")
  # The minimum for an ApS was halved on 1 January 2025.
  expect_null(says(figures(low, year = 2025), company(2025)))
  expect_equal(says(figures(replace(sound, "ContributedCapital", 1e5)), company(form = "A/S")),
               "share capital below the legal minimum")
  # In another currency there is no saying, and a foundation has no such rule.
  expect_null(says(figures(low), company(currency = "EUR")))
  expect_null(says(figures(low), company(form = "Fond")))
})

test_that("figures that cannot go together are found", {
  expect_equal(says(figures(sound, ProposedDividendRecognisedInEquity = 180000)),
               "proposed dividend beyond the free reserves")
  expect_null(says(figures(sound, ProposedDividendRecognisedInEquity = 150000)))
  expect_equal(says(figures(sound), company(employees = 0)), "staff costs but no employees")
  expect_equal(says(figures(sound, EquityRatio = 35)),
               "another equity ratio than its figures give")
  # 20 per cent, whether written 20 or 0.20.
  expect_null(says(figures(sound, EquityRatio = 20)))
  expect_null(says(figures(sound, EquityRatio = 0.2)))
})

test_that("an amount with one side only is not below zero, but equity may be", {
  r <- .implausible(figures(sound, ShorttermDebtToBanks = -5000), company())
  expect_equal(r$finding, "an amount below zero that cannot be")
  expect_equal(r$amount, -5000)
  expect_equal(says(figures(sound, Revenue = -10)), "an amount below zero that cannot be")
  expect_null(says(figures(sound, ShorttermDebtToBanks = -1)))
  expect_null(says(figures(replace(sound, "Equity", -2e5))))
})

test_that("last year's report is held against this year's", {
  comp <- rbind(company(2022), company(2023))
  same <- .implausible(rbind(figures(sound, year = 2022), figures(sound)), comp)
  expect_equal(same$finding, "the same figures as last year")
  expect_equal(same$file, "2023.xml")
  # A result that happens to be the same is not enough.
  other <- replace(sound, "Assets", 1.1e6)
  expect_null(.implausible(rbind(figures(sound, year = 2022), figures(other)), comp))

  big <- c(Assets = 6e7, Equity = 2e7, ContributedCapital = 5e4, ProfitLoss = 1)
  staff <- transform(comp, employees = 60)
  now <- replace(big, "ProfitLoss", 2)
  r <- .implausible(rbind(figures(big, year = 2022), figures(now)), staff)
  expect_equal(r$finding, "class B beyond its size limits")
  # The first year over the limits the class still stands.
  staff$employees[1] <- 40
  expect_null(.implausible(rbind(figures(big, year = 2022), figures(now)), staff))
})

test_that("another currency is another currency only with none in common", {
  expect_equal(.other_currency(c("CAD", "DKK+USD", "DKK", NA, "DKK"),
                               c("DKK", "USD", "DKK", "DKK", NA)),
               c(TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(.other_currency(character(), character()), logical())
  comp <- rbind(company(2022), company(2023, currency = "CAD"))
  r <- .currency_changes(comp)
  expect_equal(r$detail, "DKK, then CAD")
  expect_equal(r$file, "2023.xml")
  p <- data.frame(cvr = "1", period_end = as.Date(c("2022-12-31", "2023-12-31")),
                  basis = "parent", class = "B", currency = c("DKK", "CAD"),
                  assets = c(100, 400), equity = c(50, 80), profit = c(1, 2),
                  operating_profit = c(1, 2))
  expect_true(all(is.na(xbrl_ratios(p)$assets_growth)))
  p$currency <- "DKK"
  expect_equal(xbrl_ratios(p)$assets_growth[2], 3)
})

test_that("a group's equity is its parent's, with or without the minority", {
  two <- function(group, own, minority = NULL) rbind(
    figures(c(Equity = group, MinorityInterests = minority), basis = "consolidated"),
    figures(c(Equity = own)))
  expect_null(.group_equity(two(1000, 1000)))
  expect_null(.group_equity(two(1200, 1000, 200)))
  expect_null(.group_equity(two(1000, 1000, 200)))
  r <- .group_equity(two(1500, 1000))
  expect_equal(r$finding, "the group's equity is not the parent's")
  expect_equal(r$amount, 500)
  expect_null(.group_equity(figures(c(Equity = 1000))))
})

test_that("a period between two reports is listed as left out", {
  dir <- withr::local_tempdir()
  for (y in c(2020, 2022, 2023)) write_filing(file.path(dir, paste0(y, ".xml")), "10000001", y)
  d <- suppressMessages(read_reports(dir))
  gap <- d$left_out[d$left_out$reason == "a period between two reports", ]
  expect_equal(gap$cvr, "10000001")
  expect_equal(gap$period_end, as.Date("2021-12-31"))
  expect_equal(gap$detail, "nothing from 2021-01-01 to 2021-12-31")
})
