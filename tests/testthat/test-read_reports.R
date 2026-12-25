# The whole way, from XBRL files on disk written against the packaged
# taxonomy.

folder <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  write_filing(file.path(dir, "11111111_2022-12-31.xml"), "11111111", 2022)
  write_filing(file.path(dir, "11111111_2023-12-31.xml"), "11111111", 2023, 500)
  write_filing(file.path(dir, "22222222_2023-12-31.xml"), "22222222", 2023, 300)
  dir
}
quiet_read <- function(...) suppressMessages(read_reports(...))

test_that("the other functions take what it returned", {
  dir <- withr::local_tempdir()
  write_filing(file.path(dir, "a.xml"), "11111111", year = 2022)
  write_filing(file.path(dir, "b.xml"), "11111111", year = 2023)
  write_filing(file.path(dir, "c.xml"), "22222222", year = 2023)
  d <- quiet_read(dir)
  quiet <- function(e) suppressWarnings(suppressMessages(e))
  for (f in list(xbrl_lines, xbrl_movements, xbrl_company, xbrl_panel, xbrl_screen,
                 xbrl_validate, xbrl_period, check_statement, check_cascade,
                 check_cashflow, check_breakdown, check_movement))
    expect_equal(quiet(f(d)), quiet(f(d$facts)))
  expect_equal(xbrl_ratios(d), xbrl_ratios(d$panel))
  expect_equal(xbrl_robustness(d), xbrl_robustness(d$panel))
  expect_equal(quiet(xbrl_lines(d, "income_statement")), quiet(xbrl_lines(d$facts, "income")))
})

test_that("a folder becomes one object with every table", {
  d <- quiet_read(folder())
  expect_s3_class(d, "cvrr_reports")
  expect_named(d, c("panel", "company", "location", "audit", "checks",
                    "income_statement", "balance", "cash_flow", "movements",
                    "prose", "subtotals", "findings", "corrections", "left_out", "facts"))
  expect_equal(nrow(d$panel), 3)
  expect_equal(d$panel$equity_ratio, c(0.4, 0.5, 0.3))
  expect_true("n_factors" %in% names(d$panel))
  expect_true(all(d$panel$balance_reconciled))
  expect_equal(nrow(d$left_out), 0)
  expect_output(print(d), "3 filings")
})

test_that("the facts are validated, and the steps one by one give the same", {
  dir <- folder()
  d <- quiet_read(dir)
  x <- suppressMessages(read_xbrl(dir))
  expect_false(is.null(.validated(d$facts)))
  p <- suppressMessages(xbrl_panel(x))
  expect_equal(as.data.frame(d$panel[names(p)]), as.data.frame(p),
               ignore_attr = TRUE)
  expect_equal(d$balance[names(d$balance) != "all_passed"],
               suppressMessages(xbrl_accounts(x))$balance,
               ignore_attr = TRUE)
})

test_that("a figure is the same in the panel and in the statements", {
  dir <- withr::local_tempdir()
  write_filing(file.path(dir, "a.xml"), "11111111")
  x <- suppressMessages(read_xbrl(dir))
  local_mocked_bindings(read_xbrl = function(...) x)
  local_mocked_bindings(xbrl_standardise = function(x, ...) {
    i <- x$elementid == "Equity"
    x$value_tagged <- x$value
    x$standardised <- NA_character_
    x$value[i] <- 450
    x$standardised[i] <- "test"
    attr(x, "standardisation") <- tibble::tibble(
      kind = "unit", file = x$file[1], cvr = "11111111", elementid = "Equity",
      period = "2023-12-31", value_tagged = 400, value = 450,
      action = c("corrected comparative", "undecided"), detail = "")
    x
  })
  d <- quiet_read(dir)
  expect_equal(d$panel$equity, 450)
  expect_equal(d$balance$value[d$balance$elementid == "Equity"], 450)
  # Only what was changed is a correction.
  expect_equal(nrow(d$corrections), 1)
  expect_equal(d$corrections$value_tagged, 400)
})

test_that("a report that does not add up is marked, not removed", {
  dir <- folder()
  write_filing(file.path(dir, "33333333_2023-12-31.xml"), "33333333",
               assets = 5000)
  d <- quiet_read(dir)
  expect_true("33333333" %in% d$panel$cvr)
  expect_false(d$panel$balance_reconciled[d$panel$cvr == "33333333"])
  expect_true("33333333" %in% d$findings$cvr)
})

test_that("a report filed again replaces the first, everywhere, and is named", {
  dir <- folder()
  write_filing(file.path(dir, "22222222_2023-12-31_2.xml"), "22222222", 2023,
               350, approved = "2024-07-01")
  expect_no_warning(d <- quiet_read(dir))
  expect_equal(d$panel$equity[d$panel$cvr == "22222222"], 350)
  expect_equal(sum(d$company$cvr == "22222222"), 1)
  expect_equal(d$left_out$reason, "replaced by a later filing")
  expect_equal(basename(d$left_out$file), "22222222_2023-12-31.xml")
  expect_equal(d$left_out$cvr, "22222222")
})

test_that("what could not be read is in left_out with the reason", {
  dir <- folder()
  writeLines("not XML at all", file.path(dir, "44444444_2023-12-31.xml"))
  d <- suppressWarnings(quiet_read(dir))
  expect_equal(d$left_out$reason, "could not be read")
  expect_true(nzchar(d$left_out$detail))

  writeLines("<a/>", file.path(dir, "44444444_2023-12-31.xml"))
  d <- suppressWarnings(quiet_read(dir))
  expect_equal(d$left_out$reason, "no XBRL facts")
})

test_that("the record of the search says which reports are not there", {
  dir <- folder()
  writeLines("not XML at all", file.path(dir, "44444444_2023-12-31.xml"))
  h <- tibble::tibble(
    cvrnummer = c("11111111", "11111111", "44444444", "55555555", "66666666", "66666666"),
    slutdato = "2023-12-31",
    dokumenturl = paste0("http://example.invalid/", 1:6),
    dokumentmimetype = c("application/xml", "application/pdf", "application/xml",
                         "application/pdf", "application/xml", "application/pdf"),
    dokumenttype = "AARSRAPPORT",
    file = c("11111111_2023-12-31.xml", "11111111_2023-12-31.pdf",
             "44444444_2023-12-31.xml", "55555555_2023-12-31.pdf",
             "66666666_2023-12-31.xml", "66666666_2023-12-31.pdf"))
  saveRDS(h, file.path(dir, "hits.rds"))
  l <- suppressWarnings(quiet_read(dir))$left_out
  expect_equal(l$cvr, c("44444444", "55555555", "66666666"))
  expect_equal(l$reason, c("could not be read", "not published as XBRL",
                           "not downloaded"))
  expect_equal(l$detail[2], "published as pdf")
  expect_equal(l$period_end, rep(as.Date("2023-12-31"), 3))
})

test_that("a hits.rds that is something else does not stop the reading", {
  dir <- folder()
  saveRDS(1:3, file.path(dir, "hits.rds"))
  expect_equal(nrow(quiet_read(dir)$panel), 3)
})

test_that("with a register the panel gets the industry and compares within it", {
  per <- list(gyldigFra = "2010-01-01", gyldigTil = NULL)
  co <- function(cvr, code) list(
    cvrNummer = cvr, navne = list(list(navn = "Navn", periode = per)),
    livsforloeb = list(list(periode = per)),
    hovedbranche = list(list(branchekode = code, branchetekst = "b", periode = per)))
  reg <- .new_register(.register_tables(
    list(co(11111111, "411000"), co(22222222, "561010")),
    c("names", "lifespans", "industries")))
  d <- quiet_read(folder(), register = reg)
  expect_true(all(d$panel$registered))
  expect_equal(d$panel$industry_code, c("411000", "411000", "561010"),
               ignore_attr = TRUE)
  expect_equal(attr(d$panel, "group"), "industry_group")
  expect_equal(attr(quiet_read(folder())$panel, "group"), "class")
})

test_that("a wrong register or no taxonomy is refused before reading", {
  expect_error(read_reports("findes ikke", register = data.frame(a = 1)), "register")
  expect_error(read_reports("findes ikke", taxonomy = FALSE), "needs the taxonomy")
  expect_error(read_reports("findes ikke"), "not exist")
  expect_error(read_reports(withr::local_tempdir()), "xml")
})

test_that("a report takes the object, and ranks a company among the others", {
  dir <- withr::local_tempdir()
  for (i in 1:6)
    write_filing(file.path(dir, paste0(i, ".xml")), strrep(i, 8), equity = 100 * i)
  d <- quiet_read(dir, group = "currency")
  r <- suppressMessages(xbrl_report_data(d, cvr = "11111111", group = "currency"))
  expect_true(r$meta$peers)
  # The peers' panel has ratios already; the company's are computed all the same.
  expect_equal(r$panel$equity_ratio, 0.1)
  expect_equal(r$panel$equity_ratio_pct, 100 * 0.5 / 6)
  f <- withr::local_tempfile(fileext = ".html")
  suppressMessages(xbrl_report(d, f))
  expect_true(file.exists(f))
})

test_that("all_passed is on every table of figures, and says what failed", {
  dir <- folder()
  write_filing(file.path(dir, "33333333_2023-12-31.xml"), "33333333", assets = 5000)
  # A result for the year no signs can reach from the result before tax.
  write_filing(file.path(dir, "44444444_2023-12-31.xml"), "44444444", profit = 9999)
  d <- quiet_read(dir)
  ok <- stats::setNames(d$panel$all_passed, d$panel$cvr)
  expect_true(all(ok[c("11111111", "22222222")]))
  expect_false(ok[["33333333"]])
  expect_false(ok[["44444444"]])
  why <- stats::setNames(d$panel$failed_checks, d$panel$cvr)
  expect_true(is.na(why[["22222222"]]))
  expect_match(why[["33333333"]], "balance_reconciled")
  expect_equal(why[["44444444"]], "income_reconciled")
  for (t in c("income_statement", "balance")) {
    expect_equal(d[[t]]$all_passed, unname(ok[d[[t]]$cvr]), info = t)
    expect_equal(utils::tail(names(d[[t]]), 1), "file")
  }
  expect_message(read_reports(dir), "3 passed every check")
})

test_that("a report without a cash flow statement passes, and has no rows of one", {
  d <- quiet_read(folder())
  expect_equal(nrow(d$cash_flow), 0)
  expect_true("all_passed" %in% names(d$cash_flow))
  expect_false(any(d$panel$has_cash_flow))
  expect_true(all(is.na(d$panel$cashflow_reconciled)))
  expect_true(all(d$panel$all_passed))
})

test_that("the overall verdict is NA only where a statement went unchecked", {
  v <- function(income = TRUE, balance = TRUE, cash = NA, debt = NA, moves = NA,
                cover = NA, has = FALSE)
    .with_overall(tibble::tibble(
      income_reconciled = income, balance_reconciled = balance,
      cashflow_reconciled = cash, cashflow_debt_backed = debt,
      movements_reconciled = moves, movements_cover = cover, has_cash_flow = has))
  expect_true(v()$all_passed)
  expect_true(v(cash = TRUE, has = TRUE)$all_passed)
  expect_true(is.na(v(has = TRUE)$all_passed))
  expect_true(is.na(v(balance = NA)$all_passed))
  # A failure is a failure, whatever else is not known.
  expect_false(v(balance = NA, income = FALSE)$all_passed)
  two <- v(cash = FALSE, cover = FALSE, has = TRUE)
  expect_false(two$all_passed)
  expect_equal(two$failed_checks, "cashflow_reconciled, movements_cover")
  expect_equal(nrow(.with_overall(v()[0, ])), 0)
})
