# The join itself, on filings written against the packaged taxonomy. What the
# taxonomy package on disk gives is in test-taxonomy.R.

ACTIVITY <- "IdentificationOfComponentOfCashFlowsFromUsedInFinancingActivitiesDimension"
AMOUNT <- "AmountOfComponentOfCashFlowsFromUsedInFinancingActivities"
NAMED <- "NameOfComponentOfCashFlowsFromUsedInFinancingActivities"
GRANTS <- "IdentificationOfOtherOperatingIncomeDimension"

filings <- function(..., env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  f <- file.path(dir, c(...))
  for (k in seq_along(f)) write_filing(f[k], paste0("1111111", k))
  f
}

test_that("one filing with a taxonomy nobody has does not take the others with it", {
  f <- filings("a.xml", "b.xml")
  s <- readLines(f[1])
  writeLines(sub("taxonomy/20231001", "taxonomy/19990101", s, fixed = TRUE), f[1])
  expect_warning(x <- suppressMessages(read_xbrl(f)), "No packaged taxonomy holds")
  # The unknown one is first in the folder. The default that makes an untagged
  # figure the parent's was once taken from the first filing for all of them.
  expect_equal(unique(x$basis[x$file == f[2]]), "parent")
  expect_true(all(is.na(x$basis[x$file == f[1]])))
  expect_true(any(x$statement[x$file == f[2]] %in% "BalanceSheetAccountForm"))
})

test_that("a filing that names no taxonomy keeps its facts beside one that does", {
  f <- filings("a.xml", "b.xml")
  s <- readLines(f[1])
  writeLines(s[!grepl("schemaRef", s)], f[1])
  x <- suppressMessages(read_xbrl(f))
  a <- x[x$file == f[1], ]
  expect_equal(a$value[a$elementid == "Assets"], 1000)
  expect_true(all(is.na(a$statement)))
  # In the order of the files, and of each filing's own facts.
  expect_equal(unique(x$file), f)
  one <- suppressMessages(read_xbrl(f[2]))
  expect_equal(x$elementid[x$file == f[2]], one$elementid)
})

test_that("the taxonomy is not joined on twice", {
  f <- filings("a.xml")
  x <- suppressMessages(read_xbrl(f))
  expect_error(add_taxonomy(x), "has its taxonomy already")
  bare <- read_xbrl(f, taxonomy = FALSE)
  expect_equal(suppressMessages(add_taxonomy(bare)), x, ignore_attr = "failed")
  expect_false(any(grepl("^dim_", names(add_taxonomy(bare, dimensions = FALSE)))))
})

test_that("a subsidiary's equity is not the company's", {
  f <- filings("a.xml")
  related <- "IdentificationOfRelatedEntityDimension"
  add_typed(f, list(related, 1, "Equity", 77, "i"), list(related, 2, "Equity", 88, "i"))
  x <- suppressMessages(read_xbrl(f))
  q <- x[x$elementid == "Equity" & x$statement %in% "BalanceSheetAccountForm", ]
  expect_equal(q$value, c(400, 77, 88))
  expect_equal(q$is_line, c(TRUE, FALSE, FALSE))
  expect_equal(q$dimensions[2:3], rep(paste0("fsa:", related), 2))
  expect_equal(q$dim_IdentificationOfRelatedEntity, c(NA, "1", "2"))
  l <- xbrl_lines(x, "balance")
  expect_equal(l$value[l$elementid == "Equity"], 400)
  # They are no parts of it either.
  expect_equal(nrow(check_breakdown(x)), 0)
})

test_that("a cash flow the filer named is a line with that name", {
  f <- filings("a.xml")
  add_facts(f, list("CashFlowsFromUsedInFinancingActivities", 90, "y"),
            list("CashFlowsFromUsedInOperatingActivities", 10, "y"),
            list("NetIncreaseDecreaseInCashAndCashEquivalents", 100, "y"))
  add_typed(f, list(ACTIVITY, 1, NAMED, "Loan from the owner", "y"),
            list(ACTIVITY, 1, AMOUNT, 60, "y"),
            list(ACTIVITY, 2, NAMED, "Deposit from tenants", "y"),
            list(ACTIVITY, 2, AMOUNT, 30, "y"),
            # Two of the same amount are two lines.
            list(ACTIVITY, 3, AMOUNT, 30, "y"), list(ACTIVITY, 4, AMOUNT, -30, "y"))
  x <- suppressMessages(read_xbrl(f))
  l <- xbrl_lines(x, "cashflow")
  own <- l[l$elementid == AMOUNT, ]
  expect_equal(own$value, c(60, 30, 30, -30))
  expect_equal(own$label[1:2], c("Loan from the owner", "Deposit from tenants"))
  # Without a name it keeps the taxonomy's.
  expect_match(own$label[3], "pengestr")
  expect_equal(sub("^.*[.]", "", own$code), c("001", "002", "003", "004"))
  # And they make up the activity.
  cf <- check_cashflow(x)
  expect_equal(cf$verdict[cf$check == "untagged: financing"], "complete")
})

test_that("a sign is turned on the one line of the filer's that has it wrong", {
  f <- filings("a.xml")
  add_facts(f, list("CashFlowsFromUsedInFinancingActivities", 30, "y"))
  add_typed(f, list(ACTIVITY, 1, AMOUNT, 60, "y"), list(ACTIVITY, 2, AMOUNT, 30, "y"))
  x <- suppressMessages(xbrl_standardise(suppressMessages(read_xbrl(f))))
  own <- x[x$elementid == AMOUNT, ]
  expect_equal(own$value, c(60, -30))
  expect_equal(own$value_tagged, c(60, 30))
  expect_equal(attr(x, "standardisation")$elementid, AMOUNT)
})

test_that("a line given in parts only is their sum, and says so", {
  f <- filings("a.xml")
  add_typed(f, list(GRANTS, 1, "OtherOperatingIncome", 25, "y"),
            list(GRANTS, 2, "OtherOperatingIncome", 15, "y"))
  l <- xbrl_lines(suppressMessages(read_xbrl(f)), "income")
  part <- l[l$elementid == "OtherOperatingIncome", ]
  expect_equal(part$value, 40)
  expect_equal(part$source, "derived: sum of its parts")
  # Where the filing gives the line, that is the line.
  add_facts(f, list("OtherOperatingIncome", 45, "y"))
  l <- xbrl_lines(suppressMessages(read_xbrl(f)), "income")
  expect_equal(l$value[l$elementid == "OtherOperatingIncome"], 45)
  expect_equal(l$source[l$elementid == "OtherOperatingIncome"], "reported")
})

test_that("a filing newer than the tables is read with the newest they have", {
  f <- filings("a.xml", "b.xml")
  s <- readLines(f[1])
  writeLines(gsub("20231001", "20991001", s, fixed = TRUE), f[1])
  bare <- read_xbrl(f, taxonomy = FALSE)
  expect_message(x <- add_taxonomy(bare), "20991001 is not packaged with cvrr; read with 20251001")
  a <- x[x$file == f[1], c("elementid", "statement", "value", "basis")]
  b <- x[x$file == f[2], c("elementid", "statement", "value", "basis")]
  a <- a[a$statement %in% "BalanceSheetAccountForm", ]
  expect_equal(a, b[b$statement %in% "BalanceSheetAccountForm", ])
  expect_equal(unique(a$basis), "parent")
  # One the tables have is not spoken of.
  expect_no_message(add_taxonomy(bare[bare$file == f[2], ]))
})

test_that("a taxonomy given for the new filings leaves the others the packaged one", {
  f <- filings("a.xml")
  tax <- read_taxonomy(testthat::test_path("fixtures", "taxonomy-20240101.zip"))
  own <- testthat::test_path("fixtures", "balance-filing.xml")
  x <- suppressMessages(read_xbrl(c(f, own), taxonomy = tax))
  expect_true("BalanceSheetAccountForm" %in% x$statement[x$file == f])
  expect_true("BalanceSheet" %in% x$statement[x$file == own])
})
