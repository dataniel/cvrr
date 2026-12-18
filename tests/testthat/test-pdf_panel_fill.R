# What the balance sheet leaves no room for, and what it prints unnamed.
row <- function(...) {
  x <- data.frame(assets = 1000000, noncurrent_assets = 600000, current_assets = 400000,
                  intangible_assets = 0, tangible_assets = 500000, financial_assets = 100000,
                  equity = 300000, provisions = 50000, longterm_debt = 250000, shortterm_debt = 400000,
                  balance_reconciled = TRUE)
  m <- list(...)
  for (k in names(m)) x[[k]] <- m[[k]]
  x
}

test_that("a figure the rest leaves no room for is nought, and says so", {
  out <- .pdf_panel_fill(row(longterm_debt = NA, shortterm_debt = 650000), list(numeric()))
  expect_equal(out$longterm_debt, 0)
  expect_equal(out$derived, "longterm_debt")
  # Rounded to the thousand, a remainder of a thousand or two is nought too.
  out <- .pdf_panel_fill(row(longterm_debt = NA, shortterm_debt = 649000), list(numeric()))
  expect_equal(out$longterm_debt, 0)
})

test_that("a remainder is filled in only where the balance sheet prints it", {
  x <- row(provisions = NA)
  expect_true(is.na(.pdf_panel_fill(x, list(c(1000000, 300000)))$provisions))
  out <- .pdf_panel_fill(x, list(c(1000000, 300000, 50000)))
  expect_equal(out$provisions, 50000)
  expect_equal(out$derived, "provisions")
})

test_that("nothing is filled where two are missing, the sheet does not add up, or the rest is below nought", {
  expect_true(all(is.na(unlist(.pdf_panel_fill(row(provisions = NA, longterm_debt = NA), list(50000))[c("provisions", "longterm_debt")]))))
  expect_true(is.na(.pdf_panel_fill(row(provisions = NA, balance_reconciled = FALSE), list(50000))$provisions))
  expect_true(is.na(.pdf_panel_fill(row(provisions = NA, equity = 400000), list(-50000))$provisions))
  expect_true(is.na(.pdf_panel_fill(row(), list(numeric()))$derived))
})

test_that("a figure filled by one identity may complete the next", {
  out <- .pdf_panel_fill(row(noncurrent_assets = NA, intangible_assets = NA), list(c(1000000, 600000)))
  expect_equal(out$noncurrent_assets, 600000)
  expect_equal(out$intangible_assets, 0)
  expect_equal(out$derived, "noncurrent_assets; intangible_assets")
})
