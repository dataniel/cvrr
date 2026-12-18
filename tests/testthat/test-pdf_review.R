# What failed, why, and where: pdf_review() on what pdf_verify() returns,
# made by hand.
verified <- function() {
  reports <- tibble::tibble(id = 1:4, cvr = c("11111111", "22222222", "33333333", "44444444"),
                            name = c("A", "B", "C", "D"), period_end = as.Date("2023-12-31"),
                            verified = c(TRUE, FALSE, FALSE, FALSE),
                            income = c("adds up", "adds up", "adds up", "not found"),
                            file = paste0(c("a", "b", "c", "d"), ".pdf"))
  accounts <- data.frame(id = rep(1:3, each = 2), part = "statement",
                         statement = rep(c("income", "assets"), 3), label = "x", note = NA_character_,
                         explains = NA_character_, heading = NA_character_,
                         ocr = c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE), corrected = FALSE,
                         file = rep(c("a.pdf", "b.pdf", "c.pdf"), each = 2), page = rep(c(3L, 4L), 3),
                         stringsAsFactors = FALSE)
  checks <- data.frame(
    id = c(1L, 2L, 2L, 3L, 4L), cvr = reports$cvr[c(1, 2, 2, 3, 4)], name = reports$name[c(1, 2, 2, 3, 4)],
    period_end = as.Date("2023-12-31"), report = 1L,
    check = c("income statement adds up", "assets equal liabilities", "depreciation agrees",
              "assets equal liabilities", "income statement adds up"),
    ok = c(TRUE, FALSE, FALSE, FALSE, FALSE),
    detail = c(NA, "1 in assets, 2 in liabilities", "x", "y", "no income statement was found"),
    diff = c(NA, 1000, 5, 400000, NA), share = c(NA, 0.0001, 0, 0.2, NA),
    file = reports$file[c(1, 2, 2, 3, 4)], stringsAsFactors = FALSE)
  out <- list(reports = reports, accounts = tibble::as_tibble(accounts),
              movements = data.frame(id = integer(), file = character(), page = integer()),
              tax = NULL, checks = tibble::as_tibble(checks))
  class(out) <- c("cvrr_pdf_accounts", "list")
  out
}

test_that("each no is given its cause, and the report nearest to verified comes first", {
  r <- pdf_review(verified())
  expect_equal(r$cvr, c("22222222", "33333333", "44444444"))
  expect_equal(r$cause, c("small", "scan", "not found"))
  expect_equal(r$pages, c("4", "4", NA))
  expect_equal(r$others, c(0L, 0L, 0L))
  expect_equal(attr(r, "reports")$why, c("verified", "small", "scan", "not found"))
  # Advice is left out unless asked for.
  expect_false("depreciation agrees" %in% r$check)
  expect_true("depreciation agrees" %in% pdf_review(verified(), advice = TRUE)$check)
})

test_that("pdf_review() wants what pdf_verify() returned", {
  expect_error(pdf_review(list()), "pdf_verify")
})
