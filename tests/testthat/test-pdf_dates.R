# An accounting year does not always end in December.

test_that("a line is a balance at the start or at the end by its words, or by its date", {
  from <- as.Date("2022-05-01")
  to <- as.Date("2023-04-30")
  low <- c("likvider primo", "likvider ultimo", "likvider 1. maj", "likvider 30. april 2023", "likvider 01-05-2022",
           "likvider 30/4", "k\u00f8b af b\u00e5d 1. juni 2022", "\u00e5rets resultat")
  expect_equal(.pdf_balance_at(low, from, to), c("start", "end", "start", "end", "start", "end", "", ""))
  # The day before the first is the start as well: "Egenkapital 30. april 2022".
  expect_equal(.pdf_balance_at("egenkapital 30. april 2022", from, to), "start")
  # With no period known, the first and the last of any month.
  expect_equal(.pdf_balance_at(c("saldo 1. juli", "saldo 30. juni", "saldo 1-5 \u00e5r"), NA, NA), c("start", "end", ""))
})

test_that("the last day of the year is that of this year or another", {
  end <- as.Date("2023-06-30")
  expect_equal(.pdf_at_year_end(c("egenkapital 30.06.2021", "kapitalforh\u00f8jelse 31.08.2015", "30. juni"), end),
               c(TRUE, FALSE, TRUE))
  expect_true(.pdf_at_year_end("28. februar 2023", as.Date("2024-02-29")))
  expect_true(.pdf_at_year_end("31. marts"))
  expect_false(.pdf_at_year_end("1. marts"))
})

test_that("a day and a month are read in words and in figures", {
  d <- .pdf_label_day(c("1. oktober 2023", "31 december", "1/10", "01.10", "may 31", "1.000", "note 12"))
  expect_equal(d$day, c(1L, 31L, 1L, 1L, NA, NA, NA))
  expect_equal(d$month, c(10L, 12L, 10L, 10L, NA, NA, NA))
  expect_equal(.pdf_label_date(c("pr. 30.9.23", "31 dec 2022", "31/12 2021", "2023")), as.Date(c("2023-09-30", "2022-12-31", "2021-12-31", NA)))
})

test_that("months later is the first of the month", {
  expect_equal(as.Date(.pdf_months_later(as.Date(c("2023-01-31", "2023-11-15")), c(1L, 3L))),
               as.Date(c("2023-02-01", "2024-02-01")))
  expect_true(is.na(.pdf_months_later(as.Date(NA), 1L)))
})
