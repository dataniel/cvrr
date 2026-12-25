# What a figure of the changes in equity is: which year it moved in, and
# whether its column is the whole or a part.

# An equity statement as the reader has it: a line per label, a value per column.
equity_of <- function(label, ..., header = NULL, part = "statement", explains = NA_character_,
                      role = "line", element = NA_character_, page = 1L) {
  V <- cbind(...)
  n <- nrow(V)
  k <- ncol(V)
  if (is.null(header)) header <- c(rep("", k - 1L), "I alt")
  data.frame(id = 1L, file = "a.pdf", page = page, part = part, statement = "equity", heading = NA_character_,
             explains = explains, line = rep(seq_len(n), each = k), label = rep(label, each = k),
             role = rep(rep(role, length.out = n), each = k), element = rep(rep(element, length.out = n), each = k),
             column = rep(seq_len(k), n), header = rep(header, n), value = as.vector(t(V)), unit = 1,
             period_start = as.Date("2023-01-01"), period_end = as.Date("2023-12-31"), stringsAsFactors = FALSE)
}

# The period of each line, as "start/end", with the start left out of a balance.
years_of <- function(a) {
  y <- .pdf_equity_years(a, .pdf_balance_at(tolower(a$label), a$period_start, a$period_end))
  out <- rep(NA_character_, nrow(a))
  out[y$row] <- ifelse(is.na(y$period_start), format(y$period_end), paste(y$period_start, y$period_end, sep = "/"))
  out[!duplicated(paste(a$part, a$line))]
}
this_year <- "2023-01-01/2023-12-31"
last_year <- "2022-01-01/2022-12-31"

test_that("the changes in equity over two or three years are each in their own", {
  two <- equity_of(c("Egenkapital 1. januar 2022", "\u00c5rets resultat", "Egenkapital 1. januar 2023",
                     "\u00c5rets resultat", "Egenkapital 31. december 2023"), c(100, 20, 120, 30, 150))
  expect_equal(years_of(two), c("2021-12-31", last_year, "2022-12-31", this_year, "2023-12-31"))

  three <- equity_of(c("Egenkapital 1. januar 2021", "\u00c5rets resultat", "Egenkapital 1. januar 2022", "\u00c5rets resultat",
                       "Egenkapital 1. januar 2023", "\u00c5rets resultat", "Egenkapital 31. december 2023"),
                     c(90, 10, 100, 20, 120, 30, 150))
  expect_equal(years_of(three), c("2020-12-31", "2021-01-01/2021-12-31", "2021-12-31", last_year, "2022-12-31",
                                  this_year, "2023-12-31"))

  one <- equity_of(c("Egenkapital 1. januar 2023", "\u00c5rets resultat", "Egenkapital 31. december 2023"), c(120, 30, 150))
  expect_equal(years_of(one), c("2022-12-31", this_year, "2023-12-31"))
})

test_that("the last line of the changes in equity needs no name to be the end", {
  a <- equity_of(c("Egenkapital 1. januar 2022", "\u00c5rets resultat", "Egenkapital 1. januar 2023", "\u00c5rets resultat", ""),
                 c(100, 20, 120, 30, 150), role = c("line", "line", "sum", "line", "sum"),
                 element = c("Equity", NA, "Equity", NA, "Equity"))
  expect_equal(years_of(a), c("2021-12-31", last_year, "2022-12-31", this_year, "2023-12-31"))
  # One that ends in no equity is left as it is.
  b <- a[a$line < 5, ]
  expect_true(all(is.na(years_of(b[b$line < 3, ]))))
})

test_that("what puts the start of the year right is no year of its own", {
  a <- equity_of(c("Egenkapital 1. januar 2023", "\u00c6ndring af regnskabspraksis", "Korrigeret egenkapital 1. januar 2023",
                   "\u00c5rets resultat", "Egenkapital 31. december 2023"), c(100, 5, 105, 30, 135))
  y <- years_of(a)
  expect_equal(y[2], this_year)
  expect_equal(y[c(3, 4, 5)], c("2022-12-31", this_year, "2023-12-31"))
})

test_that("last year in a table of its own is last year", {
  now <- equity_of(c("Egenkapital 1. januar 2023", "\u00c5rets resultat", "Egenkapital 31. december 2023"), c(120, 30, 150))
  before <- equity_of(c("Egenkapital 1. januar 2022", "\u00c5rets resultat", "Egenkapital 31. december 2022"), c(100, 20, 120),
                      part = "note", explains = "Egenkapital 1. januar 2023", page = 2L)
  expect_equal(years_of(rbind(now, before)),
               c("2022-12-31", this_year, "2023-12-31", "2021-12-31", last_year, "2022-12-31"))
  # A note to another line of it is a note.
  before$explains <- "\u00c5rets resultat"
  expect_true(all(is.na(years_of(rbind(now, before))[4:6])))
})

test_that("the whole of the equity is the column the others come to", {
  label <- c("Egenkapital 1. januar", "\u00c5rets resultat", "Egenkapital 31. december")
  whole <- function(..., header) .pdf_equity_whole(equity_of(label, ..., header = header))[seq_along(header)]
  capital <- c(500, 0, 500)
  carried <- c(700, 300, 1000)
  minority <- c(80, 20, 100)
  # Whatever stands over it.
  expect_equal(whole(capital, carried, capital + carried, header = c("tkr.", "", "Ultimo")), c(FALSE, FALSE, TRUE))
  # "I alt" is the owners' share where the minority and one for all follow.
  owners <- capital + carried
  expect_equal(whole(capital, carried, owners, minority, owners + minority,
                     header = c("Kapital", "Overf\u00f8rt", "I alt", "Minoriteter", "Egenkapital i alt")),
               c(FALSE, FALSE, FALSE, FALSE, TRUE))
  # Two reserves and no column for the whole.
  expect_equal(whole(capital, carried, header = c("Kapital", "Overf\u00f8rt")), c(NA, NA))
  # One reserve and the whole add to nothing, so the words tell, in both languages.
  expect_equal(whole(carried, carried, header = c("Overf\u00f8rt resultat", "I alt Total")), c(FALSE, TRUE))
})

test_that("development projects and reserves are parts, and no variance", {
  m <- .pdf_column_meaning(c("Udviklingsprojekter under udf\u00f8relse", "Reserve for udviklingsomkostninger",
                             "Midlertidig forskel", "Udvikling", "Forskel", "\u00c6ndring", "Afvigelse"),
                           rep(2023L, 7), as.Date(rep("2023-01-01", 7)), as.Date(rep("2023-12-31", 7)))
  expect_equal(m$scenario, c("actual", "actual", "actual", rep("variance", 4)))
  expect_equal(m$member[2], "reserve for udviklingsomkostninger")
})
