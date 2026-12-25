# Whose report it is, as the front page has it.

# A line of a page, in letters of the height given.
set <- function(text, y, height = 10, x = 60) {
  w <- strsplit(text, " ", fixed = TRUE)[[1]]
  size <- nchar(w) * height / 2
  data.frame(width = size, height = height, x = x + cumsum(c(0, size[-length(size)] + 3)), y = y,
             space = seq_along(w) < length(w), text = w)
}
rest <- function() rbind(set("Havnevej 1, 3900 Nuuk", 140), set("CVR-nr. 12 34 56 74", 160),
                         set("Dirigent for generalforsamlingen er valgt af de fremm\u00f8dte", 400))
whole <- function(name, ...) .pdf_whole_name(name, list(rbind(..., rest())))

test_that("a name in two lines on the front page is read whole", {
  expect_equal(whole("ApS", set("Bygdens T\u00f8mrer- og Entrepren\u00f8rfirma", 80, 28), set("ApS", 110, 28, 150)),
               "Bygdens T\u00f8mrer- og Entrepren\u00f8rfirma ApS")
  expect_equal(whole("Fiskehuset -", set("Fiskehuset -", 80, 28), set("Havnens Venner", 110, 28)),
               "Fiskehuset - Havnens Venner")
  # What stands apart on the line above is no part of it.
  expect_equal(whole("Development A/S", set("Fjeldets By", 80, 20), set("\u00c5rsrapport 2021", 80, 20, 330),
                     set("Development A/S", 102, 20)), "Fjeldets By Development A/S")
})

test_that("a line that is no part of the name is left out of it", {
  one <- set("Fiskehuset A/S", 110, 28)
  # In other letters, further up, the auditor's, a title, or another company.
  expect_equal(whole("Fiskehuset A/S", set("Velkommen til", 90, 12), one), "Fiskehuset A/S")
  expect_equal(whole("Fiskehuset A/S", set("Velkommen til", 40, 28), one), "Fiskehuset A/S")
  expect_equal(whole("Fiskehuset A/S", set("Havnens Revision", 80, 28), one), "Fiskehuset A/S")
  expect_equal(whole("Fiskehuset A/S", set("\u00c5rsrapport for", 80, 28), one), "Fiskehuset A/S")
  expect_equal(whole("Fiskehuset A/S", set("Moderselskabet ApS", 80, 28), one), "Fiskehuset A/S")
  # In running text, letters of one size say nothing.
  expect_equal(whole("Fiskehuset A/S", set("Vi har revideret", 98), set("Fiskehuset A/S", 110)), "Fiskehuset A/S")
  expect_equal(.pdf_whole_name(NA_character_, list()), NA_character_)
})

test_that("a title or a rule about the name is taken off", {
  name <- function(line) .pdf_company(list(c(line, "CVR-nr. 12 34 56 74")))$name
  expect_equal(name("\u00c5rsrapport 2023 Fiskehuset A/S"), "Fiskehuset A/S")
  expect_equal(name("2 Fiskehuset A/S \u2013\u2013\u2013\u2013"), "Fiskehuset A/S")
  expect_equal(name("3 Is ApS"), "3 Is ApS")
})
