skip_if_not_installed("pdftools")

# Words are placed one by one, as a typesetter does: figures by their right edge.
page <- function(lines, edges, number = NULL) {
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  graphics::plot.window(c(0, 595), c(0, 842), xaxs = "i", yaxs = "i")
  y <- 780
  for (l in lines) {
    if (nzchar(l[1])) graphics::text(60, y, l[1], adj = c(0, 0), cex = .75)
    for (k in seq_along(l)[-1]) if (nzchar(l[k]))
      graphics::text(edges[k - 1], y, l[k], adj = c(1, 0), cex = .75)
    y <- y - 16
  }
  if (!is.null(number)) graphics::text(530, 30, number, adj = c(1, 0), cex = .75)
}
report <- function(..., edges = c(430, 530), name = "internt.pdf", env = parent.frame()) {
  f <- file.path(withr::local_tempdir(.local_envir = env), name)
  grDevices::pdf(f, width = 595 / 72, height = 842 / 72)
  for (p in list(...)) page(p, edges)
  grDevices::dev.off()
  f
}
front <- function(name = "Testskibet ApS", cvr = "12 34 56 74", year = 2023) list(
  c(name), c("Havnevej 1, 3900 Nuuk"), c(paste("CVR-nr.", cvr)), c("\u00c5rsrapport"),
  c(sprintf("1. januar - 31. december %d", year)))
statement <- list(
  c("Resultatopg\u00f8relse 1. januar - 31. december"),
  c("Note", "2023", "2022"),
  c("Fangst og salg", "1.000.000", "900.000"),
  c("Olie og is", "-200.000", "-250.000"),
  c("D\u00e6kningsbidrag", "800.000", "650.000"),
  c("1. Hyre", "-500.000", "-450.000"),
  c("2. Skibets drift", "-120.000", "-90.000"),
  c("Resultat f\u00f8r skat", "180.000", "110.000"),
  c("Skat", "-45.000", "-27.500"),
  c("\u00c5rets resultat", "135.000", "82.500"))
notes <- list(
  c("Noter"), c("", "2023", "2022"),
  c("1. Hyre"),
  c("Hyre til bes\u00e6tning", "470.000", "430.000"),
  c("Pension", "40.000", "20.000"),
  c("Refusion af sygehyre", "-10.000", "0"),
  c("", "500.000", "450.000"),
  c("Gennemsnitligt antal ansatte", "3", "2"),
  c("2. Skibets drift"),
  c("Reparation af garn", "70.000", "60.000"),
  c("Havneafgift", "50.000", "30.000"),
  c("I alt", "120.000", "90.000"))
val <- function(p, l, k = 1, part = "statement")
  p$value[p$label == l & p$column == k & p$part == part]

test_that("a statement with names of its own is read by its sums", {
  expect_no_warning(p <- read_pdf_income(report(front(), statement, notes)))
  s <- p[p$part == "statement", ]
  expect_true(all(s$reconciled))
  expect_equal(unique(s$label[s$role == "sum"]),
               c("D\u00e6kningsbidrag", "Resultat f\u00f8r skat", "\u00c5rets resultat"))
  expect_equal(val(p, "Hyre"), -500000)
  expect_equal(val(p, "\u00c5rets resultat", 2), 82500)
  expect_equal(unique(s$header[s$column == 2]), "2022")
  expect_equal(unique(s$note[s$label == "Hyre"]), "1")
  expect_false(any(s$turned))
})

test_that("a note on costs gets the sign of the statement, people do not", {
  p <- read_pdf_income(report(front(), statement, notes))
  n <- p[p$part == "note" & p$explains == "Hyre", ]
  expect_true(all(n$reconciled))
  expect_equal(val(n, "Hyre til bes\u00e6tning", part = "note"), -470000)
  expect_equal(val(n, "Refusion af sygehyre", part = "note"), 10000)
  expect_equal(n$value[n$role == "sum" & n$column == 1], -500000)
  expect_equal(val(n, "Gennemsnitligt antal ansatte", part = "note"), 3)
  expect_true(all(n$turned[n$label == "Pension"]))
  expect_false(any(n$turned[n$label == "Gennemsnitligt antal ansatte"]))
  expect_equal(sum(p$value[p$explains %in% "Skibets drift" & p$role == "line" & p$column == 1]), -120000)
})

test_that("costs printed without a minus get one", {
  bare <- lapply(statement, function(l) sub("^-", "", l))
  p <- read_pdf_income(report(front(), bare, notes))
  expect_equal(val(p, "Hyre"), -500000)
  expect_equal(val(p, "Skat"), -45000)
  expect_true(all(p$turned[p$label == "Olie og is"]))
  expect_false(any(p$turned[p$label == "Fangst og salg"]))
  expect_true(all(p$turned[p$part == "note" & p$label == "Pension"]))
})

test_that("specifications without a number are found by their amount", {
  plain <- function(x) lapply(x, function(l) sub("^[0-9]\\. ", "", l))
  p <- read_pdf_income(report(front(), plain(statement), plain(notes)))
  n <- p[p$part == "note", ]
  expect_setequal(n$explains, c("Hyre", "Skibets drift"))
  expect_equal(val(n, "Havneafgift", part = "note"), -50000)
})

test_that("a budget and \u00f8re are read", {
  p <- read_pdf_income(report(c(front(), list(c("Regnskabet er et internt arbejdspapir til bestyrelsen og er ikke offentliggjort"))), list(
    c("Driftsregnskab", "Realiseret", "Budget", "Afvigelse"),
    c("Salg", "1.000.000,50", "950.000,00", "50.000,50"),
    c("Vareforbrug", "-400.000,25", "-380.000,00", "-20.000,25"),
    c("Husleje", "-100.000,00", "-100.000,00", "0,00"),
    c("\u00c5rets resultat", "500.000,25", "470.000,00", "30.000,25")),
    edges = c(330, 430, 530)))
  expect_true(all(p$reconciled))
  expect_equal(val(p, "Salg"), 1000000.5)
  expect_equal(unique(p$header), c("Realiseret", "Budget", "Afvigelse"))
})

test_that("a figure that breaks a sum is told of, wherever it stands", {
  for (k in c(3, 6, 9)) {
    wrong <- statement
    wrong[[k]][2] <- sub("([0-9])0\\.000$", "\\17.000", wrong[[k]][2])
    if (identical(wrong, statement)) wrong[[k]][2] <- "-48.000"
    expect_warning(p <- read_pdf_income(report(front(), wrong, notes)), "does not add up")
    # This year's column is wrong; last year's adds up by itself.
    s <- p[p$part == "statement", ]
    expect_false(any(s$reconciled[s$column == 1]))
    expect_true(all(s$reconciled[s$column == 2]))
  }
})

test_that("a file without a statement is named", {
  expect_warning(p <- read_pdf_income(report(front(), notes)), "No income statement.*internt")
  expect_equal(nrow(p), 0)
  expect_true(all(c("turned", "explains", "name") %in% names(p)))
})

test_that("company and period are read, and the auditor's number is not", {
  r <- read_pdf_reports(report(
    c(front(year = 2022), list(c("Nordlys Revision A/S"), c("CVR-nr. 10 00 00 09"))), statement))
  expect_equal(r$cvr, "12345674")
  expect_equal(r$name, "Testskibet ApS")
  expect_equal(r$period_start, as.Date("2022-01-01"))
  expect_equal(r$period_end, as.Date("2022-12-31"))
  # A number that fails its check digit is not one.
  expect_true(is.na(read_pdf_reports(report(front(cvr = "12 34 56 78"), statement))$cvr))
})

test_that("periods are known in the ways they are written", {
  per <- function(...) format(.pdf_period(list(c(...))))
  expect_equal(per("Regnskabs\u00e5r 01.07.2021 - 30.06.2022"), c("2021-07-01", "2022-06-30"))
  expect_equal(per("1 April 2023 to 31 March 2024"), c("2023-04-01", "2024-03-31"))
  expect_equal(per("\u00c5rsrapport 2022", "1. januar - 31. december"), c("2022-01-01", "2022-12-31"))
  expect_equal(per("1/10 2022 - 30/9 2023"), c("2022-10-01", "2023-09-30"))
  expect_equal(per("intet her"), c(NA_character_, NA_character_))
})

test_that("two reports in one file are kept apart", {
  other <- list(
    c("Resultatopg\u00f8relse"), c("Note", "2022", "2021"),
    c("Udlejning", "700.000", "600.000"), c("1. Vedligehold", "-300.000", "-200.000"),
    c("Renter", "-50.000", "-60.000"), c("\u00c5rets resultat", "350.000", "340.000"))
  spec <- list(c("Noter"), c("1. Vedligehold"), c("Tag", "200.000", "150.000"),
               c("Maling", "100.000", "50.000"), c("", "300.000", "200.000"))
  f <- report(front(), statement, notes, front("Fjeldhuset ApS", "11 11 11 14", 2022), other, spec)
  r <- read_pdf_reports(f)
  expect_equal(r$cvr, c("12345674", "11111114"))
  expect_equal(r$first_page, c(1, 4))
  expect_equal(r$period_end, as.Date(c("2023-12-31", "2022-12-31")))

  p <- read_pdf_income(f)
  expect_equal(unique(p$report), 1:2)
  # Note 1 is another note in each of them.
  expect_equal(unique(p$label[p$report == 2 & p$part == "note" & p$role == "line"]), c("Tag", "Maling"))
  expect_equal(unique(p$page[p$report == 2 & p$part == "statement"]), 5)
})
