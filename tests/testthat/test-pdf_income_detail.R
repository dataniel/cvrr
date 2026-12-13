skip_if_not_installed("pdftools")

page <- function(lines, edges = c(430, 530)) {
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  graphics::plot.window(c(0, 595), c(0, 842), xaxs = "i", yaxs = "i")
  y <- 790
  for (l in lines) {
    if (nzchar(l[1])) graphics::text(60, y, l[1], adj = c(0, 0), cex = .75)
    for (k in seq_along(l)[-1]) if (nzchar(l[k]))
      graphics::text(edges[k - 1], y, l[k], adj = c(1, 0), cex = .75)
    y <- y - 15
  }
}
detail_report <- function(..., env = parent.frame()) {
  f <- file.path(withr::local_tempdir(.local_envir = env), "internt.pdf")
  grDevices::pdf(f, width = 595 / 72, height = 842 / 72)
  for (p in list(...)) page(p)
  grDevices::dev.off()
  f
}

front <- list(c("Fiskehuset A/S"), c("CVR-nr. 12 34 56 74"), c("Internt årsregnskab"),
              c("1. januar - 31. december 2023"))
statement <- list(
  c("Resultatopgørelse"), c("Note", "2023", "2022"),
  c("1. Nettoomsætning", "5.000.000", "4.500.000"),
  c("Vareforbrug", "-2.100.000", "-1.900.000"),
  c("Bruttofortjeneste", "2.900.000", "2.600.000"),
  c("2. Personaleomkostninger", "-1.400.000", "-1.300.000"),
  c("3. Andre eksterne omkostninger", "-900.000", "-850.000"),
  c("Resultat før skat", "600.000", "450.000"),
  c("Skat af årets resultat", "-100.000", "-90.000"),
  c("Årets resultat", "500.000", "360.000"))
notes <- list(
  c("Noter"),
  c("1. Nettoomsætning", "2023", "2022"),
  c("Salg af fisk", "4.200.000", "3.800.000"),
  c("Salg af rejer", "800.000", "700.000"),
  c("I alt", "5.000.000", "4.500.000"),
  c(""),
  c("2. Personaleomkostninger", "2023", "2022"),
  c("Lønninger", "1.300.000", "1.210.000"),
  c("Pension", "100.000", "90.000"),
  c("I alt", "1.400.000", "1.300.000"),
  c("Heraf vederlag til direktion", "400.000", "380.000"),
  c(""),
  # Of a part of the line only: it does not come to it.
  c("3. Andre eksterne omkostninger", "2023", "2022"),
  c("Husleje", "300.000", "300.000"),
  c("Revision", "50.000", "45.000"),
  c("I alt", "350.000", "345.000"))

test_that("the details come to the result for the year", {
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, statement, notes)))
  d <- pdf_income_detail(a)
  expect_named(d, c("status", "lines"))
  st <- d$status
  expect_equal(nrow(st), 1)
  expect_true(st$adds_up)
  expect_equal(st$result, 500000)
  expect_equal(st$difference, 0)
  # Revenue and staff costs from their notes, other external costs as printed.
  expect_equal(st$expanded, 2L)
  expect_equal(st$kept, "Andre eksterne omkostninger")

  l <- d$lines
  det <- l[l$kind == "detail", ]
  expect_equal(sum(det$value), 500000)
  expect_equal(l$value[l$kind == "result"], 500000)
  expect_equal(det$statement_line, c("Nettoomsætning", "Nettoomsætning", "Vareforbrug",
    "Personaleomkostninger", "Personaleomkostninger", "Andre eksterne omkostninger",
    "Skat af årets resultat"))
  expect_equal(det$detail_1, c("Salg af fisk", "Salg af rejer", NA, "Lønninger", "Pension", NA, NA))
  expect_true(all(is.na(det$detail_2)))
  # The pay to the board is of the staff costs, told beside them.
  expect_false(any(grepl("direktion", l$label)))
  # Costs keep the sign of the statement, so the lines add up.
  expect_equal(det$value[det$label == "Lønninger"], -1300000)
  expect_true(all(det$depth[det$label %in% c("Salg af fisk", "Pension")] == 1L))
  expect_true(all(l$verified))
  expect_equal(unique(l$statement_line[l$label == "Pension"]), "Personaleomkostninger")
})

test_that("earlier years come only where asked for", {
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, statement, notes)))
  d <- pdf_income_detail(a, comparative = TRUE)
  expect_equal(nrow(d$status), 2)
  expect_equal(d$status$period_end, as.Date(c("2023-12-31", "2022-12-31")))
  expect_true(all(d$status$adds_up))
  expect_equal(d$status$result, c(500000, 360000))
  last <- d$lines[d$lines$period_end == as.Date("2022-12-31") & d$lines$kind == "detail", ]
  expect_equal(sum(last$value), 360000)
})

test_that("a report without an income statement is told of, and nothing is nothing", {
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, statement, notes)))
  a$accounts <- a$accounts[a$accounts$statement != "income", ]
  d <- pdf_income_detail(a)
  expect_equal(nrow(d$status), nrow(a$reports))
  expect_false(d$status$adds_up)
  expect_equal(d$status$details, 0L)
  expect_true(is.na(d$status$result))
  expect_equal(nrow(d$lines), 0)

  a$reports <- a$reports[0, ]
  d <- pdf_income_detail(a)
  expect_equal(nrow(d$status), 0)
  expect_true("adds_up" %in% names(d$status))
  expect_named(d$lines, c("cvr", "name", "period_start", "period_end", "basis", "scenario",
                          "kind", "depth", "statement_line", "detail_1", "detail_2", "label", "element",
                          "value", "verified", "confirmed", "note", "page", "file"))
})

test_that("what is printed twice is set out once", {
  one <- detail_report(front, statement, notes)
  dir <- withr::local_tempdir()
  file.copy(one, file.path(dir, "regnskab 2023.pdf"))
  file.copy(one, file.path(dir, "regnskab 2023 underskrevet.pdf"))
  d <- pdf_income_detail(suppressWarnings(read_pdf_accounts(dir)))
  expect_equal(nrow(d$status), 1)
  expect_equal(d$status$copies, 2L)
  expect_false(d$status$differ)
  expect_equal(sum(d$lines$value[d$lines$kind == "detail"]), 500000)

  # A page and a note printed twice in one document.
  for (f in list(detail_report(front, statement, statement, notes),
                 detail_report(front, statement, notes, notes))) {
    d <- pdf_income_detail(suppressWarnings(read_pdf_accounts(f)))
    expect_equal(nrow(d$status), 1)
    expect_true(d$status$adds_up)
    expect_equal(sum(d$lines$value[d$lines$kind == "detail"]), 500000)
    expect_equal(nrow(d$lines), 8)
  }
})

test_that("a draft beside the final report is said", {
  up <- c("5.000.000" = "5.100.000", "2.900.000" = "3.000.000", "600.000" = "700.000",
          "500.000" = "600.000", "4.200.000" = "4.300.000")
  bump <- function(p) lapply(p, function(z) { i <- z %in% names(up); z[i] <- up[z[i]]; z })
  dir <- withr::local_tempdir()
  file.copy(detail_report(front, statement, notes), file.path(dir, "regnskab 2023.pdf"))
  file.copy(detail_report(front, bump(statement), bump(notes)), file.path(dir, "regnskab 2023 udkast.pdf"))
  a <- suppressWarnings(read_pdf_accounts(dir))
  expect_warning(d <- pdf_income_detail(a), "other figures")
  expect_equal(nrow(d$status), 1)
  expect_true(d$status$differ)
  expect_true(d$status$adds_up)
  # The details are of one of them, not of both.
  expect_equal(sum(d$lines$value[d$lines$kind == "detail"]), d$status$result)
  expect_equal(length(unique(d$lines$file)), 1)
})

test_that("the group and the parent are told apart where nothing says which", {
  group <- list(
    c("Koncernens resultatopg\u00f8relse for 2023"), c("Note", "2023", "2022"),
    c("Nettooms\u00e6tning", "9.000.000", "8.000.000"),
    c("Vareforbrug", "-4.000.000", "-3.600.000"),
    c("Personaleomkostninger", "-3.000.000", "-2.800.000"),
    c("Resultat f\u00f8r skat", "2.000.000", "1.600.000"),
    c("Skat af \u00e5rets resultat", "-440.000", "-350.000"),
    c("\u00c5rets resultat", "1.560.000", "1.250.000"))
  parent <- list(
    c("Modervirksomhedens resultatopg\u00f8relse for 2023"), c("Note", "2023", "2022"),
    c("Nettooms\u00e6tning", "5.000.000", "4.500.000"),
    c("Vareforbrug", "-2.100.000", "-1.900.000"),
    c("Personaleomkostninger", "-1.400.000", "-1.300.000"),
    c("Indt\u00e6gter af kapitalandele i dattervirksomheder", "600.000", "500.000"),
    c("Resultat f\u00f8r skat", "2.100.000", "1.800.000"),
    c("Skat af \u00e5rets resultat", "-540.000", "-550.000"),
    c("\u00c5rets resultat", "1.560.000", "1.250.000"))
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, group, parent)))
  l <- pdf_lines(a)
  rev <- l[l$statement == "income" & l$label == "Nettooms\u00e6tning" & l$period_end == as.Date("2023-12-31"), ]
  expect_equal(rev$value[rev$basis == "consolidated"], 9000000)
  expect_equal(rev$value[rev$basis == "parent"], 5000000)
  d <- pdf_income_detail(a)
  expect_setequal(d$status$basis, c("consolidated", "parent"))
  expect_true(all(d$status$adds_up))
  for (b in c("consolidated", "parent"))
    expect_equal(sum(d$lines$value[d$lines$kind == "detail" & d$lines$basis == b]), 1560000)
})

test_that("the length of the period over a column is no part of the whole", {
  m <- .pdf_column_meaning(c("12 mdr. 2023", "12 m\u00e5neder", "6 months", "Grunde og bygninger"),
                           c(2023L, 2022L, 2023L, 2023L), as.Date(rep("2023-01-01", 4)), as.Date(rep("2023-12-31", 4)))
  expect_equal(m$member, c(NA, NA, NA, "grunde og bygninger"))
})

test_that("it says what is wrong with its arguments", {
  expect_error(pdf_income_detail(list(a = 1)), "read_pdf_accounts")
  a <- list(reports = data.frame(), accounts = data.frame(), checks = data.frame())
  expect_error(pdf_income_detail(a, comparative = NA), "TRUE")
  expect_error(pdf_income_detail(a, scenario = "forecast"), "should be one of")
})
