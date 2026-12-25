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
  d <- pdf_detail(a)
  expect_named(d, c("status", "lines"))
  st <- d$status
  expect_equal(nrow(st), 1)
  expect_true(st$adds_up)
  expect_equal(st$total, 500000)
  expect_equal(st$difference, 0)
  # Revenue and staff costs from their notes, other external costs as printed.
  expect_equal(st$expanded, 2L)
  expect_equal(st$kept, "Andre eksterne omkostninger")

  l <- d$lines
  det <- l[l$kind == "detail", ]
  expect_equal(sum(det$value), 500000)
  expect_equal(l$value[l$kind == "total"], 500000)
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

test_that("a note that ends in its line but adds up wrong gets a residual", {
  wrong <- notes
  # 1.300.000 + 90.000 is not the 1.400.000 under it.
  wrong[[9]] <- c("Pension", "90.000", "90.000")
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, statement, wrong)))
  d <- pdf_detail(a)
  st <- d$status
  expect_true(st$adds_up)
  expect_equal(st$expanded, 2L)
  expect_equal(st$residual, 1L)
  expect_equal(st$kept, "Andre eksterne omkostninger")
  det <- d$lines[d$lines$kind == "detail", ]
  expect_equal(sum(det$value), 500000)
  staff <- det[det$statement_line == "Personaleomkostninger", ]
  expect_equal(staff$detail_1, c("Lønninger", "Pension", "Residual"))
  expect_equal(staff$value, c(-1300000, -90000, -10000))
  expect_equal(staff$residual, c(FALSE, FALSE, TRUE))
  expect_true(is.na(staff$element[3]))
  # The note did not add up, so none of it is verified.
  expect_false(any(staff$verified))
  expect_false(any(det$residual[det$statement_line != "Personaleomkostninger"]))
  # pdf_extract() gives it too, marked.
  ex <- pdf_extract(a, "income")
  expect_equal(sum(ex$residual), 1L)

  # An incomplete specification may leave most of its anchored total
  # unspecified: keep the printed components and name the rest.
  part <- notes
  part[[8]] <- c("Lønninger", "300.000", "1.210.000")
  part[[9]] <- c("Pension", "100.000", "90.000")
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, statement, part)))
  st <- pdf_detail(a)$status
  expect_equal(st$residual, 1L)
  expect_equal(st$kept, "Andre eksterne omkostninger")
  ex <- pdf_extract(a, "income")
  staff <- ex[ex$statement_line == "Personaleomkostninger", ]
  expect_equal(staff$value, c(-300000, -100000, -1000000))
  expect_equal(staff$residual, c(FALSE, FALSE, TRUE))
  expect_false(any(staff$verified))
  expect_equal(sum(ex$value[ex$kind == "detail"]), 500000)
})

test_that("earlier years come only where asked for", {
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, statement, notes)))
  d <- pdf_detail(a, comparative = TRUE)
  expect_equal(nrow(d$status), 2)
  expect_equal(d$status$period_end, as.Date(c("2023-12-31", "2022-12-31")))
  expect_true(all(d$status$adds_up))
  expect_equal(d$status$total, c(500000, 360000))
  last <- d$lines[d$lines$period_end == as.Date("2022-12-31") & d$lines$kind == "detail", ]
  expect_equal(sum(last$value), 360000)
})

test_that("a report without an income statement is told of, and nothing is nothing", {
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, statement, notes)))
  a$accounts <- a$accounts[a$accounts$statement != "income", ]
  d <- pdf_detail(a)
  expect_equal(nrow(d$status), nrow(a$reports))
  expect_false(d$status$adds_up)
  expect_equal(d$status$details, 0L)
  expect_true(is.na(d$status$total))
  expect_equal(nrow(d$lines), 0)

  a$reports <- a$reports[0, ]
  d <- pdf_detail(a)
  expect_equal(nrow(d$status), 0)
  expect_true("adds_up" %in% names(d$status))
  expect_named(d$lines, c("cvr", "name", "period_start", "period_end", "basis", "scenario",
                          "statement", "kind", "level_1", "level_2", "level_3", "placed",
                          "depth", "statement_line", "detail_1", "detail_2", "label", "element",
                          "line_element", "value", "residual", "verified", "confirmed", "note", "page", "file"))
})

test_that("what is printed twice is set out once", {
  one <- detail_report(front, statement, notes)
  dir <- withr::local_tempdir()
  file.copy(one, file.path(dir, "regnskab 2023.pdf"))
  file.copy(one, file.path(dir, "regnskab 2023 underskrevet.pdf"))
  d <- pdf_detail(suppressWarnings(read_pdf_accounts(dir)))
  expect_equal(nrow(d$status), 1)
  expect_equal(d$status$copies, 2L)
  expect_false(d$status$differ)
  expect_equal(sum(d$lines$value[d$lines$kind == "detail"]), 500000)

  # A page and a note printed twice in one document.
  for (f in list(detail_report(front, statement, statement, notes),
                 detail_report(front, statement, notes, notes))) {
    d <- pdf_detail(suppressWarnings(read_pdf_accounts(f)))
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
  expect_warning(d <- pdf_detail(a), "other figures")
  expect_equal(nrow(d$status), 1)
  expect_true(d$status$differ)
  expect_true(d$status$adds_up)
  # The details are of one of them, not of both.
  expect_equal(sum(d$lines$value[d$lines$kind == "detail"]), d$status$total)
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
  d <- pdf_detail(a)
  expect_setequal(d$status$basis, c("consolidated", "parent"))
  expect_true(all(d$status$adds_up))
  for (b in c("consolidated", "parent"))
    expect_equal(sum(d$lines$value[d$lines$kind == "detail" & d$lines$basis == b]), 1560000)
})

test_that("the one cash flow of a report with both is the group's, unless it says the parent's", {
  # Section 86(4) of the act: the parent may leave its own out.
  group <- list(
    c("Koncernens resultatopg\u00f8relse for 2023"), c("Note", "2023", "2022"),
    c("Nettooms\u00e6tning", "9.000.000", "8.000.000"), c("Vareforbrug", "-4.000.000", "-3.600.000"),
    c("Personaleomkostninger", "-3.000.000", "-2.800.000"), c("Resultat f\u00f8r skat", "2.000.000", "1.600.000"),
    c("Skat af \u00e5rets resultat", "-440.000", "-350.000"), c("\u00c5rets resultat", "1.560.000", "1.250.000"))
  parent <- list(
    c("Modervirksomhedens resultatopg\u00f8relse for 2023"), c("Note", "2023", "2022"),
    c("Nettooms\u00e6tning", "5.000.000", "4.500.000"), c("Vareforbrug", "-2.100.000", "-1.900.000"),
    c("Personaleomkostninger", "-1.400.000", "-1.300.000"),
    c("Indt\u00e6gter af kapitalandele i dattervirksomheder", "600.000", "500.000"),
    c("Resultat f\u00f8r skat", "2.100.000", "1.800.000"), c("Skat af \u00e5rets resultat", "-540.000", "-550.000"),
    c("\u00c5rets resultat", "1.560.000", "1.250.000"))
  cash <- function(title) list(
    c(title), c("", "2023", "2022"),
    c("\u00c5rets resultat", "1.560.000", "1.250.000"), c("Reguleringer", "300.000", "250.000"),
    c("Pengestr\u00f8mme fra driftsaktivitet", "1.860.000", "1.500.000"),
    c("K\u00f8b af materielle anl\u00e6gsaktiver", "-900.000", "-700.000"),
    c("Pengestr\u00f8mme fra investeringsaktivitet", "-900.000", "-700.000"),
    c("Afdrag p\u00e5 l\u00e5n", "-400.000", "-400.000"),
    c("Pengestr\u00f8mme fra finansieringsaktivitet", "-400.000", "-400.000"),
    c("\u00c6ndring i likvider", "560.000", "400.000"),
    c("Likvider 1. januar", "500.000", "100.000"), c("Likvider 31. december", "1.060.000", "500.000"))
  whose <- function(...) {
    a <- suppressWarnings(read_pdf_accounts(detail_report(front, ...)))
    l <- pdf_lines(a)
    unique(l$basis[l$statement == "cash flow"])
  }
  expect_equal(whose(group, parent, cash("Pengestr\u00f8msopg\u00f8relse")), "consolidated")
  expect_equal(whose(parent, cash("Pengestr\u00f8msopg\u00f8relse")), "parent")

})

test_that("what a statement or a note ends in tells whose it is, the group's or the parent's", {
  # The balance sheet of both in one table, and under it what has no word over it.
  figures <- function(statement, label, header, value, part = "statement", explains = NA, page = 1L, line = 1L) data.frame(
    id = 1L, file = "a.pdf", page = page, part = part, statement = statement, note = NA_character_, heading = NA_character_,
    explains = explains, line = line, label = label, element = NA_character_, column = seq_along(value), header = header,
    year = as.integer(sub("^\\D*", "", header)), value = value, unit = 1000, stringsAsFactors = FALSE)
  four <- c("Moder 2023", "Moder 2022", "Koncern 2023", "Koncern 2022")
  sheet <- rbind(figures("assets", "Likvide beholdninger", four, c(400, 100, 87000, 38000) * 1000),
                 figures("assets", "Varebeholdninger", four, c(5000, 4000, 9000, 8000) * 1000, line = 2L),
                 figures("liabilities", "Egenkapital", four, c(1178000, 1481000, 1446000, 1750000) * 1000))
  whose <- function(x) {
    a <- rbind(sheet, x)
    b <- .pdf_whose(a, ifelse(grepl("Koncern", a$header), "consolidated", "parent"))
    expect_equal(b[seq_len(nrow(sheet))], rep(c("parent", "parent", "consolidated", "consolidated"), 3))
    unique(b[-seq_len(nrow(sheet))])
  }
  flow <- function(end, header = c("2023", "2022")) figures("cash flow", "Likvider ultimo", header, end * 1000, page = 2L)
  expect_equal(whose(flow(c(87000, 38000))), "consolidated")
  expect_equal(whose(flow(c(400, 100))), "parent")
  # In neither: the parent may leave its own out (section 86(4) of the act).
  expect_equal(whose(flow(c(12000, 900))), "consolidated")
  # A word over the columns is asked first.
  expect_equal(whose(flow(c(12000, 900), c("Moderselskab 2023", "Moderselskab 2022"))), "parent")
  expect_equal(whose(flow(c(87000, 400), c("Koncern 2023", "Moderselskab 2023"))), c("consolidated", "parent"))

  equity <- function(end) rbind(
    figures("equity", "Egenkapital 1. januar", rep("Aktiekapital", length(end)), 0 * end, page = 3L),
    figures("equity", "Egenkapital 31. december", rep("Aktiekapital", length(end)), end * 1000, page = 3L, line = 2L))
  # What the group's owners have is the parent's equity, on the way to the total.
  expect_equal(whose(equity(c(850000, 328000, 1178000, 268000, 1446000))), "consolidated")
  expect_equal(whose(equity(c(850000, 328000, 1178000))), "parent")
  # Two that end in nothing known follow the two balance sheets.
  expect_equal(whose(rbind(equity(c(1, 2)), equity(c(3, 4)))), c("parent", "consolidated"))

  # A note to a line is of the balance sheet whose amount it comes to, and
  # one to the cash flow goes with the cash flow.
  note <- function(value, to = "Varebeholdninger", statement = "assets")
    figures(statement, "I alt", c("2023", "2022"), value * 1000, part = "note", explains = to, page = 4L)
  expect_equal(whose(note(c(9000, 8000))), "consolidated")
  expect_equal(whose(note(c(5000, 4000))), "parent")
  expect_equal(whose(note(c(77, 78))), "parent")
  expect_equal(whose(rbind(flow(c(87000, 38000)), note(c(1, 2), "Reguleringer", "cash flow"))), "consolidated")
  # A report with one set of accounts is not looked into.
  one <- sheet[1:2, ]
  expect_equal(.pdf_whose(one, c("parent", "parent")), c("parent", "parent"))
})

test_that("the length of the period over a column is no part of the whole", {
  m <- .pdf_column_meaning(c("12 mdr. 2023", "12 m\u00e5neder", "6 months", "Grunde og bygninger"),
                           c(2023L, 2022L, 2023L, 2023L), as.Date(rep("2023-01-01", 4)), as.Date(rep("2023-12-31", 4)))
  expect_equal(m$member, c(NA, NA, NA, "grunde og bygninger"))
})

assets <- list(
  c("Balance 31. december"), c("Aktiver", "2023", "2022"),
  c("4. Grunde og bygninger", "1.800.000", "1.900.000"),
  c("Varebeholdninger", "300.000", "250.000"),
  c("5. Andre tilgodehavender", "150.000", "120.000"),
  c("Likvide beholdninger", "250.000", "230.000"),
  c("Aktiver i alt", "2.500.000", "2.500.000"))
liabilities <- list(
  c("Passiver", "2023", "2022"),
  c("Virksomhedskapital", "500.000", "500.000"),
  c("Overf\u00f8rt resultat", "1.200.000", "700.000"),
  c("Egenkapital i alt", "1.700.000", "1.200.000"),
  c("Gæld til pengeinstitutter", "600.000", "1.100.000"),
  c("Leverand\u00f8rer af varer og tjenesteydelser", "200.000", "200.000"),
  c("Passiver i alt", "2.500.000", "2.500.000"))
balance_notes <- list(
  c("Noter"),
  c("4. Grunde og bygninger", "2023", "2022"),
  c("Kostpris 1. januar 2023", "2.500.000", "2.500.000"),
  c("Tilgang", "0", "0"),
  c("Kostpris 31. december 2023", "2.500.000", "2.500.000"),
  c("Afskrivninger 1. januar 2023", "600.000", "500.000"),
  c("\u00c5rets afskrivninger", "100.000", "100.000"),
  c("Afskrivninger 31. december 2023", "700.000", "600.000"),
  c("Regnskabsm\u00e6ssig v\u00e6rdi 31. december 2023", "1.800.000", "1.900.000"),
  c(""),
  c("5. Andre tilgodehavender", "2023", "2022"),
  c("Moms", "90.000", "70.000"),
  c("Deposita", "60.000", "50.000"),
  c("I alt", "150.000", "120.000"))
equity <- list(
  c("Egenkapitalopg\u00f8relse"),
  c("", "Virksomhedskapital", "Overf\u00f8rt resultat"),
  c("Egenkapital 1. januar 2023", "500.000", "700.000"),
  c("\u00c5rets resultat", "0", "500.000"),
  c("Egenkapital 31. december 2023", "500.000", "1.200.000"))

test_that("the balance sheet is set out in detail, each side to its total", {
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, statement, notes, assets, liabilities,
                                                        balance_notes), all = TRUE))
  b <- pdf_detail(a, "balance")
  expect_equal(nrow(b$status), 1)
  expect_true(b$status$adds_up)
  expect_equal(b$status$total, 2500000)
  l <- b$lines
  for (side in c("assets", "liabilities"))
    expect_equal(sum(l$value[l$statement == side & l$kind == "detail"]), 2500000)
  # Other receivables by their note; the fixed asset note is how the line
  # moved, and no breakdown of it.
  expect_setequal(l$detail_1[l$statement_line == "Andre tilgodehavender"], c("Moms", "Deposita"))
  expect_equal(l$value[l$statement_line == "Grunde og bygninger"], 1800000)
  expect_true(is.na(l$detail_1[l$statement_line == "Grunde og bygninger"]))
  expect_true(is.na(b$status$kept))
  expect_equal(l$label[l$kind == "total"], c("Aktiver i alt", "Passiver i alt"))
})

test_that("fixed assets and equity move from start to end, and end in the balance sheet", {
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, statement, notes, assets, liabilities,
                                                        balance_notes, equity), all = TRUE))
  m <- pdf_movements(a)
  expect_named(m, c("status", "lines"))
  s <- m$status
  expect_equal(nrow(s), 1)
  l <- m$lines
  f <- l[l$what == "fixed assets", ]
  expect_equal(unique(f$class), "LandAndBuildings")
  expect_true(s$fixed_adds_up)
  expect_true(s$fixed_in_balance)
  expect_equal(f$value[f$layer == "carrying" & f$item == "closing"], 1800000)
  cost <- f[f$layer == "cost", ]
  expect_equal(sum(cost$value[cost$item != "closing"]), cost$value[cost$item == "closing"])
  e <- l[l$what == "equity", ]
  expect_true(s$equity_adds_up)
  expect_true(s$equity_in_balance)
  res <- e[e$class %in% "overf\u00f8rt resultat", ]
  expect_equal(res$item, c("opening", "movement", "closing"))
  expect_equal(res$value, c(700000, 500000, 1200000))
  # No column for the total: the reserves together are the equity.
  expect_true(all(e$in_balance[e$item == "closing"]))
  expect_equal(sum(e$value[!is.na(e$class) & e$item == "closing"]), 1700000)
  expect_true(s$verified)
})

test_that("a line names the date it is at", {
  expect_equal(.pdf_label_date(c("egenkapital 01-01-2023", "saldo 1. maj 2022", "anden g\u00e6ld")),
               as.Date(c("2023-01-01", "2022-05-01", NA)))
})

test_that("a year moves day by day, and the end of a month stays one", {
  expect_equal(.pdf_years_later(as.Date(c("2024-02-29", "2023-02-28", "2023-06-30", "2023-04-15")), c(-1L, 1L, -2L, 1L)),
               as.Date(c("2023-02-28", "2024-02-29", "2021-06-30", "2024-04-15")))
  # The year to the end of February, with no start found.
  m <- .pdf_column_meaning(c("2024", "2023"), c(2024L, 2023L), as.Date(c(NA, NA)), as.Date(rep("2024-02-28", 2)))
  expect_equal(m$period_end, as.Date(c("2024-02-28", "2023-02-28")))
  expect_equal(m$period_start, as.Date(c("2023-03-01", "2022-03-01")))
})

test_that("thousands are taken from the words only where they give the amounts", {
  pages <- list(data.frame(text = c("Resultatet", "udg\u00f8r", "4.102", "t.kr.", "mod", "4.340", "t.kr.",
                                    "sidste", "\u00e5r", "og", "125", "kr.")))
  expect_equal(.pdf_told_thousands(pages), c(4102, 4340))
})

cash <- list(
  c("Pengestr\u00f8msopg\u00f8relse"), c("Note", "2023", "2022"),
  c("\u00c5rets resultat", "500.000", "360.000"),
  c("Afskrivninger", "100.000", "100.000"),
  c("\u00c6ndring i driftskapital", "-80.000", "-60.000"),
  c("Pengestr\u00f8mme fra driftsaktivitet", "520.000", "400.000"),
  c("Afdrag p\u00e5 g\u00e6ld", "-500.000", "-380.000"),
  c("Pengestr\u00f8mme fra finansieringsaktivitet", "-500.000", "-380.000"),
  c("\u00c6ndring i likvider", "20.000", "20.000"),
  c("Likvider 1. januar", "230.000", "210.000"),
  c("Likvider 31. december", "250.000", "230.000"))

test_that("three steps: the text, the statements checked, and what is wanted out", {
  f <- detail_report(front, statement, notes, assets, liabilities, balance_notes, equity, cash)
  t <- pdf_text(f)
  expect_s3_class(t, "cvrr_pdf_text")
  expect_equal(t$files$state, "ok")
  expect_equal(t$files$pages, 8L)
  expect_output(print(t), "1 PDF file, 8 pages")

  a <- suppressWarnings(pdf_verify(t))
  expect_s3_class(a, "cvrr_pdf_accounts")
  expect_true(a$reports$verified)
  expect_equal(a$reports$cash_flow, "adds up")
  expect_output(print(a), "1 report, 1 verified")
  # From the files at once, the same.
  b <- suppressWarnings(pdf_verify(f))
  expect_equal(b$reports$verified, a$reports$verified)
  expect_equal(nrow(b$accounts), nrow(a$accounts))

  inc <- pdf_extract(a, "income")
  expect_equal(sum(inc$value[inc$kind == "detail" & inc$period_end == as.Date("2023-12-31")]), 500000)
  expect_true(all(attr(inc, "status")$adds_up))
  bal <- pdf_extract(a, "balance")
  expect_setequal(unique(bal$statement), c("assets", "liabilities"))

  cf <- pdf_extract(a, "cash_flow")
  y <- cf[cf$period_end == as.Date("2023-12-31"), ]
  expect_equal(y$kind[c(1, nrow(y))], c("opening", "closing"))
  expect_equal(y$value[y$kind == "opening"], 230000)
  expect_equal(y$value[y$kind == "closing"], 250000)
  # What flowed, line by line, comes to the cash at the end less that at the start.
  expect_equal(sum(y$value[y$kind == "detail"]), 20000)
  expect_true(attr(cf, "status")$adds_up[1])

  fa <- pdf_extract(a, "fixed_assets")
  expect_equal(unique(fa$class), "LandAndBuildings")
  expect_true(all(fa$verified))
  eq <- pdf_extract(a, "equity")
  expect_equal(sum(eq$value[eq$item == "closing"]), 1700000)
})

test_that("only what proved itself is taken, unless asked", {
  wrong <- statement
  wrong[[3]][2] <- "5.100.000"   # revenue misprinted: the statement no longer adds up
  a <- suppressWarnings(pdf_verify(detail_report(front, wrong, notes)))
  inc <- pdf_extract(a, "income")
  expect_false(any(inc$period_end == as.Date("2023-12-31")))
  expect_false(attr(inc, "status")$adds_up[1])
  all_of_it <- pdf_extract(a, "income", verified = FALSE)
  expect_true(any(all_of_it$period_end == as.Date("2023-12-31")))
})

test_that("the panel is one row per company and year, from what holds", {
  a <- suppressWarnings(pdf_verify(detail_report(front, statement, notes, assets, liabilities,
                                                 balance_notes)))
  p <- pdf_extract(a, "panel")
  expect_s3_class(p, "cvrr_panel")
  y <- p[p$period_end == as.Date("2023-12-31"), ]
  expect_equal(nrow(y), 1)
  expect_equal(y$profit, 500000)
  expect_equal(y$assets, 2500000)
  expect_equal(y$source, "pdf")
  # The year before is read as last year's figures only, and is not a row
  # unless asked for.
  expect_false(any(p$comparative))
  expect_gt(nrow(pdf_extract(a, "panel", comparative = TRUE)), nrow(p))
  # The ratios are worked out on it as on the filings' own.
  r <- xbrl_ratios(p, group = "basis")
  expect_equal(r$equity_ratio[r$period_end == as.Date("2023-12-31")], y$equity / y$assets)

  # A statement that does not add up gives no figures, and the others theirs.
  wrong <- statement
  wrong[[3]][2] <- "5.100.000"
  b <- suppressWarnings(pdf_verify(detail_report(front, wrong, notes, assets, liabilities,
                                                 balance_notes)))
  q <- pdf_extract(b, "panel")
  expect_false(q$income_reconciled)
  expect_true(is.na(q$profit))
  expect_equal(q$assets, 2500000)
  expect_equal(pdf_extract(b, "panel", verified = FALSE)$profit, 500000)
})

test_that("the last step runs the ones before it", {
  text <- pdf_text(detail_report(front, statement, notes))
  a <- suppressWarnings(pdf_verify(text))
  expect_equal(suppressWarnings(pdf_extract(text, "income")), pdf_extract(a, "income"))
})

test_that("the steps say what is wrong with what they are given", {
  expect_error(pdf_verify(list(a = 1)), "pdf_text")
  expect_error(pdf_extract(list(a = 1)), "pdf_verify")
  expect_error(pdf_text("no-such-file.pdf"), "not found")
  expect_error(pdf_text(tempdir(), ocr = NA), "ocr")
})

test_that("it says what is wrong with its arguments", {
  expect_error(pdf_detail(list(a = 1)), "pdf_verify")
  a <- list(reports = data.frame(), accounts = data.frame(), checks = data.frame())
  expect_error(pdf_detail(a, comparative = NA), "TRUE")
  expect_error(pdf_detail(a, scenario = "forecast"), "`scenario` must be one of")
})

# The same company filed: the lines of the statements, and of what the PDF
# specifies, only the sums.
fiskehuset_filed <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  f <- file.path(d, "12345674.xml")
  write_filing(f, "12345674", year = 2023)
  add_facts(f,
    list("Revenue", 5000000, "y"), list("RawMaterialsAndConsumablesUsed", 2100000, "y"),
    list("OtherExternalExpenses", 900000, "y"), list("EmployeeBenefitsExpense", 1400000, "y"),
    list("ProfitLossFromOrdinaryActivitiesBeforeTax", 600000, "y"), list("TaxExpense", 100000, "y"),
    list("ProfitLoss", 500000, "y"),
    list("Assets", 2500000, "i"), list("PropertyPlantAndEquipment", 1800000, "i"),
    list("CurrentAssets", 700000, "i"),
    list("LiabilitiesAndEquity", 2500000, "i"), list("Equity", 1700000, "i"),
    list("ShorttermLiabilitiesOtherThanProvisions", 800000, "i"),
    drop = c("GrossProfitLoss", "EmployeeBenefitsExpense", "ProfitLossFromOrdinaryOperatingActivities",
             "OtherFinanceExpenses", "ProfitLossFromOrdinaryActivitiesBeforeTax", "TaxExpense",
             "ProfitLoss", "Assets", "LiabilitiesAndEquity", "Equity", "Provisions",
             "ShorttermLiabilitiesOtherThanProvisions"))
  suppressWarnings(read_reports(f))
}

test_that("the filed accounts come out in the shape of the printed", {
  filed <- fiskehuset_filed()
  inc <- xbrl_extract(filed, "income")
  expect_true(all(attr(inc, "status")$adds_up))
  det <- inc[inc$kind == "detail", ]
  expect_equal(sum(det$value), 500000)
  # Costs are negative, as printed.
  expect_equal(det$value[det$element == "EmployeeBenefitsExpense"], -1400000)
  expect_equal(inc$value[inc$kind == "total"], 500000)
  expect_true(all(c("statement_line", "detail_1", "line_element", "verified") %in% names(inc)))

  bal <- xbrl_extract(filed, "balance")
  expect_true(attr(bal, "status")$adds_up)
  expect_setequal(unique(bal$statement), c("assets", "liabilities"))
  expect_equal(sum(bal$value[bal$kind == "detail" & bal$statement == "assets"]), 2500000)

  expect_error(xbrl_extract(list(a = 1)), "read_reports")
  expect_equal(nrow(xbrl_extract(filed, "cash_flow")), 0)
})

test_that("the printed and the filed are held against each other", {
  a <- suppressWarnings(pdf_verify(detail_report(front, statement, notes)))
  filed <- fiskehuset_filed()
  cmp <- pdf_compare(a, filed, "income")
  y <- cmp[cmp$period_end == as.Date("2023-12-31"), ]
  expect_false(any(y$status == "differ"))
  # Lines named otherwise in the two are in one only, not counted as differing.
  expect_equal(y$status[y$element == "Revenue"], "agree")
  expect_equal(y$status[y$element == "EmployeeBenefitsExpense"], "agree")
  expect_equal(y$status[y$element == "ProfitLoss"], "agree")
  expect_equal(attr(cmp, "status")$differ, 0L)

  # A figure misprinted in the filing is told.
  wrong <- fiskehuset_filed()
  wrong$facts$value[wrong$facts$elementid == "TaxExpense"] <- 110000
  w <- pdf_compare(a, wrong, "income")
  expect_equal(w$status[w$element %in% "TaxExpense" & w$period_end == as.Date("2023-12-31")], "differ")
})

test_that("the panel takes the filing's figure first and the print's where it has none", {
  a <- suppressWarnings(pdf_verify(detail_report(front, statement, notes, assets, liabilities,
                                                 balance_notes)))
  filed <- fiskehuset_filed()
  alone <- pdf_extract(a, "panel")
  p <- pdf_extract(a, "panel", xbrl = filed)
  y <- p[p$period_end == as.Date("2023-12-31") & p$basis == "parent", ]
  expect_equal(nrow(y), 1)
  expect_equal(y$profit, alone$profit)
  expect_true(y$source %in% c("both", "xbrl"))
  # What only the print has is still there.
  only <- names(alone)[vapply(alone, is.numeric, NA)]
  expect_false(any(is.na(y[only]) & !is.na(alone[only])))
})

test_that("the printed and the filed are put together", {
  a <- suppressWarnings(pdf_verify(detail_report(front, statement, notes, assets, liabilities,
                                                  balance_notes)))
  filed <- fiskehuset_filed()
  inc <- pdf_extract(a, "income", xbrl = filed)
  y <- inc[inc$period_end == as.Date("2023-12-31"), ]
  # The filing's revenue and staff costs, with the specifications of the PDF.
  expect_true(all(c("Salg af fisk", "Lønninger") %in% y$label))
  expect_equal(unique(y$source[y$label %in% c("Salg af fisk", "Pension")]), "pdf")
  expect_equal(sum(y$value[y$kind == "detail"]), 500000)
  expect_true(attr(inc, "status")$adds_up[attr(inc, "status")$period_end == as.Date("2023-12-31")])
  # The year only printed comes from the PDF.
  expect_true(all(inc$source[inc$period_end == as.Date("2022-12-31")] %in% "pdf") ||
                !any(inc$period_end == as.Date("2022-12-31")))

  bal <- pdf_extract(a, "balance", xbrl = filed)
  b <- bal[bal$period_end == as.Date("2023-12-31"), ]
  # Land and buildings, which the filing has only as property, plant and
  # equipment, from the PDF where it comes to that line.
  expect_true("Grunde og bygninger" %in% b$label)
  expect_equal(b$source[b$label == "Grunde og bygninger"], "pdf")
  expect_equal(sum(b$value[b$kind == "detail" & b$statement == "assets"]), 2500000)
  expect_equal(sum(b$value[b$kind == "detail" & b$statement == "liabilities"]), 2500000)

  # Without the filing, as before.
  expect_false("source" %in% names(pdf_extract(a, "income")))
})

test_that("the start of a class is the balance sheet a year before, read as a movement or worked out", {
  mv <- function(class, layer, item, value) data.frame(
    id = 1L, cvr = "12345674", period_end = as.Date("2023-12-31"), report = 1L, category = "tangible",
    class = class, heading = class, layer = layer, item = item, label = paste(layer, item), value = value,
    unit = 1, reconciled = TRUE, page = 6L, file = "f.pdf")
  r <- data.frame(id = 1L, name = "Fiskehuset A/S", period_start = as.Date("2023-01-01"))
  bal <- function(el, before, now, basis = "parent")
    data.frame(cvr = "12345674", period_end = as.Date(c("2022-12-31", "2023-12-31")),
               element = el, value = c(before, now), basis = basis)
  # The write-ups at the start, read as made in the year.
  ip <- mv("InvestmentProperty", c("cost", "cost", "cost", "revaluation", "revaluation", "revaluation", "carrying"),
           c("opening", "additions", "closing", "revaluations", "revaluations", "closing", "closing"),
           c(1000, 100, 1100, 200, 50, 250, 1350))
  out <- .pdf_roll_fixed(ip, r, bal("InvestmentProperty", 1200, 1350))
  expect_equal(out$item[out$layer == "revaluation"], c("opening", "revaluations", "closing"))
  expect_true(all(out$verified))
  expect_true(all(out$in_balance[out$item == "opening"]))
  # Where the year before had none, they were made in the year.
  out <- .pdf_roll_fixed(ip, r, bal("InvestmentProperty", 1000, 1350))
  expect_equal(out$item[out$layer == "revaluation"], c("revaluations", "revaluations", "closing"))
  expect_true(all(out$verified))
  # And where nothing makes the start the year before, it is not verified.
  out <- .pdf_roll_fixed(ip, r, bal("InvestmentProperty", 5000, 1350))
  expect_false(any(out$verified[out$item == "opening"]))
  # A note that begins with the additions: the cost at the start worked out.
  lb <- mv("LandAndBuildings", c("cost", "cost", "depreciation", "depreciation", "depreciation", "carrying"),
           c("additions", "closing", "opening", "charge", "closing", "closing"), c(100, 1100, 300, 50, 350, 750))
  out <- .pdf_roll_fixed(lb, r, bal("LandAndBuildings", 700, 750))
  start <- out[out$layer == "cost" & out$item == "opening", ]
  expect_equal(start$value, 1000)
  expect_true(is.na(start$label))
  expect_true(all(out$verified))
  # The group's balance sheet says nothing of the parent's note.
  out <- .pdf_roll_fixed(lb, r, bal("LandAndBuildings", 700, 750, basis = "consolidated"))
  expect_true(all(is.na(out$in_balance)))
  expect_false("opening" %in% out$item[out$layer == "cost"])
  # A note of the carrying amount alone, from start to end.
  sal <- mv("PlantAndMachinery", rep("carrying", 4), c("opening", "additions", "charge", "closing"), c(500, 100, -150, 450))
  out <- .pdf_roll_fixed(sal, r, bal("PlantAndMachinery", 500, 450))
  expect_equal(out$value, c(500, 100, -150, 450))
  expect_true(all(out$adds_up) && all(out$verified) && all(out$in_balance[c(1, 4)]))
  out <- .pdf_roll_fixed(sal, r, bal("PlantAndMachinery", 700, 450))
  expect_false(out$verified[1])
})

test_that("a fixed asset note with no end to cost or depreciation is worked out to the balance sheet", {
  more_assets <- assets
  more_assets[[3]] <- c("4. Grunde og bygninger", "2.000.000", "1.900.000")
  more_assets[[7]] <- c("Aktiver i alt", "2.700.000", "2.500.000")
  more_debt <- liabilities
  more_debt[[5]] <- c("G\u00e6ld til pengeinstitutter", "800.000", "1.100.000")
  more_debt[[7]] <- c("Passiver i alt", "2.700.000", "2.500.000")
  short <- list(
    c("Noter"),
    c("4. Grunde og bygninger", "2023", "2022"),
    c("Kostpris 1. januar 2023", "2.500.000", "2.500.000"),
    c("Tilgang", "200.000", "0"),
    c("Afskrivninger 1. januar 2023", "600.000", "500.000"),
    c("\u00c5rets afskrivninger", "100.000", "100.000"),
    c("Regnskabsm\u00e6ssig v\u00e6rdi 31. december 2023", "2.000.000", "1.900.000"))
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, statement, notes, more_assets, more_debt, short),
                                          all = TRUE))
  f <- pdf_extract(a, "fixed_assets")
  expect_equal(f$item[f$layer == "cost"], c("opening", "additions", "closing"))
  expect_equal(f$value[f$layer == "cost" & f$item == "closing"], 2700000)
  expect_true(is.na(f$label[f$layer == "cost" & f$item == "closing"]))
  expect_equal(f$value[f$layer == "depreciation" & f$item == "closing"], 700000)
  expect_equal(f$value[f$layer == "carrying" & f$item == "closing"], 2000000)
  # What was left at the start is not printed, and follows from the rest.
  expect_equal(f$value[f$layer == "carrying" & f$item == "opening"], 1900000)
  expect_true(all(f$verified))
})

test_that("the public report and the internal one for a year are one, set out from the longer", {
  public <- list(
    c("Resultatopg\u00f8relse"), c("Note", "2023", "2022"),
    c("Bruttofortjeneste", "2.900.000", "2.600.000"),
    c("2. Personaleomkostninger", "-1.400.000", "-1.300.000"),
    c("3. Andre eksterne omkostninger", "-900.000", "-850.000"),
    c("Resultat f\u00f8r skat", "600.000", "450.000"),
    c("Skat af \u00e5rets resultat", "-100.000", "-90.000"),
    c("\u00c5rets resultat", "500.000", "360.000"))
  # The internal one sets out the external costs, and one sum of it is off.
  off <- notes
  off[[length(off)]] <- c("I alt", "360.000", "345.000")
  dir <- withr::local_tempdir()
  file.copy(detail_report(front, public, notes[-(2:6)]), file.path(dir, "aarsrapport 2023.pdf"))
  file.copy(detail_report(front, statement, off), file.path(dir, "internt regnskab 2023.pdf"))
  a <- suppressWarnings(read_pdf_accounts(dir))
  expect_equal(nrow(a$reports), 2)
  expect_false(all(a$reports$verified))
  expect_no_warning(d <- pdf_detail(a))
  expect_equal(nrow(d$status), 1)
  expect_equal(d$status$copies, 2L)
  expect_false(d$status$differ)
  expect_equal(basename(d$status$file), "internt regnskab 2023.pdf")
  expect_true("Nettooms\u00e6tning" %in% d$lines$statement_line)
})

test_that("one specified component can leave a residual against the note's own total", {
  partial <- notes[-9]
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, statement, partial)))
  ex <- pdf_extract(a, "income")
  staff <- ex[ex$statement_line == "Personaleomkostninger", ]
  expect_equal(staff$value, c(-1300000, -100000))
  expect_equal(staff$residual, c(FALSE, TRUE))
  expect_false(any(staff$verified))
  expect_equal(sum(ex$value[ex$kind == "detail"]), 500000)

  # The note's own total must agree with the main statement.
  partial[[9]] <- c("I alt", "1.350.000", "1.300.000")
  a <- suppressWarnings(read_pdf_accounts(detail_report(front, statement, partial)))
  ex <- pdf_extract(a, "income")
  staff <- ex[ex$statement_line == "Personaleomkostninger", ]
  expect_equal(staff$value, -1400000)
  expect_false(any(staff$residual))
})
