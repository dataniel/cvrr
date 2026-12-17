skip_if_not_installed("pdftools")

# Reports bound together: the public report, which begins at the gross profit,
# and the internal one, which begins at the revenue and sets out the costs;
# the group and the parent; and the tax pages behind them. Made up, but
# consistent to the krone: both copies come to the same result.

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
# A page may have edges of its own: structure(list(...), edges = ...).
bundle <- function(..., env = parent.frame(),
                   f = file.path(withr::local_tempdir(.local_envir = env), "regnskab.pdf")) {
  grDevices::pdf(f, width = 595 / 72, height = 842 / 72)
  for (p in list(...)) page(p, if (is.null(attr(p, "edges"))) c(430, 530) else attr(p, "edges"))
  grDevices::dev.off()
  f
}

pub_front <- list(c("Fiskehuset A/S"), c("CVR-nr. 12 34 56 74"), c("Årsrapport 2023"),
                  c("1. januar - 31. december 2023"))
int_front <- list(c("Fiskehuset A/S"), c("CVR-nr. 12 34 56 74"), c("Internt årsregnskab 2023"),
                  c("1. januar - 31. december 2023"))
# A page of words and no figures, as the management's review.
review <- list(
  c("Ledelsesberetning"),
  c("Selskabets hovedaktivitet er handel med fisk og skaldyr fra egne fartøjer."),
  c("Årets resultat anses for tilfredsstillende, og ledelsen forventer et resultat på samme niveau"),
  c("i det kommende år. Der er ikke efter regnskabsårets afslutning indtruffet begivenheder,"),
  c("som væsentligt vil kunne påvirke vurderingen af selskabets finansielle stilling."))
pub_income <- list(
  c("Resultatopgørelse"), c("Note", "2023", "2022"),
  c("Bruttofortjeneste", "2.000.000", "1.800.000"),
  c("1 Personaleomkostninger", "-1.400.000", "-1.300.000"),
  c("Afskrivninger", "-200.000", "-200.000"),
  c("Resultat før finansielle poster", "400.000", "300.000"),
  c("Finansielle omkostninger", "-50.000", "-40.000"),
  c("Resultat før skat", "350.000", "260.000"),
  c("Skat af årets resultat", "-79.200", "-57.200"),
  c("Årets resultat", "270.800", "202.800"))
pub_notes <- list(
  c("Noter"), c("", "2023", "2022"),
  c("1. Personaleomkostninger"),
  c("Lønninger", "1.300.000", "1.210.000"),
  c("Pension", "100.000", "90.000"),
  c("", "1.400.000", "1.300.000"))
int_income <- list(
  c("Resultatopgørelse"), c("Note", "2023", "2022"),
  c("1 Nettoomsætning", "5.000.000", "4.500.000"),
  c("Vareforbrug", "-2.100.000", "-1.900.000"),
  c("Andre eksterne omkostninger", "-900.000", "-800.000"),
  c("Bruttofortjeneste", "2.000.000", "1.800.000"),
  c("Personaleomkostninger", "-1.400.000", "-1.300.000"),
  c("Afskrivninger", "-200.000", "-200.000"),
  c("Resultat før finansielle poster", "400.000", "300.000"),
  c("Finansielle omkostninger", "-50.000", "-40.000"),
  c("Resultat før skat", "350.000", "260.000"),
  c("Skat af årets resultat", "-79.200", "-57.200"),
  c("Årets resultat", "270.800", "202.800"))
# The other external costs with subtotals of their own, and no note number.
int_specs <- list(
  c("Specifikationer"), c("", "2023", "2022"),
  c("1. Nettoomsætning"),
  c("Salg af fisk", "4.200.000", "3.800.000"),
  c("Salg af rejer", "800.000", "700.000"),
  c("", "5.000.000", "4.500.000"),
  c("Andre eksterne omkostninger"),
  c("Husleje", "300.000", "280.000"),
  c("El og varme", "100.000", "90.000"),
  c("Lokaleomkostninger i alt", "400.000", "370.000"),
  c("Revision", "60.000", "55.000"),
  c("Kontorartikler", "40.000", "35.000"),
  c("Administrationsomkostninger i alt", "100.000", "90.000"),
  c("Reklame", "250.000", "200.000"),
  c("Rejser", "150.000", "140.000"),
  c("Salgsomkostninger i alt", "400.000", "340.000"),
  c("Andre eksterne omkostninger i alt", "900.000", "800.000"))
int_details <- c("Salg af fisk", "Salg af rejer", "Husleje", "El og varme", "Revision",
                 "Kontorartikler", "Reklame", "Rejser")

details <- function(d) d$lines[d$lines$kind == "detail", , drop = FALSE]

test_that("a public and an internal report bound in one file are two copies, and the internal is set out", {
  for (f in list(
    # Each with a front page; the internal one without; the internal one first.
    bundle(pub_front, review, pub_income, pub_notes, int_front, int_income, int_specs),
    bundle(pub_front, review, pub_income, pub_notes, review, int_income, int_specs),
    bundle(int_front, int_income, int_specs, pub_front, pub_income, pub_notes))) {
    a <- suppressWarnings(read_pdf_accounts(f))
    expect_equal(nrow(a$reports), 2)
    expect_true(all(a$reports$verified))
    expect_equal(unique(a$reports$cvr), "12345674")
    d <- suppressWarnings(pdf_detail(a))
    expect_equal(nrow(d$status), 1)
    expect_equal(d$status$copies, 2L)
    expect_false(d$status$differ)
    x <- details(d)
    # From the revenue down, the costs set out under their subtotals.
    expect_true(all(int_details %in% x$label))
    expect_equal(x$value[x$label == "Husleje"], -300000)
    expect_equal(sum(x$value[x$statement_line == "Andre eksterne omkostninger"]), -900000)
    expect_equal(sum(x$value), 270800)
  }
})

test_that("two statements on pages next to each other are read as one set of accounts", {
  # No front page and nothing between them, so the file is not split: the
  # statement from the revenue is used, with the notes of both.
  a <- suppressWarnings(read_pdf_accounts(bundle(pub_front, pub_income, int_income, pub_notes, int_specs)))
  expect_equal(nrow(a$reports), 1)
  expect_true(a$reports$verified)
  d <- suppressWarnings(pdf_detail(a))
  x <- details(d)
  expect_true(all(c(int_details, "Lønninger", "Pension") %in% x$label))
  expect_equal(sum(x$value), 270800)
})

test_that("documents of one company in a folder are put together, whatever their order", {
  seen <- list()
  for (nm in list(c("offentlig.pdf", "internt.pdf", "specifikationer.pdf"),
                  c("b offentlig.pdf", "c internt.pdf", "a specifikationer.pdf"))) {
    dir <- withr::local_tempdir()
    bundle(pub_front, pub_income, pub_notes, f = file.path(dir, nm[1]))
    bundle(int_front, int_income, f = file.path(dir, nm[2]))
    # Says neither whose nor when: it goes with the accounts in the folder.
    bundle(int_specs, f = file.path(dir, nm[3]))
    a <- suppressWarnings(read_pdf_accounts(dir))
    expect_equal(nrow(a$reports), 2)
    # The specifications go with the internal report, the one with more lines.
    with_specs <- a$reports$documents[grepl(nm[3], a$reports$documents, fixed = TRUE)]
    expect_match(with_specs, nm[2], fixed = TRUE)
    d <- suppressWarnings(pdf_detail(a))
    expect_equal(d$status$copies, 2L)
    x <- details(d)
    expect_equal(sum(x$value), 270800)
    seen[[length(seen) + 1L]] <- x[order(x$label), c("label", "value")]
  }
  expect_equal(seen[[1]], seen[[2]], ignore_attr = TRUE)
})

test_that("the group and the parent with the same result are told apart", {
  # A Danish parent that takes its subsidiaries in at equity has the group's
  # result, so the result alone does not tell two copies from group and parent.
  side <- structure(list(
    c("Resultatopgørelse"),
    c("", "Koncern", "", "Moderselskab", ""),
    c("Note", "2023", "2022", "2023", "2022"),
    c("Nettoomsætning", "9.000.000", "8.000.000", "5.000.000", "4.500.000"),
    c("Vareforbrug", "-4.000.000", "-3.600.000", "-2.100.000", "-1.900.000"),
    c("Personaleomkostninger", "-3.000.000", "-2.800.000", "-1.400.000", "-1.300.000"),
    c("Indtægter af kapitalandele i dattervirksomheder", "0", "0", "600.000", "500.000"),
    c("Resultat før skat", "2.000.000", "1.600.000", "2.100.000", "1.800.000"),
    c("Skat af årets resultat", "-440.000", "-350.000", "-540.000", "-550.000"),
    c("Årets resultat", "1.560.000", "1.250.000", "1.560.000", "1.250.000")), edges = c(330, 400, 470, 540))
  group_front <- list(c("Fiskehuset Holding A/S"), c("CVR-nr. 12 34 56 74"), c("Koncernregnskab 2023"),
                      c("1. januar - 31. december 2023"))
  group <- list(
    c("Koncernens resultatopgørelse"), c("Note", "2023", "2022"),
    c("Nettoomsætning", "9.000.000", "8.000.000"),
    c("Vareforbrug", "-4.000.000", "-3.600.000"),
    c("Personaleomkostninger", "-3.000.000", "-2.800.000"),
    c("Resultat før skat", "2.000.000", "1.600.000"),
    c("Skat af årets resultat", "-440.000", "-350.000"),
    c("Årets resultat", "1.560.000", "1.250.000"))
  parent <- list(
    c("Modervirksomhedens resultatopgørelse"), c("Note", "2023", "2022"),
    c("Nettoomsætning", "5.000.000", "4.500.000"),
    c("Vareforbrug", "-2.100.000", "-1.900.000"),
    c("Personaleomkostninger", "-1.400.000", "-1.300.000"),
    c("Indtægter af kapitalandele i dattervirksomheder", "600.000", "500.000"),
    c("Resultat før skat", "2.100.000", "1.800.000"),
    c("Skat af årets resultat", "-540.000", "-550.000"),
    c("Årets resultat", "1.560.000", "1.250.000"))
  # Side by side in one table, and on pages of their own some pages apart.
  for (f in list(bundle(pub_front, side), bundle(group_front, review, group, review, review, parent))) {
    a <- suppressWarnings(read_pdf_accounts(f))
    expect_equal(nrow(a$reports), 1)
    expect_true(a$reports$verified)
    l <- suppressWarnings(pdf_lines(a))
    rev <- l[l$statement == "income" & l$label == "Nettoomsætning" & l$period_end == as.Date("2023-12-31"), ]
    expect_equal(rev$value[rev$basis == "consolidated"], 9000000)
    expect_equal(rev$value[rev$basis == "parent"], 5000000)
    d <- suppressWarnings(pdf_detail(a))
    expect_setequal(d$status$basis, c("consolidated", "parent"))
    expect_equal(d$status$copies, c(1L, 1L))
    for (b in c("consolidated", "parent"))
      expect_equal(sum(details(d)$value[details(d)$basis == b]), 1560000)
  }
})

# Not built yet: what the copies of one set of accounts say of each other, and
# the depreciation in the accounts as the tax computation gives it.

test_that("a note in the public copy sets out a line the internal copy leaves as it is", {
  f <- bundle(pub_front, review, pub_income, pub_notes, int_front, int_income, int_specs)
  d <- suppressWarnings(pdf_detail(suppressWarnings(read_pdf_accounts(f))))
  x <- details(d)
  expect_equal(x$value[x$statement_line == "Personaleomkostninger"], c(-1300000, -100000))
  expect_true(all(c(int_details, "Lønninger", "Pension") %in% x$label))
  expect_equal(sum(x$value), 270800)
  # The gross profit stands in both copies, and so is confirmed by the other.
  l <- suppressWarnings(pdf_lines(suppressWarnings(read_pdf_accounts(f))))
  gp <- l[l$label == "Bruttofortjeneste" & l$period_end == as.Date("2023-12-31"), ]
  expect_equal(nrow(gp), 1)
  expect_true(gp$confirmed)
})

tax_income <- list(
  c("Resultatopgørelse"), c("Note", "2023", "2022"),
  c("Nettoomsætning", "5.000.000", "4.500.000"),
  c("Vareforbrug", "-2.100.000", "-1.900.000"),
  c("Andre eksterne omkostninger", "-900.000", "-800.000"),
  c("Bruttofortjeneste", "2.000.000", "1.800.000"),
  c("Personaleomkostninger", "-1.400.000", "-1.300.000"),
  c("Afskrivninger", "-200.000", "-200.000"),
  c("Resultat før finansielle poster", "400.000", "300.000"),
  c("Finansielle omkostninger", "-50.000", "-40.000"),
  c("Resultat før skat", "350.000", "260.000"),
  c("Skat af årets resultat", "-76.450", "-46.200"),
  c("Årets resultat", "273.550", "213.800"))
computation <- function(book = "200.000", taxable = "347.500", tax = "76.450") list(
  c("Skattemæssige specifikationer"), c("", "2023", "2022"),
  c("Opgørelse af skattepligtig indkomst"),
  c("Resultat før skat", "350.000", "260.000"),
  c("Regnskabsmæssige afskrivninger", book, "200.000"),
  c("Skattemæssige afskrivninger", "-212.500", "-250.000"),
  c("Ikke fradragsberettigede omkostninger", "10.000", "0"),
  c("Skattepligtig indkomst", taxable, "210.000"),
  c("Skat heraf 22 %", tax, "46.200"))

test_that("the depreciation in the accounts, as the tax computation gives it, is held against the statement", {
  check <- "depreciation in the computation agrees"
  ok <- function(a) a$checks[a$checks$check == check, , drop = FALSE]
  a <- suppressWarnings(read_pdf_accounts(bundle(int_front, tax_income, computation())))
  expect_true(ok(a)$ok)
  # 250.000 in the computation and 200.000 in the statement: the computation
  # still adds up, but it is not of these accounts' depreciation.
  a <- suppressWarnings(read_pdf_accounts(bundle(int_front, tax_income, computation("250.000", "397.500", "87.450"))))
  expect_true(a$checks$ok[a$checks$check == "taxable income adds up"])
  expect_false(ok(a)$ok)
  expect_match(ok(a)$detail, "250.000", fixed = TRUE)
  # It is advice, and does not count against the report.
  expect_true(a$reports$verified)
})
