skip_if_not_installed("pdftools")

page <- function(lines, edges) {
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
report <- function(..., edges = c(430, 530), env = parent.frame()) {
  f <- file.path(withr::local_tempdir(.local_envir = env), "internt.pdf")
  grDevices::pdf(f, width = 595 / 72, height = 842 / 72)
  for (p in list(...)) page(p, edges)
  grDevices::dev.off()
  f
}

# Internal accounts: no note numbers on some lines, specifications in two steps,
# and costs without a minus in the notes.
front <- list(c("Fiskehuset A/S"), c("CVR-nr. 12 34 56 74"), c("Internt \u00e5rsregnskab"),
              c("1. januar - 31. december 2023"))
statement <- list(
  c("Resultatopg\u00f8relse"), c("Note", "2023", "2022"),
  c("1. Nettooms\u00e6tning", "5.000.000", "4.500.000"),
  c("2. Vareforbrug", "-2.100.000", "-1.900.000"),
  c("Andre driftsindt\u00e6gter", "150.000", "0"),
  c("Andre eksterne omkostninger", "-900.000", "-800.000"),
  c("Bruttofortjeneste", "2.150.000", "1.800.000"),
  c("3. Personaleomkostninger", "-1.400.000", "-1.300.000"),
  c("Afskrivninger", "-200.000", "-200.000"),
  c("Andre driftsomkostninger", "-50.000", "0"),
  c("\u00c5rets resultat", "500.000", "300.000"))
specs <- list(
  c("Specifikationer"), c("", "2023", "2022"),
  c("1. Nettooms\u00e6tning"),
  c("Salg af fisk", "4.200.000", "3.900.000"),
  c("Salg af rejer", "900.000", "650.000"),
  c("Afgivne rabatter", "-100.000", "-50.000"),
  c("", "5.000.000", "4.500.000"),
  c("2. Vareforbrug"),
  c("Varek\u00f8b", "2.000.000", "1.950.000"),
  c("Lagerforskydning", "100.000", "-50.000"),
  c("", "2.100.000", "1.900.000"),
  c("3. Personaleomkostninger"),
  c("L\u00f8nninger", "1.300.000", "1.200.000"),
  c("Pension", "100.000", "100.000"),
  c("", "1.400.000", "1.300.000"),
  c("Andre driftsindt\u00e6gter"),
  c("Tilskud", "110.000", "0"),
  c("Huslejeindt\u00e6gt", "40.000", "0"),
  c("", "150.000", "0"))
more <- list(
  c("Specifikationer"), c("", "2023", "2022"),
  c("Andre eksterne omkostninger"),
  c("Salgsomkostninger", "300.000", "250.000"),
  c("Lokaleomkostninger", "450.000", "400.000"),
  c("Administration", "150.000", "150.000"),
  c("Andre eksterne omkostninger i alt", "900.000", "800.000"),
  c("Lokaleomkostninger"),
  c("Husleje", "360.000", "330.000"),
  c("El og varme", "90.000", "70.000"),
  c("Lokaleomkostninger i alt", "450.000", "400.000"),
  c("Andre driftsomkostninger"),
  c("Tab ved salg af truck", "50.000", "0"),
  c("", "50.000", "0"))

test_that("revenue to gross profit is put together with its notes, in two steps", {
  a <- read_pdf_accounts(report(front, statement, specs, more))
  x <- a$accounts[a$accounts$column == 1, ]
  by <- function(what, level) x[x$explains %in% what & x$level == level & x$role == "line", ]
  expect_equal(by("Nettooms\u00e6tning", 1)$value, c(4200000, 900000, -100000))
  expect_equal(by("Vareforbrug", 1)$value, c(-2000000, -100000))
  expect_equal(by("Andre driftsindt\u00e6gter", 1)$label, c("Tilskud", "Huslejeindt\u00e6gt"))
  expect_equal(by("Andre driftsomkostninger", 1)$value, -50000)
  expect_equal(by("Andre eksterne omkostninger", 1)$value, c(-300000, -450000, -150000))
  # One of those lines has a specification of its own.
  expect_equal(by("Lokaleomkostninger", 2)$value, c(-360000, -90000))
  expect_equal(unique(x$year), 2023L)
  expect_true(all(x$reconciled))
  # What is at the bottom of it all comes to the result.
  has <- unique(x$explains[x$part == "note"])
  leaf <- x[x$role == "line" & !x$label %in% has, ]
  expect_equal(sum(leaf$value), 500000)

  expect_true(a$reports$verified)
  expect_equal(a$reports$cvr, "12345674")
  expect_true(a$checks$ok[a$checks$check == "gross profit is specified"])
})

test_that("a report is held against its filing", {
  filed <- data.frame(cvr = "12345674", period_start = as.Date("2023-01-01"),
                      period_end = as.Date("2023-12-31"), enddate = as.Date("2023-12-31"),
                      elementid = c("fsa:ProfitLoss", "fsa:GrossProfitLoss", "fsa:EmployeeBenefitsExpense"),
                      value = c(500000, 2150000, 1400000))
  f <- report(front, statement, specs, more)
  a <- read_pdf_accounts(f, xbrl = filed)
  ok <- stats::setNames(a$checks$ok, a$checks$check)
  expect_true(ok[["result as filed"]])
  expect_true(ok[["gross profit as filed"]])
  expect_true(ok[["period as filed"]])
  s <- a$accounts[a$accounts$part == "statement" & a$accounts$column == 1, ]
  expect_true(s$as_filed[s$label == "Personaleomkostninger"])
  expect_false(s$as_filed[s$label == "Vareforbrug"])
  expect_true(all(is.na(a$accounts$as_filed[a$accounts$column == 2])))

  filed$value[1] <- 480000
  b <- read_pdf_accounts(f, xbrl = list(facts = filed))
  expect_false(b$reports$verified)
  expect_equal(b$reports$failed, "result as filed")
  expect_match(b$checks$detail[b$checks$check == "result as filed"], "500.000 here, 480.000 filed", fixed = TRUE)

  expect_error(read_pdf_accounts(f, xbrl = data.frame(a = 1)), "read_reports")
})

test_that("a note that does not come to its line is named", {
  wrong <- specs
  wrong[[5]][2] <- "950.000"
  expect_no_error(a <- read_pdf_accounts(report(front, statement, wrong, more)))
  expect_equal(a$reports$failed, "notes add up")
  expect_match(a$checks$detail[a$checks$check == "notes add up"], "Nettooms\u00e6tning (note 1)", fixed = TRUE)
})

test_that("every table has a title and knows its sums", {
  t <- read_pdf_tables(report(front, specs))
  expect_true(all(c("table", "title", "role") %in% names(t)))
  expect_equal(unique(t$role[t$value == 5000000]), "sum")
  expect_equal(unique(t$role[t$label == "Salg af rejer"]), "line")
})

test_that("the years of the columns are read, and a budget has none", {
  expect_equal(.pdf_year(c("2023", "2022/23 kr.", "31.12.24", "Budget 2024", "Koncern 2021", NA, "Afvigelse")),
               c(2023L, 2023L, 2024L, NA, 2021L, NA, NA))
})
