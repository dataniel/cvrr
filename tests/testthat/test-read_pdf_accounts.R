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
# A page may have edges of its own: structure(list(...), edges = ...).
report <- function(..., edges = c(430, 530), env = parent.frame(),
                   f = file.path(withr::local_tempdir(.local_envir = env), "internt.pdf")) {
  grDevices::pdf(f, width = 595 / 72, height = 842 / 72)
  for (p in list(...)) page(p, if (is.null(attr(p, "edges"))) edges else attr(p, "edges"))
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
  expect_match(a$reports$failed, "^notes add up")
  expect_match(a$checks$detail[a$checks$check == "notes add up"], "Nettooms\u00e6tning (note 1)", fixed = TRUE)
  # The note does not add up by itself either.
  expect_false(a$checks$ok[a$checks$check == "notes add up in themselves"])
  expect_match(a$checks$detail[a$checks$check == "notes add up in themselves"], "note 1")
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

test_that("accounts in several documents are put together", {
  one <- read_pdf_accounts(report(front, statement, specs, more))
  dir <- withr::local_tempdir()
  # The second says whose it is, the third does not.
  report(front, statement, f = file.path(dir, "regnskab.pdf"))
  report(c(front[c(1, 4)], specs), f = file.path(dir, "a noter 1.pdf"))
  report(more, f = file.path(dir, "noter 2.pdf"))
  expect_no_warning(a <- read_pdf_accounts(dir))

  expect_equal(nrow(a$reports), 1)
  expect_true(a$reports$verified)
  expect_equal(a$reports$documents, "a noter 1.pdf; noter 2.pdf; regnskab.pdf")
  expect_equal(sort(a$accounts$value), sort(one$accounts$value))
  expect_equal(unique(a$accounts$cvr), "12345674")
  # Each figure says which document and which page of it.
  x <- a$accounts[a$accounts$label == "Husleje", ]
  expect_equal(basename(unique(x$file)), "noter 2.pdf")
  expect_equal(unique(x$page), 1)

  r <- read_pdf_reports(dir)
  expect_equal(length(unique(r$id)), 1)
  expect_equal(sort(r$holds), c("notes", "notes", "statement"))
})

test_that("a document is in the units it is in", {
  small <- lapply(statement, function(l) if (length(l) == 3 && l[1] != "Note") c(l[1], sub("\\.000$", "", l[-1])) else l)
  small[[1]] <- "Resultatopg\u00f8relse (t.kr.)"
  dir <- withr::local_tempdir()
  report(front, small, f = file.path(dir, "regnskab.pdf"))
  report(specs, f = file.path(dir, "noter.pdf"))
  a <- suppressWarnings(read_pdf_accounts(dir))
  x <- a$accounts[a$accounts$column == 1, ]
  expect_equal(x$value[x$label == "Nettooms\u00e6tning"], 5000000)
  expect_equal(x$value[x$label == "Salg af fisk"], 4200000)
  expect_equal(x$value[x$label == "Varek\u00f8b"], -2000000)
})

test_that("documents that may belong to more than one are left alone and named", {
  dir <- withr::local_tempdir()
  other <- front
  other[[1]] <- "Rejehuset A/S"
  other[[2]] <- "CVR-nr. 11 11 11 14"
  report(front, statement, f = file.path(dir, "fisk.pdf"))
  report(other, statement, f = file.path(dir, "rejer.pdf"))
  report(specs, f = file.path(dir, "noter.pdf"))
  expect_warning(a <- read_pdf_accounts(dir), "No income statement.*noter.pdf")
  expect_equal(nrow(a$reports), 3)
  expect_false(any(a$accounts$part == "note"))

  # A folder for each company says it.
  dir.create(file.path(dir, "fisk"))
  file.rename(file.path(dir, c("fisk.pdf", "noter.pdf")), file.path(dir, "fisk", c("fisk.pdf", "noter.pdf")))
  expect_no_warning(a <- read_pdf_accounts(dir))
  expect_equal(nrow(a$reports), 2)
  expect_equal(unique(a$accounts$name[a$accounts$part == "note"]), "Fiskehuset A/S")
})

test_that("two years in a folder are told apart by the year in the name", {
  dir <- withr::local_tempdir()
  last <- front
  last[[4]] <- "1. januar - 31. december 2022"
  report(front, statement, f = file.path(dir, "regnskab 2023.pdf"))
  report(last, statement, f = file.path(dir, "regnskab 2022.pdf"))
  report(specs, f = file.path(dir, "noter 2023.pdf"))
  a <- read_pdf_accounts(dir)
  expect_equal(nrow(a$reports), 2)
  expect_equal(unique(a$accounts$period_end[a$accounts$part == "note"]), as.Date("2023-12-31"))
})

test_that("several processes give the same", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  # They load the installed package, so only there is it this code they run.
  skip_if(system.file("Meta", "package.rds", package = "cvrr") == "")
  dir <- withr::local_tempdir()
  report(front, statement, f = file.path(dir, "regnskab.pdf"))
  report(specs, f = file.path(dir, "noter.pdf"))
  expect_equal(read_pdf_accounts(dir, cores = 2), read_pdf_accounts(dir))
  expect_error(read_pdf_income(dir, cores = 0), "cores")
})


# The balance sheet on two pages, with a group of one line and a note to a line,
# and a cash flow that ends in the cash of the balance sheet.
assets <- list(
  c("Balance 31. december"), c("Aktiver", "2023", "2022"),
  c("Driftsmateriel", "800.000", "900.000"),
  c("4. Materielle anl\u00e6gsaktiver", "800.000", "900.000"),
  c("Anl\u00e6gsaktiver i alt", "800.000", "900.000"),
  c("R\u00e5varer", "300.000", "250.000"),
  c("Varebeholdninger", "300.000", "250.000"),
  c("Tilgodehavender fra salg", "400.000", "350.000"),
  c("Likvide beholdninger", "500.000", "200.000"),
  c("Oms\u00e6tningsaktiver i alt", "1.200.000", "800.000"),
  c("Aktiver i alt", "2.000.000", "1.700.000"))
liabilities <- list(
  c("Balance 31. december"), c("Passiver", "2023", "2022"),
  c("Virksomhedskapital", "500.000", "500.000"),
  c("Overf\u00f8rt resultat", "900.000", "400.000"),
  c("Egenkapital i alt", "1.400.000", "900.000"),
  c("Bankg\u00e6ld", "200.000", "400.000"),
  c("Leverand\u00f8rer", "400.000", "400.000"),
  c("G\u00e6ldsforpligtelser i alt", "600.000", "800.000"),
  c("Passiver i alt", "2.000.000", "1.700.000"))
cashflow <- list(
  c("Pengestr\u00f8msopg\u00f8relse"), c("", "2023", "2022"),
  c("\u00c5rets resultat", "500.000", "300.000"),
  c("Afskrivninger", "200.000", "200.000"),
  c("\u00c6ndring i driftskapital", "-100.000", "-150.000"),
  c("Pengestr\u00f8mme fra driftsaktivitet", "600.000", "350.000"),
  c("K\u00f8b af driftsmateriel", "-100.000", "-50.000"),
  c("Pengestr\u00f8mme fra investeringsaktivitet", "-100.000", "-50.000"),
  c("Afdrag p\u00e5 bankg\u00e6ld", "-200.000", "-200.000"),
  c("Pengestr\u00f8mme fra finansieringsaktivitet", "-200.000", "-200.000"),
  c("\u00c6ndring i likvider", "300.000", "100.000"),
  c("Likvider primo", "200.000", "100.000"),
  c("Likvider ultimo", "500.000", "200.000"))
fixed <- list(
  c("Noter"), c("", "2023", "2022"),
  c("4. Materielle anl\u00e6gsaktiver"),
  c("Kostpris primo", "1.500.000", "1.450.000"),
  c("Tilgang", "100.000", "50.000"),
  c("Kostpris ultimo", "1.600.000", "1.500.000"),
  c("Afskrivninger primo", "-600.000", "-400.000"),
  c("\u00c5rets afskrivninger", "-200.000", "-200.000"),
  c("Afskrivninger ultimo", "-800.000", "-600.000"),
  c("Regnskabsm\u00e6ssig v\u00e6rdi 31. december", "800.000", "900.000"))

test_that("the balance sheet and the cash flow are read and held together", {
  a <- suppressWarnings(read_pdf_accounts(report(front, statement, assets, liabilities, cashflow, specs, more, fixed)))
  s <- a$accounts[a$accounts$part == "statement" & a$accounts$column == 1, ]
  expect_setequal(unique(s$statement), c("income", "assets", "liabilities", "cash flow"))
  expect_true(all(s$reconciled))
  # A group of one line is a sum of it.
  expect_equal(s$role[s$label == "Varebeholdninger"], "sum")
  expect_equal(s$value[s$statement == "assets" & s$label == "Aktiver i alt"], 2000000)
  expect_equal(s$value[s$statement == "cash flow" & s$label == "Likvider ultimo"], 500000)
  expect_equal(unique(s$year[s$statement == "liabilities"]), 2023L)

  # The note to a line of the balance sheet ends in its amount.
  n <- a$accounts[a$accounts$part == "note" & a$accounts$statement == "assets" & a$accounts$column == 1, ]
  expect_true(all(n$reconciled))
  expect_true("Kostpris ultimo" %in% n$label)

  ok <- stats::setNames(a$checks$ok, a$checks$check)
  for (k in c("balance sheet adds up", "assets equal liabilities", "cash flow adds up",
              "cash as in the balance sheet", "result carried over", "notes add up"))
    expect_true(ok[[k]], label = k)
  expect_true(is.na(ok[["equity as in the balance sheet"]]))
  r <- a$reports
  expect_true(r$verified)
  expect_equal(c(r$income, r$balance, r$cash_flow, r$equity),
               c("adds up", "adds up", "adds up", "not found"))
})

test_that("a balance sheet that does not balance is named", {
  off <- liabilities
  off[[9]] <- c("Passiver i alt", "2.100.000", "1.700.000")
  off[[8]] <- c("G\u00e6ldsforpligtelser i alt", "700.000", "800.000")
  off[[7]] <- c("Leverand\u00f8rer", "500.000", "400.000")
  a <- suppressWarnings(read_pdf_accounts(report(front, statement, assets, off)))
  ok <- stats::setNames(a$checks$ok, a$checks$check)
  expect_false(ok[["assets equal liabilities"]])
  expect_match(a$checks$detail[a$checks$check == "assets equal liabilities"], "2.000.000 in assets, 2.100.000", fixed = TRUE)
  expect_false(a$reports$verified)
})

test_that("the statements can be written to a workbook to read", {
  skip_if_not_installed("openxlsx2")
  a <- suppressWarnings(read_pdf_accounts(report(front, statement, assets, liabilities, cashflow, specs)))
  f <- file.path(withr::local_tempdir(), "regnskaber.xlsx")
  expect_identical(pdf_write(a, f), f)
  expect_setequal(openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(f)),
                  c("Overview", "Checks", "Panel", "Side by side", "Income statement", "Balance sheet", "Cash flow",
                    "Equity", "Notes", "Fixed assets", "Fixed asset data", "Details", "Data", "All figures"))
  o <- openxlsx2::read_xlsx(f, "Overview")
  expect_equal(o$`Balance sheet`, "adds up")
  b <- openxlsx2::read_xlsx(f, "Balance sheet", col_names = FALSE)
  expect_true(any(grepl("assets \u2013 adds up", b[[1]])))
  expect_error(pdf_write(a, f, overwrite = FALSE), "there already")
  expect_error(pdf_write(list(), f), "pdf_verify")
})

# The accounts printed, and then made a picture of: no words left in it.
scanned_report <- function(env = parent.frame()) {
  text <- report(front, statement, assets, liabilities)
  dir <- withr::local_tempdir(.local_envir = env)
  png <- pdftools::pdf_convert(text, "png", dpi = 200, verbose = FALSE,
                               filenames = file.path(dir, sprintf("p%d.png", 1:4)))
  pic <- file.path(dir, "scannet.pdf")
  grDevices::pdf(pic, width = 595 / 72, height = 842 / 72)
  for (p in png) {
    graphics::par(mar = c(0, 0, 0, 0))
    graphics::plot.new()
    graphics::rasterImage(png::readPNG(p), 0, 0, 1, 1)
  }
  grDevices::dev.off()
  pic
}

test_that("a report that is a picture is read by text recognition", {
  skip_on_cran()
  skip_if_not(.pdf_can_ocr())
  skip_if_not_installed("png")
  pic <- scanned_report()
  expect_equal(sum(vapply(pdftools::pdf_data(pic), nrow, 1L)), 0)

  # By default the income statement only.
  a <- suppressWarnings(read_pdf_accounts(pic))
  expect_equal(a$reports$ocr_pages, 4L)
  expect_true(all(a$accounts$ocr))
  expect_equal(unique(a$accounts$statement[a$accounts$part == "statement"]), "income")
  expect_equal(c(a$reports$income, a$reports$balance), c("adds up", "not read"))
  s <- a$accounts[a$accounts$part == "statement" & a$accounts$column == 1, ]
  # Recognition may read the first letter as A; the result is the last line all the same.
  expect_equal(s$value[which.max(s$line)], 500000)

  # With all, every statement.
  a <- suppressWarnings(read_pdf_accounts(pic, all = TRUE))
  s <- a$accounts[a$accounts$part == "statement" & a$accounts$column == 1, ]
  expect_equal(s$value[s$statement == "assets" & grepl("^Aktiver i alt", s$label)], 2000000)
  expect_true(a$checks$ok[a$checks$check == "assets equal liabilities"])
  expect_equal(a$reports$balance, "adds up")
  expect_error(read_pdf_accounts(pic, all = NA), "all")

  # Without it, the file is named as one that could not be read.
  expect_warning(read_pdf_accounts(pic, ocr = FALSE), "scanned")
})

test_that("RapidOCR reads a report that is a picture as tesseract does", {
  # It starts Python, and the first time fetches it: only when asked for.
  skip_on_cran()
  skip_if_not(nzchar(Sys.getenv("CVRR_TEST_RAPIDOCR")))
  skip_if_not_installed("png")
  skip_if_not(.pdf_can_ocr("rapidocr"))
  pic <- scanned_report()
  withr::local_options(cvrr.ocr_cache = withr::local_tempdir())
  a <- suppressWarnings(read_pdf_accounts(pic, ocr = "rapidocr", all = TRUE))
  expect_equal(a$reports$ocr_pages, 4L)
  expect_true(all(a$accounts$ocr))
  expect_equal(c(a$reports$income, a$reports$balance), c("adds up", "adds up"))
  s <- a$accounts[a$accounts$part == "statement" & a$accounts$column == 1, ]
  expect_equal(s$value[s$statement == "assets" & grepl("^Aktiver i ?alt", s$label)], 2000000)
  # The engine is in the name of what was kept, so the two are not mixed.
  expect_true(all(grepl("rapidocr", list.files(getOption("cvrr.ocr_cache")))))
})

test_that("the engine is TRUE, FALSE or named, and the option sets the default", {
  expect_equal(.pdf_ocr_engine(TRUE), "tesseract")
  expect_false(.pdf_ocr_engine(FALSE))
  expect_equal(.pdf_ocr_engine("rapidocr"), "rapidocr")
  withr::with_options(list(cvrr.ocr_engine = "rapidocr"), expect_equal(.pdf_ocr_engine(TRUE), "rapidocr"))
  expect_error(.pdf_ocr_engine("easyocr"), "rapidocr")
  expect_error(.pdf_ocr_engine(NA), "TRUE")
  expect_error(pdf_text(tempdir(), ocr = "easyocr"), "easyocr")
  expect_false(.pdf_can_ocr(FALSE))
  expect_match(.pdf_ocr_install("rapidocr"), "reticulate")
  expect_match(.pdf_ocr_install("tesseract"), "tesseract")
})

test_that("a misprint in last year's column leaves this year reconciled", {
  off <- statement
  off[[4]] <- c("2. Vareforbrug", "-2.100.000", "-1.990.000")
  a <- suppressWarnings(read_pdf_accounts(report(front, off, specs)))
  s <- a$accounts[a$accounts$part == "statement" & a$accounts$statement == "income", ]
  expect_true(all(s$reconciled[s$column == 1]))
  expect_false(any(s$reconciled[s$column == 2]))
  expect_equal(a$reports$income, "adds up this year")
  ch <- a$checks[a$checks$check == "income statement adds up", ]
  expect_true(ch$ok)
  expect_match(ch$detail, "earlier column")
  # A sign as printed is the report's own, and is left as it is.
  expect_false(any(a$accounts$corrected))
})

test_that("a minus lost in recognition is put back where a sum says so", {
  V <- cbind(c(5000, -2100, 2900, -1400, 1500), c(4500, -1900, 2600, -1300, 1300))
  label <- c("Nettoomsaetning", "Vareforbrug", "Bruttofortjeneste", "Personaleomkostninger", "Aarets resultat")
  # The minus of the costs this year is lost: 1400 for -1400.
  V[4, 1] <- 1400
  r <- .pdf_reduce(V, label, ocr = TRUE)
  expect_true(r$flip[4, 1])
  expect_equal(sum(r$flip), 1)
  expect_true(r$sum[5])
  # On a page with its text, the sign stays, and the line is no sum.
  r <- .pdf_reduce(V, label, ocr = FALSE)
  expect_false(any(r$flip))
  # Nor where nothing else vouches for it: one column, and no total called so.
  r <- .pdf_reduce(V[, 1, drop = FALSE], c(label[1:4], "Andet"), ocr = TRUE)
  expect_false(any(r$flip))
})

test_that("a group of one line is a sum of it also where one year has nothing", {
  V <- cbind(c(1458855, 0, 0, 700038, 2158893), c(2405850, 15160, 15160, 1224326, 3645336))
  label <- c("Egenkapital", "Udskudt skat", "Hensatte forpligtelser", "Kortfristet gæld", "Passiver i alt")
  r <- .pdf_reduce(V, label)
  expect_equal(r$sum, c(FALSE, FALSE, TRUE, FALSE, TRUE))
  expect_setequal(r$parts[[5]][, 1], c(1, 3, 4))
})

# A note with a column for each class explains several lines, or their total.
classes <- list(
  c("Balance 31. december"), c("Aktiver", "2023", "2022"),
  c("5. Grunde og bygninger", "1.200.000", "1.300.000"),
  c("5. Driftsmateriel", "300.000", "350.000"),
  c("Materielle anlægsaktiver i alt", "1.500.000", "1.650.000"),
  c("Likvide beholdninger", "500.000", "50.000"),
  c("Omsætningsaktiver i alt", "500.000", "50.000"),
  c("Aktiver i alt", "2.000.000", "1.700.000"))
debt <- list(
  c("Balance 31. december"), c("Passiver", "2023", "2022"),
  c("Virksomhedskapital", "500.000", "500.000"),
  c("Overført resultat", "800.000", "400.000"),
  c("Egenkapital i alt", "1.300.000", "900.000"),
  c("7. Langfristet gæld", "600.000", "700.000"),
  c("7. Kortfristet del af langfristet gæld", "100.000", "100.000"),
  c("Gældsforpligtelser i alt", "700.000", "800.000"),
  c("Passiver i alt", "2.000.000", "1.700.000"))
by_class <- list(
  c("Noter"),
  c("5. Materielle anlægsaktiver"),
  c("", "Bygninger", "Driftsmateriel"),
  c("Kostpris ultimo", "2.000.000", "600.000"),
  c("Afskrivninger ultimo", "-800.000", "-300.000"),
  c("Regnskabsmæssig værdi 31. december", "1.200.000", "300.000"),
  c("7. Langfristet gæld"),
  c("", "Gæld i alt", "Afdrag næste år"),
  c("Realkreditinstitut", "700.000", "100.000"))

test_that("a note to several lines is kept once and names them all", {
  a <- suppressWarnings(read_pdf_accounts(report(front, statement, classes, debt, by_class)))
  n <- a$accounts[a$accounts$part == "note", ]
  expect_true(all(n$reconciled[n$note %in% c("5", "7")]))
  expect_equal(unique(n$explains[n$note == "5"]), "Grunde og bygninger; Driftsmateriel")
  # The debt less what falls due within the year is the long-term part.
  expect_setequal(strsplit(unique(n$explains[n$note == "7"]), "; ")[[1]],
                  c("Langfristet gæld", "Kortfristet del af langfristet gæld"))
  expect_true(a$checks$ok[a$checks$check == "notes add up"])
  # Each figure of the note once.
  expect_equal(sum(n$note == "5" & n$label == "Kostpris ultimo"), 2)

  # The total of the classes, where there is no column for it.
  one <- classes[-4]
  one[[3]] <- c("5. Materielle anlægsaktiver", "1.500.000", "1.650.000")
  a <- suppressWarnings(read_pdf_accounts(report(front, statement, one, debt, by_class)))
  n <- a$accounts[a$accounts$part == "note" & a$accounts$note == "5", ]
  expect_true(all(n$reconciled))
  expect_equal(unique(n$explains), "Materielle anlægsaktiver")
})

test_that("a page whose table is a picture under a heading in text is read", {
  skip_on_cran()
  skip_if_not(.pdf_can_ocr())
  skip_if_not_installed("png")
  # The balance sheet as a picture, pasted under a heading and a stamp in text,
  # in a report that is otherwise text.
  dir <- withr::local_tempdir()
  shot <- report(assets, f = file.path(dir, "balance.pdf"))
  png <- suppressWarnings(pdftools::pdf_convert(shot, "png", dpi = 200, verbose = FALSE,
                                                filenames = file.path(dir, "b.png")))
  mixed <- file.path(dir, "blandet.pdf")
  grDevices::pdf(mixed, width = 595 / 72, height = 842 / 72)
  page(front, c(430, 530))
  page(statement, c(430, 530))
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  graphics::plot.window(c(0, 595), c(0, 842), xaxs = "i", yaxs = "i")
  # The top of the picture is blank, where the heading stands in text.
  graphics::rasterImage(png::readPNG(png), 0, 0, 595, 842)
  graphics::text(60, 820, "Signeret digitalt af revisor, dokument-ID 12345-ABCDE-67890", adj = c(0, 0), cex = .6)
  page(liabilities, c(430, 530))
  grDevices::dev.off()
  w <- pdftools::pdf_data(mixed)
  expect_gt(nrow(w[[3]]), 5)

  a <- suppressWarnings(read_pdf_accounts(mixed))
  expect_equal(a$reports$ocr_pages, 1L)
  s <- a$accounts[a$accounts$part == "statement" & a$accounts$column == 1, ]
  expect_true(all(s$ocr[s$statement == "assets"]))
  expect_false(any(s$ocr[s$statement != "assets"]))
  expect_equal(s$value[s$statement == "assets" & grepl("^Aktiver i alt", s$label)], 2000000)
  # Mostly text: the balance sheet is read without all.
  expect_equal(a$reports$balance, "adds up")
})

test_that("last year is held against the report for it", {
  dir <- withr::local_tempdir()
  y22 <- list(c("Fiskehuset A/S"), c("CVR-nr. 12 34 56 74"), c("Internt årsregnskab"),
              c("1. januar - 31. december 2022"))
  now <- report(front, statement, f = file.path(dir, "2023.pdf"))
  last <- statement
  last[[2]] <- c("Note", "2022", "2021")
  last[-(1:2)] <- lapply(last[-(1:2)], function(l) if (length(l) == 3) c(l[1], l[3], l[3]) else l)
  then <- report(y22, last, f = file.path(dir, "2022.pdf"))
  a <- suppressWarnings(read_pdf_accounts(dir))
  ch <- a$checks[a$checks$check == "last year as reported then", ]
  expect_true(ch$ok[ch$period_end == as.Date("2023-12-31")])
  expect_true(is.na(ch$ok[ch$period_end == as.Date("2022-12-31")]))
  expect_true("last year as reported then" %in% .PDF_ADVICE)

  # Last year verified before, and handed in instead of read again.
  before <- suppressWarnings(pdf_verify(pdf_text(then)))
  b <- suppressWarnings(pdf_verify(pdf_text(now), previous = before))
  expect_true(b$checks$ok[b$checks$check == "last year as reported then"])
  # A figure of last year's that this year's report gives otherwise is told.
  then_wrong <- before
  i <- then_wrong$accounts$label == "Personaleomkostninger" | grepl("Personaleomkostninger$", then_wrong$accounts$label)
  then_wrong$accounts$value[which(i)[1]] <- -1
  then_wrong$accounts$value[then_wrong$accounts$part == "statement" & then_wrong$accounts$statement == "income" &
                              then_wrong$accounts$line == max(then_wrong$accounts$line[then_wrong$accounts$statement == "income"])] <- 1
  c <- suppressWarnings(pdf_verify(pdf_text(now), previous = then_wrong))
  expect_false(c$checks$ok[c$checks$check == "last year as reported then"])
  expect_error(pdf_verify(pdf_text(now), previous = list()), "previous")
})

test_that("a word set in pieces is mended, two words set tight are not", {
  w <- data.frame(text = c("Kredit", "inst", "it", "ut", "t", "er,", "langfrist", "et", "del",
                           rep(c("for", "året"), 12)),
                  x = c(87, 117, 134, 141, 152, 156, 172, 212, 224, 60 + 25 * (0:23)),
                  width = c(28, 16, 5, 9, 2, 13, 38, 8, 14, rep(c(12, 18), 12)),
                  y = c(rep(100, 9), rep(200, 24)), height = 12, space = TRUE)
  w$x[10:33] <- 60 + cumsum(c(0, head(w$width[10:33], -1) + 3))
  m <- .pdf_mend_words(w, c("kreditinstitutter", "langfristet", "foraaret"))
  expect_equal(m$text[1:3], c("Kreditinstitutter,", "langfristet", "del"))
  expect_true(all(c("for", "året") %in% m$text))
})

test_that("a line is given its element by its name", {
  d <- data.frame(label = c("Andre eksterne omkostninger", "Andre ekst erne omkostninger",
                            "Bruttofortjeneste", "Noget helt andet"),
                  part = "statement", statement = "income")
  e <- .pdf_elements(d)
  expect_equal(e[1:3], c("OtherExternalExpenses", "OtherExternalExpenses", "GrossProfitLoss"))
  expect_true(is.na(e[4]))
})

test_that("a digit recognised as one that looks like it is put right by the sums", {
  V <- matrix(c(104, 112, 132, 848), ncol = 1)
  r <- list(sum = c(FALSE, FALSE, FALSE, TRUE), parts = list(NULL, NULL, NULL, cbind(1:3, 1)))
  fix <- .pdf_digit(V, r, 1)
  expect_equal(fix$row, 4L)
  expect_equal(fix$value, 348)
  # Two ways to make it right: neither is taken.
  r2 <- list(sum = c(FALSE, FALSE, TRUE), parts = list(NULL, NULL, cbind(1:2, 1)))
  expect_null(.pdf_digit(matrix(c(10, 13, 18), ncol = 1), r2, 1))
})

test_that("a line said again over cash at the end of the year is counted once", {
  V <- cbind(c(454226, -450000, -1955, 2271, 10571, 2271, 12842),
             c(184550, -190000, 4101, -1349, 11920, -1349, 10571))
  label <- c("Pengestrømme fra driftsaktivitet", "Pengestrømme fra investeringsaktivitet",
             "Pengestrømme fra finansieringsaktivitet", "Ændring i likvider", "Likvider primo",
             "Ændring i likvider", "Likvider ultimo")
  r <- .pdf_reduce(V, label)
  expect_true(r$sum[7])
  expect_true(all(.pdf_holds(V, r)))
  expect_equal(sort(r$parts[[7]][, 1]), c(4L, 5L))
})

test_that("a scan's note column, a speck in the margin and a line of nothing are read past", {
  line <- function(y, label, cells) {
    lw <- strsplit(label, " ")[[1]]
    x <- 89 + c(0, cumsum(nchar(lw) * 4.5 + 3))[seq_along(lw)]
    words <- data.frame(width = nchar(lw) * 4.5, height = 6, x = x, y = y, space = TRUE, text = lw)
    if (!nrow(cells)) return(words)
    rbind(words,
          data.frame(width = nchar(cells$text) * 4.5, height = 6, x = cells$right - nchar(cells$text) * 4.5,
                     y = y, space = TRUE, text = cells$text))
  }
  cell <- function(...) { t <- c(...); data.frame(text = t, right = c(337, 418, 492)[seq_along(t) + 3 - length(t)]) }
  w <- rbind(
    line(150, "Resultatopgørelse", data.frame(text = character(), right = numeric())),
    line(170, "Note", data.frame(text = c("2023", "2022"), right = c(418, 492))),
    line(190, "Bruttofortjeneste", cell("1", "98.105", "92.611")),
    line(200, "Personaleomkostninger", cell("2", "0", "0")),
    line(210, "Indtjeningsbidrag", cell("98.105", "92.611")),
    line(220, "Afskrivninger", cell("5,6", "-2.131", "-3.984")),
    line(230, "Resultat før skat", cell("95.974", "88.627")),
    line(240, "Skat af årets resultat", cell("7", "-486", "1.119")),
    line(250, "Årets resultat", cell("95.488", "89.746")))
  # A speck far out in the margin, read as a letter.
  w <- rbind(w, data.frame(width = 4.8, height = 10, x = 546, y = 239, space = TRUE, text = "R"))
  L <- .pdf_ocr_rows(list(w), 1)
  s <- .pdf_statement(L, "income")
  expect_true(s$ok)
  expect_equal(s$note[s$label == "Afskrivninger"], "5,6")
  expect_equal(unname(s$V[s$label == "Skat af årets resultat", ]), c(-486, 1119))
})

test_that("a note ties by a total with no name, by debt less what falls due, and by classes in two tables", {
  income <- list(
    c("Resultatopgørelse"), c("Note", "2023", "2022"),
    c("Nettoomsætning", "3.000.000", "2.800.000"),
    c("2. Personaleomkostninger", "-1.000.000", "-900.000"),
    c("Afskrivninger", "-500.000", "-500.000"),
    c("4. Andre driftsomkostninger", "0", "0"),
    c("Årets resultat", "1.500.000", "1.400.000"))
  assets <- list(
    c("Balance 31. december"), c("Aktiver", "2023", "2022"),
    c("3. Materielle anlægsaktiver", "4.000.000", "4.500.000"),
    c("Likvide beholdninger", "1.000.000", "400.000"),
    c("Aktiver i alt", "5.000.000", "4.900.000"))
  debt <- list(
    c("Balance 31. december"), c("Passiver", "2023", "2022"),
    c("Virksomhedskapital", "500.000", "500.000"),
    c("Overført resultat", "2.300.000", "2.000.000"),
    c("Egenkapital i alt", "2.800.000", "2.500.000"),
    c("5. Langfristet gæld", "1.800.000", "2.000.000"),
    c("Kortfristet gæld", "400.000", "400.000"),
    c("Gældsforpligtelser i alt", "2.200.000", "2.400.000"),
    c("Passiver i alt", "5.000.000", "4.900.000"))
  notes <- list(
    c("Noter"),
    c("2. Personaleomkostninger"), c("", "2023", "2022"),
    # Last year's wages are not printed; the total under the rule is.
    c("Lønninger", "950.000", ""),
    c("Pension", "50.000", "60.000"),
    c("", "1.000.000", "900.000"),
    c("3. Materielle anlægsaktiver"), c("", "Grunde", "Maskiner"),
    c("Kostpris ultimo", "3.000.000", "1.000.000"),
    c("Regnskabsmæssig værdi 31. december", "2.500.000", "800.000"),
    c("", "Inventar", "Leasing"),
    c("Kostpris ultimo", "600.000", "400.000"),
    c("Regnskabsmæssig værdi 31. december", "500.000", "200.000"),
    c("4. Andre driftsomkostninger"),
    c("Tab ved salg af truck", "0", "20.000"),
    c("5. Langfristet gæld"),
    c("", "31/12 2023", "Inden for 1 år", "Efter 5 år", "31/12 2022"),
    c("Realkreditinstitut", "2.200.000", "400.000", "1.000.000", "2.400.000"))
  a <- suppressWarnings(read_pdf_accounts(report(front, income, assets, debt, notes,
                                                 edges = c(300, 380, 460, 540))))
  n <- a$accounts[a$accounts$part == "note", ]
  for (k in c("2", "3", "5")) expect_true(any(n$reconciled[n$note == k]), label = paste("note", k))
  expect_true(a$checks$ok[a$checks$check == "notes add up"])
  # A line of nothing has nothing to tie.
  expect_false(isTRUE(grepl("driftsomkostninger", a$checks$detail[a$checks$check == "notes add up"])))
})

test_that("what falls due within a year is taken off, and a note on a part of a line is named so", {
  income <- list(
    c("Resultatopgørelse"), c("Note", "2023", "2022"),
    c("Nettoomsætning", "5.000.000", "4.000.000"),
    c("3. Administrationsomkostninger", "-2.000.000", "-1.800.000"),
    c("Årets resultat", "3.000.000", "2.200.000"))
  assets <- list(
    c("Balance 31. december"), c("Aktiver", "2023", "2022"),
    c("Tilgodehavender", "400.000", "500.000"),
    c("Likvide beholdninger", "3.000.000", "2.500.000"),
    c("Oms\u00e6tningsaktiver i alt", "3.400.000", "3.000.000"),
    c("Aktiver i alt", "3.400.000", "3.000.000"))
  debt <- list(
    c("Balance 31. december"), c("Passiver", "2023", "2022"),
    c("Virksomhedskapital", "500.000", "500.000"),
    c("Overf\u00f8rt resultat", "1.500.000", "500.000"),
    c("Egenkapital i alt", "2.000.000", "1.000.000"),
    c("6. Leasinggæld", "900.000", "1.500.000"),
    c("6. Kortfristet del af leasinggæld", "500.000", "500.000"),
    c("Gældsforpligtelser i alt", "1.400.000", "2.000.000"),
    c("Passiver i alt", "3.400.000", "3.000.000"))
  notes <- list(
    c("Noter"),
    c("3. Personaleomkostninger"), c("", "2023", "2022"),
    c("Lønninger", "1.000.000", "900.000"),
    c("Pension", "100.000", "100.000"),
    c("", "1.100.000", "1.000.000"),
    c("Administrationsomkostninger", "800.000", "700.000"),
    c("Produktionsomkostninger", "300.000", "300.000"),
    c("", "1.100.000", "1.000.000"),
    c("6. Leasinggæld"), c("", "2023", "2022"),
    c("Leasinggæld i alt", "1.400.000", "2.000.000"),
    c("Heraf forfalder inden for 1 år", "-500.000", "-500.000"),
    c("", "900.000", "1.500.000"))
  a <- suppressWarnings(read_pdf_accounts(report(front, income, assets, debt, notes)))
  n <- a$accounts[a$accounts$part == "note" & a$accounts$note == "6", ]
  expect_true(all(n$reconciled))
  expect_setequal(strsplit(unique(n$explains), "; ")[[1]],
                  c("Leasinggæld", "Kortfristet del af leasinggæld"))
  ch <- a$checks[a$checks$check == "notes add up", ]
  expect_true(ch$ok)
  expect_match(ch$detail, "a part of it: Administrationsomkostninger (note 3)", fixed = TRUE)
})

test_that("a note ties without a total, on this year alone, to a class that is gone, and to its group", {
  income <- list(
    c("Resultatopgørelse"), c("Note", "2023", "2022"),
    c("Nettoomsætning", "5.000.000", "4.000.000"),
    c("2. Andre eksterne omkostninger", "-1.000.000", "-900.000"),
    c("3. Finansielle omkostninger", "-175.000", "-212.000"),
    c("Resultat før skat", "3.825.000", "2.888.000"),
    c("4. Skat af årets resultat", "-825.000", "-688.000"),
    c("Årets resultat", "3.000.000", "2.200.000"))
  assets <- list(
    c("Balance 31. december"), c("Aktiver", "2023", "2022"),
    c("5. Kapitalandele", "0", "250.000"),
    c("Finansielle anlægsaktiver i alt", "0", "250.000"),
    c("Likvide beholdninger", "5.000.000", "2.750.000"),
    c("Aktiver i alt", "5.000.000", "3.000.000"))
  debt <- list(
    c("Balance 31. december"), c("Passiver", "2023", "2022"),
    c("6. Virksomhedskapital", "500.000", "500.000"),
    c("Overført resultat", "4.000.000", "2.000.000"),
    c("Egenkapital i alt", "4.500.000", "2.500.000"),
    c("Kortfristet gæld", "500.000", "500.000"),
    c("Passiver i alt", "5.000.000", "3.000.000"))
  notes <- list(
    c("Noter"),
    c("2. Honorar til revisor"), c("", "2023", "2022"),
    c("Lovpligtig revision", "40.000", "35.000"),
    c("Skatterådgivning", "10.000", "5.000"),
    c("", "50.000", "40.000"),
    c("3. Finansielle omkostninger"), c("", "2023", "2022"),
    c("Renter, tilknyttede virksomheder", "56.000", "0"),
    c("Andre finansielle omkostninger", "119.000", "212.000"),
    c("4. Skat af årets resultat"), c("", "2023", "2022"),
    c("Aktuel skat", "800.000", "700.000"),
    c("Ændring i udskudt skat", "25.000", "-20.000"),
    c("", "825.000", "680.000"),
    c("5. Kapitalandele"), c("", "2023", "2022"),
    c("Kostpris 1. januar", "250.000", "250.000"),
    c("Afgang ved spaltning", "-250.000", "0"),
    c("Regnskabsmæssig værdi 31. december", "0", "250.000"),
    c("6. Egenkapital"), c("", "2023", "2022"),
    c("Egenkapital 1. januar", "2.500.000", "1.300.000"),
    c("Udbytte", "-1.000.000", "-1.000.000"),
    c("Årets resultat", "3.000.000", "2.200.000"),
    c("Egenkapital 31. december", "4.500.000", "2.500.000"))
  a <- suppressWarnings(read_pdf_accounts(report(front, income, assets, debt, notes)))
  n <- a$accounts[a$accounts$part == "note", ]
  for (k in c("3", "5", "6")) expect_true(all(n$reconciled[n$note == k]), label = paste("note", k))
  # Last year's tax in the note is not the statement's: this year is reconciled.
  expect_true(all(n$reconciled[n$note == "4" & n$column == 1]))
  expect_false(any(n$reconciled[n$note == "4" & n$column == 2]))
  ch <- a$checks[a$checks$check == "notes add up", ]
  expect_true(ch$ok)
  expect_match(ch$detail, "a part of it: Andre eksterne omkostninger (note 2)", fixed = TRUE)
})

test_that("a line with two notes is what they have together", {
  income <- list(
    c("Resultatopgørelse"), c("Note", "2023", "2022"),
    c("Nettoomsætning", "5.000.000", "4.000.000"),
    c("4,5. Afskrivninger", "-300.000", "-240.000"),
    c("Årets resultat", "4.700.000", "3.760.000"))
  notes <- list(
    c("Noter"),
    c("4. Immaterielle anlægsaktiver"), c("", "Software"),
    c("Kostpris 1. januar", "500.000"),
    c("Kostpris 31. december", "500.000"),
    c("Af- og nedskrivninger 1. januar", "250.000"),
    c("Årets afskrivninger", "100.000"),
    c("Af- og nedskrivninger 31. december", "350.000"),
    c("Regnskabsmæssig værdi 31. december", "150.000"),
    c("5. Materielle anlægsaktiver"), c("", "Maskiner"),
    c("Kostpris 1. januar", "2.000.000"),
    c("Kostpris 31. december", "2.000.000"),
    c("Af- og nedskrivninger 1. januar", "800.000"),
    c("Årets afskrivninger", "200.000"),
    c("Af- og nedskrivninger 31. december", "1.000.000"),
    c("Regnskabsmæssig værdi 31. december", "1.000.000"))
  a <- suppressWarnings(read_pdf_accounts(report(front, income, notes)))
  n <- a$accounts[a$accounts$part == "note", ]
  expect_true(any(n$reconciled[n$note == "4"]))
  expect_true(any(n$reconciled[n$note == "5"]))
  expect_true(a$checks$ok[a$checks$check == "notes add up"])
  # Cost less depreciation is what the assets are worth: the notes add up.
  expect_true(a$checks$ok[a$checks$check == "notes add up in themselves"])
})

test_that("a note without a unit is checked in itself without an error", {
  n <- tibble::tibble(
    file = "a.pdf", page = 3L, heading = "Udskudt skat", note = "5", explains = "Udskudt skat",
    line = rep(1:4, each = 2), column = rep(1:2, 4),
    label = rep(c("Primo", "Årets ændring", "", "Regnskabsmæssig værdi"), each = 2),
    role = rep(c("line", "line", "sum", "line"), each = 2),
    value = c(100, 80, 20, 20, 120, 100, 120, 100), unit = NA_real_)
  expect_no_error(bad <- .pdf_note_totals(n))
  expect_length(bad, 0)
  n$value[7] <- 130
  expect_match(.pdf_note_totals(n), "note 5 Udskudt skat")
})

test_that("a line whose name runs over two, with its note in front, is no note heading", {
  # As on a balance sheet: "4  Modtagne forudbetalinger ... arbejder" over
  # "for fremmed regning  2.232.106  1.922.604".
  head <- "4 Modtagne forudbetalinger vedrørende igangværende arbejder"
  rest <- "for fremmed regning"
  L <- list(
    w = data.frame(line = 1:3, figure = c(FALSE, TRUE, FALSE), text = c(head, "2.232.106", "5 Pantsætninger")),
    line = 1:3, has = c(FALSE, TRUE, FALSE), words = c(head, rest, "5 Pantsætninger"),
    label = c(head, paste(sub("^4 ", "", head), rest), "5 Pantsætninger"),
    number = c("4", "4", "5"))
  h <- .pdf_note_heads(L, 16L)
  expect_false(4L %in% h$n)
  # A heading of its own stays one.
  expect_true(5L %in% h$n)
})

test_that("the taxonomy names a line the dictionary does not know, by the total it is under", {
  tx <- .pdf_taxonomy_names(cvrr_line)
  d <- data.frame(file = "a.pdf", page = 4L, part = "statement", statement = "liabilities",
                  note = NA, explains = NA, heading = NA, line = 1:4,
                  label = c("Leverandører af varer og tjenesteydelser", "Anden gæld",
                            "Kortfristede gældsforpligtelser i alt", "Passiver i alt"),
                  role = c("line", "line", "sum", "sum"))
  el <- .pdf_elements(d, e = NULL, tx = tx)
  expect_equal(el[3], "ShorttermLiabilitiesOtherThanProvisions")
  # "Anden gæld" is the short term part, under the short term debt.
  expect_match(el[2], "Shortterm")
  # Not in the notes, where its names were as often wrong as right.
  d$part <- "note"
  expect_true(all(is.na(.pdf_elements(d, e = NULL, tx = tx))))
})

# Internal accounts with the budget beside the year, and the quarters.
budget <- list(
  c("Resultatopgørelse"), c("", "Realiseret", "Budget", "Afvigelse", "Afv. %"),
  c("Nettoomsætning", "5.000.000", "4.800.000", "200.000", "4"),
  c("Vareforbrug", "-2.100.000", "-2.000.000", "-100.000", "5"),
  c("Andre eksterne omkostninger", "-900.000", "-950.000", "50.000", "-5"),
  c("Bruttofortjeneste", "2.000.000", "1.850.000", "150.000", "8"),
  c("Personaleomkostninger", "-1.400.000", "-1.350.000", "-50.000", "4"),
  c("Afskrivninger", "-200.000", "-200.000", "0", "0"),
  c("Årets resultat", "400.000", "300.000", "100.000", "33"))

test_that("a variance column is actual less budget, and its per cent the variance over the budget", {
  a <- read_pdf_accounts(report(front, budget, edges = c(300, 380, 460, 530)))
  cw <- a$checks[a$checks$check == "columns agree", ]
  expect_true(cw$ok)
  expect_match(cw$detail, "Afvigelse = Realiseret - Budget", fixed = TRUE)
  expect_match(cw$detail, "Afv. % = (Realiseret - Budget) / Budget in %", fixed = TRUE)
  expect_true(a$reports$verified)

  # A variance misprinted: the statement does not add up in that column, and
  # the line is named.
  off <- budget
  off[[7]][4] <- "-60.000"
  a <- suppressWarnings(read_pdf_accounts(report(front, off, edges = c(300, 380, 460, 530))))
  cw <- a$checks[a$checks$check == "columns agree", ]
  expect_false(cw$ok)
  expect_match(cw$detail, "Personaleomkostninger: -60.000 where the others give -50.000", fixed = TRUE)
  expect_match(a$reports$failed, "columns agree")
})

test_that("a total is the quarters beside it, and two years beside each other tie nothing", {
  q <- list(c("Resultatopgørelse"), c("", "1. kvt.", "2. kvt.", "3. kvt.", "4. kvt.", "I alt"),
    c("Nettoomsætning", "1.200.000", "1.300.000", "1.250.000", "1.250.000", "5.000.000"),
    c("Vareforbrug", "-500.000", "-550.000", "-525.000", "-525.000", "-2.100.000"),
    c("Bruttofortjeneste", "700.000", "750.000", "725.000", "725.000", "2.900.000"),
    c("Personaleomkostninger", "-350.000", "-350.000", "-350.000", "-350.000", "-1.400.000"),
    c("Årets resultat", "350.000", "400.000", "375.000", "375.000", "1.500.000"))
  a <- read_pdf_accounts(report(front, q, edges = c(260, 330, 400, 470, 540)))
  cw <- a$checks[a$checks$check == "columns agree", ]
  expect_true(cw$ok)
  expect_equal(cw$detail, "income: I alt = 1. kvt. + ... + 4. kvt.")

  a <- read_pdf_accounts(report(front, statement, specs, more))
  expect_true(is.na(a$checks$ok[a$checks$check == "columns agree"]))
})

test_that("a per cent column is reconciled by what it follows from, and not by adding up", {
  f <- report(front, budget, edges = c(300, 380, 460, 530))
  expect_no_warning(p <- read_pdf_income(f))
  expect_false(any(p$reconciled[p$column == 4]))
  expect_true(all(p$reconciled[p$column %in% 1:3]))
  a <- read_pdf_accounts(f)
  expect_true(all(a$accounts$reconciled))
  expect_equal(a$reports$income, "adds up")
})

test_that("a dash that recognition read as a digit is nothing where a tie across says so", {
  expect_true(0 %in% .pdf_misread(-9))
  expect_false(0 %in% .pdf_misread(-90))
  expect_true(3 %in% .pdf_misread(8))
  # A note in thousands with a column for each class and one for all: "-"
  # read as "-9" in a class that had nothing left.
  v <- rbind(c(82933, 2222, 3349, 12865, 101369), c(21709, 2212, 3349, 8270, 35540),
             c(61224, 10, -9, 4596, 65829), c(57783, 5, 0, 5927, 63715))
  d <- data.frame(id = 1L, file = "x.pdf", statement = "assets", part = "note", level = 1L, note = "6",
                  heading = "Materielle anl\u00e6gsaktiver", explains = "Materielle anl\u00e6gsaktiver",
                  line = rep(1:4, each = 5), column = rep(1:5, 4), page = 9L,
                  label = rep(c("Kostpris", "Afskrivninger", "Regnskabsm\u00e6ssig v\u00e6rdi primo",
                                "Regnskabsm\u00e6ssig v\u00e6rdi ultimo"), each = 5),
                  header = NA_character_, unit = 1000, value = as.vector(t(v)) * 1000,
                  reconciled = FALSE, corrected = FALSE, ocr = TRUE)
  m <- .pdf_columns_mend(d)
  expect_equal(m$value[m$line == 3 & m$column == 3], 0)
  expect_true(m$corrected[m$line == 3 & m$column == 3])
  expect_equal(sum(m$corrected), 1)
  expect_true(.pdf_columns_agree(m)$ok)
  # In a report that has its text, a figure is the report's own.
  d$ocr <- FALSE
  expect_identical(.pdf_columns_mend(d)$value, d$value)
  expect_false(.pdf_columns_agree(d)$ok)
})

test_that("a column is a period, a scenario or a part of the whole", {
  m <- .pdf_column_meaning(c("2023", "2022", "Budget 2023", "Afvigelse", "Afv. %", "Grunde og bygninger t.kr.",
                             "I alt", "Koncern 2023", "2. kvt.", "Marts", "Separat"),
                           .pdf_year(c("2023", "2022", "Budget 2023", "Afvigelse", "Afv. %", "Grunde og bygninger t.kr.",
                                       "I alt", "Koncern 2023", "2. kvt.", "Marts", "Separat")),
                           rep(as.Date("2023-01-01"), 11), rep(as.Date("2023-12-31"), 11))
  expect_equal(m$scenario, c("actual", "actual", "budget", "variance", "per cent", "actual", "actual",
                             "actual", "actual", "actual", "actual"))
  expect_equal(m$member, c(NA, NA, NA, NA, NA, "grunde og bygninger", NA, NA, NA, NA, "separat"))
  expect_equal(m$basis[8], "consolidated")
  expect_equal(m$period_end[1:3], as.Date(c("2023-12-31", "2022-12-31", "2023-12-31")))
  expect_equal(m$period_start[2], as.Date("2022-01-01"))
  expect_equal(c(m$period_start[9], m$period_end[9]), as.Date(c("2023-04-01", "2023-06-30")))
  expect_equal(c(m$period_start[10], m$period_end[10]), as.Date(c("2023-03-01", "2023-03-31")))
  # A year that ends in June: the year before ends in June too.
  y <- .pdf_column_meaning(c("2023/24", "2022/23"), c(2024L, 2023L),
                           rep(as.Date("2023-07-01"), 2), rep(as.Date("2024-06-30"), 2))
  expect_equal(y$period_end, as.Date(c("2024-06-30", "2023-06-30")))
  expect_equal(y$period_start, as.Date(c("2023-07-01", "2022-07-01")))
})

test_that("each fact is kept once, and standing in two places verifies it", {
  a <- suppressWarnings(read_pdf_accounts(report(front, statement, assets, liabilities, cashflow, specs, more, fixed)))
  l <- pdf_lines(a)
  expect_s3_class(l, "cvrr_pdf_lines")
  k <- paste(l$cvr, l$basis, l$scenario, l$period_start, l$period_end, l$statement, l$part,
             l$element, l$member, ifelse(is.na(l$element), l$label, ""))
  expect_false(anyDuplicated(k) > 0)
  expect_true(all(l$verified))
  # Revenue in the statement and as the total of its note: one fact, from the statement.
  r <- l[l$element %in% "Revenue" & l$period_end == as.Date("2023-12-31"), ]
  expect_equal(nrow(r), 1)
  expect_equal(r$part, "statement")
  expect_true(r$confirmed)
  expect_gte(r$sources, 2)
  # Cash at the start of 2023 is cash at the end of 2022, and a balance has no start.
  cash <- l[l$statement == "cash flow" & grepl("^Likvider", l$label), ]
  expect_true(all(is.na(cash$period_start)))
  expect_setequal(cash$period_end, as.Date(c("2021-12-31", "2022-12-31", "2023-12-31")))
  expect_true(cash$confirmed[cash$period_end == as.Date("2022-12-31")])
  expect_true(all(is.na(l$period_start[l$statement %in% c("assets", "liabilities")])))
})

test_that("the budget is a scenario of its own, and the panel is that of the filings", {
  a <- read_pdf_accounts(report(front, budget, edges = c(300, 380, 460, 530)))
  l <- pdf_lines(a)
  expect_setequal(unique(l$scenario), c("actual", "budget", "variance"))
  expect_false("per cent" %in% l$scenario)
  expect_true("per cent" %in% pdf_lines(a, scenario = "per cent")$scenario)
  p <- pdf_panel(a)
  expect_s3_class(p, "cvrr_panel")
  expect_equal(p$scenario, c("actual", "budget", "variance"))
  expect_equal(p$gross_profit, c(2000000, 1850000, 150000))
  # Costs are positive, as in the panel of the filings.
  expect_equal(p$staff_costs[1], 1400000)
  expect_true(all(setdiff(names(.panel_skeleton()), "file") %in% names(p)))
  expect_true(all(p$income_reconciled))
  expect_equal(p$source, rep("pdf", 3))
})

test_that("a debt under the long term debt is long term, though its name is short term's", {
  d <- data.frame(id = 1L, file = "x.pdf", page = 2L, part = "statement", statement = "liabilities",
                  note = NA_character_, explains = NA_character_, heading = NA_character_, column = 1L,
                  unit = 1, line = 1:7,
                  label = c("Egenkapital i alt", "G\u00e6ld til pengeinstitutter", "Anden g\u00e6ld",
                            "Langfristede g\u00e6ldsforpligtelser i alt", "G\u00e6ld til pengeinstitutter",
                            "Kortfristede g\u00e6ldsforpligtelser i alt", "Passiver i alt"),
                  role = c("line", "line", "line", "sum", "line", "sum", "sum"),
                  value = c(500, 300, 100, 400, 200, 200, 1100))
  el <- .pdf_elements(d)
  expect_equal(el[2], "LongtermDebtToBanks")
  expect_equal(el[5], "ShorttermDebtToBanks")
  expect_match(el[3], "Longterm")
  # Long term debt of one line with no total of its own is under no short term total.
  d2 <- d[-4, ]
  d2$line <- seq_len(nrow(d2))
  d2$role[2:3] <- "line"
  d2$label[2] <- "Langfristet g\u00e6ld til pengeinstitutter"
  u <- .pdf_under(d2)
  expect_false(identical(d2$label[u[3]], "Kortfristede g\u00e6ldsforpligtelser i alt"))
})

# A holding company: a loss in a subsidiary, and the computation of taxable
# income under the note on the tax, as internal accounts have it.
holding <- list(
  c("Resultatopgørelse"), c("Note", "2023", "2022"),
  c("Nettoomsætning", "5.000.000", "4.500.000"),
  c("Andre eksterne omkostninger", "-900.000", "-800.000"),
  c("Bruttofortjeneste", "4.100.000", "3.700.000"),
  c("Personaleomkostninger", "-3.500.000", "-3.300.000"),
  c("Resultat før finansielle poster", "600.000", "400.000"),
  c("Indtægter af kapitalandele i dattervirksomheder", "-200.000", "100.000"),
  c("Finansielle omkostninger", "-50.000", "-40.000"),
  c("Resultat før skat", "350.000", "460.000"),
  c("5 Skat af årets resultat", "-127.600", "-79.200"),
  c("Årets resultat", "222.400", "380.800"))
computation <- function(start = "350.000", taxable = "580.000") list(
  c("Opgørelse af skattepligtig indkomst"),
  c("Resultat før skat ifølge resultatopgørelsen", start, "460.000"),
  c("Permanente forskelle:"),
  c("Indtægter af kapitalandele i dattervirksomheder", "200.000", "-100.000"),
  c("Ikke fradragsberettigede omkostninger", "30.000", "0"),
  c("", "230.000", "-100.000"),
  c("Skattepligtig indkomst", taxable, "360.000"),
  c("Skat heraf 22 %", "127.600", "79.200"))
tax_note <- list(c("Noter"), c("", "2023", "2022"), c("5. Skat af årets resultat"),
                 c("Beregnet skat af skattepligtig indkomst", "127.600", "79.200"),
                 c("", "127.600", "79.200"))

test_that("the computation of taxable income is no part of the note on the tax", {
  a <- read_pdf_accounts(report(front, holding, c(tax_note, computation())))
  n <- a$accounts[a$accounts$part == "note" & a$accounts$column == 1, ]
  # The note is the tax computed, and the computation is not in it.
  expect_equal(n$value, c(-127600, -127600))
  expect_false(any(grepl("kapitalandele|fradrag|^Skattepligtig indkomst$", n$label)))
  expect_true(a$reports$verified)
  # It is read for itself, with the signs the tax law gives.
  x <- a$tax[a$tax$year == 2023, ]
  expect_equal(unique(x$kind), "computation")
  expect_equal(x$role, c("start", "line", "line", "sum", "end", "tax"))
  expect_equal(x$value, c(350000, 200000, 30000, 230000, 580000, 127600))
  expect_equal(x$section[x$role == "line"], c("Permanente forskelle", "Permanente forskelle"))
  expect_equal(x$rate, c(NA, NA, NA, NA, NA, 0.22))
  expect_true(all(a$tax$reconciled))
  ok <- function(check) a$checks$ok[a$checks$check == check]
  expect_true(ok("taxable income adds up"))
  expect_true(ok("tax at the rate"))
  # The subsidiary in the statement has its element, under the act's new name.
  s <- a$accounts[a$accounts$part == "statement" & grepl("kapitalandele", a$accounts$label), ]
  expect_equal(unique(s$element), "IncomeFromInvestmentsInGroupEnterprises")
})

test_that("a computation that begins elsewhere than the result before tax is named", {
  a <- read_pdf_accounts(report(front, holding, c(tax_note, computation("340.000", "570.000"))))
  ch <- a$checks[a$checks$check %in% c("taxable income adds up", "tax at the rate"), ]
  expect_equal(ch$ok, c(FALSE, FALSE))
  expect_match(ch$detail[1], "340.000 to begin with, 350.000 before tax", fixed = TRUE)
  # The tax pages are kept apart: neither counts against the statements.
  expect_true(a$reports$verified)
  expect_true(is.na(a$reports$failed))
})

test_that("a tax the computation names no rate for is at the Danish or the Greenlandic", {
  tax <- data.frame(kind = "computation", file = "f.pdf", page = 6L,
                    heading = "Opgørelse af skattepligtig indkomst", line = 1:3,
                    label = c("Resultat før skat", "Ikke fradragsberettigede omkostninger", "Skattepligtig indkomst"),
                    role = c("start", "line", "end"), column = 1L, header = "2023", year = 2023L,
                    value = c(950000, 50000, 1000000), rate = NA_real_, unit = 1, reconciled = TRUE)
  paid <- function(x) data.frame(
    id = 1L, part = c("statement", "statement", "note"), statement = "income",
    label = c("Resultat før skat", "Skat af årets resultat", "Aktuel skat"), role = "line",
    column = 1L, year = 2023L, value = c(950000, -x, -x), unit = 1, file = "f.pdf",
    page = c(3L, 3L, 5L), note = c(NA, "4", "4"), explains = c(NA, NA, "Skat af årets resultat"),
    line = c(5L, 6L, 2L))
  kr <- function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
  near <- function(x, ux, y, uy) abs(x - y) <= 1.01
  at_rate <- function(x) .pdf_tax_checks(tax, paid(x), near, kr)
  # Denmark; Greenland with all of it paid on account, some, and none.
  for (x in c(220000, 250000, 258000, 265000)) expect_true(at_rate(x)$ok[["tax at the rate"]])
  no <- at_rate(240000)
  expect_false(no$ok[["tax at the rate"]])
  expect_equal(no$detail[["tax at the rate"]], "1.000.000 of taxable income, and the tax is 240.000: 24 % of it")
  # Where it says its rate, that is the one.
  tax$heading <- "Opgørelse af skattepligtig indkomst (skat 22 %)"
  expect_false(at_rate(250000)$ok[["tax at the rate"]])
})

test_that("the depreciation for tax may be in a table for each pool", {
  tax <- rbind(
    data.frame(kind = "computation", heading = "Opgørelse af skattepligtig indkomst", line = 1:4,
               label = c("Resultat før skat", "Regnskabsmæssige afskrivninger",
                         "Skattemæssige afskrivninger", "Skattepligtig indkomst"),
               role = c("start", "line", "line", "end"), value = c(950000, 300000, -274000, 976000), rate = NA),
    data.frame(kind = "depreciation", heading = "Skattemæssige afskrivninger, driftsmidler", line = 1:3,
               label = c("Saldo primo", "Afskrivning 30 %", "Saldo ultimo"),
               role = c("start", "line", "end"), value = c(580000, -174000, 406000), rate = c(NA, 0.30, NA)),
    data.frame(kind = "depreciation", heading = "Skattemæssige afskrivninger, bygninger", line = 5:7,
               label = c("Anskaffelsessum", "Afskrivning 5 %", "Nedskreven værdi"),
               role = c("start", "line", "end"), value = c(2000000, -100000, 1900000), rate = c(NA, 0.05, NA)))
  tax <- cbind(tax, file = "f.pdf", page = c(6L, 6L, 6L, 6L, 7L, 7L, 7L, 8L, 8L, 8L), column = 1L,
               header = NA, year = NA_integer_, unit = 1, reconciled = TRUE)
  a <- data.frame(id = 1L, part = "statement", statement = "income", label = "Resultat før skat",
                  role = "line", column = 1L, year = NA_integer_, value = 950000, unit = 1, file = "f.pdf",
                  page = 3L, note = NA, explains = NA, line = 5L)
  kr <- function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
  near <- function(x, ux, y, uy) abs(x - y) <= 1.01
  expect_true(.pdf_tax_checks(tax, a, near, kr)$ok[["tax depreciation agrees"]])
  tax$value[3] <- -250000
  tc <- .pdf_tax_checks(tax, a, near, kr)
  expect_false(tc$ok[["tax depreciation agrees"]])
  expect_equal(tc$detail[["tax depreciation agrees"]],
               "274.000 of depreciation for tax is not in the computation of taxable income")
})

test_that("a report with no computation has nothing to check of it", {
  a <- read_pdf_accounts(report(front, statement, specs, more))
  expect_equal(nrow(a$tax), 0)
  expect_true(is.na(a$checks$ok[a$checks$check == "taxable income adds up"]))
})

# The tax pages an accountant puts behind internal accounts, made up but
# consistent to the krone: the computation of taxable income, the depreciation
# for tax, and the deferred tax with a column for the value in the accounts,
# the value for tax and the difference.
tx_income <- list(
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
  c("5 Skat af årets resultat", "-79.200", "-57.200"),
  c("Årets resultat", "270.800", "202.800"))
tx_assets <- list(
  c("Balance 31. december"), c("Aktiver", "2023", "2022"),
  c("Driftsmateriel", "800.000", "900.000"),
  c("4. Materielle anlægsaktiver", "800.000", "900.000"),
  c("Anlægsaktiver i alt", "800.000", "900.000"),
  c("Råvarer", "300.000", "250.000"),
  c("Varebeholdninger", "300.000", "250.000"),
  c("Tilgodehavender fra salg", "400.000", "350.000"),
  c("Likvide beholdninger", "343.000", "239.200"),
  c("Omsætningsaktiver i alt", "1.043.000", "839.200"),
  c("Aktiver i alt", "1.843.000", "1.739.200"))
tx_liabilities <- list(
  c("Balance 31. december"), c("Passiver", "2023", "2022"),
  c("Virksomhedskapital", "500.000", "500.000"),
  c("Overført resultat", "670.800", "400.000"),
  c("Egenkapital i alt", "1.170.800", "900.000"),
  c("6 Hensættelse til udskudt skat", "35.750", "33.000"),
  c("Hensatte forpligtelser i alt", "35.750", "33.000"),
  c("Bankgæld", "200.000", "400.000"),
  c("Leverandører", "400.000", "400.000"),
  c("7 Selskabsskat", "36.450", "6.200"),
  c("Gældsforpligtelser i alt", "636.450", "806.200"),
  c("Passiver i alt", "1.843.000", "1.739.200"))
tx_fixed <- list(
  c("Noter"), c("", "2023", "2022"),
  c("4. Materielle anlægsaktiver"),
  c("Kostpris primo", "1.500.000", "1.450.000"),
  c("Tilgang", "100.000", "50.000"),
  c("Kostpris ultimo", "1.600.000", "1.500.000"),
  c("Afskrivninger primo", "-600.000", "-400.000"),
  c("Årets afskrivninger", "-200.000", "-200.000"),
  c("Afskrivninger ultimo", "-800.000", "-600.000"),
  c("Regnskabsmæssig værdi 31. december", "800.000", "900.000"))
tx_deferred_note <- list(
  c("6. Hensættelse til udskudt skat"),
  c("Udskudt skat primo", "33.000", "22.000"),
  c("Årets regulering", "2.750", "11.000"),
  c("Udskudt skat ultimo", "35.750", "33.000"))
tx_notes <- c(tx_fixed, list(
  c("5. Skat af årets resultat"),
  c("Aktuel skat", "76.450", "46.200"),
  c("Regulering af udskudt skat", "2.750", "11.000"),
  c("", "79.200", "57.200")), tx_deferred_note)
tx_taxable <- list(
  c("Skattemæssige specifikationer"), c("", "2023", "2022"),
  c("Opgørelse af skattepligtig indkomst"),
  c("Resultat før skat", "350.000", "260.000"),
  c("Regnskabsmæssige afskrivninger", "200.000", "200.000"),
  c("Skattemæssige afskrivninger", "-212.500", "-250.000"),
  c("Ikke fradragsberettigede omkostninger", "10.000", "0"),
  c("Skattepligtig indkomst", "347.500", "210.000"),
  c("Skat heraf 22 %", "76.450", "46.200"))
tx_depreciation <- list(
  c("Skattemæssige afskrivninger"), c("", "2023", "2022"),
  c("Driftsmidler"),
  c("Saldo primo", "750.000", "950.000"),
  c("Tilgang", "100.000", "50.000"),
  c("Afskrivningsgrundlag", "850.000", "1.000.000"),
  c("Afskrivning 25 %", "-212.500", "-250.000"),
  c("Saldo ultimo", "637.500", "750.000"))
tx_deferred <- structure(list(
  c("Opgørelse af udskudt skat"),
  c("", "Regnskabsmæssig", "Skattemæssig", "Forskel"),
  c("", "værdi", "værdi", ""),
  c("Driftsmateriel", "800.000", "637.500", "162.500"),
  c("Varebeholdninger", "300.000", "300.000", "0"),
  c("Midlertidige forskelle i alt", "", "", "162.500"),
  c("Udskudt skat 22 %", "", "", "35.750")), edges = c(330, 430, 530))
tx_report <- function(..., env = parent.frame())
  do.call(report, c(list(front, tx_income, tx_assets, tx_liabilities, tx_notes), list(...), list(env = env)))

test_that("the tax pages are read as tables of their own, each of its kind, and held against the accounts", {
  a <- read_pdf_accounts(tx_report(tx_taxable, tx_depreciation, tx_deferred))
  expect_true(a$reports$verified)
  expect_equal(unique(a$tax$kind), c("computation", "depreciation", "deferred"))
  # None of their lines is a line of the accounts.
  expect_false(any(a$accounts$page >= 6))
  expect_equal(nrow(a$movements[a$movements$page >= 6, ]), 0)
  # A line at a rate of the one it is worked out from has the rate.
  r <- a$tax[!is.na(a$tax$rate) & a$tax$year %in% c(2023, NA), ]
  expect_equal(r$value, c(76450, -212500, 35750))
  expect_equal(r$rate, c(0.22, 0.25, 0.22))
  # The differences are told by the figures: the value in the accounts less the
  # value for tax.
  d <- a$tax[a$tax$kind == "deferred", ]
  expect_equal(d$role[d$column == 3], c("start", "line", "end", "tax"))
  expect_equal(d$value[d$column == 1], c(800000, 300000))
  ok <- stats::setNames(a$checks$ok, a$checks$check)
  for (k in c("taxable income adds up", "tax at the rate", "tax depreciation agrees", "depreciation in the computation agrees",
              "deferred tax as in the balance sheet", "change in deferred tax agrees"))
    expect_true(ok[[k]], label = k)
})

test_that("a note on the tax that begins with the computation is what comes after it", {
  notes <- c(tx_fixed, list(
    c("5. Skat af årets resultat"),
    c("Resultat før skat", "350.000", "260.000"),
    c("Regnskabsmæssige afskrivninger", "200.000", "200.000"),
    c("Skattemæssige afskrivninger", "-212.500", "-250.000"),
    c("Ikke fradragsberettigede omkostninger", "10.000", "0"),
    c("Skattepligtig indkomst", "347.500", "210.000"),
    c("Beregnet skat 22 %", "76.450", "46.200"),
    c("Regulering af udskudt skat", "2.750", "11.000"),
    c("Skat af årets resultat", "79.200", "57.200")), tx_deferred_note)
  a <- read_pdf_accounts(report(front, tx_income, tx_assets, tx_liabilities, notes))
  n <- a$accounts[a$accounts$part == "note" & a$accounts$note %in% "5" & a$accounts$column == 1, ]
  expect_equal(n$label, c("Beregnet skat 22 %", "Regulering af udskudt skat", "Skat af årets resultat"))
  expect_equal(n$value, c(-76450, -2750, -79200))
  expect_true(a$reports$verified)
  x <- a$tax[a$tax$year == 2023, ]
  expect_equal(x$role, c("start", "line", "line", "line", "end", "tax"))
  expect_equal(x$heading[1], "5. Skat af årets resultat")
  expect_true(a$checks$ok[a$checks$check == "taxable income adds up"])
})

test_that("a table that carries the income statement on to a tax result is no second report", {
  result <- list(
    c("Til brug for selvangivelsen"), c("", "2023", "2022"),
    c("Resultat før finansielle poster", "400.000", "300.000"),
    c("Regnskabsmæssige afskrivninger", "200.000", "200.000"),
    c("Skattemæssige afskrivninger", "-212.500", "-250.000"),
    c("Ikke fradragsberettigede omkostninger", "10.000", "0"),
    c("Renteudgifter", "-50.000", "-40.000"),
    c("Resultat", "347.500", "210.000"))
  # By its figures alone: it begins at a subtotal of the income statement, and
  # ends in an amount the statement does not have.
  a <- read_pdf_accounts(tx_report(result))
  expect_equal(nrow(a$reports), 1)
  s <- a$accounts[a$accounts$statement == "income" & a$accounts$part == "statement", ]
  expect_equal(unique(s$page), 2)
  expect_true(a$reports$verified)
  # Under a heading the tax law gives, it is a computation that begins at the
  # operating result.
  result[[1]] <- c("Skattemæssig resultatopgørelse")
  a <- read_pdf_accounts(tx_report(result))
  expect_equal(nrow(a$reports), 1)
  x <- a$tax[a$tax$year == 2023, ]
  expect_equal(x$label[x$role %in% c("start", "end")], c("Resultat før finansielle poster", "Resultat"))
  expect_true(a$checks$ok[a$checks$check == "taxable income adds up"])
})

test_that("the owner's tax is told by its lines, and is not held against the business", {
  owner <- list(
    c("Skatteberegning"), c("", "2023", "2022"),
    c("Personlig indkomst", "347.500", "210.000"),
    c("Arbejdsmarkedsbidrag 8 %", "-27.800", "-16.800"),
    c("Personlig indkomst efter AM-bidrag", "319.700", "193.200"),
    c("Kapitalindkomst", "-5.000", "-4.000"),
    c("Ligningsmæssige fradrag", "-20.000", "-20.000"),
    c("Skattepligtig indkomst", "294.700", "169.200"),
    c("Bundskat", "37.000", "21.000"),
    c("Kommuneskat", "73.000", "42.000"),
    c("Skat i alt", "110.000", "63.000"),
    c("Betalt foreløbig skat", "-100.000", "-60.000"),
    c("Restskat", "10.000", "3.000"))
  a <- read_pdf_accounts(tx_report(owner))
  expect_equal(unique(a$tax$kind), "personal")
  expect_true(is.na(a$checks$ok[a$checks$check == "taxable income adds up"]))
  expect_true(a$reports$verified)
  x <- a$tax[a$tax$year == 2023, ]
  expect_equal(x$rate[x$label == "Arbejdsmarkedsbidrag 8 %"], 0.08)
  expect_equal(x$role[x$label %in% c("Skattepligtig indkomst", "Bundskat", "Restskat")], c("end", "tax", "sum"))
})

test_that("depreciation for tax that the computation does not have is named, and does not count", {
  pools <- structure(list(
    c("Skattemæssige afskrivninger"),
    c("", "Driftsmidler", "Bygninger", "I alt"),
    c("Saldo primo", "750.000", "1.000.000", "1.750.000"),
    c("Tilgang", "100.000", "0", "100.000"),
    c("Afskrivningsgrundlag", "850.000", "1.000.000", "1.850.000"),
    c("Afskrivning (25 % / 4 %)", "-212.500", "-40.000", "-252.500"),
    c("Saldo ultimo", "637.500", "960.000", "1.597.500")), edges = c(330, 430, 530))
  a <- read_pdf_accounts(tx_report(tx_taxable, pools))
  d <- a$tax[a$tax$kind == "depreciation" & a$tax$label == "Afskrivning (25 % / 4 %)", ]
  expect_equal(d$rate, c(0.25, 0.04, NA))
  ch <- a$checks[a$checks$check == "tax depreciation agrees", ]
  expect_false(ch$ok)
  expect_match(ch$detail, "252.500 of depreciation for tax", fixed = TRUE)
  expect_true(a$reports$verified)
})

test_that("losses carried forward are read for themselves", {
  losses <- list(
    c("Fremførbart underskud"), c("", "2023", "2022"),
    c("Underskud primo", "500.000", "600.000"),
    c("Anvendt i året", "-347.500", "-100.000"),
    c("Underskud ultimo", "152.500", "500.000"))
  a <- read_pdf_accounts(tx_report(losses))
  x <- a$tax[a$tax$year == 2023, ]
  expect_equal(unique(x$kind), "losses")
  expect_equal(x$role, c("start", "line", "end"))
  expect_true(all(x$reconciled))
  expect_true(a$reports$verified)
})

test_that("a line of a note to the income statement is not named as what is owed", {
  a <- read_pdf_accounts(tx_report())
  expect_false(any(a$accounts$element[a$accounts$label == "Aktuel skat"] %in% "ShorttermTaxPayables"))
  s <- a$accounts[a$accounts$part == "statement" & a$accounts$label == "Selskabsskat", ]
  expect_equal(unique(s$element), "ShorttermTaxPayables")
  # A flow is no stock: but the cash flow has cash, and the distribution of the
  # result the dividend in the equity.
  expect_equal(.pdf_type_fits(c("ShorttermTaxPayables", "CurrentTaxExpense", "ProposedDividendRecognisedInEquity",
                                "CashAndCashEquivalents", "Revenue"),
                              c("note income", "note income", "note income", "statement cash flow",
                                "statement assets")),
               c(FALSE, TRUE, TRUE, TRUE, FALSE))
})

test_that("the change in deferred tax is the group's, where the parent's stands beside it", {
  a <- data.frame(id = 1L, part = rep(c("statement", "note"), each = 4),
                  statement = rep(c("liabilities", "income"), each = 4),
                  label = rep(c("Udskudt skat", "Årets regulering af udskudt skat"), each = 4),
                  role = "line", column = rep(1:4, 2), year = rep(c(2021L, 2020L), 4),
                  value = c(12009000, 10159000, 12009000, 10159000, -1850000, -2530000, -1850000, -2530000),
                  unit = 1, file = "f.pdf", page = rep(c(3L, 8L), each = 4), note = rep(c(NA, "5"), each = 4))
  kr <- function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
  near <- function(x, ux, y, uy) abs(x - y) <= 1.01
  expect_true(.pdf_tax_checks(NULL, a, near, kr)$ok[["change in deferred tax agrees"]])
  a$value[1] <- 12509000
  tc <- .pdf_tax_checks(NULL, a, near, kr)
  expect_false(tc$ok[["change in deferred tax agrees"]])
  expect_equal(tc$detail[["change in deferred tax agrees"]],
               "2.350.000 change in the balance sheet, 1.850.000 in the tax for the year")
})

test_that("the deferred tax of the year may be one line of how the provision moved", {
  # 5.831.602 to 8.949.471 in the balance sheet; 3.447.960 in the note on the
  # tax, and in the note on the provision with a new rate beside it.
  a <- data.frame(
    id = 1L, part = c("statement", "statement", rep("note", 6)),
    statement = c("liabilities", "liabilities", "income", rep("liabilities", 5)),
    note = c(NA, NA, "7", rep("11", 5)),
    explains = c(NA, NA, "Skat af årets resultat", rep("Udskudt skat", 5)),
    label = c("Udskudt skat", "Udskudt skat", "Ændring af udskudt skat", "Primo",
              "Indregnet i resultatopgørelsen", "Effekt af ændret skatteprocent", "Ultimo",
              "Materielle anlægsaktiver"),
    role = c("line", "line", "line", "line", "line", "line", "sum", "line"),
    line = c(4L, 4L, 3L, 1L, 2L, 3L, 4L, 6L), column = c(1L, 2L, rep(1L, 6)),
    year = c(2021L, 2020L, rep(2021L, 6)),
    value = c(8949471, 5831602, -3447960, 5831602, 3447960, -330091, 8949471, 3000000),
    unit = 1, file = "f.pdf", page = c(3L, 3L, 9L, rep(12L, 5)))
  kr <- function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
  near <- function(x, ux, y, uy) abs(x - y) <= 1.01
  agrees <- function(a) .pdf_tax_checks(NULL, a, near, kr)$ok[["change in deferred tax agrees"]]
  expect_true(agrees(a))
  # What the provision is made of, after its movement, is not part of it.
  a$value[3] <- -3000000
  expect_false(agrees(a))
  # Nor is a table that does not begin at last year's amount.
  a$value[3] <- -3447960
  a$value[4] <- 5000000
  expect_false(agrees(a))
})

test_that("a note is held to this year's column, and an earlier one is told", {
  n <- data.frame(file = "f.pdf", page = 5L, heading = "Andre eksterne omkostninger", note = "3",
                  explains = "Andre eksterne omkostninger", line = rep(1:3, 2), column = rep(1:2, each = 3),
                  year = rep(c(2023L, 2022L), each = 3),
                  label = rep(c("Lokaleomkostninger", "Administration", "I alt"), 2),
                  role = "line", value = c(100, 50, 150, 90, 40, 140), unit = 1)
  bad <- .pdf_note_totals(n)
  expect_length(bad, 0)
  expect_equal(attr(bad, "earlier"), "note 3 Andre eksterne omkostninger: I alt")
  n$value[3] <- 160
  expect_equal(as.vector(.pdf_note_totals(n)), "note 3 Andre eksterne omkostninger: I alt")
})

test_that("a total over parts with sums of their own is all of them, and the stock at the end is a line", {
  note <- function(label, value, heading = "Andre eksterne omkostninger")
    data.frame(file = "f.pdf", page = 5L, heading = heading, note = "3", explains = heading,
               line = seq_along(label), column = 1L, year = 2023L, label = label, role = "line",
               value = value, unit = 1)
  # Four groups, each with a sum with no name, and the costs in all.
  groups <- note(c("Annoncer", "Repræsentation", "", "Husleje", "El", "", "Kontor", "Telefon", "",
                   "Bil", "Forsikring", "", "Andre eksterne omkostninger i alt"),
                 1000 * c(100, 20, 120, 300, 50, 350, 30, 10, 40, 60, 15, 75, 585))
  expect_length(.pdf_note_totals(groups), 0)
  groups$value[13] <- 595000
  expect_equal(as.vector(.pdf_note_totals(groups)),
               "note 3 Andre eksterne omkostninger: Andre eksterne omkostninger i alt")
  expect_equal(attr(.pdf_note_totals(groups), "where")$line, 13L)
  # The stock at the end taken off the goods for sale, under a sum and not.
  for (n in list(note(c("Varelager primo", "Varekøb", "", "Varelager ultimo", "Vareforbrug i alt"),
                      c(100, 500, 600, -120, 480), "Vareforbrug"),
                 note(c("Varelager primo", "Varekøb", "Varelager ultimo", "Vareforbrug i alt"),
                      c(100, 500, 120, 480), "Vareforbrug")))
    expect_length(.pdf_note_totals(n), 0)
  # Also where the table found the goods used to be the sum they are.
  used <- note(c("Varelager primo", "Varekøb", "", "Varelager ultimo", "Vareforbrug i alt"),
               c(100, 500, 600, -120, 480), "Vareforbrug")
  used$role[c(3, 5)] <- "sum"
  expect_length(.pdf_note_totals(used), 0)
  # A cost at the end that is not what came before stays wrong, though what
  # the asset is worth is that cost less its depreciation.
  cost <- note(c("Kostpris 1. januar", "Tilgang", "Kostpris 31. december", "Af- og nedskrivninger 1. januar",
                 "Årets afskrivninger", "Af- og nedskrivninger 31. december", "Regnskabsmæssig værdi"),
               c(1000, 2000, 1200, 300, 50, 350, 850), "Grunde og bygninger")
  expect_equal(as.vector(.pdf_note_totals(cost)), "note 3 Grunde og bygninger: Kostpris 31. december")
})

test_that("a taxable income rounded down to a hundred kroner adds up, and the tax depreciation may be a difference", {
  b <- list(e = 3L, V = matrix(c(950000, 50050, 1000000)), r = list(sum = c(FALSE, FALSE, FALSE)))
  expect_true(.pdf_tax_rounded(b))
  b$V[3] <- 999000
  expect_false(.pdf_tax_rounded(b))
  b$V[3] <- 1000040
  expect_false(.pdf_tax_rounded(b))

  tax <- rbind(
    data.frame(kind = "computation", heading = "Opgørelse af skattepligtig indkomst", line = 1:3,
               label = c("Resultat før skat", "Forskel mellem regnskabsmæssige og skattemæssige afskrivninger",
                         "Skattepligtig indkomst"),
               role = c("start", "line", "end"), value = c(950000, -74000, 876000), rate = NA),
    data.frame(kind = "depreciation", heading = "Skattemæssige afskrivninger, driftsmidler", line = 1:3,
               label = c("Saldo primo", "Afskrivning 30 %", "Saldo ultimo"),
               role = c("start", "line", "end"), value = c(580000, -174000, 406000), rate = c(NA, 0.30, NA)),
    data.frame(kind = "depreciation", heading = "Skattemæssige afskrivninger, bygninger", line = 5:7,
               label = c("Anskaffelsessum", "Afskrivning 5 %", "Nedskreven værdi"),
               role = c("start", "line", "end"), value = c(2000000, -100000, 1900000), rate = c(NA, 0.05, NA)))
  tax <- cbind(tax, file = "f.pdf", page = c(6L, 6L, 6L, 7L, 7L, 7L, 8L, 8L, 8L), column = 1L,
               header = NA, year = NA_integer_, unit = 1, reconciled = TRUE)
  a <- data.frame(id = 1L, part = "statement", statement = "income",
                  label = c("Afskrivninger", "Resultat før skat"), role = "line", column = 1L,
                  year = NA_integer_, value = c(-200000, 950000), unit = 1, file = "f.pdf", page = 3L,
                  note = NA, explains = NA, line = 4:5)
  kr <- function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
  near <- function(x, ux, y, uy) abs(x - y) <= 1.01
  expect_true(.pdf_tax_checks(tax, a, near, kr)$ok[["tax depreciation agrees"]])
  a$value[1] <- -150000
  expect_false(.pdf_tax_checks(tax, a, near, kr)$ok[["tax depreciation agrees"]])
})

test_that("a heading over columns is read past a word or a column with no place", {
  w <- data.frame(line = c(1L, 1L), x = c(400, NA), right = c(430, 530), text = c("2023", "2022"),
                  figure = FALSE)
  expect_equal(.pdf_column_names(w, c(430, 530)), c("2023", NA))
  expect_equal(.pdf_column_names(w[1, ], c(430, NA)), c("2023", NA))
  expect_equal(.pdf_column_names(w[2, ], c(430, 530)), c(NA_character_, NA_character_))
})

test_that("a file that cannot be read for an error leaves itself out, and not the rest", {
  dir <- withr::local_tempdir()
  report(front, statement, specs, more, f = file.path(dir, "a.pdf"))
  report(front, statement, f = file.path(dir, "b.pdf"))
  t <- pdf_text(dir)
  # Pages that are no pages: reading them is an error.
  t$pages[[2]] <- list("no page")
  expect_warning(a <- pdf_verify(t), "could not be read for an error")
  expect_equal(nrow(a$reports), 1)
  expect_equal(basename(a$reports$file), "a.pdf")
  expect_true(a$reports$verified)
})

test_that("a numbered note leaves its own specifications available for deeper detail", {
  numbered <- statement
  numbered[[6]][1] <- "4. Andre eksterne omkostninger"
  numbered_more <- more
  numbered_more[[3]][1] <- "4. Andre eksterne omkostninger"
  a <- read_pdf_accounts(report(front, numbered, specs, numbered_more))
  n <- a$accounts[a$accounts$column == 1 & a$accounts$label == "Husleje", ]
  expect_equal(n$level, 2L)
  expect_equal(n$explains, "Lokaleomkostninger")
  expect_equal(n$value, -360000)
  ex <- pdf_extract(a, "income")
  expect_equal(ex$value[ex$label == "Husleje"], -360000)
  expect_equal(ex$depth[ex$label == "Husleje"], 2L)
  expect_false(any(ex$label == "Lokaleomkostninger"))
  expect_equal(sum(ex$value[ex$kind == "detail"]), 500000)
})
