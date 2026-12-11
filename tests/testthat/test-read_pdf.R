# Printed notes, drawn here so that nobody's report is needed. Words are placed
# one by one, as a typesetter does: figures by their right edge.
skip_if_not_installed("pdftools")

page <- function(lines, edges, top = 740, size = 9) {
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  graphics::plot.window(c(0, 595), c(0, 842), xaxs = "i", yaxs = "i")
  y <- top
  for (l in lines) {
    if (nzchar(l[1])) graphics::text(60, y, l[1], adj = c(0, 0), cex = size / 12)
    for (k in seq_along(l)[-1]) if (nzchar(l[k]))
      graphics::text(edges[k - 1], y, l[k], adj = c(1, 0), cex = size / 12)
    y <- y - 16
  }
}
report <- function(..., edges = c(330, 430, 530), env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  f <- file.path(dir, "12345678_2023-12-31.pdf")
  grDevices::pdf(f, width = 595 / 72, height = 842 / 72)
  for (p in list(...)) page(p, edges)
  grDevices::dev.off()
  f
}
get <- function(m, class, layer, item)
  m$value[m$class %in% class & m$layer == layer & m$item == item]

note <- list(
  c("3. Materielle aktiver", "Bygninger", "Skibe", "Inventar"),
  c("", "kr.", "kr.", "kr."),
  c("Kostpris 1. januar 2023", "500.000", "5.482.227", "896.437"),
  c("Tilgang", "0", "100.000", "0"),
  c("Afgang", "0", "-82.227", "0"),
  c("Kostpris 31. december 2023", "500.000", "5.500.000", "896.437"),
  c("Af- og nedskrivninger 1. januar 2023", "170.208", "4.829.655", "794.821"),
  c("Tilbagef\u00f8rsel ved afgang", "0", "-29.655", "0"),
  c("\u00c5rets afskrivninger", "32.500", "11.902", "28.200"),
  c("Af- og nedskrivninger 31. december 2023", "202.708", "4.811.902", "823.021"),
  c("Regnskabsm\u00e6ssig v\u00e6rdi 31. december 2023", "297.292", "688.098", "73.416"))

test_that("the note is read by class, and the sums vouch for it", {
  m <- read_pdf_movements(report(note))
  expect_setequal(m$class, c("LandAndBuildings", "Ships", "FixturesFittingsToolsAndEquipment"))
  expect_true(all(m$reconciled))
  expect_equal(get(m, "Ships", "cost", "additions"), 100000)
  expect_equal(get(m, "Ships", "cost", "disposals"), -82227)
  expect_equal(get(m, "Ships", "depreciation", "reversals"), -29655)
  expect_equal(get(m, "Ships", "depreciation", "charge"), 11902)
  expect_equal(get(m, "Ships", "carrying", "closing"), 688098)
  expect_equal(unique(m$cvr), "12345678")
  expect_equal(unique(m$period_end), as.Date("2023-12-31"))
})

test_that("a figure that breaks a sum takes its class out, and only that", {
  wrong <- note
  wrong[[9]][3] <- "11.092"
  f <- report(wrong)
  expect_warning(m <- read_pdf_movements(f), "sums do not hold.*12345678")
  expect_false("Ships" %in% m$class)
  expect_true("LandAndBuildings" %in% m$class)
  all <- read_pdf_movements(f, reconciled_only = FALSE)
  expect_false(any(all$reconciled[all$class %in% "Ships"]))
  expect_equal(get(all, "Ships", "depreciation", "charge"), 11092)
})

test_that("thousands, parentheses, a total and a purchase with no opening", {
  m <- read_pdf_movements(report(list(
    c("4. Materielle aktiver", "Trawler", "Under udf\u00f8relse", "I alt"),
    c("", "t.kr.", "t.kr.", "t.kr."),
    c("Kostpris primo", "900", "50", "950"),
    c("Overf\u00f8rt", "50", "(50)", "0"),
    c("Kostpris ultimo", "950", "0", "950"),
    c("Af- og nedskrivninger primo", "(100)", "0", "(100)"),
    c("\u00c5rets afskrivninger", "(45)", "0", "(45)"),
    c("Af- og nedskrivninger ultimo", "(145)", "0", "(145)"),
    c("Regnskabsm\u00e6ssig v\u00e6rdi ultimo", "805", "0", "805"))))
  expect_setequal(m$class, c("Ships", "PropertyPlantAndEquipmentInProgressAndPrepaymentsForPropertyPlantAndEquipment"))
  expect_equal(get(m, "Ships", "depreciation", "charge"), 45000)
  expect_equal(get(m, "PropertyPlantAndEquipmentInProgressAndPrepaymentsForPropertyPlantAndEquipment", "cost", "transfers"), -50000)
  expect_equal(unique(m$unit), 1000)

  m <- read_pdf_movements(report(list(
    c("5. Goodwill", "", "kr."),
    c("Tilgang", "", "40.000"),
    c("Kostpris 31. december 2023", "", "40.000"),
    c("\u00c5rets afskrivninger", "", "10.000"),
    c("Af- og nedskrivninger 31. december 2023", "", "10.000"),
    c("Regnskabsm\u00e6ssig v\u00e6rdi 31. december 2023", "", "30.000"))))
  expect_equal(get(m, "Goodwill", "cost", "additions"), 40000)
  expect_equal(unique(m$category), "intangible")
  expect_true(all(m$reconciled))
})

test_that("a note per class with last year beside it gives this year", {
  m <- read_pdf_movements(report(list(
    c("", "31/12 2023", "31/12 2022"),
    c("5. Produktionsanl\u00e6g og maskiner"),
    c("Kostpris 1. januar 2023", "14.787.979", "14.147.104"),
    c("Tilgang i \u00e5rets l\u00f8b", "48.000", "640.875"),
    c("Kostpris 31. december 2023", "14.835.979", "14.787.979"),
    c("Af- og nedskrivninger 1. januar 2023", "-11.324.426", "-10.464.145"),
    c("\u00c5rets afskrivninger", "-780.669", "-860.281"),
    c("Af- og nedskrivninger 31. december 2023", "-12.105.095", "-11.324.426"),
    c("Regnskabsm\u00e6ssig v\u00e6rdi 31. december 2023", "2.730.884", "3.463.553"))))
  expect_equal(unique(m$class), "PlantAndMachinery")
  expect_equal(get(m, "PlantAndMachinery", "depreciation", "charge"), 780669)
  expect_equal(get(m, "PlantAndMachinery", "cost", "additions"), 48000)
})

english <- list(
  c("Notes to the financial statements of the company"),
  c("7 Tangible assets", "Vessels", "Fixtures"),
  c("Cost at 1 January", "1,372,737", "208,940"),
  c("Additions for the year", "100,000", "0"),
  c("Disposals for the year", "-330,737", "-208,940"),
  c("Cost at 31 December", "1,142,000", "0"),
  c("Impairment losses and depreciation at 1 January", "309,025", "198,340"),
  c("Depreciation for the year", "18,132", "10,600"),
  c("Reversal of depreciation of sold assets", "-313,858", "-208,940"),
  c("Impairment losses and depreciation at 31 December", "13,299", "0"),
  c("Carrying amount at 31 December", "1,128,701", "0"))

test_that("a report in English is read, commas and all", {
  m <- read_pdf_movements(report(english, edges = c(430, 530)))
  expect_setequal(m$class, c("Ships", "FixturesFittingsToolsAndEquipment"))
  expect_equal(get(m, "Ships", "cost", "additions"), 100000)
  expect_equal(get(m, "Ships", "cost", "disposals"), -330737)
  expect_equal(get(m, "Ships", "depreciation", "reversals"), -313858)
  expect_equal(get(m, "Ships", "depreciation", "charge"), 18132)
  expect_equal(get(m, "Ships", "carrying", "closing"), 1128701)
})

test_that("a translation under each line is not taken for the next line", {
  m <- read_pdf_movements(report(list(
    c("3. Skibe", "", "kr."),
    c("Kostpris 1. januar 2023", "", "750.000"), c("Cost at 1 January 2023"),
    c("Kostpris 31. december 2023", "", "750.000"), c("Cost at 31 December 2023"),
    c("Af- og nedskrivninger 1. januar 2023", "", "178.571"),
    c("Depreciation and impairment losses at 1 January 2023"),
    c("\u00c5rets afskrivninger", "", "107.143"), c("Depreciation for the year"),
    c("Af- og nedskrivninger 31. december 2023", "", "285.714"),
    c("Depreciation and impairment losses at 31 December 2023"),
    c("Regnskabsm\u00e6ssig v\u00e6rdi 31. december 2023", "", "464.286"),
    c("Carrying amount at 31 December 2023"))))
  expect_equal(get(m, "Ships", "depreciation", "opening"), 178571)
  expect_equal(get(m, "Ships", "depreciation", "charge"), 107143)
})

test_that("fixed assets without a readable note are named, their absence is not", {
  owns <- list(c("Balance", "2023", "2022"),
               c("Materielle anl\u00e6gsaktiver", "1.200.000", "900.000"),
               c("Aktiver i alt", "2.000.000", "1.800.000"),
               c("Dette regnskab har en note, der er skrevet som tekst og ikke som tabel"))
  expect_warning(m <- read_pdf_movements(report(owns)), "no note that could be read.*12345678")
  expect_equal(nrow(m), 0)
  none <- owns
  none[[2]] <- c("Materielle anl\u00e6gsaktiver", "0", "900.000")
  expect_no_warning(read_pdf_movements(report(none)))
})

test_that("shares have a note of the same shape and are not fixed assets here", {
  m <- read_pdf_movements(report(list(
    c("6. Finansielle aktiver", "", "Kapitalandele"),
    c("Kostpris 1. januar 2023", "", "200.000"),
    c("Kostpris 31. december 2023", "", "200.000"),
    c("Regnskabsm\u00e6ssig v\u00e6rdi 31. december 2023", "", "200.000"))))
  expect_equal(nrow(m), 0)
  expect_true("value" %in% names(m))
})

test_that("any table comes out line by line", {
  t <- read_pdf_tables(report(note, list(
    c("2. Personale", "2023", "2022"),
    c("L\u00f8n og gager", "1.200.500", "(900.000)"),
    c("Pensioner", "80.250", "-"))))
  z <- t[t$page == 2, ]
  expect_equal(z$value[z$label == "L\u00f8n og gager"], c(1200500, -900000))
  expect_equal(z$value[z$label == "Pensioner"], c(80250, 0))
  expect_equal(z$column[z$label == "Pensioner"], 1:2)
  expect_match(t$header[t$page == 1 & t$column == 2][1], "Skibe")
  expect_match(t$label[t$value == 688098], "v\u00e6rdi 31. december 2023")
})

test_that("a scan is named, and what is not there is said", {
  dir <- withr::local_tempdir()
  grDevices::pdf(file.path(dir, "scan.pdf"))
  graphics::plot.new()
  grDevices::dev.off()
  expect_warning(r <- read_pdf_tables(dir), "scanned")
  expect_equal(nrow(r), 0)
  expect_error(read_pdf_tables("nowhere.pdf"), "not found")
  expect_error(read_pdf_movements(withr::local_tempdir()), "no PDF files")
  expect_error(read_pdf_tables(1), "must be PDF files")
})
