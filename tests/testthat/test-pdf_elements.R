# What a printed line is called in the taxonomy (R/pdf_elements.R).

# Lines of one statement, as .pdf_elements() is given them. A total is marked
# by a "+" before its name.
lines_of <- function(label, value = 0, statement = "liabilities", under = NA, part = "statement") {
  sum <- startsWith(label, "+")
  value <- if (is.matrix(value)) value else matrix(value, length(label), 1)
  columns <- lapply(seq_len(ncol(value)), function(k) {
    data.frame(file = "a.pdf", page = 1L, part = part, statement = statement, note = NA_character_,
               explains = NA_character_, heading = NA_character_, line = seq_along(label), label = sub("^\\+", "", label),
               role = ifelse(sum, "sum", "line"), under = under, column = k, value = value[, k], unit = 1,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, columns)
}

test_that("a name is known by its stems where its endings are others", {
  same <- function(a, b) expect_equal(.pdf_label_stem(a), .pdf_label_stem(b))
  same("Varebeholdning", "Varebeholdninger")
  same("Kapitalandele i associeret virksomhed", "Kapitalandele i associerede virksomheder")
  same("\u00d8vrige tilgodehavender", "Andre tilgodehavender")
  same("Andre eksterne udgifter", "Andre eksterne omkostninger")
  same("Kapitalandele i datterselskaber", "Kapitalandele i tilknyttede virksomheder")
  same("Aktiver under opf\u00f8relse", "Aktiver under udf\u00f8relse")
  same("Pengestr\u00f8m fra driftsaktivitet", "Pengestr\u00f8mme fra driftsaktiviteter")
  expect_false(.pdf_label_stem("Immaterielle anl\u00e6gsaktiver") == .pdf_label_stem("Materielle anl\u00e6gsaktiver"))
})

test_that("a name with a letter wrong is the known name, and a name of whole words is not another's", {
  known <- c("omsaetningsaktiver", "salgafmaterielleanlaegsaktiver", "gaeldsforpligtelser", "regnskabsmaessigvaerdi")
  el <- c("CurrentAssets", "SaleOfTangible", "Liabilities", NA)
  near <- function(x, sure = FALSE) .pdf_near_names(x, known, el, rep(sure, length(x)))
  # As a scanned page gives them, and as one was printed.
  expect_equal(near(c("omseetningsaktiver", "gaeldforpligtelser")), c("omsaetningsaktiver", "gaeldsforpligtelser"))
  # A lost "ae" is one letter, not two.
  expect_equal(near("omsetningsaktiver"), "omsaetningsaktiver")
  # Two letters from the sale of the tangible ones, and another thing.
  expect_equal(near("salgafimmaterielleanlaegsaktiver", sure = TRUE), NA_character_)
  # A name known to say nothing may be the nearest, and is the answer.
  expect_equal(near("regnskabsmessigvaerdi"), "regnskabsmaessigvaerdi")
  # The first letters must be the same, and a short name is not guessed at.
  expect_equal(near(c("xmsaetningsaktiver", "skat")), c(NA_character_, NA_character_))
})

test_that("two names as near as each other are told apart only where they are one thing", {
  known <- c("andengaeldsbrev", "andengaeldsbrev", "andengaeldsbrek")
  expect_equal(.pdf_near_names("andengaeldsbret", known, c("LongtermOther", "LongtermOther", "ShorttermOther")),
               "andengaeldsbrev")
  expect_equal(.pdf_near_names("andengaeldsbret", known, c("LongtermOther", "LongtermOther", "Deposits")), NA_character_)
  expect_equal(.pdf_near_names("andengaeldsbret", known, c("LongtermOther", "LongtermOther", NA)), NA_character_)
})

test_that("words are looked up one by one, the short ones left out", {
  words <- c("salg", "immaterielle", "anl\u00e6gsaktiver")
  expect_equal(.pdf_all_words(c("Salg af immaterielle anl\u00e6gsaktiver", "Salg af immatrielle anl\u00e6gsaktiver", "I alt"), words),
               c(TRUE, FALSE, TRUE))
})

test_that("a name known to say nothing gets no element, and none like it either", {
  e <- data.frame(kind = c("note assets", "note assets", ""),
                  label = c("regnskabsmaessigvaerdiultimo", "regnskabsmaessigvaerdiultima", "bankgaeld"),
                  element = c(NA, "LandAndBuildings", "DebtToBanks"), stringsAsFactors = FALSE)
  d <- lines_of(c("Regnskabsm\u00e6ssig v\u00e6rdi ultimo", "Bankg\u00e6ld"), statement = "assets", part = "note")
  expect_equal(.pdf_elements(d, e = e, tx = NULL), c(NA, "DebtToBanks"))
})

test_that("what is sold is not another asset, one word from it", {
  d <- lines_of(c("K\u00f8b af immaterielle anl\u00e6gsaktiver", "K\u00f8b af materielle anl\u00e6gsaktiver",
                  "Salg af immaterielle anl\u00e6gsaktiver", "Salg af materielle anl\u00e6gsaktiver"), statement = "cash flow")
  el <- .pdf_elements(d)
  expect_match(el[1], "Intangible")
  expect_match(el[2], "PropertyPlantAndEquipment")
  expect_match(el[3], "Intangible")
  expect_match(el[4], "PropertyPlantAndEquipment")
})

test_that("a misspelled name is looked up as the right one, with its heading", {
  d <- lines_of(c("Anden geld", "+Langfristede g\u00e6ldsforpligtelser i alt", "Anden geld",
                  "+Kortfristede g\u00e6ldsforpligtelser i alt"), c(5, 5, 7, 7))
  right <- lines_of(c("Anden g\u00e6ld", "+Langfristede g\u00e6ldsforpligtelser i alt", "Anden g\u00e6ld",
                      "+Kortfristede g\u00e6ldsforpligtelser i alt"), c(5, 5, 7, 7))
  expect_equal(.pdf_elements(d), .pdf_elements(right))
  expect_false(anyNA(.pdf_elements(d)))
})

test_that("a loan paid off is under the long term debt all the same", {
  label <- c("G\u00e6ld til pengeinstitutter", "+Langfristede g\u00e6ldsforpligtelser i alt",
             "G\u00e6ld til pengeinstitutter", "Leverand\u00f8rer af varer og tjenesteydelser",
             "+Kortfristede g\u00e6ldsforpligtelser i alt", "+G\u00e6ldsforpligtelser i alt")
  # This year, and last year: the long term debt is nought now.
  value <- cbind(c(0, 0, 358, 309, 667, 667), c(397, 397, 0, 300, 300, 697))
  d <- lines_of(label, value)
  up <- .pdf_under(d)
  expect_equal(d$label[up[1:6]], label_of <- sub("^\\+", "", label)[c(2, 6, 5, 5, 6, NA)])
  # The same total whichever column a figure is in.
  expect_equal(d$label[up[7:12]], label_of)
  el <- .pdf_elements(d)
  expect_equal(el[c(1, 3)], c("LongtermDebtToBanks", "ShorttermDebtToBanks"))
  expect_equal(el[1:6], el[7:12])
})

test_that("a total that does not add up this year is added up in last year's column", {
  # This year a figure of the total is misprinted.
  d <- lines_of(c("Bygninger", "Inventar", "+Materielle anl\u00e6gsaktiver", "Goodwill", "+Anl\u00e6gsaktiver"),
                cbind(c(50, 20, 75, 10, 85), c(40, 20, 60, 5, 65)), statement = "assets")
  expect_equal(d$label[.pdf_under(d)[1:5]], c("Materielle anl\u00e6gsaktiver", "Materielle anl\u00e6gsaktiver", "Anl\u00e6gsaktiver",
                                              "Anl\u00e6gsaktiver", NA))
})

test_that("a piece of a known name is it, where all the names it is a piece of are one", {
  known <- c("fremstilledevareroghandelsvarer", "andreanlaegdriftsmaterieloginventar", "gaeldtilbanker", "gaeldtilbankerogandre")
  el <- c("ManufacturedGoods", "Fixtures", "LongtermDebtToBanks", "OtherDebt")
  expect_equal(.pdf_part_of_names(c("handelsvarer", "driftsmaterieloginventar", "gaeldtilbanker", "varer"), known, el),
               c("ManufacturedGoods", "Fixtures", NA, NA))
})

test_that("the total of the liabilities is not that of the assets", {
  a <- lines_of(c("+Aktiver i alt"), 100, statement = "assets")
  l <- lines_of(c("+Passiver i alt"), 100, statement = "liabilities")
  expect_equal(.pdf_elements(a), "Assets")
  expect_equal(.pdf_elements(l), "LiabilitiesAndEquity")
  # The same word in English for both sides is told by the statement.
  expect_equal(.pdf_elements(lines_of("+Total equity and liabilities", 100)), "LiabilitiesAndEquity")
  expect_equal(.pdf_elements(lines_of("+Total assets", 100, statement = "assets")), "Assets")
})

test_that("a name broken in two is one name", {
  d <- lines_of(c("G\u00e6ld t il pengeinstitut ter", "+Kortfristede g\u00e6ldsforpligtelser i alt"), 5)
  expect_equal(.pdf_elements(d)[1], "ShorttermDebtToBanks")
})
