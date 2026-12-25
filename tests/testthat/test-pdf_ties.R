# The statements held against each other: a report as a table of figures,
# written by hand, so that each tie can be broken by itself.
accounts <- function() {
  row <- function(statement, label, now, before, part = "statement", element = NA_character_)
    data.frame(id = 1L, part = part, statement = statement, label = label, role = "line",
               column = c(1L, 2L), year = c(2023L, 2022L), value = c(now, before), unit = 1,
               file = "f.pdf", page = match(statement, c("income", "assets", "liabilities", "cash flow", "equity")),
               line = 1L, note = NA_character_, explains = NA_character_, element = element,
               stringsAsFactors = FALSE)
  a <- rbind(
    row("income", "Afskrivninger", -200000, -180000),
    row("income", "\u00c5rets resultat", 500000, 300000),
    row("assets", "Varebeholdninger", 400000, 300000),
    row("assets", "Aktiver i alt", 3000000, 2500000),
    row("liabilities", "Selskabskapital", 600000, 500000),
    row("liabilities", "Overkurs ved emission", 150000, 100000),
    row("liabilities", "Foresl\u00e5et udbytte for regnskabs\u00e5ret", 250000, 200000),
    row("liabilities", "Egenkapital i alt", 1800000, 1350000),
    row("liabilities", "Langfristede g\u00e6ldsforpligtelser i alt", 800000, 700000),
    row("cash flow", "Af- og nedskrivninger", 200000, 180000),
    row("cash flow", "\u00c6ndring i varebeholdninger", -100000, 50000),
    row("cash flow", "K\u00f8b af materielle anl\u00e6gsaktiver", -350000, -100000),
    row("cash flow", "Optagelse af g\u00e6ld til kreditinstitutter", 300000, 0),
    row("cash flow", "Afdrag p\u00e5 g\u00e6ld til kreditinstitutter", -200000, -100000),
    row("cash flow", "Kontant kapitalforh\u00f8jelse", 150000, 0),
    row("cash flow", "Betalt udbytte", -200000, -150000))
  a$line <- stats::ave(seq_len(nrow(a)), a$statement, a$column, FUN = seq_along)
  a$line[a$statement == "income" & a$label == "\u00c5rets resultat"] <- 99L
  a
}
move <- data.frame(id = 1L, category = "tangible", class = "PlantAndMachinery", heading = "Driftsmidler",
                   layer = "cost", item = c("opening", "additions", "closing"),
                   label = c("Kostpris primo", "Tilgang", "Kostpris ultimo"),
                   value = c(1000000, 350000, 1350000), unit = 1, reconciled = TRUE, page = 9L,
                   file = "f.pdf")
kr <- function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
ties <- function(a, m = move) .pdf_tie_checks(a, m, kr)

test_that("a report whose statements belong together passes every tie", {
  tc <- ties(accounts())
  expect_true(all(tc$ok), info = paste(names(tc$ok)[!tc$ok %in% TRUE], collapse = ", "))
  expect_true(all(is.na(tc$diff)))
  # The equity moved by the result, the dividend proposed last year, and the
  # capital raised.
  expect_match(tc$detail[["equity carried forward"]], "dividend")
})

test_that("cash spent on assets the note never received is named, with which way and how much", {
  a <- accounts()
  a$value[a$label == "K\u00f8b af materielle anl\u00e6gsaktiver" & a$column == 1] <- -550000
  tc <- ties(a)
  expect_false(tc$ok[["purchases as in the fixed asset note"]])
  expect_equal(tc$diff[["purchases as in the fixed asset note"]], 200000)
  expect_match(tc$detail[["purchases as in the fixed asset note"]], "550.000 bought", fixed = TRUE)
  expect_match(tc$detail[["purchases as in the fixed asset note"]], "more than the note received")
  # Less than the note, as with a lease, is the other way round.
  a$value[a$label == "K\u00f8b af materielle anl\u00e6gsaktiver" & a$column == 1] <- -150000
  expect_match(ties(a)$detail[["purchases as in the fixed asset note"]], "lease")
  # Within five per cent is the same.
  a$value[a$label == "K\u00f8b af materielle anl\u00e6gsaktiver" & a$column == 1] <- -340000
  expect_true(ties(a)$ok[["purchases as in the fixed asset note"]])
})

test_that("the group's purchases are held against the group's note, and not both notes together", {
  both <- rbind(cbind(move, basis = "consolidated"), cbind(move, basis = "parent"))
  both$value[both$basis == "parent" & both$item == "additions"] <- 90000
  both$page[both$basis == "parent"] <- 12L
  a <- accounts()
  what <- "purchases as in the fixed asset note"
  expect_true(ties(a, both)$ok[[what]])
  # On one page as well, where the page does not tell them apart.
  both$page <- 9L
  expect_true(ties(a, both)$ok[[what]])
  a$value[a$label == "K\u00f8b af materielle anl\u00e6gsaktiver" & a$column == 1] <- -440000
  expect_false(ties(a, both)$ok[[what]])
})

test_that("borrowing the balance sheet does not owe is told from a lease", {
  a <- accounts()
  a$value[a$label == "Optagelse af g\u00e6ld til kreditinstitutter" & a$column == 1] <- 700000
  tc <- ties(a)
  expect_false(tc$ok[["debt as in the balance sheet"]])
  expect_match(tc$detail[["debt as in the balance sheet"]], "borrowed more than owed")
  a <- accounts()
  a$value[a$label == "Langfristede g\u00e6ldsforpligtelser i alt" & a$column == 1] <- 1300000
  expect_match(ties(a)$detail[["debt as in the balance sheet"]], "owed more than borrowed")
})

test_that("inventories, capital, dividends and depreciation are each held against their line", {
  a <- accounts()
  a$value[a$label == "\u00c6ndring i varebeholdninger" & a$column == 1] <- -10000
  a$value[a$label == "Kontant kapitalforh\u00f8jelse" & a$column == 1] <- 400000
  a$value[a$label == "Betalt udbytte" & a$column == 1] <- -320000
  a$value[a$label == "Af- og nedskrivninger" & a$column == 1] <- 210000
  tc <- ties(a)
  for (k in c("inventories as in the balance sheet", "capital as in the balance sheet",
              "dividend as proposed", "depreciation in the cash flow agrees"))
    expect_false(tc$ok[[k]], label = k)
  expect_match(tc$detail[["dividend as proposed"]], "extraordinary")
})

test_that("equity that moved by more than the report accounts for is named with the amount", {
  a <- accounts()
  a$value[a$label == "Egenkapital i alt" & a$column == 1] <- 2400000
  tc <- ties(a)
  expect_false(tc$ok[["equity carried forward"]])
  expect_equal(tc$diff[["equity carried forward"]], 2400000 - 1350000 - 500000)
})

test_that("a tie with nothing to hold against is not asked", {
  a <- accounts()
  a <- a[a$statement != "cash flow", ]
  tc <- ties(a, move[0, ])
  expect_true(all(is.na(tc$ok[setdiff(names(tc$ok), "equity carried forward")])))
  # With no cash flow there is nothing to say what else moved the equity.
  expect_false(tc$ok[["equity carried forward"]])
  # A balance sheet of one year has no change.
  tc <- ties(accounts()[accounts()$column == 1, ])
  expect_true(all(is.na(tc$ok[c("inventories as in the balance sheet", "debt as in the balance sheet",
                                "dividend as proposed", "equity carried forward")])))
})

test_that("the currency and the unit are read off the words of a report", {
  expect_equal(.pdf_currency(list(c("Resultatopg\u00f8relse", "Note 2023 2022", "t.kr.")))$currency, "DKK")
  expect_equal(.pdf_currency(list(c("Income statement", "USD'000 2023 2022")))$currency, "USD")
  expect_equal(.pdf_currency(list(c("The annual report is presented in EUR.", "DKK 2023")))$currency, "EUR")
  expect_equal(.pdf_currency(list(c("Balance", "TDKK 2023 2022")))$unit, 1000)
  expect_equal(.pdf_currency(list(c("Balance", "Mio. kr. 2023 2022")))$unit, 1e6)
  expect_equal(.pdf_currency(list(c("Balance", "kr.")))$unit, 1)
  expect_true(is.na(.pdf_currency(list(c("Balance", "2023 2022")))$currency))
})

test_that("a currency said only in the text is found there, and millions in a sentence are no unit", {
  r <- .pdf_currency(list(c("Balance", "2023 2022", "Oms\u00e6tningen steg med 4.102 t.kr. i \u00e5ret")))
  expect_equal(r$currency, "DKK")
  expect_true(is.na(r$unit))
  r <- .pdf_currency(list(c("Balance", "kr. 2023 2022", "at andrage 200 mio. kr.")))
  expect_equal(r$unit, 1)
})

test_that("a thousand apart is named as a unit read wrong", {
  a <- accounts()
  m <- move
  m$value <- m$value / 1000
  tc <- ties(a, m)
  expect_false(tc$ok[["purchases as in the fixed asset note"]])
  expect_match(tc$detail[["purchases as in the fixed asset note"]], "a thousand apart")
})

test_that("a fixed asset note in thousands read as kroner is put right by the balance sheet", {
  a <- data.frame(id = 1L, part = "statement", statement = "assets",
                  label = c("Driftsmidler", "Aktiver i alt"), column = 1L, year = 2023L,
                  value = c(1350000, 3000000), unit = 1, stringsAsFactors = FALSE)
  m <- move
  m$layer[3] <- "carrying"
  m$value <- m$value / 1000
  out <- .pdf_movements_scale(m, a)
  expect_equal(out$value, move$value)
  expect_equal(unique(out$unit), 1000)
  # Where a carrying amount is in the balance sheet as it is, nothing is done.
  expect_equal(.pdf_movements_scale(m, transform(a, value = c(1350, 3000000)))$value, m$value)
})
