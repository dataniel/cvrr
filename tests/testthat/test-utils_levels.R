test_that("the same line is at the same level however deep it is printed", {
  a <- levels_accounts()
  expect_true(all(a$reports$income == "adds up"))
  d <- as.data.frame(pdf_extract(a, "income"))
  d <- d[d$kind == "detail", ]
  staff <- d[d$level_2 %in% "Personaleomkostninger", ]

  # Printed at three depths, and at one level.
  expect_setequal(staff$depth, 0:2)
  expect_setequal(staff$level_1, "Driftsomkostninger")
  by <- split(staff$value, staff$name)
  expect_equal(unname(vapply(by, sum, 1)), rep(-3e6, 3))
  expect_equal(as.vector(tapply(staff$level_3, staff$name, paste, collapse = " ")), rep("Gager Pensioner Kurser", 3))

  # And so is the rest, though each names and nests its lines its own way.
  sums <- tapply(d$value, list(d$name, paste(d$level_1, d$level_2, sep = " | ")), sum)
  expect_false(anyNA(sums))
  expect_equal(unname(sums[, "Bruttofortjeneste | Nettoomsætning"]), rep(1e7, 3))
  expect_equal(unname(sums[, "Bruttofortjeneste | Vareforbrug"]), rep(-4e6, 3))
  expect_equal(unname(sums[, "Bruttofortjeneste | Andre eksterne omkostninger"]), rep(-1.2e6, 3))
  expect_equal(unname(sums[, "Driftsomkostninger | Af- og nedskrivninger"]), rep(-3e5, 3))
  expect_equal(unname(sums[, "Finansielle poster | Finansielle indtægter"]), rep(1e4, 3))
  expect_equal(unname(sums[, "Finansielle poster | Finansielle omkostninger"]), rep(-1.1e5, 3))
  expect_equal(unname(sums[, "Skat | Skat af årets resultat"]), rep(-308000, 3))

  # The details still come to the result.
  expect_equal(unname(rowSums(sums)), rep(1092000, 3))
})

test_that("it is said how a line was placed, and the least certain are counted", {
  a <- levels_accounts()
  d <- pdf_extract(a, "income")
  how <- function(label) unique(d$placed[d$label %in% label])
  expect_equal(how("Nettoomsætning"), "name")
  expect_setequal(how("Gager"), c("name", "total"))
  expect_equal(how("Autodrift"), "word")
  expect_equal(how("Salg, udland"), "place")
  st <- attr(d, "status")
  expect_equal(st$by_place[match(c("Alfa Montage A/S", "Beta Byg ApS", "Gamma Service ApS"), st$name)], c(1L, 0L, 2L))
  # Totals have no level: summed over a level, nothing counts twice.
  expect_true(all(is.na(d$level_1[d$kind == "total"])))
})

test_that("in the balance sheet a line goes by its name, its heading or its total", {
  a <- levels_accounts()
  b <- as.data.frame(pdf_extract(a, "balance"))
  b <- b[b$kind == "detail" & b$name == "Alfa Montage A/S", ]
  group <- stats::setNames(b$level_1, b$label)
  # No total of its own, and only the heading over it.
  expect_equal(group[["Rubinmine"]], "Materielle anlægsaktiver")
  expect_equal(group[["Handelsvarer"]], "Varebeholdninger")
  expect_equal(group[["Diverse udlæg"]], "Tilgodehavender")
  expect_equal(group[["Bankindestående"]], "Likvide beholdninger")
  # Right after the equity, and none of it.
  expect_equal(group[["Lån fra Holding Nord"]], "Kortfristede gældsforpligtelser")
  sums <- tapply(b$value, b$level_1, sum)
  expect_equal(sums[["Egenkapital"]], 2592000)
  expect_equal(sums[["Kortfristede gældsforpligtelser"]], 1300000)
})

test_that("you can say where a line belongs", {
  a <- levels_accounts()
  own <- pdf_extract(a, "income", place = c("Autodrift" = "Vareforbrug", "fragt og told" = "andre eksterne omkostninger"))
  car <- own[own$label == "Autodrift", ]
  expect_equal(unique(car$level_2), "Vareforbrug")
  expect_equal(unique(car$level_3), "Autodrift")
  expect_equal(unique(car$placed), "own")
  expect_equal(own$level_2[own$label == "Fragt og told"], "Andre eksterne omkostninger")

  expect_error(pdf_extract(a, "income", place = c("Autodrift" = "Biler")), "Biler")
  expect_error(pdf_extract(a, "income", place = c("Autodrift" = "Biler")), "Vareforbrug")
  expect_error(pdf_extract(a, "income", place = "Vareforbrug"), "named")
  expect_error(pdf_extract(a, "equity", place = c("Autodrift" = "Vareforbrug")), "place")
})

test_that("a statement by function keeps its functions, and by nature they are external expenses", {
  row <- function(label, element, value, cvr) data.frame(
    cvr = cvr, name = "A", period_end = as.Date("2024-12-31"), basis = "parent", scenario = "actual", kind = "detail",
    path = label, els = element, over = NA_character_, zone = "2", value = value)
  by_function <- rbind(row("Bruttofortjeneste", "GrossProfitLoss", 100, "1"),
                       row("Distributionsomkostninger", "DistributionCosts", -20, "1"),
                       row("Administrationsomkostninger", "AdministrativeExpenses", -30, "1"))
  expect_equal(.levels(by_function, "income")$level_2,
               c("Bruttofortjeneste", "Distributionsomkostninger", "Administrationsomkostninger"))
  by_nature <- rbind(row("Bruttofortjeneste", "GrossProfitLoss", 100, "2"),
                     row("Personaleomkostninger", "EmployeeBenefitsExpense", -20, "2"),
                     row("Administrationsomkostninger", "AdministrativeExpenses", -30, "2"))
  l <- .levels(by_nature, "income")
  expect_equal(l$level_2[3], "Andre eksterne omkostninger")
  expect_equal(l$level_3[3], "Administrationsomkostninger")
})

test_that("a word says which cost a line is, and its sign and place which it is not", {
  w <- function(name, value = -1, zone = "2") .level_by_word(name, value, zone)$line
  expect_equal(w("Gager, kontor"), "Personaleomkostninger")
  expect_equal(w("Lønsumsafgift"), "Personaleomkostninger")
  expect_equal(w("Staff canteen"), "Personaleomkostninger")
  expect_equal(w("Afskrivninger, driftsmidler"), "Af- og nedskrivninger")
  # Written down, but no wear and tear.
  expect_true(is.na(w("Nedskrivning på debitorer")))
  expect_equal(w("Nedskrivning af omsætningsaktiver"), "Nedskrivning af omsætningsaktiver")
  expect_equal(w("Nedskrivning af tilgodehavender hos tilknyttede virksomheder", 0, "3"), "Nedskrivning af finansielle aktiver")
  expect_equal(w("Fremmed arbejde"), "Vareforbrug")
  expect_equal(w("Renter, bank", 1, "3"), "Finansielle indtægter")
  expect_equal(w("Renter, bank", -1, "3"), "Finansielle omkostninger")
  expect_equal(w("Husleje"), "Andre eksterne omkostninger")
  # After the operating result it is no cost of the premises.
  expect_true(is.na(w("Husleje", -1, "3")))
  expect_equal(w("Resultat i tilknyttede virksomheder", 1, "3"), "Indtægter af kapitalandele")
  # Not tax, though it stands after it.
  expect_equal(w("Minoritetsinteressers andel af tilknyttede virksomheders resultat", -1, "4"), "Minoritetsinteresser")
  expect_equal(w("Arbejde for egen regning, opført under aktiver", 1, "1"), "Arbejde udført for egen regning")
  expect_true(is.na(w("Diverse")))
})

test_that("an income with no known name is revenue only where no line is", {
  row <- function(label, element, value, zone) data.frame(
    cvr = "1", name = "A", period_end = as.Date("2024-12-31"), basis = "parent", scenario = "actual", kind = "detail",
    path = label, els = element, over = NA_character_, zone = zone, value = value)
  tail <- rbind(row("Vareforbrug", "CostOfSales", -40, "1"), row("Personaleomkostninger", "EmployeeBenefitsExpense", -50, "2"))
  l <- .levels(rbind(row("Billetter", "", 100, "1"), row("Kiosk", "", 20, "1"), tail), "income")
  expect_equal(l$level_2[1:2], rep("Nettoomsætning", 2))
  expect_equal(l$placed[1:2], rep("place", 2))
  # A payment for a public task after the revenue: the filing of such a
  # report had it among the other operating income too.
  l <- .levels(rbind(row("Nettoomsætning", "Revenue", 100, "1"), row("Betaling for opgaver", "", 20, "1"), tail), "income")
  expect_equal(l$level_2[1:2], c("Nettoomsætning", "Andre driftsindtægter"))
})

test_that("the group of a balance sheet ends in its total", {
  s <- data.frame(statement = "liabilities",
                  label = c("Virksomhedskapital", "Reserve X", "Egenkapital", "Mellemregning", "Leverandører",
                            "Kortfristede gældsforpligtelser"),
                  element = c("ContributedCapital", NA, "Equity", NA, "ShorttermTradePayables",
                              "ShorttermLiabilitiesOtherThanProvisions"),
                  role = c("line", "line", "sum", "line", "line", "sum"), value = c(1, 2, 3, 4, 5, 9), under = NA)
  z <- .level_stand(s, "balance")$zone
  expect_equal(z[2], "Egenkapital")
  expect_equal(z[4], "Kortfristede gældsforpligtelser")
  # A heading says more than the neighbours do.
  s$under <- c(NA, NA, NA, "Langfristede gældsforpligtelser", "Kortfristede gældsforpligtelser", NA)
  expect_equal(.level_stand(s, "balance")$zone[4], "Langfristede gældsforpligtelser")
  # A total with a name of its own is known by the term in it.
  s$under <- NA
  s$label[6] <- "Kortfristet fremmedkapital i alt"
  s$element[5:6] <- NA
  expect_equal(.level_stand(s, "balance")$zone[4:5], rep("Kortfristede gældsforpligtelser", 2))
})

test_that("the operating cash flow has what is taken back apart from the working capital", {
  row <- function(label, element, value) data.frame(
    cvr = "1", name = "A", period_end = as.Date("2024-12-31"), basis = "parent", scenario = "actual", kind = "detail",
    path = label, els = element, over = "CashFlowsFromUsedInOperatingActivities", zone = NA_character_, value = value)
  d <- rbind(row("Årets resultat", "ProfitLoss", 10), row("Afskrivning på anlægstilskud", "", 2),
             row("Skat af årets resultat tilbageført", "", 3), row("Ændring i varelager", "DecreaseIncreaseInInventories", -1),
             row("Forskydning i kreditorer", "", 4), row("Betalt selskabsskat", "IncomeTaxesPaidRefundClassifiedAsOperatingActivities", -2))
  l <- .levels(d, "cash_flow")
  expect_equal(unique(l$level_1), "Driftsaktivitet")
  expect_equal(l$level_2, c("Årets resultat", "Reguleringer", "Reguleringer", "Ændring i driftskapital",
                            "Ændring i driftskapital", "Betalt selskabsskat"))
  expect_equal(l$placed[2:3], c("place", "word"))
  expect_equal(l$level_3[2], "Afskrivning på anlægstilskud")
})

test_that("a filing gives the same levels, and the two are put together at one", {
  f <- file.path(withr::local_tempdir(), "12345678.xml")
  write_filing(f, "12345678")
  f <- suppressWarnings(read_reports(f))
  x <- as.data.frame(xbrl_extract(f, "income", verified = FALSE))
  x <- x[x$kind == "detail", ]
  expect_equal(x$level_2[x$element == "EmployeeBenefitsExpense"], "Personaleomkostninger")
  expect_equal(x$level_1[x$element == "GrossProfitLoss"], "Bruttofortjeneste")

  g <- data.frame(level_1 = "Bruttofortjeneste", level_2 = "Andre eksterne omkostninger", level_3 = NA_character_,
                  placed = "word", label = c("Konsulenter", "Kurser"), stringsAsFactors = FALSE)
  staff <- x[x$element == "EmployeeBenefitsExpense", ]
  put <- .pdf_combine_levels(g, staff)
  expect_equal(put$level_1, rep("Driftsomkostninger", 2))
  expect_equal(put$level_2, rep("Personaleomkostninger", 2))
  expect_equal(put$level_3, c("Konsulenter", "Kurser"))
  # The gross profit filed is a whole group: the print says what is in it.
  gross <- x[x$element == "GrossProfitLoss", ]
  expect_equal(.pdf_combine_levels(g, gross)$level_2, rep("Andre eksterne omkostninger", 2))
  # What you placed stays.
  g$placed <- "own"
  expect_equal(.pdf_combine_levels(g, staff), g)
})

test_that("the panel has what a statement prints only the parts of", {
  a <- levels_accounts()
  p <- as.data.frame(suppressWarnings(pdf_panel(a, scenario = "actual")))
  p <- p[!p$comparative, ]
  p <- p[order(p$name), ]
  expect_equal(p$staff_costs, rep(3000000, 3))
  expect_equal(p$external_expenses, rep(1200000, 3))
  expect_equal(p$revenue, rep(10000000, 3))
  # Gamma sells at home and abroad and has no line for the two together.
  expect_match(p$derived[3], "revenue")
  expect_false(grepl("revenue", paste(p$derived[1])))
  # Not where the details do not come to the result: something is missing.
  i <- which(a$accounts$label == "Salg, udland" & a$accounts$year == 2024)
  a$accounts$value[i] <- 1000000
  p <- as.data.frame(suppressWarnings(pdf_panel(a, scenario = "actual")))
  expect_true(is.na(p$revenue[p$name == "Gamma Service ApS" & !p$comparative]))
})

test_that("a name in the user's own words goes to the term it is printed under", {
  row <- function(label, value, zone) data.frame(
    cvr = "1", name = "A", period_end = as.Date("2024-12-31"), basis = "parent", scenario = "actual", kind = "detail",
    path = label, els = "", over = NA_character_, zone = zone, value = value)
  d <- rbind(row("Mellemregning Nord", 5, "Kortfristede gældsforpligtelser"), row("Mellemregning Syd", 7, "Langfristede gældsforpligtelser"))
  l <- .levels(d, "balance", place = c("Mellemregning Nord" = "Gæld til associerede virksomheder",
                                       "Mellemregning Syd" = "Gæld til associerede virksomheder"))
  expect_equal(l$level_1, c("Kortfristede gældsforpligtelser", "Langfristede gældsforpligtelser"))
  expect_equal(l$level_2, rep("Gæld til associerede virksomheder", 2))
  expect_equal(l$placed, rep("own", 2))
})

test_that("a debt has one name whatever its term, as the group says that", {
  p <- .level_plan("balance")
  of <- function(e) p[match(e, p$element), c("group", "line")]
  tax <- of(c("ShorttermTaxPayables", "LongtermTaxPayables"))
  expect_equal(unique(tax$line), "Skyldig skat")
  expect_equal(tax$group, c("Kortfristede gældsforpligtelser", "Langfristede gældsforpligtelser"))
  # But what falls due of the long term debt is a line of its own.
  expect_true("Kortfristet del af langfristet gæld" %in% p$line)
  expect_false(any(grepl("^(kort|lang)frist", p$line[p$type == "line" & p$line != "Kortfristet del af langfristet gæld"], ignore.case = TRUE)))
})
