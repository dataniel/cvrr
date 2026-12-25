# Three accounts with the same figures, set out three ways. Alfa has the staff
# costs in the statement and the wages in a note; Beta has the capacity costs in
# the statement, the staff costs in the note to them and the wages in the note
# to that; Gamma has the wages in the statement, with a total under them.
levels_accounts <- function() {
  head <- function(name, cvr) list(name, paste("CVR-nr.", cvr), "Internt regnskab 2024", "1. januar - 31. december 2024")
  years <- function(title) list(title, c("", "2024", "2023"), c("", "kr.", "kr."))
  income <- function(...) c(years("Resultatopgørelse 1. januar - 31. december"), list(...), list(
    c("Resultat før renter", "1.500.000", "1.000.000"), c("Renteindtægter, bank", "10.000", "0"),
    c("Renteudgifter, kreditorer", "-110.000", "-100.000"), c("Resultat før skat", "1.400.000", "900.000"),
    c("Skat af årets resultat", "-308.000", "-198.000"), c("Årets resultat", "1.092.000", "702.000")))
  assets <- c(years("Balance 31. december"), list(
    "Materielle anlægsaktiver", c("Rubinmine", "900.000", "1.000.000"), c("Anlægsaktiver", "900.000", "1.000.000"),
    "Varebeholdninger", c("Handelsvarer", "600.000", "500.000"), c("", "600.000", "500.000"),
    c("Tilgodehavender fra salg", "700.000", "600.000"), c("Diverse udlæg", "100.000", "50.000"),
    c("Tilgodehavender", "800.000", "650.000"), c("Bankindestående", "1.592.000", "350.000"),
    c("Omsætningsaktiver", "2.992.000", "1.500.000"), c("Aktiver", "3.892.000", "2.500.000")))
  debts <- c(years("Balance 31. december"), list(
    c("Virksomhedskapital", "500.000", "500.000"), c("Overført resultat", "2.092.000", "1.000.000"),
    c("Egenkapital", "2.592.000", "1.500.000"), c("Lån fra Holding Nord", "300.000", "300.000"),
    c("Leverandører af varer og tjenesteydelser", "500.000", "400.000"), c("Anden gæld", "500.000", "300.000"),
    c("Kortfristede gældsforpligtelser", "1.300.000", "1.000.000"), c("Gældsforpligtelser", "1.300.000", "1.000.000"),
    c("Passiver", "3.892.000", "2.500.000")))
  staff <- function(n) list(paste(n, "Personaleomkostninger"), c("", "2024", "2023"), c("Gager", "2.500.000", "2.500.000"),
                            c("Pensioner", "400.000", "400.000"), c("Kurser", "100.000", "100.000"), c("", "3.000.000", "3.000.000"))
  common <- list(c("Lokaler", "-500.000", "-500.000"), c("Autodrift", "-100.000", "-100.000"),
                 c("Administrationsomkostninger", "-600.000", "-500.000"))
  before <- c("Resultat før afskrivninger", "1.800.000", "1.300.000")
  wear <- c("Afskrivninger", "-300.000", "-300.000")

  alfa <- text_of(head("Alfa Montage A/S", "10150817"), do.call(income, c(
    list(c("Nettoomsætning", "10.000.000", "9.000.000"), c("Vareforbrug", "-3.500.000", "-3.200.000"),
         c("Fragt og told", "-500.000", "-400.000"), c("Dækningsbidrag", "6.000.000", "5.400.000"),
         c("Personaleomkostninger", "-3.000.000", "-3.000.000")), common,
    list(c("Kapacitetsomkostninger", "-4.200.000", "-4.100.000"), before, wear))),
    assets, debts, staff(1), file = "alfa.pdf")
  beta <- text_of(head("Beta Byg ApS", "20222670"), income(
    c("Bruttofortjeneste", "6.000.000", "5.400.000"), c("Kapacitetsomkostninger", "-4.200.000", "-4.100.000"), before, wear),
    assets, debts, c(
      list("1 Bruttofortjeneste", c("", "2024", "2023"), c("Nettoomsætning", "10.000.000", "9.000.000"),
           c("Fremmed arbejde", "-500.000", "-400.000"), c("Vareforbrug", "-3.500.000", "-3.200.000"),
           c("", "6.000.000", "5.400.000"), "", "2 Kapacitetsomkostninger", c("", "2024", "2023"),
           c("Personaleomkostninger", "3.000.000", "3.000.000"), c("Lokaler", "500.000", "500.000"),
           c("Autodrift", "100.000", "100.000"), c("Administrationsomkostninger", "600.000", "500.000"),
           c("", "4.200.000", "4.100.000"), ""), staff(3)), file = "beta.pdf")
  gamma <- text_of(head("Gamma Service ApS", "42763578"), do.call(income, c(
    list(c("Salg, indland", "8.000.000", "7.000.000"), c("Salg, udland", "2.000.000", "2.000.000"),
         c("Vareforbrug", "-4.000.000", "-3.600.000"), c("Dækningsbidrag", "6.000.000", "5.400.000"),
         c("Gager", "-2.500.000", "-2.500.000"), c("Pensioner", "-400.000", "-400.000"), c("Kurser", "-100.000", "-100.000"),
         c("Personaleomkostninger i alt", "-3.000.000", "-3.000.000")), common, list(before, wear))),
    assets, debts, file = "gamma.pdf")
  text <- alfa
  text$pages <- c(alfa$pages, beta$pages, gamma$pages)
  text$files <- rbind(alfa$files, beta$files, gamma$files)
  suppressWarnings(suppressMessages(pdf_verify(text)))
}
