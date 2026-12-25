# A filing on disk, written against the packaged taxonomy.

REF <- paste0("http://archprod.service.eogs.dk/taxonomy/20231001/",
              "entryDanishGAAPBalanceSheetAccountFormIncomeStatementByNature",
              "IncludingManagementsReviewStatisticsAndTax20231001.xsd")

write_filing <- function(path, cvr, year = 2023, equity = 400, profit = 430,
                         approved = paste0(year + 1, "-05-01"), assets = 1000) {
  text <- function(el, v) sprintf('<gsd:%s contextRef="y">%s</gsd:%s>', el, v, el)
  num <- function(el, v, ctx) sprintf(
    '<fsa:%s contextRef="%s" unitRef="DKK" decimals="0">%s</fsa:%s>', el, ctx, v, el)
  writeLines(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<xbrli:xbrl xmlns:xbrli="http://www.xbrl.org/2003/instance"',
    ' xmlns:link="http://www.xbrl.org/2003/linkbase"',
    ' xmlns:xlink="http://www.w3.org/1999/xlink"',
    ' xmlns:iso4217="http://www.xbrl.org/2003/iso4217"',
    ' xmlns:gsd="http://xbrl.dcca.dk/gsd" xmlns:fsa="http://xbrl.dcca.dk/fsa">',
    sprintf('<link:schemaRef xlink:type="simple" xlink:href="%s"/>', REF),
    sprintf('<xbrli:context id="y"><xbrli:period><xbrli:startDate>%d-01-01</xbrli:startDate><xbrli:endDate>%d-12-31</xbrli:endDate></xbrli:period></xbrli:context>', year, year),
    sprintf('<xbrli:context id="i"><xbrli:period><xbrli:instant>%d-12-31</xbrli:instant></xbrli:period></xbrli:context>', year),
    '<xbrli:unit id="DKK"><xbrli:measure>iso4217:DKK</xbrli:measure></xbrli:unit>',
    text("IdentificationNumberCvrOfReportingEntity", cvr),
    text("NameOfReportingEntity", paste("Selskab", cvr)),
    text("ReportingPeriodStartDate", paste0(year, "-01-01")),
    text("ReportingPeriodEndDate", paste0(year, "-12-31")),
    text("DateOfGeneralMeeting", approved),
    num("GrossProfitLoss", 800, "y"),
    num("EmployeeBenefitsExpense", 300, "y"),
    num("ProfitLossFromOrdinaryOperatingActivities", 500, "y"),
    num("OtherFinanceExpenses", 20, "y"),
    num("ProfitLossFromOrdinaryActivitiesBeforeTax", 480, "y"),
    num("TaxExpense", 50, "y"),
    num("ProfitLoss", profit, "y"),
    num("Assets", assets, "i"), num("LiabilitiesAndEquity", 1000, "i"),
    num("Equity", equity, "i"), num("Provisions", 100, "i"),
    num("ShorttermLiabilitiesOtherThanProvisions", 900 - equity, "i"),
    "</xbrli:xbrl>"), path)
}

# More facts in a filing already written. `when` is "y" for the year and "i"
# for its last day, "o" for the last day of the year before.
add_facts <- function(path, ..., drop = character()) {
  s <- readLines(path)
  for (el in drop) s <- s[!grepl(paste0("<fsa:", el, " "), s, fixed = TRUE)]
  if (!any(grepl('context id="o"', s))) {
    year <- as.integer(sub(".*<xbrli:instant>(\\d{4}).*", "\\1", grep('context id="i"', s, value = TRUE)))
    s <- append(s, after = grep('context id="i"', s), sprintf(
      '<xbrli:context id="o"><xbrli:period><xbrli:instant>%d-12-31</xbrli:instant></xbrli:period></xbrli:context>',
      year - 1L))
  }
  f <- vapply(list(...), function(r) sprintf(
    '<fsa:%s contextRef="%s" unitRef="DKK" decimals="0">%s</fsa:%s>',
    r[[1]], r[[3]], format(r[[2]], scientific = FALSE), r[[1]]), "")
  writeLines(append(s, f, after = length(s) - 1L), path)
}

# Facts under a number of the filer's own -- a typed member -- which is how a
# filing tells its subsidiaries apart, or the cash flows it has named itself.
# Each is list(dimension, number, element, value, when); text gets no unit.
add_typed <- function(path, ...) {
  s <- readLines(path)
  period <- function(when) sub("^.*(<xbrli:period>.*</xbrli:period>).*$", "\\1",
                               grep(sprintf('context id="%s"', when), s, value = TRUE))
  new <- unlist(lapply(seq_along(list(...)), function(k) {
    r <- list(...)[[k]]
    unit <- if (is.numeric(r[[4]])) ' unitRef="DKK" decimals="0"' else ""
    c(sprintf('<xbrli:context id="t%d">%s<xbrli:scenario><xbrldi:typedMember dimension="fsa:%s"><fsa:own>%s</fsa:own></xbrldi:typedMember></xbrli:scenario></xbrli:context>',
              k, period(r[[5]]), r[[1]], r[[2]]),
      sprintf('<fsa:%s contextRef="t%d"%s>%s</fsa:%s>', r[[3]], k, unit,
              format(r[[4]], scientific = FALSE), r[[3]]))
  }))
  s <- sub("<xbrli:xbrl ", '<xbrli:xbrl xmlns:xbrldi="http://xbrl.org/2006/xbrldi" ', s, fixed = TRUE)
  writeLines(append(s, new, after = length(s) - 1L), path)
}
