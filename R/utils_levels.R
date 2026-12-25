# The same levels for every report
#
# A report sets its statements out its own way. One has the staff costs in the
# statement and the wages in a note; the next has the capacity costs in the
# statement, the staff costs in the note to them and the wages in the note to
# that; a third has the wages in the statement itself. How deep a figure stands
# says how the report was printed and not what the figure is, so figures at one
# depth can neither be compared nor added across reports.
#
# Here each figure gets its place in one plan, the same for all: the group of
# the statement (`level_1`), the line of the Danish Financial Statements Act
# (`level_2`), and what is told under it (`level_3` and on). Staff costs are at
# level 2 wherever they were printed, and wages at level 3.
#
# The plan is the act's own schedule: the income statement by nature, with the
# lines by function for the reports that use them, and for the balance sheet
# and the cash flow the tree of the XBRL taxonomy. The first group of the
# income statement ends where the act lets a small company begin, at the gross
# profit, so that `level_1` can be compared for all of them. That is section 32
# of the act: lines 1 to 5 of schedule 3 (by nature), or lines 1 to 3 and 6 of
# schedule 4 (by function), and line 6 there is other operating income
# (Consolidation Act no. 1057 of 23 September 2024, annex 2).
#
# A figure is placed by the first name on its way down that is a line of the
# plan. In public reports that is nearly all of them; internal accounts have
# lines of their own, as "Autodrift", and no line may need a name known
# beforehand. Such a line goes by the total it is under, where that has a name;
# in the income statement by a word in it that says what kind of cost it is,
# as "Gager, kontor" is staff; and else by where it stands, between the results
# of the statement, and by its sign. `placed` says which it was, so that what
# was not placed by name can be looked at.

.level <- function(group, line, whole, part = NULL) {
  data.frame(element = c(whole, part), group = group, line = line,
             whole = rep(c(TRUE, FALSE), c(length(whole), length(part))), stringsAsFactors = FALSE)
}

.LEVEL_GROSS <- "Bruttofortjeneste"
.LEVEL_OPERATING <- "Driftsomkostninger"
.LEVEL_FINANCIAL <- "Finansielle poster"
.LEVEL_TAX <- "Skat"
.LEVEL_SALES <- "Nettooms\u00e6tning"
.LEVEL_GOODS <- "Vareforbrug"
.LEVEL_EXTERNAL <- "Andre eksterne omkostninger"
.LEVEL_OTHER_INCOME <- "Andre driftsindt\u00e6gter"
.LEVEL_OTHER_COSTS <- "Andre driftsomkostninger"
.LEVEL_FINANCE_IN <- "Finansielle indt\u00e6gter"
.LEVEL_FINANCE_OUT <- "Finansielle omkostninger"
.LEVEL_STAFF <- "Personaleomkostninger"
.LEVEL_DEPRECIATION <- "Af- og nedskrivninger"
.LEVEL_OWN_WORK <- "Arbejde udf\u00f8rt for egen regning"
.LEVEL_FAIR_VALUE <- "Dagsv\u00e6rdireguleringer"
.LEVEL_SHARES <- "Indt\u00e6gter af kapitalandele"
.LEVEL_WRITEDOWN <- "Nedskrivning af oms\u00e6tningsaktiver"
.LEVEL_IMPAIRMENT <- "Nedskrivning af finansielle aktiver"
.LEVEL_MINORITY <- "Minoritetsinteresser"

.DEPRECIATION <- paste0("DepreciationAmortisationExpenseAndImpairmentLossesOfPropertyPlantAndEquipment",
                        "AndIntangibleAssetsRecognisedInProfitOrLoss")

# The income statement. A `part` is told under its line, also where it stands
# in the statement by itself, as the wages do in some internal accounts.
.LEVELS_INCOME <- rbind(
  .level(.LEVEL_GROSS, .LEVEL_SALES, "Revenue"),
  .level(.LEVEL_GROSS, "\u00c6ndring i varelagre", "ChangeInInventoriesOfFinishedGoodsWorkInProgressAndGoodsForResale"),
  .level(.LEVEL_GROSS, .LEVEL_OWN_WORK, "WorkPerformedByEntityAndCapitalised"),
  .level(.LEVEL_GROSS, .LEVEL_OTHER_INCOME, "OtherOperatingIncome"),
  .level(.LEVEL_GROSS, .LEVEL_GOODS, c("CostOfSales", "RawMaterialsAndConsumablesUsed")),
  .level(.LEVEL_GROSS, "Produktionsomkostninger", "CostOfProduction"),
  .level(.LEVEL_GROSS, .LEVEL_EXTERNAL, c("OtherExternalExpenses", "ExternalExpenses"),
         c("PropertyCost", "DistributionCosts", "AdministrativeExpenses")),
  .level(.LEVEL_GROSS, .LEVEL_GROSS, c("GrossProfitLoss", "GrossResult")),
  .level(.LEVEL_OPERATING, .LEVEL_STAFF, "EmployeeBenefitsExpense",
         c("WagesAndSalaries", "PostemploymentBenefitExpense", "SocialSecurityContributions",
           "OtherEmployeeExpense", "EmployeeExpensesTransferredToAssets")),
  .level(.LEVEL_OPERATING, .LEVEL_DEPRECIATION, .DEPRECIATION),
  .level(.LEVEL_OPERATING, .LEVEL_WRITEDOWN,
         c("WritedownsOfCurrentAssetsOtherThanCurrentFinancialAssets",
           "WritedownsOfCurrentAssetsThatExceedNormalWritedowns")),
  .level(.LEVEL_OPERATING, .LEVEL_OTHER_COSTS, "OtherOperatingExpenses"),
  .level(.LEVEL_OPERATING, "Forsknings- og udviklingsomkostninger", "ResearchAndDevelopmentExpenditure",
         c("ResearchExpenditure", "DevelopmentExpenditure")),
  .level(.LEVEL_OPERATING, "Indt\u00e6gter af negativ goodwill", "IncomeFromNegativeGoodwill"),
  .level(.LEVEL_OPERATING, .LEVEL_FAIR_VALUE, "GainsLossesFromCurrentValueAdjustmentsOfInvestmentAssets",
         paste0("GainsLossesFromCurrentValueAdjustmentsOf",
                c("InvestmentProperty", "OtherInvestmentAssets", "BiologicalAssets", "DebtLiabilities",
                  "DebtLiabilitiesConcerningInvestmentProperty", "DebtLiabilitiesConcerningOtherInvestmentAssets"))),
  .level(.LEVEL_FINANCIAL, .LEVEL_SHARES, "IncomeFromInvestmentsInGroupEnterprisesAndAssociates",
         paste0("IncomeFromInvestmentsIn", c("GroupEnterprises", "Associates", "ParticipatingInterests", "JointVentures"))),
  .level(.LEVEL_FINANCIAL, "Indt\u00e6gter af andre kapitalandele og v\u00e6rdipapirer",
         "IncomeFromOtherLongtermInvestmentsAndReceivables"),
  .level(.LEVEL_FINANCIAL, .LEVEL_FINANCE_IN, c("OtherFinanceIncome", "FinanceIncome"),
         c("OtherFinanceIncomeFromGroupEnterprises", "InterestIncomeFromGroupEnterprises", "OtherInterestIncome")),
  .level(.LEVEL_FINANCIAL, .LEVEL_IMPAIRMENT, "ImpairmentOfFinancialAssets"),
  .level(.LEVEL_FINANCIAL, .LEVEL_FINANCE_OUT, c("OtherFinanceExpenses", "FinanceExpenses"),
         c("FinanceExpensesArisingFromGroupEnterprises", "InterestExpenseAssignedToGroupEnterprises",
           "RestOfOtherFinanceExpenses", "OtherInterestExpenses")),
  .level("Ekstraordin\u00e6re poster", "Ekstraordin\u00e6re indt\u00e6gter", "ExtraordinaryIncome"),
  .level("Ekstraordin\u00e6re poster", "Ekstraordin\u00e6re omkostninger", "ExtraordinaryExpenses"),
  .level(.LEVEL_TAX, "Skat af \u00e5rets resultat", c("TaxExpense", "TaxExpenseOnOrdinaryActivities"),
         c("CurrentTaxExpense", "AdjustmentsForDeferredTax", "AdjustmentsForCurrentTaxOfPriorPeriod",
           "AdjustmentsForCurrentTaxRelatingToTaxRateChangesOrImpositionOfNewTaxes",
           "TaxExpenseOnExtraordinaryEvents")),
  .level(.LEVEL_TAX, "Andre skatter", "OtherTaxExpenses"),
  .level("Oph\u00f8rende aktiviteter", "Oph\u00f8rende aktiviteter", "ProfitLossFromDiscontinuedOperations"),
  .level(.LEVEL_MINORITY, .LEVEL_MINORITY, "ProfitLossAttributableToMinorityInterest"))

# By function, selling and administration are lines of their own after the
# gross profit; by nature they are external expenses. The statement is by
# function where it has none of the lines by nature.
.LEVELS_FUNCTION <- rbind(
  .level(.LEVEL_OPERATING, "Distributionsomkostninger", "DistributionCosts"),
  .level(.LEVEL_OPERATING, "Administrationsomkostninger", "AdministrativeExpenses"))
.LEVEL_BY_NATURE <- c("EmployeeBenefitsExpense", "OtherExternalExpenses", "ExternalExpenses", .DEPRECIATION,
                      "WagesAndSalaries", "RawMaterialsAndConsumablesUsed")

# Lines of the plan only where nothing on the way down from them is one: the
# gross profit whose note gives the revenue and the costs, and the external
# expenses with the raw materials among them.
.LEVEL_OPEN <- c("GrossProfitLoss", "GrossResult", "ExternalExpenses")

# The groups of the other statements, by the element of their total.
.LEVEL_GROUPS <- list(
  balance = c(
    IntangibleAssets = "Immaterielle anl\u00e6gsaktiver", PropertyPlantAndEquipment = "Materielle anl\u00e6gsaktiver",
    LongtermInvestmentsAndReceivables = "Finansielle anl\u00e6gsaktiver", Inventories = "Varebeholdninger",
    ShorttermReceivables = "Tilgodehavender", ShorttermInvestments = "V\u00e6rdipapirer og kapitalandele",
    CashAndCashEquivalents = "Likvide beholdninger", AssetsMeantForSale = "Aktiver bestemt for salg",
    Equity = "Egenkapital", Provisions = "Hensatte forpligtelser",
    LongtermLiabilitiesOtherThanProvisions = "Langfristede g\u00e6ldsforpligtelser",
    ShorttermLiabilitiesOtherThanProvisions = "Kortfristede g\u00e6ldsforpligtelser",
    LiabilitiesRelatedToAssetsMeantForSale = "Forpligtelser vedr\u00f8rende aktiver bestemt for salg"),
  cash_flow = c(
    CashFlowsFromUsedInOperatingActivities = "Driftsaktivitet",
    CashFlowsFromUsedInInvestingActivities = "Investeringsaktivitet",
    CashFlowsFromUsedInFinancingActivities = "Finansieringsaktivitet"))
.LEVEL_OTHER_CASH <- "\u00d8vrige \u00e6ndringer i likvider"

# Lines of the balance sheet the taxonomy has two or three of and reports do
# not tell apart: a bank loan is filed as debt to banks by one and as debt to
# other credit institutions by the next, for the same words in print.
.LEVEL_SAME <- list(
  "G\u00e6ld til kreditinstitutter" = c(
    "DebtToBanks", "DebtToOtherCreditInstitutions", "DebtToCreditInstitutions", "LongtermDebtToBanks",
    "LongtermDebtToOtherCreditInstitutions", "LongtermDebtToCreditInstitutions", "ShorttermDebtToBanks",
    "ShorttermDebtToOtherCreditInstitutions", "ShorttermDebtToCreditInstitutions"),
  "G\u00e6ld til realkreditinstitutter" = c("MortgageDebt", "LongtermMortgageDebt", "ShorttermMortgageDebt"),
  "Materielle anl\u00e6gsaktiver under udf\u00f8relse" = c(
    "PropertyPlantAndEquipmentInProgress", "PropertyPlantAndEquipmentInProgressAndPrepaymentsForPropertyPlantAndEquipment",
    "PrepaymentsForPropertyPlantAndEquipment"),
  "Udviklingsprojekter under udf\u00f8relse" = c(
    "DevelopmentProjectsInProgress", "DevelopmentProjectsInProgressAndPrepaymentsForIntangibleAssets",
    "PrepaymentsForIntangibleAssets"),
  "Anden g\u00e6ld" = c(
    "OtherPayables", "OtherLongtermPayables", "OtherShorttermPayables",
    "OtherPayablesIncludingTaxPayablesLiabilitiesOtherThanProvisionsLongterm",
    "OtherPayablesIncludingTaxPayablesLiabilitiesOtherThanProvisionsShortterm"))

# Words that say which line of the income statement one with no known name is.
# The first that fits is taken. `but` are words that say it is not; `sign` is
# the sign it must have, 0 for either; `whole` are names of the line itself,
# and not of a part of it; `zones` are the parts of the statement it may stand
# in (see .level_stand()): what is financial or tax by its place is no external
# expense for a word of office costs in it, and a value adjustment after the
# operating result is of securities or loans.
#
# They are the words of the lines the act has and of everyday bookkeeping, in
# Danish and English, and no names from any report. A flat statement needs them
# above all: "Gager" among the costs, with no "Personaleomkostninger" over it,
# would by its place alone be an external expense.
.level_word <- function(line, words, but = NA, sign = 0, whole = NA, zones = "1234")
  data.frame(line = line, words = words, but = but, sign = sign, whole = whole, zones = zones, stringsAsFactors = FALSE)
.LEVEL_WORDS <- rbind(
  .level_word(.LEVEL_MINORITY, "minoritet|minorit(y|ies)|non-?controlling"),
  .level_word(.LEVEL_OWN_WORK, "egen regning|\\bown account|aktivere(t|de) (egen|eget|l\u00f8n|arbejde|omkostning)|work performed|capitali[sz]ed (work|cost|wage)",
              sign = 1, zones = "12"),
  .level_word(.LEVEL_WRITEDOWN, "nedskrivning.*oms\u00e6tningsaktiv|(write-?downs?|impairment).*current assets", but = "finansielle", zones = "12"),
  .level_word(.LEVEL_IMPAIRMENT, "nedskrivning|impairment|write-?down", zones = "3"),
  .level_word(.LEVEL_DEPRECIATION, "afskrivning|nedskrivning|depreciat|amorti[sz]ation|impairment",
              but = "debitor|tilgodehav|varelag|varebehold|kapitalandel|finansiel|v\u00e6rdipapir|receivable|inventor|debtor|udl\u00e5n",
              sign = -1),
  .level_word(.LEVEL_STAFF,
              paste0("personale|medarbejder|\\bl\u00f8n|l\u00f8nning|l\u00f8nsum|\\bgage|pension|feriepenge|ferieforpligt|",
                     "social(e|t)? (bidrag|sikring|omkostning|ydelse)|\\batp\\b|staff|\\bwages|salar(y|ies)|payroll|employee|personnel"),
              but = "personalel\u00e5n|\\brente",
              whole = "personale(omkostning|udgift)|l\u00f8n(omkostning|udgift)|(staff|payroll|personnel|employee) (cost|expense)"),
  .level_word(.LEVEL_GOODS,
              paste0("vareforbrug|varek\u00f8b|k\u00f8b af varer|r\u00e5vare|hj\u00e6lpemateriale|materialeforbrug|fremmed arbejde|",
                     "underentrepr|underleverand|\\bcost of (sales|goods)|raw material|subcontract"), sign = -1,
              whole = "vareforbrug|cost of (sales|goods)", zones = "12"),
  .level_word(.LEVEL_FAIR_VALUE, "dagsv\u00e6rdi|v\u00e6rdiregulering|fair value", zones = "12"),
  .level_word(.LEVEL_SHARES,
              paste0("kapitalandel|kapitalinteress|associere|joint venture|dattervirksomhed|dattersel|subsidiar|\\bassociate|",
                     "(resultat|andel) .*tilknyttede")),
  .level_word(.LEVEL_FINANCE_IN, "\\brente|finansiel|\\binterest|financ|valutakurs|kursgevinst|kursregulering|exchange (rate|gain)",
              but = "kontor|omkostning.*udvikling", sign = 1),
  .level_word(.LEVEL_FINANCE_OUT, "\\brente|finansiel|\\binterest|financ|valutakurs|kurstab|kursregulering|exchange (rate|loss)",
              but = "kontor", sign = -1),
  .level_word(.LEVEL_SALES, "nettooms\u00e6tning|\\boms\u00e6tning\\b|\\brevenue|turnover|net sales|varesalg", sign = 1, zones = "12"),
  .level_word(.LEVEL_EXTERNAL,
              paste0("husleje|lokale|ejendomsomkostning|\\bel[, ]|\\bvarme|\\bvand\\b|telefon|kontor|revis(or|ion)|advokat|",
                     "forsikring|rejse|repr\u00e6sentation|reklame|annonce|markedsf\u00f8ring|\\bbiler?\\b|autodrift|\\bedb\\b|software|",
                     "sm\u00e5anskaffelse|vedligehold|reparation|tab p\u00e5 (debitor|tilgodeh)|kontingent|administration|salgsomkostning|",
                     "\\brent\\b|premises|travel|insurance|audit|marketing|\\boffice"), sign = -1, zones = "12"))

# What the taxonomy calls an element, without what it adds to tell two apart:
# "Andre tilgodehavender [kortfristede]".
.level_names <- function() {
  if (is.null(.xbrl_code_cache[["level names"]])) {
    z <- as.data.frame(cvrr::cvrr_line)[c("elementid", "label", "version")]
    z <- z[!is.na(z$elementid) & !is.na(z$label), ]
    z <- z[order(as.character(z$version), decreasing = TRUE, method = "radix"), ]
    z <- z[!duplicated(z$elementid), ]
    name <- trimws(gsub("\\s*[\\[(][^])]*[])]", "", z$label))
    name <- sub(", herunder .*$|, g\u00e6ldsforpligtelser$|, forpligtelser$", "", name)
    # `level_1` says that already, and the term of a debt or a claim: "Kortfristet
    # skyldig skat" is "Skyldig skat" among the short term debts, and has the
    # name it has among the long term ones.
    name <- sub(",? klassificeret som (drifts|investerings|finansierings)aktivitet$", "", name)
    name <- sub(", (kort|lang)friste(t|de)( g\u00e6ldsforpligtelser| tilgodehavender)?$", "", name)
    name <- sub(paste0("^(kort|lang)friste(t|de) (?!del af langfristet g\u00e6ld)(del af )?",
                       "(?!(g\u00e6ld|g\u00e6ldsforpligtelser|forpligtelser|tilgodehavender)$)"), "",
                name, ignore.case = TRUE, perl = TRUE)
    name <- sub("^(Anden|Konvertible og udbyttegivende) (kort|lang)friste(t|de) ", "\\1 ", name)
    name <- sub("^g\u00e6ldsforpligtelser til ", "G\u00e6ld til ", name)
    name <- sub("^forudbetalinger fra kunder$", "Modtagne forudbetalinger fra kunder", name)
    name <- paste0(toupper(substr(name, 1, 1)), substr(name, 2, nchar(name)))
    assign("level names", stats::setNames(name, z$elementid), envir = .xbrl_code_cache)
  }
  .xbrl_code_cache[["level names"]]
}

# The plan of a statement: each element with its group and its line, whether
# it is the line itself, and `type`: "line"; "open", a line only where nothing
# under it is one; "group".
.level_plan <- function(what) {
  key <- paste("level plan", what)
  if (!is.null(.xbrl_code_cache[[key]])) return(.xbrl_code_cache[[key]])
  if (what == "income") {
    p <- .LEVELS_INCOME
    p$type <- ifelse(p$element %in% .LEVEL_OPEN, "open", "line")
  } else {
    groups <- .LEVEL_GROUPS[[what]]
    z <- as.data.frame(cvrr::cvrr_line)[c("elementid", "code", "version")]
    z <- z[!is.na(z$elementid) & startsWith(z$code, if (what == "balance") "40" else "60"), ]
    # The newest first, and of its forms the account form.
    z <- z[order(-rank(as.character(z$version)), z$code), ]
    row_of <- paste(z$version, z$code)
    # Up from each line until its group: the step before it is the line.
    here <- z$code
    below <- group <- line <- rep(NA_character_, nrow(z))
    for (step in 1:9) {
      el <- z$elementid[match(paste(z$version, here), row_of)]
      hit <- is.na(group) & el %in% names(groups)
      group[hit] <- el[hit]
      line[hit] <- below[hit]
      go <- is.na(group) & grepl(".", here, fixed = TRUE)
      below[go] <- here[go]
      here[go] <- sub("[.][^.]*$", "", here[go])
    }
    line <- z$elementid[match(paste(z$version, line), row_of)]
    k <- which(!is.na(group) & !duplicated(paste(z$elementid, is.na(group))))
    name <- .level_names()
    same <- stats::setNames(rep(names(.LEVEL_SAME), lengths(.LEVEL_SAME)), unlist(.LEVEL_SAME))
    name[names(same)] <- same
    p <- data.frame(element = z$elementid[k], group = unname(groups[group[k]]),
                    line = ifelse(is.na(line[k]), unname(groups[group[k]]), unname(name[line[k]])),
                    whole = is.na(line[k]) | line[k] == z$elementid[k],
                    type = ifelse(is.na(line[k]), "group", "line"), stringsAsFactors = FALSE)
    p$whole <- p$whole | p$element %in% names(same)
  }
  assign(key, p, envir = .xbrl_code_cache)
  p
}

# Where the lines of a statement stand that no name places: for each row of
# `s`, one statement in its printed order, the element of the total it is under
# that is a line or a group of the plan (`over`), and its `zone`: in the income
# statement 1 to 4, to the gross profit, the operating result, the result
# before tax and after it; in the others the name of its group.
.level_stand <- function(s, what) {
  n <- length(s$element)
  out <- data.frame(over = rep(NA_character_, n), zone = rep(NA_character_, n), stringsAsFactors = FALSE)
  if (!n) return(out)
  plan <- .level_plan(what)
  k <- match(s$element, plan$element)
  sum <- s$role %in% "sum"
  lost <- !sum & is.na(k)
  telling <- sum & !is.na(k) & if (what == "income") plan$type[k] == "line" else plan$type[k] == "group"
  if (any(telling) && (any(lost) || what == "balance")) {
    v <- s$value
    up <- .pdf_under(data.frame(
      file = 1L, page = 1L, part = "statement", statement = "", note = "", explains = "", heading = "",
      line = seq_len(n), column = 1L, value = v,
      unit = if (all(is.na(v) | v %% 1000 == 0)) 1000 else 1, role = ifelse(sum, "sum", "line")))
    at <- up
    for (step in 1:6) {
      hit <- !is.na(at) & telling[at] & is.na(out$over)
      out$over[hit] <- s$element[at[hit]]
      at <- up[at]
    }
    out$over[sum] <- NA
  }
  # A line with a name may have a note with lines that have none, so the zones
  # of the income statement are always told.
  if (!any(lost) && what != "income") return(out)
  if (what == "cash_flow") {
    ends <- match(s$element, names(.LEVEL_GROUPS$cash_flow))
    ends[!sum] <- NA
    # A line belongs to the section whose total comes next.
    nxt <- rev(cummin(rev(ifelse(is.na(ends), 9L, ends))))
    out$zone <- c(unname(.LEVEL_GROUPS$cash_flow), .LEVEL_OTHER_CASH)[pmin(nxt, 4L)]
    if (!any(!is.na(ends))) out$zone <- NA_character_
  } else if (what == "balance") {
    out$zone <- .level_balance_zone(s, plan$group[k], sum, sum & plan$type[k] %in% "group")
  } else {
    # Known lines and results fix the zones around them; what stands between
    # two of them moves on with each result that has no name we know.
    first <- c(Revenue = 1L, CostOfSales = 1L, RawMaterialsAndConsumablesUsed = 1L, CostOfProduction = 1L,
               ChangeInInventoriesOfFinishedGoodsWorkInProgressAndGoodsForResale = 1L,
               WorkPerformedByEntityAndCapitalised = 1L)
    zone <- unname(first[s$element])
    z <- match(plan$group[k], c("", .LEVEL_OPERATING, .LEVEL_FINANCIAL, .LEVEL_TAX))
    zone <- ifelse(is.na(zone), z, zone)
    ends <- unname(c(GrossProfitLoss = 1L, GrossResult = 1L,
                     ProfitLossFromOrdinaryOperatingActivitiesBeforeGainsLossesFromFairValueAdjustments = 2L,
                     ProfitLossFromOrdinaryOperatingActivities = 2L,
                     ProfitLossFromOrdinaryActivitiesBeforeTax = 3L, ProfitLoss = 4L)[s$element])
    # The staff costs in all, under the wages, are no result.
    zone[sum & !telling] <- NA
    lo <- c(1L, utils::head(cummax(pmax(ifelse(is.na(zone), 1L, zone), ifelse(is.na(ends), 1L, pmin(ends + 1L, 4L)))), -1))
    hi <- c(utils::tail(rev(cummin(rev(pmin(ifelse(is.na(zone), 4L, zone), ifelse(is.na(ends), 4L, ends))))), -1), 4L)
    known <- !is.na(zone) | !is.na(ends)
    # Results with no name since the last thing that has one.
    since <- ave(as.integer(sum & !known), cumsum(known), FUN = cumsum)
    since <- c(0L, utils::head(since, -1))
    out$zone <- as.character(pmax(lo, pmin(hi, lo + since)))
  }
  out
}

# The group of the balance sheet each row stands in. `g` is the group of the
# rows that have a name, `sum` the sums, `total` the sums that are a group's
# own. The heading a line stands under says it, where that is a group; else a
# line is of the group whose total comes next, where no line of another stands
# between; else of the one it follows; and after a sum, of the one that begins
# below. A loan from the parent, printed right after the equity, had been put
# in it.
.level_balance_zone <- function(s, g, sum, total) {
  n <- length(g)
  groups <- .LEVEL_GROUPS$balance
  debts <- unname(groups[c("LongtermLiabilitiesOtherThanProvisions", "ShorttermLiabilitiesOtherThanProvisions")])
  owing <- s$statement[1] %in% "liabilities"
  # The debts by term are known by the word where they have a name of their
  # own: "Langfristet fremmedkapital".
  by_term <- function(x) {
    if (!owing) return(rep(NA_character_, length(x)))
    x <- tolower(x)
    ifelse(grepl(.PDF_LONG, x), debts[1], ifelse(grepl(.PDF_SHORT, x), debts[2], NA))
  }
  term <- by_term(s$label)
  lost <- sum & is.na(g) & !is.na(term)
  g[lost] <- term[lost]
  total <- total | lost
  mark <- which(!is.na(g) & (total | !sum))
  out <- rep(NA_character_, n)
  if (length(mark)) {
    at <- findInterval(seq_len(n), mark)
    above <- ifelse(at > 0L, mark[pmax(at, 1L)], NA)
    below <- ifelse(at < length(mark), mark[pmin(at + 1L, length(mark))], NA)
    # A sum we do not know, between a line and the total below, ends its group,
    # and so does any sum between a line and the one above.
    sums <- cumsum(sum & is.na(g))
    ends <- !is.na(below) & total[below] %in% TRUE & sums[below] == sums
    follows <- !is.na(above) & !total[above] %in% TRUE & sums[above] == sums
    out <- ifelse(ends, g[below], ifelse(follows | is.na(below), g[above], g[below]))
  }
  if (!is.null(s$under) && any(!is.na(s$under))) {
    each <- unique(s$under[!is.na(s$under)])
    el <- .pdf_elements(data.frame(label = each, part = "statement", statement = s$statement[1], role = "sum",
                                   stringsAsFactors = FALSE))
    head <- unname(groups[el])
    head <- ifelse(is.na(head), by_term(each), head)[match(s$under, each)]
    out <- ifelse(is.na(head), out, head)
  }
  low <- tolower(s$label)
  # What is owed is not the owners' own.
  owed <- out %in% unname(groups[c("Equity", "Provisions")]) & grepl(.LEVEL_OWED, low)
  out[owed] <- vapply(which(owed), function(i) {
    d <- which(g %in% debts & seq_len(n) > i)
    if (length(d)) g[d[1]] else debts[2]
  }, "")
  if (!owing) out[grepl(.LEVEL_CASH, low) & !grepl(.LEVEL_OWED, low)] <- groups[["CashAndCashEquivalents"]]
  out
}
.LEVEL_OWED <- "g\u00e6ld|\\bl\u00e5n\\b|kreditor|leverand\u00f8r|skyldig|payable|\\bloans?\\b|\\bdebt|creditor"
.LEVEL_CASH <- "\\bbank(er|konto|konti|bog|beholdning|indest\u00e5ende|indskud)?\\b|\\bkasse(n|beholdning)?\\b|likvide?r?\\b|\\bgiro|\\bcash\\b"

.level_split <- function(x) {
  if (!length(x)) return(list(character()))
  z <- data.table::tstrsplit(x, "\r", fixed = TRUE)
  lapply(z, function(v) { v[!is.na(v) & !nzchar(v)] <- NA; v })
}

# The levels of the figures in `lines`, which say of each their way down as
# printed (`path`) and the elements on it (`els`), and of the statement's line
# what .level_stand() found (`over`, `zone`). `place` is the user's own: names
# as printed, and the line each belongs to.
.levels <- function(lines, what, place = NULL) {
  n <- nrow(lines)
  if (!n) return(data.frame(level_1 = character(), level_2 = character(), level_3 = character(),
                            placed = character(), stringsAsFactors = FALSE))
  plan <- .level_plan(what)
  P <- .level_split(lines$path)
  E <- .level_split(lines$els)
  m <- length(P)
  E <- c(E, rep(list(rep(NA_character_, n)), max(0L, m - length(E))))[seq_len(m)]
  det <- lines$kind %in% "detail"
  # Not the file: a note may be lent from another copy of the same accounts.
  report <- paste(lines$cvr, lines$name, lines$period_end, lines$basis, lines$scenario, sep = "\r")
  group <- line <- placed <- rep(NA_character_, n)
  # The first name to be told under the line: 1 is the statement's own line.
  from <- rep(NA_integer_, n)

  K <- lapply(E, match, table = plan$element)
  if (what == "income") {
    by_function <- E[[1]] %in% .LEVELS_FUNCTION$element & !report %in% report[E[[1]] %in% .LEVEL_BY_NATURE |
                                                                                lines$over %in% .LEVEL_BY_NATURE]
    if (any(by_function)) {
      own <- nrow(plan) + match(E[[1]][by_function], .LEVELS_FUNCTION$element)
      plan <- rbind(plan, cbind(.LEVELS_FUNCTION, type = "line"))
      K[[1]][by_function] <- own
    }
  }
  take <- function(i, k, start, how) {
    group[i] <<- plan$group[k]
    line[i] <<- plan$line[k]
    from[i] <<- start
    placed[i] <<- how
  }

  # What the user says goes before all else.
  if (length(place)) {
    to <- .level_target(place, plan)
    # A name two groups have, as the debts by term do, is of the one the line is
    # printed in.
    k <- match(lines$over, plan$element)
    printed <- ifelse(is.na(k), lines$zone, plan$group[k])
    both <- paste(plan$group, plan$line)
    for (j in seq_len(m)) {
      hit <- match(.pdf_label_key(P[[j]]), .pdf_label_key(names(place)))
      i <- which(det & is.na(from) & !is.na(hit) & !is.na(P[[j]]))
      group[i] <- ifelse(paste(printed[i], to$line[hit[i]]) %in% both, printed[i], to$group[hit[i]])
      line[i] <- ifelse(is.na(to$line[hit[i]]), P[[j]][i], to$line[hit[i]])
      from[i] <- j
      placed[i] <- "own"
    }
  }
  # Under a total with a name: "Personaleomkostninger i alt" below the wages.
  k <- match(lines$over, plan$element)
  i <- which(det & is.na(from) & !is.na(k) & plan$type[k] == "line" & is.na(K[[1]]))
  take(i, k[i], 1L, "total")
  # The first name on the way down that is a line of the plan.
  for (j in seq_len(m)) {
    k <- K[[j]]
    i <- which(det & is.na(from) & !is.na(k) & plan$type[k] == "line")
    take(i, k[i], j + plan$whole[k[i]], "name")
  }
  # A line whose note has other lines of the plan in it, as the capacity costs
  # have the staff costs, is none itself, nor a level of its own.
  loose <- det & is.na(from)
  start <- rep(1L, n)
  way <- report
  for (j in seq_len(max(0L, m - 1L))) {
    way <- paste(way, P[[j]], sep = "\r")
    many <- way %in% way[det & !is.na(from) & from > j]
    i <- loose & start == j & many & !is.na(P[[j + 1L]])
    start[i] <- j + 1L
  }
  # The nearest above it that is open or a group.
  for (j in rev(seq_len(m))) {
    k <- K[[j]]
    i <- which(det & is.na(from) & !is.na(k))
    if (!length(i)) next
    last <- if (j == m) rep(TRUE, length(i)) else is.na(P[[j + 1L]][i])
    take(i[last], k[i[last]], j + 1L, "name")
    # Under the group of a balance sheet, a line the taxonomy has not.
    if (j < m) {
      u <- i[!last]
      to <- plan$type[k[u]] == "group" | !plan$line[k[u]] %in% .LEVEL_GROSS
      take(u[to], k[u[to]], j + 1L, "name")
      own <- u[to][plan$type[k[u[to]]] == "group"]
      line[own] <- P[[j + 1L]][own]
      from[own] <- j + 2L
      # In the note to the gross profit: by its place there.
      lines$zone[u[!to]] <- "1"
      start[u[!to]] <- pmax(start[u[!to]], j + 1L)
    }
  }

  loose <- which(det & is.na(from))
  if (length(loose) && what == "income") {
    # By a word in the names from where the levels begin. A result that stands
    # for lines the statement does not set out is none of them.
    result <- grepl("^ProfitLoss", E[[1]][loose])
    for (j in seq_len(m)) {
      i <- loose[is.na(from[loose]) & start[loose] <= j & !is.na(P[[j]][loose]) & !result]
      if (!length(i)) next
      w <- .level_by_word(P[[j]][i], lines$value[i], lines$zone[i])
      hit <- !is.na(w$line)
      line[i[hit]] <- w$line[hit]
      from[i[hit]] <- j + w$whole[hit]
      placed[i[hit]] <- "word"
    }
    group[loose] <- plan$group[match(line[loose], plan$line)]
    line[loose[result]] <- P[[1]][loose[result]]
    from[loose[result]] <- 2L
    loose <- loose[is.na(from[loose])]
    line[loose] <- .level_by_place(lines, loose, group, line, placed, report, E, plan)
    group[loose] <- plan$group[match(line[loose], plan$line)]
    from[loose] <- start[loose]
    placed[loose] <- ifelse(is.na(line[loose]), NA, "place")
  } else if (length(loose)) {
    k <- match(lines$over[loose], plan$element)
    group[loose] <- ifelse(is.na(k), lines$zone[loose], plan$group[k])
    line[loose] <- vapply(loose, function(r) P[[start[r]]][r], "")
    from[loose] <- start[loose] + 1L
    placed[loose] <- ifelse(!is.na(k), "total", ifelse(is.na(group[loose]), NA, "place"))
    if (what == "cash_flow") {
      w <- .level_operating(line, group, placed, loose, report, det)
      i <- loose[!is.na(w$line)]
      line[i] <- w$line[!is.na(w$line)]
      placed[i] <- w$how[!is.na(w$line)]
      from[i] <- start[i]
    }
  }

  # The total a line is printed under, and comes to, says its group before its
  # name does: "Andre v\u00e6rdipapirer og kapitalandele" is a fixed asset by its
  # name, and one report has them among the current ones. Over 330 public
  # reports the two said the same of every other amount of a balance sheet.
  if (what != "income") {
    k <- match(lines$over, plan$element)
    i <- which(det & placed %in% "name" & lines$value != 0 & plan$type[k] %in% "group" & plan$group[k] != group)
    group[i] <- plan$group[k[i]]
  }

  # The names under the line: the taxonomy's where it has one for a part of a
  # line, so that "Gager" and "L\u00f8nninger" are one, else as printed.
  name <- .level_names()
  N <- lapply(seq_len(m), function(j) {
    k <- K[[j]]
    std <- !is.na(k) & !plan$whole[k]
    ifelse(std, unname(name[E[[j]]]), P[[j]])
  })
  # "Andre finansielle omkostninger" is the line itself where it is alone.
  rest <- det & E[[1]] %in% "RestOfOtherFinanceExpenses" & from %in% 1L
  if (any(rest)) {
    costs <- det & line %in% .LEVEL_FINANCE_OUT
    each <- !duplicated(paste(report, P[[1]], sep = "\r")[costs])
    from[rest & table(report[costs][each])[report] %in% 1L] <- 2L
  }
  at <- function(t) {
    c <- from + t - 1L
    out <- rep(NA_character_, n)
    for (j in seq_len(m)) { i <- which(c == j); out[i] <- N[[j]][i] }
    out
  }
  under <- lapply(seq_len(m), at)
  used <- vapply(under, function(v) any(!is.na(v)), NA)
  under <- under[seq_len(max(1L, which(used)))]
  names(under) <- paste0("level_", 2L + seq_along(under))
  data.frame(level_1 = group, level_2 = line, under, placed = placed, stringsAsFactors = FALSE)
}

# The lines of the operating cash flow with no known name: what is taken back
# from the result ("Skat af \u00e5rets resultat tilbagef\u00f8rt") and the changes in
# working capital, by a word that says it, or by standing among them. The
# first are told in as many ways as there are reports, and all come before the
# working capital.
.level_operating <- function(name, group, placed, loose, report, det) {
  out <- data.frame(line = rep(NA_character_, length(loose)), how = NA_character_, stringsAsFactors = FALSE)
  mine <- group[loose] %in% .LEVEL_GROUPS$cash_flow[1]
  low <- tolower(name[loose])
  back <- mine & grepl("tilbagef|regulering|revers|adjust|non-?cash|uden likvid|ikke[- ]?likvid", low)
  moved <- mine & !back & grepl("^\\W*(\u00e6ndring|forskydning|stigning|fald|change|increase|decrease)|driftskapital|working capital", low)
  out$line[back] <- .LEVEL_ADJUSTED
  out$line[moved] <- .LEVEL_WORKING
  out$how[back | moved] <- "word"
  known <- ifelse(placed %in% "name", name, NA)
  known[loose[back | moved]] <- out$line[back | moved]
  for (r in unique(report[loose[mine & is.na(out$line)]])) {
    a <- which(report == r & det & group %in% .LEVEL_GROUPS$cash_flow[1])
    seen <- a[!is.na(known[a])]
    for (q in which(report[loose] == r & mine & is.na(out$line))) {
      above <- utils::tail(known[seen[seen < loose[q]]], 1)
      below <- utils::head(known[seen[seen > loose[q]]], 1)
      if (!length(below)) next
      if (below == .LEVEL_ADJUSTED || (below == .LEVEL_WORKING && length(above) && above != .LEVEL_WORKING))
        out$line[q] <- .LEVEL_ADJUSTED else
        if (below == .LEVEL_WORKING && length(above)) out$line[q] <- .LEVEL_WORKING
      if (!is.na(out$line[q])) out$how[q] <- "place"
    }
  }
  out
}
.LEVEL_ADJUSTED <- "Reguleringer"
.LEVEL_WORKING <- "\u00c6ndring i driftskapital"

# The line of the income statement a word in a name says.
.level_by_word <- function(name, value, zone) {
  low <- tolower(name)
  out <- data.frame(line = rep(NA_character_, length(low)), whole = FALSE, stringsAsFactors = FALSE)
  for (r in seq_len(nrow(.LEVEL_WORDS))) {
    w <- .LEVEL_WORDS[r, ]
    i <- which(is.na(out$line) & grepl(w$words, low, perl = TRUE) & (w$sign == 0 | sign(value) == w$sign))
    if (!is.na(w$but)) i <- i[!grepl(w$but, low[i], perl = TRUE)]
    # A place that is not known rules none out.
    i <- i[is.na(zone[i]) | zone[i] %in% strsplit(w$zones, "")[[1]]]
    out$line[i] <- w$line
    if (!is.na(w$whole)) out$whole[i] <- grepl(w$whole, low[i], perl = TRUE)
  }
  out
}

# The line of the income statement a figure with no known name belongs to, by
# its zone and its sign. A cost before the gross profit is one of goods where
# other costs come after it ("D\u00e6kningsbidrag", or a gross profit before the
# premises and the cars), and where the external expenses come later and no
# goods are named; where neither is so, the gross profit is the act's, after
# the external expenses, and the cost is one of them. A cost after it is an
# external expense for the same reason, and where the gross profit already has
# them, another operating expense. An income after the revenue is another
# operating income: a subsidy, or work on own account under a name of its own.
.level_by_place <- function(lines, loose, group, line, placed, report, E, plan) {
  v <- lines$value
  zone <- lines$zone
  named <- !is.na(group)
  zone[named] <- match(group[named], c(.LEVEL_GROSS, .LEVEL_OPERATING, .LEVEL_FINANCIAL, .LEVEL_TAX))
  # An external expense stands where it stands, before the gross profit or after.
  ext <- line %in% .LEVEL_EXTERNAL & !is.na(lines$zone)
  zone[ext] <- lines$zone[ext]
  out <- rep(NA_character_, length(loose))
  for (r in unique(report[loose])) {
    a <- which(report == r & lines$kind %in% "detail")
    i <- which(report[loose] == r)
    z <- zone[a]
    cost <- v[a] < 0
    goods <- line[a] %in% .LEVEL_GOODS
    # The line itself, and not the premises or the cars.
    ext_named <- line[a] %in% .LEVEL_EXTERNAL & placed[a] %in% "name" &
      E[[1]][a] %in% c("OtherExternalExpenses", "ExternalExpenses")
    after <- any(z %in% "2" & ((!named[a] & cost) | line[a] %in% .LEVEL_EXTERNAL))
    # The act's gross profit: with external expenses in it by name, or the
    # first line of the statement and not set out.
    act <- any(z %in% "1" & line[a] %in% .LEVEL_EXTERNAL & placed[a] %in% c("name", "own")) ||
      any(line[a] %in% .LEVEL_GROSS)
    sold <- E[[1]][a] %in% "Revenue"
    for (q in i) {
      h <- match(loose[q], a)
      neg <- v[loose[q]] < 0
      out[q] <- switch(if (is.na(z[h])) "0" else z[h],
        `1` = if (!neg) { if (any((cost | sold)[seq_len(h - 1L)])) .LEVEL_OTHER_INCOME else .LEVEL_SALES } else
          if (after || any(goods[seq_along(a) > h]) || (!any(goods) && any(ext_named[seq_along(a) > h])))
            .LEVEL_GOODS else .LEVEL_EXTERNAL,
        `2` = if (!neg) .LEVEL_OTHER_INCOME else if (act) .LEVEL_OTHER_COSTS else .LEVEL_EXTERNAL,
        `3` = if (neg) .LEVEL_FINANCE_OUT else .LEVEL_FINANCE_IN,
        `4` = "Skat af \u00e5rets resultat",
        NA_character_)
    }
  }
  out
}

# Where the user wants a name of their own: a line of the plan, or a group.
.level_target <- function(place, plan) {
  if (!is.character(place) || is.null(names(place)) || any(!nzchar(names(place))) || anyNA(place))
    cli::cli_abort(c("{.arg place} must be a named character vector: the name as printed, and the line it belongs to.",
                     "i" = "As {.code c(\"Fremmed arbejde\" = \"Vareforbrug\")}."))
  k <- match(tolower(place), tolower(plan$line))
  g <- match(tolower(place), tolower(plan$group))
  bad <- is.na(k) & is.na(g)
  if (any(bad)) {
    lines <- unique(plan$line)
    cli::cli_abort(c("{cli::qty(sum(bad))}{.arg place} has {?a line/lines} the statement does not: {.val {unname(place[bad])}}.",
                     "i" = "The lines are {.val {lines}}."))
  }
  data.frame(group = ifelse(is.na(k), plan$group[g], plan$group[k]), line = plan$line[k], stringsAsFactors = FALSE)
}
