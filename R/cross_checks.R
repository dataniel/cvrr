# Between the statements
#
# Each statement can add up and still not belong with the others. These hold
# the income statement against the balance sheet and against the fixed asset
# note. Unlike a subtotal, neither identity is certain: equity also moves for
# reasons a small filing states only in words, and a note may leave a class
# out. So each is its own column with the amount it is off by, and none of them
# counts in `all_passed`.

# What moves equity besides the result for the year, and which way. An amount
# under "down" is subtracted and one under "up" added whatever sign the filer
# gave it, because the element says which it is; under "either" the sign is
# the filer's, and the reverse is tried as well.
.EQUITY_MOVES <- list(
  down = c("DividendPaid", "Dividend", "ExtraordinaryDividendPaid",
           "DividendPaidCashFlow", "DistributionsStatementOfChangesInEquity",
           "ExtraordinaryDistributionsStatementOfChangesInEquity",
           "DecreaseOfCapital", "CostRelatedToIncreaseOfCapital",
           "PurchaseOfTreasuryShares", "PaymentToSponsorCompany",
           "InterestPaidOnAdditionalTier1Capital", "DecreaseOfEquity"),
  up = c("IncreaseOfCapital", "IncreaseOfCapitalByConversionOfDebt",
         "SalesOfTreasuryShares", "DividendsFromTreasuryShares",
         "ContributionFromGroup", "CashPaymentsConcerningFormationOfEntity",
         "IncreaseOfEquity"),
  either = c("IncreaseDecreaseOfCapital", "ValueAdjustmentsOfEquity",
             "OtherAdjustmentsOfEquity", "ChangesInEquityOfTax",
             "TaxOnChangesInEquity", "AdjustmentsOfHedgingInstruments",
             "AdjustmentsOfHedgingInstrumentsAtFairValue",
             "IncreaseDecreaseOfInvestmentsThroughNetExchangeDifferencesEquity",
             "IncreaseDecreaseOfEquityThroughCorrectionsOfErrors",
             "IncreaseDecreaseOfEquityThroughChangesInAccountingPolicies",
             "IncreaseDecreaseOfEquityThroughOtherCorrections",
             "AdditionsToDisposalsOfEquityThroughMergersAndBusinessCombinations",
             "IncreaseDecreaseOfEquityThroughCompanyMergers",
             "IncreaseDecreaseOfEquityByDivisionAndSaleOfOtherCompany",
             "TransferredToFromReserveForNetRevaluationAccordingToEquityMethod",
             "EquityTransfersToReserves", "Revaluations",
             "DissolutionOfPreviousYearsRevaluations",
             "ReversedRevaluationsDuringReportingPeriod",
             "OtherComprehensiveIncome", "IncreaseDecreaseOfEquity"))

# The columns per filing, for the files given and in that order.
.cross_checks <- function(x, basis, files, statement = NULL, movements = NULL) {
  d <- x[x$basis %in% basis & !is.na(x$value) & !is.na(x$period_end), , drop = FALSE]
  eq <- .equity_bridge(d)
  dep <- .depreciation_tie(d, movements)
  sub <- .subtotal_verdicts(statement, basis)
  e <- match(files, eq$file)
  p <- match(files, dep$file)
  s <- match(files, sub$file)
  tibble::tibble(
    equity_explained = eq$ok[e], equity_explained_by = eq$by[e],
    equity_gap = eq$gap[e],
    depreciation_matches_note = dep$ok[p], depreciation_gap = dep$gap[p],
    subtotals_add_up = sub$ok[s], subtotal_gap = sub$gap[s])
}

.CROSS_CHECKS <- c("equity_explained", "equity_explained_by", "equity_gap",
                   "depreciation_matches_note", "depreciation_gap",
                   "subtotals_add_up", "subtotal_gap")

# -- opening equity, the result, and what else moved it -----------------------

.equity_bridge <- function(d) {
  none <- data.frame(file = character(), ok = logical(), by = character(),
                     gap = numeric())
  keep <- d$elementid %in% c("Equity", "ProfitLoss", unlist(.EQUITY_MOVES),
                             "ProposedDividendRecognisedInEquity",
                             "ProposedExtraordinaryDividendRecognisedInEquity")
  d <- as.data.frame(d[keep, , drop = FALSE])
  if (!nrow(d)) return(none)

  # A statement of changes in equity is tagged per class of equity, often with
  # no total. `class` is that class where it is the only breakdown.
  dims <- .without_basis(d$dimensions)
  d$class <- ifelse(d$is_line %in% TRUE, "",
             ifelse(grepl("^[^;]*ClassesOfEquityDimension$", dims),
                    sub("^.*:", "", .equity_class(d$explicit_member, d$dimensions)), NA))
  d <- d[!is.na(d$class) & !d$class %in% "AllClassesOfEquityMember", , drop = FALSE]

  out <- lapply(split(d, d$file), .equity_one)
  out <- do.call(rbind, out)
  if (is.null(out)) none else out
}

# The dimensions of each fact with the one that says parent or group taken out.
.without_basis <- function(dims) {
  vapply(strsplit(as.character(dims), ";", fixed = TRUE), function(z)
    paste(z[!is.na(z) & !grepl("ConsolidatedSoloDimension$", z)], collapse = ";"), "")
}

.equity_class <- function(members, dims) {
  mapply(function(m, z) {
    k <- which(grepl("ClassesOfEquityDimension$", z))
    if (length(k)) m[k[1]] else NA_character_
  }, strsplit(as.character(members), ";", fixed = TRUE),
  strsplit(as.character(dims), ";", fixed = TRUE), USE.NAMES = FALSE)
}

.equity_one <- function(g) {
  end <- g$period_end[1]
  closing <- unique(g$value[g$elementid == "Equity" & g$class == "" & g$instant %in% end])
  # The opening balance is the comparative; some filers date it on the first
  # day of the year instead of the last day of the one before.
  before <- c(g$prev_end[1], g$period_start[1] - 1, g$period_start[1])
  opening <- numeric()
  for (w in before[!is.na(before)]) {
    opening <- unique(g$value[g$elementid == "Equity" & g$class == "" &
                                !is.na(g$instant) & as.numeric(g$instant) == w])
    if (length(opening)) { open_day <- w; break }
  }
  own <- g[is.na(g$instant) & g$enddate %in% end, , drop = FALSE]
  profit <- unique(own$value[own$elementid == "ProfitLoss" & own$class == ""])
  if (length(closing) != 1 || !length(opening) || length(profit) != 1) return(NULL)

  # Each element's amount: the total where it is tagged, the classes summed
  # where it is not. A transfer between reserves sums to nought and drops out.
  amount <- function(r) {
    if (any(r$class == "")) r$value[r$class == ""][1]
    else sum(r$value[!duplicated(r$class)])
  }
  moves <- own[own$elementid %in% unlist(.EQUITY_MOVES), , drop = FALSE]
  v <- vapply(split(moves, moves$elementid), amount, numeric(1))
  ways <- lapply(names(v), function(el)
    if (el %in% .EQUITY_MOVES$down) -abs(v[[el]])
    else if (el %in% .EQUITY_MOVES$up) abs(v[[el]])
    else c(v[[el]], -v[[el]]))
  names(ways) <- names(v)
  # Last year's proposed dividend is paid out this year, and for most small
  # companies that is the only trace of it.
  prop <- g$value[!is.na(g$instant) & as.numeric(g$instant) == open_day &
    ((g$elementid == "ProposedDividendRecognisedInEquity" & g$class == "") |
     (g$elementid == "Equity" & g$class == "ProposedDividendRecognisedInEquityMember"))]
  if (length(prop)) ways[["dividend proposed last year"]] <- -abs(prop[1])
  ways <- ways[vapply(ways, function(z) any(z != 0), NA)]

  # What rounding allows: each of the three figures at its own precision, since
  # a comparative is often in thousands beside a year to the krone, and the
  # movements at that of the closing balance.
  precision <- function(el, v) {
    i <- which(g$elementid == el & g$class == "" & g$value == v)[1]
    .room("decimals", g$decimals[i], g$value[i], floor = 0.5)
  }
  unit <- precision("Equity", closing)
  for (o in opening) {
    gap <- closing - o - profit
    room <- unit + precision("Equity", o) + precision("ProfitLoss", profit)
    by <- .bridge(gap, ways, room, unit)
    if (!is.null(by))
      return(data.frame(file = g$file[1], ok = TRUE,
                        by = paste(c("profit", by), collapse = ", "), gap = 0))
  }
  data.frame(file = g$file[1], ok = FALSE, by = NA_character_,
             gap = closing - opening[1] - profit)
}

# The fewest of `ways` that make up `gap`, by name; NULL where none do. Each
# is one amount, or two where its sign is open. Four at most: with more there
# is nearly always some combination, and it would mean nothing.
.bridge <- function(gap, ways, room, unit, most = 4L) {
  if (abs(gap) <= room) return(character())
  n <- length(ways)
  if (n > 12) ways <- ways[order(-vapply(ways, function(z) abs(z[1]), 0))][1:12]
  n <- length(ways)
  for (k in seq_len(min(most, n))) {
    sets <- utils::combn(n, k, simplify = FALSE)
    for (s in sets) {
      sums <- Reduce(function(a, b) as.vector(outer(a, b, `+`)), ways[s])
      if (any(abs(sums - gap) <= room + k * unit)) return(names(ways)[s])
    }
  }
  NULL
}

# -- the year's depreciation, in the income statement and in the note ---------

.depreciation_tie <- function(d, movements) {
  none <- data.frame(file = character(), ok = logical(), gap = numeric())
  if (is.null(movements) || !nrow(movements)) return(none)
  ch <- movements[movements$layer %in% "depreciation" & movements$item %in% "charge" &
                    !is.na(movements$value), , drop = FALSE]
  inc <- d[d$elementid %in% .PANEL_VARS$depreciation$el & d$is_line %in% TRUE &
             is.na(d$instant) & d$enddate == d$period_end, , drop = FALSE]
  files <- intersect(ch$file, inc$file)
  if (!length(files)) return(none)

  line <- c(tangible = "PropertyPlantAndEquipment", intangible = "IntangibleAssets")
  held <- unique(d[d$elementid %in% line & d$is_line %in% TRUE & d$value != 0 &
                     !is.na(d$instant), c("file", "elementid")])
  ch <- split(as.data.frame(ch), ch$file)
  inc <- split(as.data.frame(inc), inc$file)
  do.call(rbind, lapply(files, function(f) {
    n <- ch[[f]]
    # The classes summed, or the one undivided figure: never both.
    parts <- vapply(split(n, n$category), function(z)
      if (any(!is.na(z$class))) sum(abs(z$value[!is.na(z$class)]))
      else abs(z$value[1]), numeric(1))
    note <- sum(parts)
    r <- inc[[f]]
    r <- r[!duplicated(r$value), , drop = FALSE]
    diff <- note - abs(r$value)
    i <- which.min(abs(diff))
    room <- .room("decimals", rep(r$decimals[i], nrow(n) + 1L), c(r$value[i], n$value))
    ok <- abs(diff[i]) <= room
    # Short, and the note says nothing of assets the balance sheet has: there
    # the rest may be, so this is not a disagreement.
    unseen <- setdiff(names(line)[line %in% held$elementid[held$file == f]],
                      names(parts))
    if (!ok && diff[i] < 0 && length(unseen)) return(NULL)
    data.frame(file = f, ok = ok, gap = if (ok) 0 else diff[i])
  })) %||% none
}

# -- the balance sheet's subtotals --------------------------------------------

# More below a subtotal than the subtotal itself, or a line stated with two
# amounts. "unspecified remainder" is not among them: there the filing has left
# a detail out, which it may.
.SUBTOTAL_WRONG <- c("over-specified", "conflicting duplicates")

.subtotal_verdicts <- function(statement, basis) {
  none <- data.frame(file = character(), ok = logical(), gap = numeric())
  if (is.null(statement) || !nrow(statement) || !"basis" %in% names(statement))
    return(none)
  s <- statement[statement$basis %in% basis &
                   !statement$verdict %in% c("sides agree", "sides differ"), , drop = FALSE]
  if (!nrow(s)) return(none)
  do.call(rbind, lapply(split(as.data.frame(s), s$file), function(g) {
    bad <- g$verdict %in% .SUBTOTAL_WRONG
    r <- g$residual[bad]
    data.frame(file = g$file[1], ok = !any(bad),
               gap = if (any(bad)) r[which.max(abs(r))] else 0)
  }))
}

# The subtotals that are not the sum of what is below them, one row each.
.open_subtotals <- function(statement, basis, key) {
  cols <- c("elementid", "label", "total", "specified", "residual", "verdict", "file")
  s <- if (is.null(statement) || !nrow(statement)) NULL else
    statement[statement$basis %in% basis &
                statement$verdict %in% c(.SUBTOTAL_WRONG, "unspecified remainder"), ]
  if (is.null(s) || !nrow(s)) {
    s <- tibble::tibble(elementid = character(), label = character(),
                        total = numeric(), specified = numeric(),
                        residual = numeric(), verdict = character(),
                        file = character())
  }
  s <- tibble::as_tibble(s)[cols]
  i <- match(s$file, key$file)
  for (k in .KEYS) s[[k]] <- key[[k]][i]
  s <- s[order(!s$verdict %in% .SUBTOTAL_WRONG, -abs(s$residual)), ]
  .key_first(s)
}

# -- the income statement with its signs --------------------------------------

# What each line adds to the result for the year, from the signs the cascade
# solved. A subtotal adds nothing, nor does a line that only itemises another,
# so the column sums to the result. Where it would not -- a step unsolved, or a
# line whose figure was settled differently -- it is NA for the whole filing:
# a sum that is nearly right is worse than none.
.contributions <- function(lines, cascade, basis) {
  out <- rep(NA_real_, nrow(lines))
  sg <- attr(cascade, "signs")
  if (is.null(sg) || !nrow(lines)) return(out)
  sg <- sg[sg$basis %in% basis, , drop = FALSE]
  at <- split(seq_len(nrow(lines)), lines$file)
  for (g in split(sg, sg$file)) {
    i <- at[[g$file[1]]]
    if (!length(i)) next
    # Presented both by nature and by function, either will do.
    for (s in split(g, g$statement)) {
      v <- numeric(length(i))
      k <- match(s$elementid, lines$elementid[i])
      if (anyNA(k) || anyNA(s$sign)) next
      v[k] <- s$sign * lines$value[i][k]
      # To the result for the year and no further: a share of it belonging to
      # the minority is printed beneath, and the cascade goes on to it.
      end <- match("ProfitLoss", lines$elementid[i])
      total <- if (is.na(end)) s$total[1] else lines$value[i][end]
      if (abs(sum(v) - total) > s$room[1] && !is.na(end))
        v[lines$code[i] >= lines$code[i][end]] <- 0
      if (abs(sum(v) - total) <= s$room[1]) { out[i] <- v; break }
    }
  }
  out
}
