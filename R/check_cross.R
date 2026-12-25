# Between the statements
#
# Each statement can add up and still not belong with the others. These hold
# the income statement against the balance sheet and against the fixed asset
# note, and the notes against themselves (check_notes.R). Unlike a subtotal,
# none of these is certain: equity also moves for reasons a small filing states
# only in words, and a note may leave a class out. So each is its own column
# with the amount it is off by, and none of them counts in `all_passed`.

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

# Lines of the balance sheet whose own change moves equity: what the owners
# have paid in, and the reserves that are adjusted past the income statement.
# Retained earnings are not among them, because their change is the thing to be
# explained, nor is the reserve under the equity method, which is filled from
# the result.
.PAID_IN <- c("ContributedCapital", "SharePremium")
.OWN_RESERVES <- c("RevaluationReserve", "ReserveForCurrentValueOfHedging",
                   "ReserveForCurrentValueAdjustmentsOfCurrencyGains")

# With this many ways to explain a change, does it still catch an error? Put
# into the closing equity of 600 filings that pass, an error of 9,000, of
# 100,000 or of 14 per cent went unnoticed twice in 1,800.

# The columns per filing, for the files given and in that order.
.cross_checks <- function(x, basis, files, statement = NULL, movements = NULL,
                          notes = NULL) {
  d <- x[x$basis %in% basis & !is.na(x$value) & !is.na(x$period_end), , drop = FALSE]
  eq <- .equity_bridge(d)
  dep <- .depreciation_tie(d, movements)
  sub <- .subtotal_verdicts(statement, basis)
  note <- .note_verdicts(notes %||% .check_notes(d), basis, files)
  e <- match(files, eq$file)
  p <- match(files, dep$file)
  s <- match(files, sub$file)
  tibble::tibble(
    file = files,
    equity_explained = eq$ok[e], equity_explained_by = eq$by[e],
    equity_gap = eq$gap[e],
    depreciation_matches_note = dep$ok[p], depreciation_gap = dep$gap[p],
    subtotals_add_up = sub$ok[s], subtotal_gap = sub$gap[s],
    notes_add_up = note$notes_add_up, notes_gap = note$notes_gap,
    distribution_adds_up = note$distribution_adds_up,
    distribution_gap = note$distribution_gap)
}

.CROSS_CHECKS <- c("equity_explained", "equity_explained_by", "equity_gap",
                   "depreciation_matches_note", "depreciation_gap",
                   "subtotals_add_up", "subtotal_gap", "notes_add_up", "notes_gap",
                   "distribution_adds_up", "distribution_gap")

# -- opening equity, the result, and what else moved it -----------------------

.equity_bridge <- function(d) {
  none <- data.frame(file = character(), ok = logical(), by = character(),
                     gap = numeric())
  d <- .plain(d, c("file", "elementid", "value", "instant", "enddate", "period_start",
                   "period_end", "prev_end", "decimals", "dimensions",
                   "explicit_member", "is_line"))
  d <- d[d$elementid %in% c("Equity", "ProfitLoss", unlist(.EQUITY_MOVES),
                            .PAID_IN, .OWN_RESERVES,
                            "ProposedDividendRecognisedInEquity",
                            "ProposedExtraordinaryDividendRecognisedInEquity"), ,
         drop = FALSE]
  # A statement of changes in equity is tagged per class of equity, often with
  # no total. `class` is that class where it is the only breakdown.
  d$class <- rep("", nrow(d))
  parts <- which(!d$is_line %in% TRUE)
  d$class[parts] <- .equity_class(d$explicit_member[parts], d$dimensions[parts])
  d <- d[!is.na(d$class) & !d$class %in% "AllClassesOfEquityMember", , drop = FALSE]
  if (!nrow(d)) return(none)

  # Of 3,973 filings in the corpus that could be judged, 3,123 close with the
  # result for the year alone. Those are settled for all of them at once, and
  # .equity_one() takes the rest.
  files <- factor(d$file)
  f <- as.integer(files)
  n <- nlevels(files)
  at <- match(seq_len(n), f)
  day <- as.numeric(d$instant)
  end <- as.numeric(d$period_end)[at]
  start <- as.numeric(d$period_start)[at]
  first_at <- function(el, on) {
    i <- which(d$elementid == el & d$class == "" & on)
    d$value[i[match(seq_len(n), f[i])]]
  }
  one_at <- function(el, on) {
    v <- first_at(el, on)
    v[f[which(d$elementid == el & d$class == "" & on & d$value != v[f])]] <- NA
    v
  }
  closing <- one_at("Equity", day == end[f])
  profit <- one_at("ProfitLoss", is.na(day) & as.numeric(d$enddate) == end[f])
  # The opening balance is the comparative; some filers date it on the first
  # day of the year instead of the last day of the one before.
  opening <- rep(NA_real_, n)
  for (when in list(.as_days(d$prev_end, nrow(d))[at], start - 1, start))
    opening <- ifelse(is.na(opening), first_at("Equity", day == when[f]), opening)
  half <- pmax(0.5, .half_unit(d[["decimals"]], d$value))
  stated <- paste(f, d$elementid, d$value, d$class == "")
  precision <- function(el, v) half[match(paste(seq_len(n), el, v, TRUE), stated)]
  # Equity is itself a sum of lines rounded one by one, so it counts twice.
  room <- 2 * precision("Equity", closing) + 2 * precision("Equity", opening) +
    precision("ProfitLoss", profit)
  off <- abs(closing - opening - profit)
  settled <- which(off <= room)
  open <- which(off > room)

  rows <- split(seq_along(f), factor(f, levels = open))
  out <- rbind(
    data.frame(file = levels(files)[settled], ok = rep(TRUE, length(settled)),
               by = rep("profit", length(settled)), gap = numeric(length(settled))),
    do.call(rbind, lapply(rows, function(i) .equity_one(d[i, , drop = FALSE]))))
  rownames(out) <- NULL
  out
}

# The class of equity of each fact, NA where it is broken down by anything else
# as well. Whether it is the parent's or the group's is not a breakdown. Worked
# out once per combination: a filing repeats the same few.
.equity_class <- function(members, dims) {
  key <- paste(members, dims, sep = "\r")
  one <- !duplicated(key)
  class <- mapply(function(m, z) {
    keep <- !is.na(z) & !grepl("ConsolidatedSoloDimension$", z)
    k <- which(grepl("ClassesOfEquityDimension$", z))
    if (sum(keep) != 1 || !keep[k[1]] %in% TRUE) NA_character_ else
      sub("^.*:", "", m[k[1]])
  }, strsplit(as.character(members[one]), ";", fixed = TRUE),
  strsplit(as.character(dims[one]), ";", fixed = TRUE), USE.NAMES = FALSE)
  as.character(class)[match(key, key[one])]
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
  # A dividend paid during the year is often tagged only in the distribution
  # of the result.
  paid <- c(ProposedExtraordinaryDividendRecognisedInEquityMember = "extraordinary dividend",
            DistributionsMember = "distributions",
            ProposedDividendRecognisedInEquityMember = "dividend")
  for (m in names(paid)) {
    v <- own$value[own$elementid == "ProfitLoss" & own$class == m]
    if (length(v)) ways[[paste(paid[[m]], "in the distribution of the result")]] <- -abs(v[1])
  }
  # And a change in what the owners have paid in only in the balance sheet.
  # Where a movement is tagged it is the better account of the same amount.
  for (el in c(.PAID_IN, .OWN_RESERVES)) {
    at <- function(when) g$value[g$elementid == el & g$class == "" & !is.na(g$instant) &
                                   as.numeric(g$instant) == as.numeric(when)]
    now <- at(end)
    was <- at(open_day)
    if (length(now))
      ways[[paste("change in", el)]] <- now[1] - if (length(was)) was[1] else 0
  }
  ways <- ways[vapply(ways, function(z) any(z != 0), NA)]

  # What rounding allows: each of the three figures at its own precision, since
  # a comparative is often in thousands beside a year to the krone, and the
  # movements at that of the closing balance.
  precision <- function(el, v) {
    i <- which(g$elementid == el & g$class == "" & g$value == v)[1]
    .room("decimals", g$decimals[i], g$value[i], floor = 0.5)
  }
  unit <- precision("Equity", closing)
  # The statement of changes in equity has its own opening balance, by class.
  # It is the year's own figure, where the comparative may be a rounded one.
  by_class <- g[g$elementid == "Equity" & g$class != "" &
                  g$instant %in% g$period_start[1], , drop = FALSE]
  by_class <- by_class[!duplicated(by_class$class), , drop = FALSE]
  if (nrow(by_class) > 1) {
    # Some filers write the opening balances as credits, below zero.
    s <- sum(by_class$value)
    if (abs(-s - opening[1]) < abs(s - opening[1])) s <- -s
    # Near the comparative, or it is a table half tagged.
    near <- abs(s - opening) <= pmax(10, 0.5 * 10^3 * (abs(opening) %% 1000 == 0))
    if (any(near)) opening <- unique(c(opening, s))
  }
  for (o in opening) {
    gap <- closing - o - profit
    # Equity is itself a sum of lines rounded one by one, so it counts twice.
    room <- 2 * unit + 2 * precision("Equity", o) + precision("ProfitLoss", profit)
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
  d <- .plain(d, c("file", "elementid", "value", "instant", "enddate", "period_end",
                   "decimals", "explicit_member", "is_line"))
  ch <- movements$layer %in% "depreciation" & movements$item %in% "charge" &
    !is.na(movements$value)
  # What was worked out from the income statement cannot be held against it.
  if ("source" %in% names(movements))
    ch <- ch & !movements$source %in% "derived: income statement"
  ch <- .plain(movements, c("file", "category", "class", "value"))[ch, , drop = FALSE]
  year <- is.na(d$instant) & d$enddate == d$period_end
  inc <- d[which(d$elementid %in% .PANEL_VARS$depreciation$el & d$is_line %in% TRUE & year), ,
           drop = FALSE]
  files <- intersect(ch$file, inc$file)
  if (!length(files)) return(none)
  n <- length(files)
  ch <- ch[ch$file %in% files, , drop = FALSE]
  inc <- inc[inc$file %in% files & !duplicated(inc[c("file", "value")]), , drop = FALSE]

  # What the note has in all: the classes summed, or the one undivided figure
  # of a category, never both.
  cats <- names(.ASSET_TOTAL)
  f <- match(ch$file, files)
  part <- match(ch$category, cats) * n + f
  whole <- is.na(ch$class)
  use <- ifelse(whole, !part %in% part[!whole] & !duplicated(part), TRUE)
  noted <- .sum_by(abs(ch$value[use]), f[use], n)

  # An impairment may stand beside the year's depreciation in the note and
  # inside it in the income statement.
  imp <- d[which(d$elementid %in% c("ImpairmentLossesOfPropertyPlantAndEquipment",
                                    "ImpairmentLossesOfIntangibleAssets") &
                   year & d$value != 0 & d$file %in% files), , drop = FALSE]
  imp <- imp[!duplicated(imp[c("file", "elementid", "explicit_member", "value")]), , drop = FALSE]
  imp <- .sum_by(abs(imp$value), match(imp$file, files), n)

  # The income statement may give more than one amount. The nearest is meant.
  r <- match(inc$file, files)
  diff <- noted[r] - abs(inc$value)
  diff <- ifelse(abs(diff + imp[r]) < abs(diff), diff + imp[r], diff)
  o <- order(r, abs(diff))
  o <- o[!duplicated(r[o])]
  diff <- diff[o]
  dec <- inc[["decimals"]][o]
  room <- pmax(1, .half_unit(dec, inc$value[o]) +
                 .sum_by(.half_unit(dec[f], ch$value), f, n))
  ok <- abs(diff) <= room

  # Short, and the note says nothing of assets the balance sheet has: there
  # the rest may be, so this is not a disagreement. Nor is it where the note
  # leaves out a class, such as the ships.
  held <- which(d$elementid %in% .ASSET_TOTAL & d$is_line %in% TRUE & d$value != 0 &
                  !is.na(d$instant) & d$file %in% files)
  held <- match(d$elementid[held], .ASSET_TOTAL) * n + match(d$file[held], files)
  unseen <- seq_len(n) %in% ((setdiff(held, part) - 1) %% n + 1)
  part_only <- files %in% c(
    movements$file[which(movements[["covers_fixed_assets"]] %in% FALSE)],
    movements$file[which(movements[["covers_balance"]] %in% FALSE)],
    movements$file[which(movements[["source"]] %in% "balance sheet")])
  keep <- ok | diff >= 0 | !(unseen | part_only)
  data.frame(file = files, ok = ok, gap = ifelse(ok, 0, diff))[keep, , drop = FALSE]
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
  files <- sort(unique(s$file))
  # The largest of each filing's.
  bad <- which(s$verdict %in% .SUBTOTAL_WRONG)
  bad <- bad[order(-abs(s$residual[bad]))]
  worst <- bad[match(files, s$file[bad])]
  data.frame(file = files, ok = is.na(worst),
             gap = ifelse(is.na(worst), 0, s$residual[worst]))
}

# The subtotals that are not the sum of what is below them, one row each: in
# the balance sheet, in the notes and in the distribution of the result.
.open_subtotals <- function(statement, notes, basis, key) {
  cols <- c("statement", "elementid", "label", "total", "specified", "residual",
            "verdict", "file")
  pick <- function(d, on, where, verdict) {
    d <- as.data.frame(d)[which(d$basis %in% basis & on), , drop = FALSE]
    d$statement <- rep_len(where, nrow(d))
    if (!is.null(verdict)) d$verdict <- rep_len(verdict, nrow(d))
    d[cols]
  }
  s <- list(data.frame(
    statement = character(), elementid = character(), label = character(),
    total = numeric(), specified = numeric(), residual = numeric(),
    verdict = character(), file = character()))
  if (NROW(statement))
    s$balance <- pick(statement, statement$verdict %in%
                        c(.SUBTOTAL_WRONG, "unspecified remainder"),
                      "balance sheet", NULL)
  if (NROW(notes)) {
    dist <- notes$statement == "ProposedDistributionOfResults"
    s$notes <- pick(notes, !notes$adds_up & !dist, "notes", "does not add up")
    s$dist <- pick(notes, !notes$adds_up & dist, "distribution of the result",
                   "does not add up")
  }
  s <- tibble::as_tibble(do.call(rbind, unname(s)))
  i <- match(s$file, key$file)
  for (k in .KEYS) s[[k]] <- key[[k]][i]
  s <- s[order(s$verdict == "unspecified remainder", -abs(s$residual), s$cvr,
               s$period_end, method = "radix"), ]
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
