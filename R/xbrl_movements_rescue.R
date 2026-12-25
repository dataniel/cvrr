# A block of the note that does not close as tagged
#
# Two things explain most of them, measured on the 76 blocks of a 4,304-filing
# corpus that did not close. The balance carried forward has the wrong sign: a
# filer writes accumulated depreciation as 3,689,000 at the start of the year
# and -3,991,000 at the end. Or a movement is tagged with an element that few
# use: an impairment beside the depreciation, what came with a merger, a change
# of accounting policy.
#
# Both are tried only on a block that does not close, and kept only if it then
# does. The block's own arithmetic is the evidence; without it nothing moves.

# The rare movements. Not in .MOVEMENT_MAP, because where the block closes
# without them they are a detail of a figure already there -- adding the
# impairment to a charge that includes it would break the block.
.RARE_MOVEMENTS <- rbind(
  .mv("tangible", "cost", "disposals", "duration",
      "DisposalsOfPropertyPlantAndEquipmentInProgressAndPrepaymentsForPropertyPlantAndEquipment"),
  .mv("tangible", "cost", "adjustments", "duration",
      "IncreaseDecreaseOfPropertyPlantAndEquipmentThroughChangesInAccountingPolicies",
      "IncreaseDecreaseOfPropertyPlantAndEquipmentThroughNetExchangeDifferences"),
  .mv("tangible", "depreciation", "charge", "duration",
      "ImpairmentLossesOfPropertyPlantAndEquipment"),
  .mv("tangible", "depreciation", "additions", "duration",
      "ImpairmentLossesAndDepreciationOfAdditionsToPropertyPlantAndEquipmentThroughMergersAndBusinessCombinations"),
  .mv("tangible", "depreciation", "reversals", "duration",
      "ReversalsOfImpairmentLossesOfPropertyPlantAndEquipmentFromPreviousPeriods",
      "ImpairmentLossesAndDepreciationsOfDisposalsOfPropertyPlantAndEquipmentByDivisionAndSaleOfOtherCompany"),
  .mv("tangible", "depreciation", "adjustments", "duration",
      "IncreaseDecreaseOfImpairmentLossesAndDepreciationOfPropertyPlantAndEquipmentThroughChangesInAccountingPolicies",
      "IncreaseDecreaseOfImpairmentLossesAndDepreciationOfPropertyPlantAndEquipmentThroughNetExchangeDifferences",
      "IncreaseDecreaseOfImpairmentLossesAndAmortisationOfPropertyPlantAndEquipmentThroughNetExchangeDifferences"),
  .mv("tangible", "revaluation", "additions", "duration",
      "RevaluationOfAdditionsToPropertyPlantAndEquipmentThroughMergersAndBusinessCombinations"),
  .mv("tangible", "revaluation", "transfers", "duration",
      "TransferRevaluationOfPropertyPlantAndEquipment"),
  .mv("tangible", "revaluation", "reversals", "duration",
      "RevaluationsOfDisposalsOfPropertyPlantAndEquipmentByDivisionAndSaleOfOtherCompany"),
  .mv("tangible", "revaluation", "adjustments", "duration",
      "IncreaseDecreaseOfRevaluationsOfPropertyPlantAndEquipmentThroughChangesInAccountingPolicies",
      "IncreaseDecreaseOfRevaluationsOfPropertyPlantAndEquipmentThroughNetExchangeDifferences"),
  .mv("intangible", "cost", "disposals", "duration",
      "DisposalsOfIntangibleAssetsByDivisionAndSaleOfOtherCompany",
      "DecreaseOfIntangibleAssets"),
  .mv("intangible", "cost", "adjustments", "duration",
      "IncreaseDecreaseOfIntangibleAssetsThroughChangesInAccountingPolicies",
      "IncreaseDecreaseOfIntangibleAssetsThroughNetExchangeDifferences"),
  .mv("intangible", "depreciation", "charge", "duration",
      "ImpairmentLossesOfIntangibleAssets"),
  .mv("intangible", "depreciation", "additions", "duration",
      "ImpairmentLossesAndAmortisationOfAdditionsToIntangibleAssetsThroughMergersAndBusinessCombinations"),
  .mv("intangible", "depreciation", "reversals", "duration",
      "ImpairmentLossesAndAmortisationOfDisposedIntangibleAssets",
      "ReversalOfAmortisationOnTotalDecreaseOfIntangibleAssets",
      "ImpairmentLossesAndDepreciationsOfDisposalsOfIntangibleAssetsOnDemergerAndSaleOfOtherEnterprise"),
  .mv("intangible", "depreciation", "transfers", "duration",
      "TransferImpairmentLossesAndAmortisationOfIntangibleAssets"),
  .mv("intangible", "depreciation", "adjustments", "duration",
      "IncreaseDecreaseOfImpairmentLossesAndAmortisationOfIntangibleAssetsThroughChangesInAccountingPolicies",
      "IncreaseDecreaseOfImpairmentLossesAndAmortisationOfIntangibleAssetsThroughNetExchangeDifferences")
)

# `rows` is the schedule of every filing as tagged, `d` the facts. Returns the
# schedule block by block, with `flip`, -1 on a balance whose sign was turned.
.rescue_blocks <- function(rows, d, filing, tol = 1) {
  rows$flip <- 1
  block <- .block_of(rows)
  o <- order(block)
  rows <- rows[o, , drop = FALSE]
  block <- block[o]
  n <- max(block)
  rows <- .turn_depreciation(rows, block, n)
  ends <- .block_ends(rows, block, n)
  open <- rows$value[ends$open]
  close <- rows$value[ends$close]
  first <- match(seq_len(n), block)
  judged <- !is.na(open) & !is.na(close) & rows$layer[first] != "carrying"
  move <- which(!rows$item %in% c("opening", "closing") & abs(rows$value) > tol)
  room <- pmax(tol, .sum_by(.half_unit(rows$decimals, rows$value), block, n))
  closes <- .block_signs(rows$value[move], block[move],
                         ifelse(judged, close - open, NA), room)$fits > 0

  # Only two kinds can be helped, and a block that does not close and is of
  # neither is left as it is.
  rare <- d[which(d$elementid %in% .RARE_MOVEMENTS$elementid & d$value != 0 &
                    as.numeric(d$enddate) == filing$end[d$filing]), , drop = FALSE]
  rare <- rare[!duplicated(paste(rare$filing, rare$elementid, rare$class, rare$value)), ,
               drop = FALSE]
  kind <- .RARE_MOVEMENTS[match(rare$elementid, .RARE_MOVEMENTS$elementid), ]
  rare$item <- kind$item
  rare_key <- paste(rare$filing, kind$category, rare$class, kind$layer, sep = "\r")
  key <- paste(rows$filing, rows$category, rows$class, rows$layer, sep = "\r")[first]
  look <- which(judged & !closes & (open * close < 0 | key %in% rare_key))
  if (!length(look)) return(rows)

  mended <- lapply(look, function(b)
    .rescue_one(rows[block == b, , drop = FALSE],
                rare[rare_key == key[b], , drop = FALSE], tol))
  rows <- rbind(rows[!block %in% look, , drop = FALSE], do.call(rbind, mended))
  block <- c(block[!block %in% look], rep(look, vapply(mended, nrow, 1L)))
  rows[order(block), , drop = FALSE]
}

# Depreciation filed below zero, at both ends of the year or at the one there
# is, as it stands in the printed note. It closes as well that way, but it is a
# sum of what was written off, and is taken from the cost: with its sign, the
# carrying amount worked out for the start of the year was the cost and the
# depreciation together. 9 companies of the corpus file it so.
.turn_depreciation <- function(rows, block, n) {
  bal <- rows$layer == "depreciation" & rows$item %in% c("opening", "closing")
  below <- tabulate(block[bal & rows$value < 0], n) > 0 & tabulate(block[bal & rows$value > 0], n) == 0
  i <- which(bal & below[block] & rows$value != 0)
  rows$value[i] <- -rows$value[i]
  rows$flip[i] <- -1
  rows
}

.rescue_one <- function(g, rare, tol) {
  closes <- function(z) {
    v <- z$value[!z$item %in% c("opening", "closing")]
    v <- v[abs(v) > tol]
    gap <- z$value[z$item == "closing"] - z$value[z$item == "opening"]
    length(.sign_fits(v, gap, max(tol, .room("decimals", z$decimals, z$value)))) > 0
  }

  # One balance below zero and the other above: the same amount cannot have
  # been owed to the asset at one end of the year and by it at the other.
  ends <- which(g$item %in% c("opening", "closing"))
  turned <- g
  if (prod(sign(g$value[ends])) < 0) {
    j <- ends[g$value[ends] < 0]
    turned$value[j] <- -turned$value[j]
    turned$flip[j] <- -1
    if (closes(turned)) return(turned)
  }

  if (!nrow(rare)) return(g)
  for (base in if (any(turned$flip < 0)) list(g, turned) else list(g))
    for (n in seq_len(min(2L, nrow(rare))))
      for (pick in utils::combn(nrow(rare), n, simplify = FALSE)) {
        z <- .with_movements(base, rare[pick, , drop = FALSE])
        if (closes(z)) return(z)
      }
  g
}

# A movement goes into the row of its kind where the block has one: two rows
# for one line of the note would count it twice in a pivot.
.with_movements <- function(g, e) {
  for (k in seq_len(nrow(e))) {
    j <- which(g$item == e$item[k])
    if (length(j)) {
      # An amount of the same kind, so in the same direction.
      way <- if (g$value[j[1]] < 0) -1 else 1
      nil <- g$value[j[1]] == 0
      g$value[j[1]] <- g$value[j[1]] + way * abs(e$value[k])
      g$elementid[j[1]] <- if (nil) e$elementid[k] else NA_character_
    } else {
      r <- g[1, , drop = FALSE]
      r$item <- e$item[k]
      r$label <- .movement_label(r$layer, r$item)
      r$elementid <- e$elementid[k]
      r$value <- e$value[k]
      r$decimals <- if (is.null(e$decimals)) NA_character_ else e$decimals[k]
      r$flip <- 1
      at <- which(g$item == "closing")
      g <- rbind(g[seq_len(at - 1L), ], r, g[at:nrow(g), ])
    }
  }
  g
}

# The lines the balance sheet divides the category into, by element name --
# which is also the name of the class in the note.
.asset_lines <- function(category) {
  hit <- .ASSET_LINES[[category]]
  if (!is.null(hit)) return(hit)
  total <- c(tangible = "PropertyPlantAndEquipment",
             intangible = "IntangibleAssets")[[category]]
  l <- cvrr::cvrr_line
  l <- unique(l[grepl("BalanceSheet", l$statement) & !l$abstract, c("statement", "code", "elementid")])
  at <- unique(l[l$elementid == total, c("statement", "code")])
  el <- unlist(lapply(seq_len(nrow(at)), function(i)
    l$elementid[l$statement == at$statement[i] &
                  startsWith(l$code, paste0(at$code[i], "."))]))
  el <- unique(el[!is.na(el)])
  assign(category, el, envir = .ASSET_LINES)
  el
}
.ASSET_LINES <- new.env(parent = emptyenv())

# The classes the balance sheet has and the note does not, with a figure.
.missing_classes <- function(x, files, basis, movements, failing = files) {
  lines <- c(.asset_lines("tangible"), .asset_lines("intangible"))
  b <- x[x$file %in% files & x$elementid %in% lines & x$basis %in% basis &
           x$is_line %in% TRUE & !is.na(x$value) & x$value != 0 &
           x$instant == x$period_end, c("file", "elementid")]
  b <- unique(as.data.frame(b[!is.na(b$file), ]))
  # A class put in from the balance sheet is one the note does not have.
  movements <- as.data.frame(movements)
  put <- if (is.null(movements$source)) logical(nrow(movements)) else
    movements$source %in% "balance sheet"
  has <- paste(movements$file, movements$class)[!put]
  b <- b[b$file %in% failing & !paste(b$file, b$elementid) %in% has, , drop = FALSE]
  if (any(put))
    b <- unique(rbind(b, data.frame(file = movements$file[put],
                                    elementid = movements$class[put])))
  b <- b[b$file %in% files, , drop = FALSE]
  if (!nrow(b)) return(stats::setNames(character(), character()))
  vapply(split(b$elementid, b$file), function(e) paste(sort(e), collapse = ", "), "")
}


# The two totals of the balance sheet the note is held against.
.ASSET_TOTAL <- c(tangible = "PropertyPlantAndEquipment",
                  intangible = "IntangibleAssets")

# What the balance sheet says of each asset line on the day `when` of its
# filing, one row per filing: a line of the statement, stated with one amount.
# The group's lines are tagged as the group's, and are lines all the same: taken
# without a dimension only, no note of a group was ever held against its
# balance sheet.
.balance_lines <- function(d, when) {
  elements <- unique(c(unname(.ASSET_TOTAL), .asset_lines("tangible"),
                       .asset_lines("intangible")))
  out <- matrix(NA_real_, length(when), length(elements),
                dimnames = list(NULL, elements))
  i <- which(.is_statement_line(d$dimensions) & d$elementid %in% elements &
               as.numeric(d$instant) == when[d$filing])
  at <- cbind(d$filing[i], match(d$elementid[i], elements))
  out[at] <- d$value[i]
  out[at[out[at] != d$value[i], , drop = FALSE]] <- NA
  out
}

# The balance sheet lines of a category that no class of the note answers to,
# or one with movements and no balance. `balance` is one filing's, by line.
.left_out_lines <- function(rows, balance, cat) {
  has <- rows$category == cat & rows$layer == "carrying" & rows$item == "closing"
  v <- balance[setdiff(.asset_lines(cat), rows$class[has])]
  v[!is.na(v) & v != 0]
}

# The classes' carrying amounts, where they do not add up to the balance sheet
#
# The filing states the figure twice, as a class of the note and inside the
# balance sheet total, so a correction has something to be held against: it is
# kept only where the classes then add up to that total. Three are tried, and
# combinations of the first two with the third:
#
# * cost less depreciation instead of the carrying amount tagged, as where the
#   two years were added together, or the amount was entered as a credit;
# * the note in thousands under a balance sheet in kroner.
#
# The lines the note leaves out count as they stand in the balance sheet.
.correct_closing <- function(rows, d, filing) {
  balance <- .balance_lines(d, filing$end)
  for (cat in names(.ASSET_TOTAL)) {
    closing <- which(rows$category == cat & rows$layer == "carrying" &
                       rows$item == "closing" & !is.na(rows$class))
    if (!length(closing)) next
    total <- balance[, .ASSET_TOTAL[[cat]]]
    sums <- .sum_by(rows$value[closing], rows$filing[closing], nrow(filing))
    off <- which(!is.na(total) & total != 0 & abs(sums - total) > 1)
    for (f in intersect(off, rows$filing[closing])) {
      here <- which(rows$filing == f)
      rows[here, ] <- .correct_one(rows[here, , drop = FALSE], cat, total[f],
                                   balance[f, ])
    }
  }
  rows
}

.correct_one <- function(out, cat, total, balance) {
  i <- which(out$category == cat & out$layer == "carrying" &
               out$item == "closing" & !is.na(out$class))
  lines <- .left_out_lines(out, balance, cat)
  fits <- function(v) any(abs(sum(v) - total) <= 1,
                          abs(sum(v, lines) - total) <= 1)
  v <- out$value[i]
  if (fits(v)) return(out)

  # What the class's own layers say it should be.
  own <- vapply(i, function(k) {
    at <- function(layer) {
      z <- out$value[out$category == cat & out$class %in% out$class[k] &
                       out$item == "closing" & out$layer == layer &
                       out$source == "reported"]
      if (length(z) == 1) z else NA_real_
    }
    z <- c(at("cost"), at("depreciation"), at("revaluation"))
    if (is.na(z[1])) return(NA_real_)
    z[is.na(z)] <- 0
    z[1] - z[2] + z[3]
  }, numeric(1))
  own <- ifelse(is.na(own), v, own)

  if (fits(own)) {
    new <- which(abs(own - v) > 1)
    out$value[i[new]] <- own[new]
    out$source[i[new]] <- "derived: layers"
    out$elementid[i[new]] <- NA_character_
    # A depreciation worked out from the amount that was wrong goes with it.
    out$value[out$category == cat & out$class %in% out$class[i[new]] & out$item == "closing" &
                out$layer == "depreciation" & out$source == "derived: layers"] <- 0
  } else if (any(v != 0) && fits(v * 1000)) {
    # The whole note where its layers are in the same unit, or the one line.
    whole <- if (all(abs(own - v) <= 1)) which(out$category == cat) else i
    out$value[whole] <- out$value[whole] * 1000
    out$flip[whole] <- out$flip[whole] / 1000
  }
  out
}

# The classes a note leaves out, from the rest of the report
#
# A note may stop at buildings and fixtures where the balance sheet has ships.
# What the report says of them elsewhere is enough for a short schedule. The
# balance sheet has their carrying amount at both ends of the year, and the
# year's depreciation in the income statement, less what the note gives to the
# other classes, is theirs. What was bought, less what was sold, is then the
# change plus that depreciation.
#
# They are put in only where they close the gap: with them, the classes add up
# to the balance sheet total, which is a third figure. The depreciation is
# given only to a class that is alone in being left out. Held against the
# printed notes of four such reports, in which the ships were there all along
# and only untagged, depreciation and additions agreed to the krone in each.
.add_missing_classes <- function(rows, d, filing) {
  n <- nrow(filing)
  balance <- .balance_lines(d, filing$end)
  # The notes there can be something to add to: broken down by class, with a
  # line in the balance sheet that no class answers to, and short of the total.
  some_class <- tabulate(rows$filing[!is.na(rows$class)], n) > 0
  open <- logical(n)
  for (cat in names(.ASSET_TOTAL)) {
    i <- which(rows$category == cat & rows$layer == "carrying" &
                 rows$item == "closing" & !is.na(rows$class))
    left <- balance[, .asset_lines(cat), drop = FALSE]
    j <- match(rows$class[i], colnames(left))
    left[cbind(rows$filing[i], j)[!is.na(j), , drop = FALSE]] <- NA
    note <- .sum_by(rows$value[i], rows$filing[i], n)
    total <- balance[, .ASSET_TOTAL[[cat]]]
    open <- open | rowSums(left != 0, na.rm = TRUE) > 0 &
      ifelse(is.na(total), note == 0, abs(note - total) > 1)
  }
  look <- which(some_class & open)
  if (!length(look)) return(rows)

  opening <- .balance_lines(d, filing$prev)
  first_day <- .balance_lines(d, filing$start)
  opening[is.na(opening)] <- first_day[is.na(opening)]
  more <- lapply(look, function(f)
    .missing_in_one(rows[rows$filing == f, , drop = FALSE],
                    d[d$filing == f, , drop = FALSE], filing$end[f],
                    balance[f, ], opening[f, ]))
  out <- rbind(rows[!rows$filing %in% look, , drop = FALSE], do.call(rbind, more))
  out[order(out$filing), , drop = FALSE]
}

# One filing. `balance` and `opening` are its asset lines at the end of the
# year and at the start.
.missing_in_one <- function(out, d, end, balance, opening) {
  add <- list()
  for (cat in names(.ASSET_TOTAL)) {
    lines <- .left_out_lines(out, balance, cat)
    if (!length(lines)) next
    i <- which(out$category == cat & out$layer == "carrying" &
                 out$item == "closing")
    # A schedule for the category undivided leaves nothing out.
    if (all(is.na(out$class[i])) &&
        any(out$category == cat & is.na(out$class) & out$layer != "carrying")) next
    note <- sum(out$value[i][!is.na(out$class[i])])
    total <- balance[[.ASSET_TOTAL[[cat]]]]
    if (is.na(total) && note != 0) next
    if (is.na(total)) total <- sum(lines)
    el <- c(.ASSET_TOTAL[[cat]], names(lines))
    j <- match(el, d$elementid)
    room <- max(1, .room("decimals", c(out$decimals[i], d$decimals[j]),
                         c(out$value[i], d$value[j])))
    if (abs(note - total) <= room || abs(note + sum(lines) - total) > room) next

    for (class in names(lines)) {
      r <- out[rep(1L, 2L), , drop = FALSE]
      r$category <- cat
      r$class <- class
      r$layer <- "carrying"
      r$item <- c("opening", "closing")
      r$value <- c(opening[[class]], lines[[class]])
      r$elementid <- class
      r$decimals <- d$decimals[match(class, d$elementid)] %||% NA_character_
      r$source <- "balance sheet"
      add[[length(add) + 1L]] <- r[!is.na(r$value), , drop = FALSE]
    }
  }
  if (!length(add)) return(out)

  # Investment property is often at fair value, and its change is then mostly
  # not purchases.
  has_charge <- paste(out$category, out$class)[out$layer == "depreciation" &
                                                 out$item == "charge"]
  if (length(add) == 1 && nrow(add[[1]]) == 2 &&
      add[[1]]$class[1] != "InvestmentProperty" &&
      !paste(add[[1]]$category[1], add[[1]]$class[1]) %in% has_charge) {
    charge <- .charge_left(out, d, end)
    r <- add[[1]]
    if (!is.na(charge)) {
      e <- r
      e$layer <- c("depreciation", "carrying")
      e$item <- c("charge", "net additions")
      e$value <- c(charge, r$value[2] - r$value[1] + charge)
      e$elementid <- NA_character_
      e$source <- "derived: income statement"
      add <- list(r[1, ], e, r[2, ])
    }
  }
  add <- do.call(rbind, add)
  add$label <- .movement_label(add$layer, add$item)
  add$sign <- 1
  add$flip <- 1
  add$sign_source <- NA_character_
  add$reconciled <- NA
  # A note may have dated the closing amount at the start of the year. The
  # balance sheet has both, and stands for them.
  was <- out$layer == "carrying" &
    paste(out$category, out$class) %in% paste(add$category, add$class)
  rbind(out[!was, , drop = FALSE], add[names(out)])
}

# The year's depreciation the note does not account for: none below zero, and
# none where the income statement gives two amounts.
.charge_left <- function(out, d, end) {
  i <- which(d$elementid %in% .PANEL_VARS$depreciation$el &
               as.numeric(d$enddate) == end & .is_statement_line(d$dimensions))
  v <- unique(abs(d$value[i]))
  if (length(v) != 1) return(NA_real_)
  g <- out[out$layer == "depreciation" & out$item == "charge", , drop = FALSE]
  by_class <- !is.na(g$class)
  # A category given both ways is counted by its classes.
  keep <- by_class | !g$category %in% g$category[by_class]
  left <- v - sum(abs(g$value[keep]))
  room <- .room("decimals", c(d$decimals[i][1], g$decimals[keep]), c(v, g$value[keep]))
  if (left < -room) NA_real_ else max(left, 0)
}
