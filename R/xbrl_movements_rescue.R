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

# `rows` is one filing's schedule as tagged, `d` its facts. Returns the
# schedule with `flip`, -1 on a balance whose sign was turned.
.rescue_blocks <- function(rows, d, end, tol = 1) {
  rows$flip <- 1
  key <- paste(rows$category, rows$class, rows$layer, sep = "\r")
  rare <- d[d$elementid %in% .RARE_MOVEMENTS$elementid & d$enddate %in% end &
              !is.na(d$value) & d$value != 0, , drop = FALSE]
  rare <- rare[!duplicated(paste(rare$elementid, rare$class, rare$value)), , drop = FALSE]

  out <- lapply(split(seq_len(nrow(rows)), factor(key, unique(key))), function(i) {
    g <- rows[i, , drop = FALSE]
    open <- which(g$item == "opening")
    close <- which(g$item == "closing")
    if (length(open) != 1 || length(close) != 1 || g$layer[1] == "carrying") return(g)

    closes <- function(z) {
      v <- z$value[!z$item %in% c("opening", "closing")]
      v <- v[abs(v) > tol]
      gap <- z$value[z$item == "closing"] - z$value[z$item == "opening"]
      length(.sign_fits(v, gap, max(tol, .room("decimals", z$decimals, z$value)))) > 0
    }
    if (closes(g)) return(g)

    # One balance below zero and the other above: the same amount cannot have
    # been owed to the asset at one end of the year and by it at the other.
    ends <- c(open, close)
    turned <- g
    if (prod(sign(g$value[ends])) < 0) {
      j <- ends[g$value[ends] < 0]
      turned$value[j] <- -turned$value[j]
      turned$flip[j] <- -1
      if (closes(turned)) return(turned)
    }

    m <- .RARE_MOVEMENTS[.RARE_MOVEMENTS$category == g$category[1] &
                           .RARE_MOVEMENTS$layer == g$layer[1], , drop = FALSE]
    e <- rare[rare$elementid %in% m$elementid &
                (rare$class %in% g$class[1]), , drop = FALSE]
    if (!nrow(e)) return(g)
    e$item <- m$item[match(e$elementid, m$elementid)]
    for (base in if (any(turned$flip < 0)) list(g, turned) else list(g))
      for (n in seq_len(min(2L, nrow(e))))
        for (pick in utils::combn(nrow(e), n, simplify = FALSE)) {
          z <- .with_movements(base, e[pick, , drop = FALSE])
          if (closes(z)) return(z)
        }
    g
  })
  do.call(rbind, unname(out))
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
  assign(category, unique(el), envir = .ASSET_LINES)
  unique(el)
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

# A figure of the balance sheet: undimensioned, and stated with one amount.
.balance_line <- function(d, elementid, when) {
  v <- unique(d$value[d$elementid %in% elementid & d$instant %in% when &
                        is.na(d$dimensions)])
  if (length(v) == 1) v else NA_real_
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
.correct_closing <- function(out, d, end) {
  for (cat in unique(out$category)) {
    total <- .balance_line(d, .ASSET_TOTAL[[cat]], end)
    i <- which(out$category == cat & out$layer == "carrying" &
                 out$item == "closing" & !is.na(out$class))
    if (is.na(total) || total == 0 || !length(i)) next
    lines <- .left_out_lines(out, d, cat, end)
    fits <- function(v) any(abs(sum(v) - total) <= 1,
                            abs(sum(v, lines) - total) <= 1)
    v <- out$value[i]
    if (fits(v)) next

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
    } else if (any(v != 0) && fits(v * 1000)) {
      # The whole note where its layers are in the same unit, or the one line.
      whole <- if (all(abs(own - v) <= 1)) which(out$category == cat) else i
      out$value[whole] <- out$value[whole] * 1000
      out$flip[whole] <- out$flip[whole] / 1000
    }
  }
  out
}

# The balance sheet lines of a category that no class of the note answers to,
# or one with movements and no balance.
.left_out_lines <- function(out, d, cat, when) {
  has <- out$category == cat & out$layer == "carrying" & out$item == "closing"
  el <- setdiff(.asset_lines(cat), out$class[has])
  v <- vapply(el, function(e) .balance_line(d, e, when), numeric(1))
  v[!is.na(v) & v != 0]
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
.add_missing_classes <- function(out, d, end, opens) {
  if (!any(!is.na(out$class))) return(out)
  add <- list()
  for (cat in names(.ASSET_TOTAL)) {
    lines <- .left_out_lines(out, d, cat, end)
    if (!length(lines)) next
    i <- which(out$category == cat & out$layer == "carrying" &
                 out$item == "closing")
    # A schedule for the category undivided leaves nothing out.
    if (all(is.na(out$class[i])) &&
        any(out$category == cat & is.na(out$class) & out$layer != "carrying")) next
    note <- sum(out$value[i][!is.na(out$class[i])])
    total <- .balance_line(d, .ASSET_TOTAL[[cat]], end)
    if (is.na(total) && note != 0) next
    if (is.na(total)) total <- sum(lines)
    el <- c(.ASSET_TOTAL[[cat]], names(lines))
    j <- match(el, d$elementid)
    room <- max(1, .room("decimals", c(out$decimals[i], d$decimals[j]),
                         c(out$value[i], d$value[j])))
    if (abs(note - total) <= room || abs(note + sum(lines) - total) > room) next

    for (class in names(lines)) {
      open <- NA_real_
      for (w in seq_along(opens)) {
        open <- .balance_line(d, class, opens[w])
        if (!is.na(open)) break
      }
      r <- out[rep(1L, 2L), , drop = FALSE]
      r$category <- cat
      r$class <- class
      r$layer <- "carrying"
      r$item <- c("opening", "closing")
      r$value <- c(open, lines[[class]])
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
  i <- d$elementid %in% .PANEL_VARS$depreciation$el & d$enddate %in% end &
    is.na(d$dimensions)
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
