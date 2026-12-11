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
.missing_classes <- function(x, files, basis, movements) {
  lines <- c(.asset_lines("tangible"), .asset_lines("intangible"))
  b <- x[x$file %in% files & x$elementid %in% lines & x$basis %in% basis &
           x$is_line %in% TRUE & !is.na(x$value) & x$value != 0 &
           x$instant == x$period_end, c("file", "elementid")]
  b <- unique(b[!is.na(b$file), ])
  if (!nrow(b)) return(stats::setNames(character(), character()))
  has <- paste(movements$file, movements$class)
  b <- b[!paste(b$file, b$elementid) %in% has, , drop = FALSE]
  vapply(split(b$elementid, b$file), function(e) paste(sort(e), collapse = ", "), "")
}
