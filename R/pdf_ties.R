# The statements held against each other, as the filings are
#
# A cash flow can add up and still be wrong: an amount put under the wrong
# activity leaves every total as it was. In a filing that is a tagging error
# (check_cashflow() was written for a grant booked as a loan); in a PDF it is
# what a misread figure, or a figure read onto the wrong line, looks like. What
# shows it is the rest of the report: what the cash flow says was bought, paid
# out or borrowed is what the fixed asset note, the balance sheet and the
# equity say happened. These are the ties check_cashflow() and check_cross()
# make of a filing, made of the printed report.
#
# None of them is an identity. An asset may come on a lease and no cash go
# out, a debt may be converted to equity, a dividend may be paid that was
# never proposed. So they are judged within `rel` of the larger amount, as
# check_cashflow() judges them, and say which way a gap runs, for the
# direction tells a reason from a mistake. They count as advice: none of them
# makes a report unverified. A line in a PDF has no element, so each is found
# by the element its name gives it (pdf_elements.R) or by its words.

.PDF_TIE_CHECKS <- c("purchases as in the fixed asset note", "depreciation in the cash flow agrees",
                     "inventories as in the balance sheet", "debt as in the balance sheet",
                     "capital as in the balance sheet", "dividend as proposed", "equity carried forward")

# Words of the lines, Danish and English. A line is also found by its element.
.PDF_TIE <- list(
  buy_tangible = "(k.b|anskaffelse|erhvervelse|investering(er)?|tilgang) (af|i) (materielle|grunde|ejendom|bygning|driftsmidl|produktionsanl|skib|fart.j|inventar|maskiner|indretning)|(purchase|acquisition)s? of (property|tangible|plant|equipment|vessels?|ships?)",
  buy_intangible = "(k.b|anskaffelse|erhvervelse|investering(er)?|tilgang) (af|i) (immaterielle|goodwill|software|udviklings|r.ttigheder|kvoter)|(purchase|acquisition)s? of (intangible|goodwill|software)",
  buy_fixed = paste0("(k.b|anskaffelse|erhvervelse|investering(er)?|tilgang) (af|i) (an.gsaktiver|anl.gsaktiver)|",
                     "(purchase|acquisition)s? of (fixed|non-current) assets|immaterielle og materielle|",
                     "materielle og immaterielle|intangible and tangible|tangible and intangible|property, plant and equipment and intangible"),
  not_buy = "salg|afh.nd|sale|disposal|proceeds|finansielle|financial|v.rdipapir|securities|kapitalandel|datter|subsidiar|tilknyt|associat",
  depreciation = "afskriv|nedskriv|depreciation|amorti|impairment",
  not_depreciation = "skattem|for tax|tax depreciation|allowance|tilbagef.rt|reversal|gevinst|tab ved|gain|loss on",
  inventories_cf = "varebeholdning|varelager|lagerbeholdning|lagre\\b|inventor|stocks?\\b",
  inventories_bs = "^\\W*(varebeholdninger|varelager|lagerbeholdninger|lagre|inventories|stocks)( i ?alt| total)?\\W*$",
  raised = "optagelse af|optaget|provenu ved (optagelse|l.n)|nye l.n|indg.else af|proceeds from (borrow|loans|long|debt|mortgage)|raising of|new loans|borrowings? raised",
  repaid = "afdrag|indfrielse|tilbagebetal|nedbringelse af (g.ld|l.n|langfrist)|repayments?|redemption of",
  not_debt = "kassekredit|overtr.k|kortfrist(et|ede)? (bank|g.ld til)|overdraft|leasing ?(ydelse|betaling)|udl.n|loans? to\\b|tilgodehav|receivable",
  lt_debt = "^\\W*(langfristede g.ldsforpligtelser|langfristet g.ld|long-?term (liabilities|debt)|non-current liabilities)( i ?alt| total)?\\W*$",
  st_part = "kortfristet del af langfrist|n.ste .rs afdrag|afdrag (inden for|n.ste)|short-?term part of long|current portion of long",
  capital_cf = "kapitalforh.jelse|kapitalindskud|indskud af kapital|indbetalt kapital|capital increase|issue of (new )?shares|share issue|proceeds from (issu|shares)",
  capital_bs = "^\\W*(selskabs|virksomheds|aktie|anparts|andels|indskudt |grund)?kapital( i ?alt)?\\W*$|^\\W*(share|contributed|paid-in) capital( total)?\\W*$",
  premium_bs = "overkurs|share premium",
  dividend_cf = "udbytte|dividend|udlodning|distribution",
  not_dividend = "modtaget|received|fra (datter|tilknyt|associ)|from (subsidiar|associat)|indt.gt|income",
  proposed = "foresl.et udbytte|forslag til udbytte|udbytte for regnskabs.ret|proposed dividend|dividend proposed",
  treasury = "egne (aktier|anparter|kapitalandele)|treasury shares|own shares",
  equity = "^\\W*(egenkapital|equity|total equity)( i ?alt)?\\W*$")

# The checks of one report, in its accounts `a` and its fixed asset note
# `move`: each with ok, detail and the amount it is off by.
.pdf_tie_checks <- function(a, move, kr, rel = 0.05) {
  check <- .PDF_TIE_CHECKS
  ok <- stats::setNames(rep(NA, length(check)), check)
  detail <- stats::setNames(rep(NA_character_, length(check)), check)
  diff <- stats::setNames(rep(NA_real_, length(check)), check)
  kilo <- stats::setNames(rep(FALSE, length(check)), check)
  out <- function() list(ok = ok, detail = detail, diff = diff, thousand = kilo)
  if (is.null(a) || !nrow(a)) return(out())
  if (!"element" %in% names(a)) a$element <- NA_character_
  # Of the group and the parent one is held against itself: the one the cash
  # flow is of, or else the group.
  whose <- NULL
  if (length(unique(a$basis[a$part %in% "statement"])) > 1L) {
    whose <- unique(a$basis[a$part %in% "statement" & a$statement %in% "cash flow"])
    if (length(whose) != 1L) whose <- "consolidated"
    a <- a[a$basis %in% whose, , drop = FALSE]
  }
  low <- tolower(a$label)
  st <- a[a$part %in% "statement", , drop = FALSE]
  side <- function(kind) .pdf_first_table(st[st$statement %in% kind, , drop = FALSE])
  bs <- rbind(side("assets"), side("liabilities"))
  bs <- bs[!is.na(bs$year) & !is.na(bs$value), , drop = FALSE]
  # The first column of each year: the group's, where the parent's is beside it.
  bs <- bs[bs$column == stats::ave(bs$column, bs$statement, bs$year, FUN = min), , drop = FALSE]
  yrs <- sort(unique(bs$year), decreasing = TRUE)
  two <- length(yrs) >= 2L
  bl <- tolower(bs$label)
  # A line of the balance sheet in a year, the total where it has parts: the
  # largest of those it names. A line in one year only is nought in the other.
  bs_line <- function(el, pat, y, kind = c("assets", "liabilities")) {
    hit <- bs$statement %in% kind & (bs$element %in% el | .says(pat, bl))
    if (!any(hit)) return(NA_real_)
    v <- bs$value[hit & bs$year %in% y]
    if (!length(v)) 0 else v[which.max(abs(v))]
  }
  bs_change <- function(el, pat, kind = c("assets", "liabilities")) {
    if (!two) return(NA_real_)
    bs_line(el, pat, yrs[1], kind) - bs_line(el, pat, yrs[2], kind)
  }
  # This year's column of the cash flow and of its notes.
  cf <- rbind(.pdf_this_year(side("cash flow")),
              .pdf_this_year(a[a$part %in% "note" & a$statement %in% "cash flow", , drop = FALSE]))
  cf <- cf[!is.na(cf$value) & cf$value != 0, , drop = FALSE]
  cl <- tolower(cf$label)
  # The amount of the cash flow's line, as a magnitude: the largest that is
  # named so, for a note may set out the line.
  cf_line <- function(el, pat, not = NULL) {
    hit <- cf$element %in% el | .says(pat, cl)
    if (!is.null(not)) hit <- hit & !.says(not, cl)
    if (!any(hit)) return(NULL)
    x <- cf[hit, , drop = FALSE]
    x[which.max(abs(x$value)), , drop = FALSE]
  }
  unit <- max(c(1, a$unit), na.rm = TRUE)
  least <- 1.5 * unit + 1
  # A thousand apart, within the room of the tie: the unit of one of them was
  # read wrong, and that is no matter of the accounts. check_breakdown() reads
  # the ratio of a filing's figures for the same reason.
  thousand <- function(v, w) {
    if (!v || !w) return(FALSE)
    r <- max(v, w) / min(v, w)
    abs(r / 1000 - 1) <= rel
  }
  # Two magnitudes, one from the cash flow and one from elsewhere.
  judge <- function(what, v, w, said_v, said_w, why_smaller = NULL, why_larger = NULL) {
    v <- abs(v)
    w <- abs(w)
    if (v == 0 && w == 0) return()
    room <- max(least, rel * max(v, w))
    ok[what] <<- abs(v - w) <= room
    if (!ok[what]) {
      diff[what] <<- v - w
      kilo[what] <<- thousand(v, w)
      detail[what] <<- paste0(kr(v), " ", said_v, ", ", kr(w), " ", said_w,
                              if (thousand(v, w)) ": a thousand apart, so one of them was read in the wrong unit"
                              else if (v < w && !is.null(why_smaller)) paste0(": ", why_smaller)
                              else if (v > w && !is.null(why_larger)) paste0(": ", why_larger))
    }
  }

  # What was bought for cash is what the fixed asset note says was added. An
  # asset that came on a lease or with a company bought adds without cash;
  # cash spent on assets the note never received is the odd way round.
  if (nrow(move) && nrow(cf)) {
    add <- move[move$layer %in% c("cost", "carrying") & move$item %in% "additions" & !is.na(move$value), , drop = FALSE]
    if (is.null(add$basis)) add$basis <- rep("parent", nrow(add))
    if (any(add$basis %in% whose)) add <- add[add$basis %in% whose, , drop = FALSE]
    add <- add[!duplicated(paste(add$basis, add$category, add$class, add$heading, add$value)), , drop = FALSE]
    # A note for the group and another for the parent: each by itself, for the
    # cash flow is of one of them. A note may also stand twice in a report.
    added <- function(kind) {
      x <- add[add$category %in% kind, , drop = FALSE]
      if (!nrow(x)) return(numeric())
      unique(c(as.vector(tapply(abs(x$value), x$basis, sum)),
               as.vector(tapply(abs(x$value), paste(x$basis, x$file, x$page), sum))))
    }
    both <- paste(.PDF_TIE$not_buy, .PDF_TIE$buy_fixed, sep = "|")
    pairs <- list(
      list(cf_line("PurchaseOfPropertyPlantAndEquipmentClassifiedAsInvestingActivities",
                   .PDF_TIE$buy_tangible, both), added("tangible"), "tangible"),
      list(cf_line("PurchaseOfIntangibleAssetsClassifiedAsInvestingActivities",
                   .PDF_TIE$buy_intangible, both), added("intangible"), "intangible"),
      list(cf_line(character(), .PDF_TIE$buy_fixed, .PDF_TIE$not_buy),
           added(c("tangible", "intangible")), "fixed"))
    pairs <- pairs[vapply(pairs, function(p) !is.null(p[[1]]) && length(p[[2]]) > 0, NA)]
    # The general line only where neither kind has one of its own.
    if (length(pairs) > 1L) pairs <- pairs[vapply(pairs, function(p) p[[3]] != "fixed", NA)]
    if (length(pairs)) {
      gaps <- lapply(pairs, function(p) {
        v <- abs(p[[1]]$value)
        w <- p[[2]][which.min(abs(p[[2]] - v))]
        c(v = v, w = w, off = abs(v - w) > max(least, rel * max(v, w)))
      })
      bad <- vapply(gaps, function(g) g[["off"]] == 1, NA)
      ok["purchases as in the fixed asset note"] <- !any(bad)
      if (any(bad)) {
        g <- gaps[[which(bad)[1]]]
        p <- pairs[[which(bad)[1]]]
        diff["purchases as in the fixed asset note"] <- g[["v"]] - g[["w"]]
        kilo["purchases as in the fixed asset note"] <- thousand(g[["v"]], g[["w"]])
        detail["purchases as in the fixed asset note"] <- paste0(
          kr(g[["v"]]), " bought (", p[[1]]$label, ") in the cash flow, ", kr(g[["w"]]),
          " added to ", p[[3]], " assets in the note",
          if (thousand(g[["v"]], g[["w"]])) ": a thousand apart, so one of them was read in the wrong unit"
          else if (g[["v"]] < g[["w"]]) ": a lease, or assets that came with a company bought?"
          else ": cash spent on more than the note received, or a line misread?")
      }
    }
  }

  # The depreciation the cash flow adds back is the charge in the income
  # statement: one of its lines or the lines together.
  dep_cf <- cf[.says(.PDF_TIE$depreciation, cl) & !.says(.PDF_TIE$not_depreciation, cl), , drop = FALSE]
  inc <- .pdf_this_year(a[a$statement %in% "income" & .says(.PDF_TIE$depreciation, low) &
                            !.says(.PDF_TIE$not_depreciation, low) & !is.na(a$value) & a$value != 0, , drop = FALSE])
  if (nrow(dep_cf) && nrow(inc)) {
    is_st <- inc$part %in% "statement"
    cand <- unique(c(abs(inc$value), if (sum(is_st) > 1) sum(abs(inc$value[is_st]))))
    have <- unique(c(abs(dep_cf$value), if (nrow(dep_cf) > 1) sum(abs(dep_cf$value))))
    room <- 1.5 * unit + 1
    hit <- any(outer(have, cand, function(x, y) abs(x - y) <= room))
    ok["depreciation in the cash flow agrees"] <- hit
    if (!hit) {
      v <- abs(dep_cf$value[which.max(abs(dep_cf$value))])
      w <- cand[which.min(abs(cand - v))]
      diff["depreciation in the cash flow agrees"] <- v - w
      detail["depreciation in the cash flow agrees"] <- paste(kr(v), "added back in the cash flow,",
                                                              kr(w), "in the income statement")
    }
  }

  # The change in inventories is the change in the balance sheet, less what
  # came with a company bought.
  inv <- cf_line("DecreaseIncreaseInInventories", .PDF_TIE$inventories_cf)
  moved <- bs_change("Inventories", .PDF_TIE$inventories_bs, "assets")
  if (!is.null(inv) && !is.na(moved))
    judge("inventories as in the balance sheet", inv$value, moved,
          "in the cash flow", "change in the balance sheet")

  # Debt raised less debt repaid is what the long term debt, with the part of
  # it due within a year, moved by. As in check_cashflow(), short term bank
  # debt may be counted as borrowing, and a gap is named by its direction:
  # cash raised that the balance sheet does not owe is the one to look into.
  hit_r <- (cf$element %in% c(.CF$raised_all, .CF$raised) | .says(.PDF_TIE$raised, cl)) & !.says(.PDF_TIE$not_debt, cl)
  hit_p <- (cf$element %in% c(.CF$repaid_all, .CF$repaid) | .says(.PDF_TIE$repaid, cl)) &
    !.says(.PDF_TIE$not_debt, cl) & !hit_r
  # A note may set out the line: the statement's own lines first.
  pick <- function(hit) {
    x <- cf[hit, , drop = FALSE]
    if (any(x$part %in% "statement")) x <- x[x$part %in% "statement", , drop = FALSE]
    sum(abs(x$value[!duplicated(x$label)]))
  }
  if ((any(hit_r) || any(hit_p)) && two) {
    net <- pick(hit_r) - pick(hit_p)
    lt <- bs_change(.CF$debt[1], .PDF_TIE$lt_debt, "liabilities")
    sp <- bs_change(c(.CF$debt[2], "LongtermLiabilitiesOtherThanProvisionsDueInOneYear"),
                    .PDF_TIE$st_part, "liabilities")
    if (!is.na(lt)) {
      moved <- abs(lt) * sign(lt) + if (is.na(sp)) 0 else sp
      short <- bs_change(.CF$short_debt, "^$", "liabilities")
      readings <- c(narrow = net - moved,
                    `with short term bank debt` = if (!is.na(short)) net - moved - short else NA)
      readings <- readings[!is.na(readings)]
      gap <- readings[which.min(abs(readings))]
      room <- max(least, rel * max(abs(net), abs(moved)))
      ok["debt as in the balance sheet"] <- abs(gap) <= room
      if (!ok["debt as in the balance sheet"]) {
        diff["debt as in the balance sheet"] <- unname(gap)
        detail["debt as in the balance sheet"] <- paste0(
          kr(net), " borrowed less repaid in the cash flow, ", kr(moved),
          " change in long term debt in the balance sheet: ",
          if (gap > 0 && net > 0) "borrowed more than owed, as a grant booked as a loan, or a line misread"
          else if (gap > 0) "fell more than repaid: moved to short term or to equity?"
          else "owed more than borrowed: a lease, or debt that came with a company bought?")
      } else if (names(gap) != "narrow") detail["debt as in the balance sheet"] <- names(gap)
    }
  }

  # A capital increase for cash is what the share capital and the premium
  # moved by. Equity may grow without cash, by debt converted.
  cap <- cf_line("CashCapitalIncrease", .PDF_TIE$capital_cf)
  if (!is.null(cap) && two) {
    cc <- bs_change("ContributedCapital", .PDF_TIE$capital_bs, "liabilities")
    sp <- bs_change("SharePremium", "^\\W*(overkurs ved emission|share premium)( account)?\\W*$", "liabilities")
    if (!is.na(cc))
      judge("capital as in the balance sheet", cap$value, cc + if (is.na(sp)) 0 else sp,
            "raised as capital in the cash flow", "change in the capital and the premium in the balance sheet",
            why_smaller = "debt converted, or a capital increase not paid in cash?")
  }

  # What was paid out this year is what was proposed at the end of the last,
  # unless an extraordinary dividend was paid in between.
  div <- cf_line(c("DividendsPaidClassifiedAsFinancingActivities", "DividendPaidCashFlow"),
                 .PDF_TIE$dividend_cf, .PDF_TIE$not_dividend)
  proposed_before <- if (two) bs_line("ProposedDividendRecognisedInEquity", .PDF_TIE$proposed, yrs[2], "liabilities") else NA
  if (!is.null(div) && !is.na(proposed_before))
    judge("dividend as proposed", div$value, proposed_before,
          "paid in the cash flow", "proposed at the end of last year",
          why_larger = "an extraordinary dividend during the year?")

  # Last year's equity, with the result for the year and what else moved it,
  # is this year's: check_cross()'s bridge. What else moved it is found in the
  # cash flow, in the balance sheet and in the statement of changes in equity.
  eq_now <- if (two) bs_line("Equity", .PDF_TIE$equity, yrs[1], "liabilities") else NA
  eq_was <- if (two) bs_line("Equity", .PDF_TIE$equity, yrs[2], "liabilities") else NA
  s <- side("income")
  s <- s[s$column == min(s$column, Inf) & !is.na(s$value), , drop = FALSE]
  if (!is.na(eq_now) && !is.na(eq_was) && eq_now != 0 && nrow(s)) {
    result <- s$value[which.max(s$line)]
    ways <- list()
    if (!is.na(proposed_before) && proposed_before != 0)
      ways[["dividend proposed last year"]] <- -abs(proposed_before)
    if (!is.null(div)) ways[["dividend paid"]] <- -abs(div$value)
    if (!is.null(cap)) ways[["capital increase"]] <- abs(cap$value)
    cc <- bs_change("ContributedCapital", .PDF_TIE$capital_bs, "liabilities")
    if (!is.na(cc) && cc != 0) ways[["change in the capital"]] <- cc
    tr <- cf_line(character(), .PDF_TIE$treasury)
    if (!is.null(tr)) ways[["treasury shares"]] <- c(tr$value, -tr$value)
    # The movements in the statement of changes in equity, in its last column,
    # the total, other than the result and its start and end.
    eq <- side("equity")
    eq <- eq[eq$column == max(eq$column, -Inf) & eq$role %in% "line" & !is.na(eq$value) & eq$value != 0 &
               !.says(paste0("primo|ultimo|^\\W*(egenkapital|equity)\\b|saldo|balance at|at the (beginning|end)|",
                             "overf.rt|transfer|1\\. jan|31\\. dec"), tolower(eq$label)) &
               abs(abs(eq$value) - abs(result)) > least, , drop = FALSE]
    eq <- eq[!duplicated(eq$label), , drop = FALSE]
    for (k in seq_len(nrow(eq))) ways[[eq$label[k]]] <- c(eq$value[k], -eq$value[k])
    ways <- ways[vapply(ways, function(z) any(z != 0), NA)]
    gap <- eq_now - eq_was - result
    # Equity and the result are each a sum of lines rounded one by one.
    room <- 2.5 * unit + 2
    by <- .bridge(gap, ways, room, unit, most = 3L)
    ok["equity carried forward"] <- !is.null(by)
    if (is.null(by)) {
      diff["equity carried forward"] <- gap
      detail["equity carried forward"] <- paste0(
        kr(eq_was), " at the start, ", kr(result), " for the year, ", kr(eq_now), " at the end: ",
        kr(gap), " moved otherwise, and nothing in the report that was read makes it up")
    } else if (length(by)) detail["equity carried forward"] <- paste("with", paste(by, collapse = ", "))
  }
  out()
}
