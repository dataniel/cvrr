# What cannot be right, or hardly can
#
# A filing can add up in every place and still say something that is not so: a
# report signed before the year was over, a share capital the law does not
# allow, last year's figures handed in again. Each of these is held against
# something other than a sum -- a date, the law, the company's previous report.
# They were kept because they are quiet: over 4,304 filings the eleven of them
# point at 170, and the numbers noted below are how many each found. Left out
# was what fires on ordinary companies: the tax against the result (170 of
# 2,606 outside 0 to 35 per cent), and staff costs per employee, where half a
# salary for a part-time employee looks the same as a mistake.

# The least share capital the law has asked of each legal form, so that a
# company founded under an earlier and higher minimum is not in question. For an
# ApS it was 40,000 until 1 January 2025 and 20,000 since (Act no. 1667 of 30
# December 2024); for an A/S and a P/S it is 400,000.
.LEAST_CAPITAL <- c("A/S" = 4e5, "P/S" = 4e5, "ApS" = 4e4, "IVS" = 1)

# The size limits of accounting class B: total assets, revenue and employees. A
# company over two of them two years running belongs in class C. These are the
# limits raised in 2024, from 44 and 89 million, and used for every year: what
# is over them was over the old ones too.
.CLASS_B_LIMITS <- c(assets = 55e6, revenue = 111e6, employees = 50)

# The findings, one row each, in the columns of .finding(). `d` is the facts of
# the bases asked for and `comp` the company rows.
.implausible <- function(d, comp) {
  if (!nrow(comp)) return(NULL)
  facts <- d
  d <- .plain(d, c("file", "basis", "statement", "code", "elementid", "label",
                   "value", "is_line", "abstract", "decimals", "period", "period_end"))
  d <- d[which(d$is_line %in% TRUE & !is.na(d$value) & !d$abstract %in% TRUE &
                 d$period == d$period_end), , drop = FALSE]
  own <- d[!d$basis %in% "consolidated", , drop = FALSE]
  amount <- function(...) {
    v <- rep(NA_real_, nrow(comp))
    for (el in c(...)) {
      i <- which(own$elementid == el)
      v <- ifelse(is.na(v), own$value[i[match(comp$file, own$file[i])]], v)
    }
    v
  }
  comp$basis <- "parent"
  found <- function(on, finding, severity, detail, amount = rep(NA_real_, nrow(comp))) {
    i <- which(on)
    if (!length(i)) return(NULL)
    .finding(comp[i, c("file", "basis")], "plausibility", finding, amount[i],
             severity, detail[i])
  }
  out <- list()
  ended <- comp$period_end

  # Signed or approved before the year was over: 13 filings, twelve of them
  # with the right day and month and the year before.
  signed <- pmin(comp$approved, comp$general_meeting, na.rm = TRUE)
  out$early <- found(signed <= ended, "approved before the year ended", "low",
                     paste("dated", signed))
  # A general meeting is due within six months. A year late is seldom: 2.
  out$late <- found(comp$general_meeting > ended + 366,
                    "approved more than a year late", "low",
                    paste("dated", comp$general_meeting))

  # Below what the form allows, in kroner: 35. Some have tagged the whole equity
  # as share capital, some have left it at 0, and one had its currency wrong.
  capital <- amount("ContributedCapital")
  kroner <- comp$currency %in% "DKK"
  least <- unname(.LEAST_CAPITAL[as.character(comp$form)])
  least <- ifelse(comp$form %in% "ApS" & ended >= as.Date("2025-01-01"), 2e4, least)
  out$capital <- found(kroner & capital < least,
                       "share capital below the legal minimum", "low",
                       paste("share capital", .num(capital)))

  # More than may be paid out: what would be left is less than the capital. 3.
  dividend <- amount("ProposedDividendRecognisedInEquity")
  equity <- amount("Equity")
  short <- capital - (equity - dividend)
  out$dividend <- found(dividend > 0 & capital > 0 & short > 1,
                        "proposed dividend beyond the free reserves", "medium",
                        paste0("dividend ", .num(dividend), ", equity ", .num(equity)),
                        short)

  # A salary to nobody: 26. Small amounts are left alone: a fee to the board,
  # or somebody who left in January.
  staff <- abs(amount("EmployeeBenefitsExpense"))
  out$staff <- found(staff > 2e5 & comp$employees == 0, "staff costs but no employees",
                     "low", paste("staff costs", .num(staff)))

  # The equity ratio a filing states is the one its figures give in 132 of 135,
  # whether written 45.9 or 0.459.
  assets <- amount("Assets", "LiabilitiesAndEquity")
  stated <- amount("EquityRatio")
  given <- 100 * equity / ifelse(assets > 0, assets, NA)
  stated <- ifelse(abs(stated) <= 1.5 & abs(given) > 2, 100 * stated, stated)
  out$ratio <- found(abs(stated - given) > 1, "another equity ratio than its figures give",
                     "low", sprintf("stated %.1f, computed %.1f", stated, given))

  out$negative <- .below_zero(d)
  out$key <- .key_findings(facts)
  if (all(c("cvr", "period_end") %in% names(comp))) {
    prev <- .previous_row(comp)
    # The result and total assets both as last year, to the krone: last year's
    # figures handed in again. One did. A company with no assets is left alone:
    # its result may well be the same small fee every year.
    profit <- amount("ProfitLoss")
    out$copy <- found(profit != 0 & profit == profit[prev] & assets != 0 &
                        assets == assets[prev],
                      "the same figures as last year", "medium",
                      paste0("result ", .num(profit), ", total assets ", .num(assets)))

    lim <- .CLASS_B_LIMITS
    revenue <- amount("Revenue")
    over <- (assets > lim[["assets"]]) %in% TRUE + (revenue > lim[["revenue"]]) %in% TRUE +
      (comp$employees > lim[["employees"]]) %in% TRUE
    b <- grepl("(klasse|class) B", comp$reporting_class %||% rep("", nrow(comp)))
    out$class_b <- found(b & kroner & over >= 2 & over[prev] >= 2,
                         "class B beyond its size limits", "low",
                         paste0("total assets ", .num(assets), ", ",
                                .num(comp$employees), " employees"))
  }
  do.call(rbind, unname(out))
}

# An amount that has only one side: revenue, and every line of the balance
# sheet outside equity. A rounding of one is not a sign. In 4,304 filings 5
# have such an amount; the largest of each is given.
.below_zero <- function(d) {
  eq <- which(d$elementid %in% c("Equity", "MinorityInterests"))
  low <- which(d$value < 0 & (d$elementid %in% "Revenue" | d$statement %in% .BALANCE_STATEMENTS))
  low <- low[-d$value[low] > pmax(1, .half_unit(d$decimals[low], d$value[low]))]
  inside <- vapply(low, function(i) {
    above <- d$code[eq[d$file[eq] == d$file[i] & d$basis[eq] == d$basis[i]]]
    any(d$code[i] == above | startsWith(d$code[i], paste0(above, ".")))
  }, logical(1))
  low <- low[!inside]
  low <- low[order(d$value[low])]
  low <- low[!duplicated(d[low, c("file", "basis")])]
  .finding(d[low, , drop = FALSE], "plausibility", "an amount below zero that cannot be",
           d$value[low], "medium", paste(d$label[low], .num(d$value[low])))
}

# The currency is another than in the company's report the year before, which
# makes the two impossible to compare as they stand.
.currency_changes <- function(comp) {
  prev <- .previous_row(comp)
  on <- which(.other_currency(comp$currency, comp$currency[prev]))
  if (!length(on)) return(NULL)
  comp$basis <- "parent"
  .finding(comp[on, c("file", "basis")], "between filings", "another currency",
           NA_real_, "low",
           paste0(comp$currency[prev[on]], ", then ", comp$currency[on]))
}

# Two filings with no currency in common. One with amounts in two is written
# "DKK+USD", and may well be the same company still reporting in dollars.
.other_currency <- function(now, before) {
  out <- rep(FALSE, length(now))
  for (i in which(now != before))
    out[i] <- !any(strsplit(now[i], "+", fixed = TRUE)[[1]] %in%
                     strsplit(before[i], "+", fixed = TRUE)[[1]])
  out
}

# A parent that carries its subsidiaries at their equity has the group's own
# equity: 34 of the 38 groups in the corpus do, with or without the minority's
# share. The other four are one company that carries them at cost.
.group_equity <- function(d) {
  d <- .plain(d, c("file", "basis", "elementid", "value", "is_line", "decimals",
                   "period", "period_end"))
  d <- d[which(d$elementid %in% c("Equity", "MinorityInterests") & d$is_line %in% TRUE &
                 !is.na(d$value) & d$period == d$period_end), , drop = FALSE]
  g <- d[d$basis %in% "consolidated" & d$elementid == "Equity", , drop = FALSE]
  g <- g[!duplicated(g$file), , drop = FALSE]
  own <- d[d$basis %in% "parent" & d$elementid == "Equity", , drop = FALSE]
  own <- own[match(g$file, own$file), , drop = FALSE]
  m <- d[d$basis %in% "consolidated" & d$elementid == "MinorityInterests", , drop = FALSE]
  minority <- m$value[match(g$file, m$file)]
  minority[is.na(minority)] <- 0
  gap <- g$value - own$value
  # The group's equity is given with the minority's share by some and without
  # it by others.
  gap <- ifelse(abs(gap - minority) < abs(gap), gap - minority, gap)
  room <- 2 * pmax(1, .half_unit(g$decimals, g$value) + .half_unit(own$decimals, own$value))
  on <- which(abs(gap) > room)
  .finding(g[on, , drop = FALSE], "between statements", "the group's equity is not the parent's",
           gap[on], "low", paste0("group ", .num(g$value[on]), ", parent ", .num(own$value[on])))
}
