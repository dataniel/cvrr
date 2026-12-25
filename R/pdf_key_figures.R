# The figures of several years side by side
#
# A larger company sets out its main amounts and ratios for five years in the
# management's review ("Hoved- og n\u00f8gletal"), and internal accounts may do the
# same. Three of the five years are in no statement of the report. The other two
# are in the statements as well, so the table can be held against them: a line
# with the amounts of a line of the statements in both years is that line, and
# needs no name to be known by.
#
# Over 360 public reports (2026) no other table was so often left unread: 55 of
# them have one, with 5,485 figures.

# A year over a column: 2023, 2022/23, 31.12.23.
.PDF_YEAR_WORD <- paste0("^\\W*(20[0-9]{2}(/([0-9]{2}|20[0-9]{2}))?|",
                         "[0-9]{1,2}[./-][0-9]{1,2}[./-](20)?[0-9]{2})\\W*$")

# A figure in such a table: an amount, a rate in per cent, or nothing at all.
.PDF_KEY_VALUE <- paste0("^[-\u2212(]{0,2}[0-9]{1,3}((\\.[0-9]{3})*(,[0-9]+)?|[0-9]*(,[0-9]+)?)\\)?",
                         "[-\u2212]?( ?%)?\\)?$|^[-\u2212\u2013]$")

# The tables over three years and more on the pages of a report, one row per
# figure. `skip` are pages that are something else: a statement, which may be
# for three years too.
.pdf_key_figures <- function(L, in_thousands = FALSE, skip = integer()) {
  out <- lapply(setdiff(seq_along(L), skip), function(p) {
    t <- if (!is.null(L[[p]])) .pdf_key_tables(L[[p]], in_thousands)
    if (is.null(t)) NULL else cbind(page = p, t)
  })
  do.call(rbind, out)
}

.pdf_key_tables <- function(L, in_thousands) {
  w <- L$w
  y <- grep(.PDF_YEAR_WORD, w$text)
  if (length(y) < 3L) return(NULL)
  at <- match(w$line, L$line)
  # The lines with three years and more in a row, one after another.
  heads <- lapply(split(y, at[y]), function(k) {
    year <- .pdf_year(w$text[k])
    k <- k[!is.na(year)]
    year <- year[!is.na(year)]
    if (length(k) < 3L) return(NULL)
    step <- diff(year)
    run <- rle(step)
    e <- which(abs(run$values) == 1L & run$lengths >= 2L)
    if (!length(e)) return(NULL)
    e <- e[which.max(run$lengths[e])]
    to <- cumsum(run$lengths)[e] + 1L
    of <- (to - run$lengths[e]):to
    list(row = at[k[1]], year = year[of], header = w$text[k[of]], left = w$x[k[of]], right = w$right[k[of]])
  })
  heads <- heads[!vapply(heads, is.null, NA)]
  if (!length(heads)) return(NULL)
  tax <- .pdf_tax_inside(L)
  top <- vapply(split(w$y, at), min, 0)
  from <- vapply(heads, `[[`, 1L, "row")
  out <- NULL
  unit <- NULL
  for (h in seq_along(heads)) {
    to <- if (h < length(from)) from[h + 1L] - 1L else length(L$line)
    t <- .pdf_key_table(L, w, at, top, heads[[h]], to, tax, unit, in_thousands)
    if (is.null(t)) next
    unit <- attr(t, "unit")
    t$table <- if (is.null(out)) 1L else max(out$table) + 1L
    out <- rbind(out, t)
  }
  out
}

# One of them: the rows under a line of years.
.pdf_key_table <- function(L, w, at, top, head, to, tax, unit_above, in_thousands) {
  n <- length(head$year)
  wide <- min(abs(diff(head$right)))
  rows <- seq_len(to)
  rows <- rows[rows > head$row & !tax[rows]]
  k <- which(at %in% rows & grepl(.PDF_KEY_VALUE, w$text) & w$right > head$left[1] - wide / 2)
  # "Annual report 2023   7" at the foot of the page is no row of the table.
  k <- k[!at[k] %in% at[k[grepl("^20[0-9]{2}$", w$text[k])]]]
  if (!length(k)) return(NULL)
  # Figures and years need not end at the same edge: how far they are apart is
  # told by the rows with a figure for every year.
  near <- function(edge) {
    d <- abs(outer(w$right[k], edge, "-"))
    col <- max.col(-d, ties.method = "first")
    ifelse(d[cbind(seq_along(k), col)] <= wide / 2, col, NA_integer_)
  }
  full <- as.integer(names(which(table(at[k]) == n)))
  edge <- head$right
  if (length(full)) {
    f <- k[at[k] %in% full]
    f <- f[order(at[f], w$x[f])]
    edge <- edge + stats::median(w$right[f] - rep(edge, length(full)))
  }
  col <- near(edge)
  k <- k[!is.na(col)]
  col <- col[!is.na(col)]
  # A row has two figures and more, one for a year.
  row <- at[k]
  bad <- unique(row[duplicated(paste(row, col))])
  ok <- setdiff(as.integer(names(which(table(row) >= 2L))), bad)
  keep <- row %in% ok
  if (length(ok) < 3L) return(NULL)
  k <- k[keep]; col <- col[keep]; row <- row[keep]
  # Words that stand among the figures make a sentence of the line.
  first <- tapply(w$x[k], row, min)
  own <- at %in% ok & grepl("[[:alpha:]]{2}", w$text) & w$x > first[as.character(at)]
  said <- unique(at[own & !grepl("^(neg|pos|n/?a|i/?a|ej|-)\\W*$", tolower(w$text))])
  keep <- !row %in% said
  k <- k[keep]; col <- col[keep]; row <- row[keep]
  ok <- sort(unique(row))
  if (length(ok) < 3L) return(NULL)

  text <- w$text[k]
  percent <- grepl("%", text) | (c(w$text[-1], "") == "%" & c(at[-1], 0L) == at)[k]
  value <- .pdf_number(gsub("%", "", text))
  value[grepl("^[-\u2212\u2013]$", text)] <- 0
  decimals <- nchar(sub("^[^,]*,?([0-9]*).*$", "\\1", text))
  # What each row is called: the words before its figures, from where the names
  # of the rows begin. A menu, the board or the auditor's report may stand to
  # the left of them on a spread. What a name goes on from may be above it, and
  # what it goes on to below.
  n_line <- length(L$line)
  starts <- rep(Inf, n_line)
  starts[ok] <- first[as.character(ok)]
  name <- .pdf_key_names(w, at, starts, ok, head$left[1])
  is_row <- seq_len(n_line) %in% ok
  label <- vapply(ok, .pdf_wrapped, "", label = name, has = is_row, top = top)
  gap <- diff(top)
  usual <- stats::median(gap[seq(head$row, max(ok) - 1L)])
  words <- setdiff(seq(head$row + 1L, min(max(ok) + 1L, n_line)), ok)
  words <- words[nzchar(name[words])]
  under <- words[(words - 1L) %in% ok & grepl("^[[:lower:]]", name[words]) &
                   gap[words - 1L] <= 1.3 * usual & nchar(name[words]) < 50]
  # Not where the row below begins in small letters as well: then it is its.
  under <- under[!((under + 1L) %in% ok & grepl("^[[:lower:]]", label[match(under + 1L, ok)]))]
  label[match(under - 1L, ok)] <- paste(label[match(under - 1L, ok)], name[under])
  # The heading of a part stands clear of the row above it, or ends in a colon.
  # What a line is called in another language stands close under it, under
  # nearly every line; where such lines are few, they are headings.
  part <- setdiff(words, under)
  taken <- vapply(part, function(i) (i + 1L) %in% ok && grepl(name[i], label[match(i + 1L, ok)], fixed = TRUE), NA)
  part <- part[!taken & nchar(name[part]) < 60 & grepl("[[:alpha:]]{3}", name[part]) &
                 !(grepl(.PDF_UNIT_ROW, tolower(name[part]), perl = TRUE))]
  clear <- part == head$row + 1L | gap[part - 1L] > 1.25 * usual | grepl(":\\s*$", name[part]) |
    !(part - 1L) %in% c(ok, part) | length(part) <= length(ok) / 4
  part <- part[clear]
  of <- findInterval(ok, part)
  section <- ifelse(of > 0L, sub("\\s*:\\s*$", "", name[c(NA, part)[of + 1L]]), NA_character_)

  over <- seq(max(1L, head$row - 3L), min(ok) - 1L)
  over <- over[!L$has[over] | over == head$row]
  lead <- paste(w$text[at %in% over & !(at == head$row & w$x >= head$left[1])], collapse = " ")
  unit <- .pdf_key_unit(tolower(lead), unit_above, in_thousands)
  title <- L$words[seq_len(head$row)]
  title <- title[!grepl(.PDF_YEAR_WORD, sub("^.* ", "", title))]
  i <- match(row, ok)
  measure <- .pdf_key_measure(label, section, tapply(percent, i, any), tapply(decimals, i, max), unit$unit)
  by <- ifelse(measure == "amount", .pdf_key_own_unit(label, unit$unit), 1)[i]
  d <- data.frame(title = .pdf_title(title), section = section[i], line = i, label = label[i],
                  measure = measure[i], column = col, header = head$header[col], year = head$year[col],
                  value = value * by, unit = by, step = by * 10^-decimals, said = unit$said,
                  rate = as.vector(tapply(percent, i, any))[i] | grepl("%|\\bpct\\b", tolower(label[i])))
  d <- d[!is.na(d$value) & nzchar(label[i]), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  d <- d[order(d$line, d$column), , drop = FALSE]
  attr(d, "unit") <- unit
  d
}

# The words of each line left of its first figure, from where the names of the
# rows `ok` begin: at one and the same place on most of them.
.pdf_key_names <- function(w, at, starts, ok, years) {
  m <- nrow(w)
  # A run of words with no more than a space or two between them.
  run <- c(TRUE, at[-1L] != at[-m] | w$x[-1L] - w$right[-m] > 15)
  left <- w$x < pmin(starts[at], years)
  k <- which(run & left & at %in% ok & grepl("[[:alpha:]]", w$text))
  keep <- left
  if (length(k)) {
    x <- w$x[k]
    many <- rowSums(abs(outer(x, x, "-")) <= 4)
    # On a spread the text of the other page begins at one place as well: the
    # names are what is nearest the figures. What each row is counted in may
    # stand between, "Internet   Antal", and is the same word again and again.
    each <- cumsum(run)
    text <- .pdf_paste_lines(w$text, each, max(each), left)[each[k]]
    own <- vapply(x, function(a) { z <- text[abs(x - a) <= 4]; length(unique(z)) >= .6 * length(z) }, NA)
    good <- which(many >= .8 * max(many) & own)
    begins <- if (length(good)) max(x[good]) else x[which.max(many)]
    # Names set in from the others, as "- of which", begin to the right of it.
    with <- unique(at[k][x >= begins - 4 & x <= begins + 25])
    if (length(with) >= .6 * length(ok)) {
      # A line with nothing there is a heading out in the margin, or, where such
      # lines go on all the way down the table, the text of the other page.
      far <- w$x < begins - 40
      many <- length(unique(at[far & at >= min(ok) & at <= max(ok)])) > .3 * length(ok)
      keep <- left & (w$x >= begins - 4 | (!at %in% c(with, at[w$x >= begins - 4]) & !(many & far)))
    }
  }
  .pdf_paste_lines(w$text, at, length(starts), keep)
}

# A line that only says the unit over the columns.
.PDF_UNIT_ROW <- "^\\W*((t\\W?)?(kr|dkk)\\W*|tkr\\W*|mio\\W*|mill?\\W*|1\\.?000\\W*|'?000\\W*|i\\s+|pct\\W*|%\\W*)+$"

# What the amounts are in, by the words over them: 1, 1,000 or a million. A
# second table on a page that does not say is in what the first was.
.pdf_key_unit <- function(low, above, in_thousands) {
  unit <- if (grepl("\\bmia\\b|billion", low)) 1e9 else
    if (grepl("\\bmio\\b|million|\\bmill\\b", low)) 1e6 else
      if (grepl(.PDF_THOUSANDS, low, perl = TRUE)) 1e3 else
        if (grepl("\\b(kr|dkk|usd|eur|nok|sek|gbp)\\b", low)) 1
  if (!is.null(unit)) return(list(unit = unit, said = TRUE))
  if (!is.null(above)) return(above)
  list(unit = if (in_thousands) 1000 else 1, said = FALSE)
}

# Is a row amounts, a ratio, or a number of something: people, kilos, hours? A
# ratio is in per cent, or under a heading of ratios, or has decimals where the
# amounts have none. A name that ends in a currency is an amount wherever it
# stands, and so is one with nothing after it where the others under the
# heading say what they are in: "Bruttomargin %", "Finansiel gearing %", and
# "Rentebaerende gaeld, netto" between them.
.pdf_key_measure <- function(label, section, percent, decimals, unit) {
  low <- tolower(label)
  sec <- tolower(ifelse(is.na(section), "", section))
  money <- grepl("\\b(t?kr|t?dkk|mio)\\b", low)
  number <- (grepl("\\bantal\\b|medarbejdere|ansatte|.rsv.rk|employees|\\bfte\\b|headcount", paste(low, sec)) |
               grepl(.PDF_KEY_QUANTITY, low, perl = TRUE)) & !money
  ratios <- grepl("n.gletal|ratio|\\bi %|pct|procent|per cent", sec) & !grepl("hoved", sec)
  rate <- percent | grepl("%|\\bpct\\b", low)
  says <- rate | grepl(paste0("(\\bx|\\bantal|", .PDF_KEY_MONEY, ")\\W*$"), low, perl = TRUE)
  bare <- !says & stats::ave(as.numeric(says), sec, FUN = mean) >= .6 & stats::ave(as.numeric(rate), sec, FUN = sum) >= 3
  whole <- unit < 1e6 && sum(decimals == 0) >= 3
  ratio <- rate | ((ratios | (whole & decimals > 0)) & !number & !bare & !grepl(paste0(.PDF_KEY_MONEY, "\\W*$"), low, perl = TRUE))
  ifelse(ratio, "ratio", ifelse(number, "number", "amount"))
}

# A name that ends in what its own amounts are in: "L\u00f8nsum tkr.".
.PDF_KEY_MONEY <- "\\b(t\\.? ?kr|tkr|t\\.? ?dkk|1\\.?000 (kr|dkk)|mio\\.?( ?(kr|dkk))?|kr|dkk)"

.pdf_key_own_unit <- function(label, unit) {
  end <- regmatches(low <- tolower(label), regexpr(paste0(.PDF_KEY_MONEY, "\\W*$"), low, perl = TRUE))
  out <- rep(unit, length(label))
  said <- grepl(paste0(.PDF_KEY_MONEY, "\\W*$"), low, perl = TRUE)
  out[said] <- ifelse(grepl("mio", end), 1e6, ifelse(grepl("^(t|1)", end), 1e3, 1))
  out
}

# A name that says what it is counted in: "Samlet MWh forbrug", "Breve kg". What
# is a word of its own as well says so only at the end: "Debitorer, dage".
.PDF_KEY_QUANTITY <- paste0("\\b([kmgt]?wh|gj|kg|tons?|tonnes|stk|km|m2|m3|m\u00b2|m\u00b3|co2e?|co\u2082e?)(?![[:alnum:]])|",
                            "\\b(liter|l|timer|hours|dage|days)\\W*$")

# What .pdf_read() found as the table read_pdf_accounts() returns.
.pdf_key_rows <- function(x) {
  out <- x$key
  cols <- c("id", "cvr", "name", "period_start", "period_end", "report", "title", "section", "table", "line",
            "label", "measure", "column", "header", "year", "value", "unit", "step", "said", "rate", "ocr", "page", "file")
  if (is.null(out) || !nrow(out))
    out <- .pdf_no_rows(title = character(), section = character(), table = integer(), line = integer(),
                        label = character(), measure = character(), column = integer(), header = character(),
                        year = integer(), value = numeric(), unit = numeric(), step = numeric(),
                        said = logical(), rate = logical(), ocr = logical(), page = integer())
  rownames(out) <- NULL
  as.data.frame(out[cols])
}

# What each row is by its name
#
# An amount may be called what a line of the statements is called. A ratio or a
# number of people may not: "Bruttomargin" in per cent is not the gross profit.
# The names of key figures were learned as those of the lines were, and more
# surely: a row is known on three to five years' amounts in the filing. See
# dev/pdf_ordbog_hovedtal.R.
.pdf_key_elements <- function(key, e = .pdf_dictionary()) {
  # "Soliditetsgrad i %" is "Soliditetsgrad".
  label <- sub("[ ,]*\\(?\\s*(\\bi\\s+)?(%|\\bpct\\.?|\\bprocent)\\s*\\)?\\s*$", "", key$label, perl = TRUE)
  out <- .pdf_elements(data.frame(part = "key figures", statement = key$measure, label = label, role = "line"), e)
  own <- paste("key figures", key$measure, .pdf_label_key(label)) %in% paste(e$kind, e$label)
  out[key$measure != "amount" & !own] <- NA
  out
}

# Which line of the statements each row is, and whether they agree
#
# A row that has the amounts of a line of the statements, for the year of the
# report and for the year before, is that line; it takes its element from it.
# The key figures are rounded, to thousands or to a tenth of a million, so two
# amounts are one where they are within the last digit printed. One whose name
# says which line it is, and that has other amounts, disagrees with it. What is
# in no statement, as the investments of the year or the staff, is neither.
#
# What a row is, is what its name says, but for a name that the statements use
# of other amounts: "Resultat af ordin\u00e6r drift" may be the profit before tax.
# Of the 751 rows of amounts in 360 public reports (2026) 583 are a line of the
# statements, and four have the name of one and other amounts. One of the four
# is a misprint in the report: the total assets of last year have the amount of
# the fixed assets.
#
# A table may not say what it is in, or say it where it cannot be read. Then it
# is in what makes its rows lines of the statements.
.pdf_key_tie <- function(key, accounts, reports) {
  n <- nrow(key)
  key$element <- rep(NA_character_, n)
  key$statement_line <- rep(NA_character_, n)
  key$agrees <- rep(NA, n)
  said <- key$said
  rate <- key$rate
  key$said <- key$rate <- NULL
  if (!n) return(key)
  key$element <- .pdf_key_elements(key)
  st <- accounts[accounts$part == "statement" & !is.na(accounts$value) & !is.na(accounts$year) &
                   accounts$id %in% key$id, , drop = FALSE]
  st_of <- split(seq_len(nrow(st)), st$id)
  for (g in split(seq_len(n), key$id)) {
    i <- key$id[g[1]]
    s <- st[st_of[[as.character(i)]], , drop = FALSE]
    end <- as.integer(format(reports$period_end[match(i, reports$id)], "%Y"))
    bare <- g[key$measure[g] == "ratio" & !rate[g]]
    g <- g[key$measure[g] == "amount"]
    if (!nrow(s) || is.na(end) || !length(g)) next
    # Each line with this year and last. Group and parent may stand beside each
    # other: then a line is there once for each of them.
    line <- paste(s$file, s$page, s$statement, s$line)
    turn <- stats::ave(s$column, line, s$year, FUN = rank)
    of <- paste(line, turn)
    each <- which(!duplicated(of))
    at <- function(y) s$value[s$year == y][match(of[each], of[s$year == y])]
    s0 <- abs(at(end))
    s1 <- abs(at(end - 1L))
    own <- s[each, , drop = FALSE]
    own_words <- .pdf_long_words(own$label)
    # The lines row `k` may be, its amounts being `by` times what they were
    # read as: the nearest one of them first. A line with the element the name
    # says may be a digit or two off: that is rounding, and no disagreement.
    lines_of <- function(k, by = 1) {
      step <- by * max(key$step[k])
      k0 <- by * abs(key$value[k][match(end, key$year[k])])
      k1 <- by * abs(key$value[k][match(end - 1L, key$year[k])])
      # A few thousand are the few thousand of many lines.
      if (!isTRUE(max(k0, k1, na.rm = TRUE) >= 20 * step)) return(integer())
      room <- ifelse(own$element %in% key$element[k[1]], 2.51, 1.01) * step + ifelse(own$unit == 1000, 1000, 1)
      off <- pmax(abs(s0 - k0), abs(s1 - k1), na.rm = TRUE)
      # With one year to go by the amount has to be one of its own.
      alone <- is.na(s0 - k0) | is.na(s1 - k1)
      hit <- which(!is.na(off) & off <= room & (!alone | max(k0, k1, na.rm = TRUE) >= 100 * step))
      if (length(hit) < 2L) return(hit)
      # The investments of a year are the purchases and may be the whole cash
      # flow from investing too: the line that shares its words is the one.
      mine <- .pdf_long_words(key$label[k[1]])[[1]]
      alike <- vapply(own_words[hit], function(v) sum(v %in% mine), 1L)
      hit[order(!own$element[hit] %in% key$element[k[1]], -alike, own$role[hit] != "sum", off[hit])]
    }
    table_of <- function(k) paste(key$file[k], key$page[k], key$table[k])
    for (t in split(g, table_of(g))) {
      rows <- split(t, key$line[t])
      hits <- lapply(rows, lines_of)
      if (!any(lengths(hits)) || !said[t[1]]) {
        # What the table is in is what most of its rows are lines in.
        by <- setdiff(c(1, 1e3, 1e6) / key$unit[t[1]], 1)
        try <- lapply(by, function(b) lapply(rows, lines_of, by = b))
        n_hit <- vapply(try, function(h) sum(lengths(h) > 0), 1L)
        best <- which.max(n_hit)
        if (n_hit[best] >= 3L && n_hit[best] > sum(lengths(hits) > 0)) {
          hits <- try[[best]]
          for (col in c("value", "unit", "step")) key[[col]][t] <- key[[col]][t] * by[best]
        }
      }
      for (r in seq_along(rows)) {
        k <- rows[[r]]
        el <- key$element[k[1]]
        big <- max(abs(key$value[k][key$year[k] %in% c(end, end - 1L)]), 0) >= 20 * max(key$step[k])
        if (length(hits[[r]])) {
          j <- hits[[r]][1]
          key$agrees[k] <- TRUE
          key$statement_line[k] <- own$label[j]
          if (!is.na(own$element[j]) && (is.na(el) || el %in% own$element)) key$element[k] <- own$element[j]
        } else if (big && !is.na(el) && any(own$element %in% el & (s0 > 0 | s1 > 0) %in% TRUE)) {
          key$agrees[k] <- FALSE
          key$statement_line[k] <- own$label[own$element %in% el][1]
        }
      }
      # The main amounts may stand among the ratios with nothing to say so:
      # "Egenkapital" under "N\u00f8gletal". Their figures tell: in what the table is
      # in they are a line of the statements in both years, to three digits.
      by <- as.numeric(names(which.max(table(key$unit[t]))))
      more <- bare[table_of(bare) %in% table_of(t[1])]
      for (k in split(more, key$line[more])) {
        v <- abs(key$value[k][match(c(end, end - 1L), key$year[k])])
        if (anyNA(v) || min(v) < 100 * max(key$step[k])) next
        j <- lines_of(k, by)
        if (!length(j)) next
        for (col in c("value", "unit", "step")) key[[col]][k] <- key[[col]][k] * by
        key$measure[k] <- "amount"
        key$agrees[k] <- TRUE
        key$statement_line[k] <- own$label[j[1]]
        key$element[k] <- own$element[j[1]]
      }
    }
  }
  key
}

# Ratios and totals worked out from the amounts beside them, year by year
#
# The oldest years are in no statement of the report. But the equity ratio is
# the equity over the total assets in each of the five years, and the three cash
# flows come to the change in cash in each of them. So the table tells by itself
# whether those years were read right, and whether they were printed right.
#
# A company may use another definition of a ratio, so one that fits in no year
# or in few says nothing. One that fits in most of them and not in the rest is
# wrong in those.
#
# What each ratio is over what; "average" where some take the average of the
# start and the end of the year.
.PDF_KEY_RATIOS <- list(
  EquityRatio = list(of = "Equity", over = "Assets"),
  SolvencyRatio = list(of = "Equity", over = "Assets"),
  GrossMargin = list(of = c("GrossResult", "GrossProfitLoss"), over = "Revenue"),
  OperatingMargin = list(of = c("ProfitLossFromOrdinaryOperatingActivities", "ProfitLossFromOperatingActivities"),
                         over = "Revenue"),
  ReturnOnEquity = list(of = "ProfitLoss", over = "Equity", average = TRUE),
  ReturnOnCapitalEmployed = list(of = c("ProfitLossFromOrdinaryOperatingActivities", "ProfitLossFromOperatingActivities"),
                                 over = "Assets", average = TRUE),
  LiquidityRatio = list(of = "CurrentAssets", over = "ShorttermLiabilitiesOtherThanProvisions"))

.PDF_KEY_FLOWS <- c("CashFlowsFromUsedInOperatingActivities", "CashFlowsFromUsedInInvestingActivities",
                    "CashFlowsFromUsedInFinancingActivities")

.pdf_key_work_out <- function(key, accounts) {
  if (!nrow(key)) return(key)
  st <- accounts[accounts$part == "statement" & !is.na(accounts$value) & !is.na(accounts$year) &
                   accounts$element %in% unlist(.PDF_KEY_RATIOS) & accounts$id %in% key$id, , drop = FALSE]
  key$agrees <- as.logical(key$agrees)
  for (g in split(seq_len(nrow(key)), paste(key$file, key$page, key$table))) {
    d <- key[g, , drop = FALSE]
    amount <- d$measure == "amount" & !is.na(d$value)
    s <- st[st$id == d$id[1], , drop = FALSE]
    # The amounts of an element in a year, in the table or else in the
    # statements, and half of the last digit of each.
    of <- function(el, y) {
      k <- which(amount & d$element %in% el & d$year == y)
      if (length(k)) return(cbind(d$value[k], d$step[k] / 2))
      k <- which(s$element %in% el & s$year == y)
      cbind(s$value[k], s$unit[k] / 2)
    }
    for (r in split(seq_along(g), d$line)) {
      rule <- if (d$measure[r[1]] == "ratio") .PDF_KEY_RATIOS[[d$element[r[1]]]]
      r <- r[!is.na(d$value[r])]
      if (!is.null(rule)) {
        # Per cent or a share of one; over the end of the year or the average.
        ways <- expand.grid(scale = c(100, 1), average = c(FALSE, if (isTRUE(rule$average)) TRUE))
        fits <- lapply(seq_len(nrow(ways)), function(w) vapply(r, function(i) {
          y <- d$year[i]
          x <- of(rule$of, y)
          z <- of(rule$over, y)
          if (ways$average[w]) {
            before <- of(rule$over, y - 1L)
            if (!nrow(before) || !nrow(z)) return(NA)
            z <- cbind((z[1, 1] + before[1, 1]) / 2, (z[1, 2] + before[1, 2]) / 2)
          }
          z <- z[z[, 1] != 0, , drop = FALSE]
          if (!nrow(x) || !nrow(z)) return(NA)
          any(vapply(seq_len(nrow(x)), function(a) vapply(seq_len(nrow(z)), function(b) {
            ratio <- ways$scale[w] * x[a, 1] / z[b, 1]
            blur <- abs(ratio) * (x[a, 2] / max(abs(x[a, 1]), x[a, 2], 1e-9) + z[b, 2] / abs(z[b, 1]))
            abs(ratio - d$value[i]) <= .6 * d$step[i] + blur
          }, NA), logical(nrow(z))))
        }, NA))
        n_fit <- vapply(fits, sum, 1L, na.rm = TRUE)
        best <- which.max(n_fit)
        fit <- fits[[best]]
        if (n_fit[best] >= 2L && n_fit[best] > sum(!fit, na.rm = TRUE)) key$agrees[g[r]] <- fit
      } else if (d$measure[r[1]] == "amount" && grepl("^(Net|Cash).*(IncreaseDecrease|ChangeIn)|^IncreaseDecreaseInCash", d$element[r[1]])) {
        # The change in cash is the three flows together.
        fit <- vapply(r, function(i) {
          x <- lapply(.PDF_KEY_FLOWS, of, y = d$year[i])
          if (any(vapply(x, nrow, 1L) == 0L)) return(NA)
          abs(sum(vapply(x, function(m) m[1, 1], 0)) - d$value[i]) <= 2.01 * d$step[i]
        }, NA)
        if (sum(fit, na.rm = TRUE) >= 2L && any(!fit, na.rm = TRUE) && sum(fit, na.rm = TRUE) > sum(!fit, na.rm = TRUE))
          key$agrees[g[r]][fit %in% FALSE] <- FALSE
      }
    }
  }
  key
}

# What of them does not hold, for the checks: a row that is not the line of the
# statements its name says, and a year that is not what the amounts beside it
# give.
.pdf_key_check <- function(key) {
  none <- list(ok = NA, detail = NA_character_)
  if (is.null(key) || !nrow(key) || all(is.na(key$agrees))) return(none)
  row <- paste(key$file, key$page, key$table, key$line)
  no <- which(key$agrees %in% FALSE)
  if (!length(no)) return(list(ok = TRUE, detail = NA_character_))
  some <- row %in% row[key$agrees %in% TRUE]
  say <- vapply(split(no, factor(row[no], unique(row[no]))), function(k) {
    if (!some[k[1]]) return(sprintf("%s is another amount than \"%s\"", key$label[k[1]], key$statement_line[k[1]]))
    worked <- key$measure[k[1]] == "ratio" || grepl("IncreaseDecrease", key$element[k[1]])
    sprintf("%s for %s is %s", key$label[k[1]], paste(sort(unique(key$year[k])), collapse = ", "),
            if (worked) "not what the amounts beside it give" else "another amount than in the statements")
  }, "")
  more <- length(say) - 5L
  list(ok = FALSE, detail = paste(c(utils::head(say, 5), if (more > 0) paste("and", more, "more")), collapse = "; "))
}

# The words of four letters and more in each name.
.pdf_long_words <- function(x) {
  lapply(strsplit(tolower(x), "[^[:alpha:]]+"), function(v) unique(v[nchar(v) >= 4L]))
}
