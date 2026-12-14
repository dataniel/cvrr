# The computation of taxable income
#
# Internal accounts often end with how the taxable income was come to: the
# result before tax as in the income statement, what the tax law adds and takes
# off (the permanent differences, as income from subsidiaries that is not taxed
# and costs that may not be deducted, and the temporary ones, as depreciation
# for tax that is not the depreciation in the accounts), and the taxable income
# with the tax at the rate.
#
# Its lines are named as lines of the income statement, but they are no part of
# it: they are corrections, with the sign the tax law gives them. Read as a note
# to the tax, they made the note not add up and were turned as costs. So the
# computation ends any note it stands in, is no specification of any line, and
# is read as a table of its own, which is held against the statement instead.

# A heading over it. Only a line without figures: "Skattepligtig indkomst" with
# figures is its last line.
.PDF_TAX_TITLE <- paste0(
  "(opg.relse|beregning|udregning|specifikation) af (den |.rets )?skattepligtige? indkomst",
  "|^\\W*([0-9]{1,2}\\W*)?(skattepligtig indkomst|skatteberegning|skatteopg.relse)\\W*$",
  "|(computation|calculation|reconciliation) of (the )?taxable income|^\\W*taxable income\\W*$")
# Its last line, and the lines of tax after it.
.PDF_TAX_END <- "^\\W*(.rets |samlet )?(skattepligtige? indkomst|taxable income)\\b"
.PDF_TAX_TAX <- "skat|tax"
# The first line, said in so many words, and the line of the statement it is.
.PDF_TAX_BEFORE <- paste0(
  "^\\W*(ordin.rt )?(resultat|overskud|underskud|profit|result|income)( ?/ ?\\w+)? f.r (skat|selskabsskat)",
  "|^\\W*(profit|result|income|loss)( ?/ ?\\(?loss\\)?)? before (income )?tax")

# The rows of page L under a heading of a computation: from the heading to the
# next note, or the end of the page. `stop` ends it after the tax, so that what
# stands after on the page is read as it was.
.pdf_tax_blocks <- function(L) {
  if (is.null(L) || !length(L$line)) return(list())
  low <- tolower(L$words)
  title <- which(!L$has & nchar(L$words) < 80 & .says(.PDF_TAX_TITLE, low))
  if (!length(title)) return(list())
  # Another note begins with its number; a heading of nothing but words may be
  # a part of the computation, "Permanente forskelle:".
  heads <- which(!L$has & !is.na(L$number))
  lapply(seq_along(title), function(k) {
    t <- title[k]
    after <- c(heads[heads > t], title[title > t])
    to <- if (length(after)) min(after) - 1L else length(L$line)
    rows <- if (to > t) (t + 1L):to else integer()
    # The computation ends in the taxable income; a line or two of tax at the
    # rate may follow, and the rest is another table.
    end <- rows[L$has[rows] & .says(.PDF_TAX_END, low[rows])]
    if (length(end)) {
      last <- end[1]
      more <- rows[rows > last & L$has[rows]]
      more <- utils::head(more, 2)
      more <- more[cumsum(!.says(.PDF_TAX_TAX, low[more])) == 0]
      rows <- rows[rows <= max(c(last, more))]
      list(title = t, rows = rows, sum = rows[rows <= last & L$has[rows]], tax = more)
    } else list(title = t, rows = rows, sum = rows[L$has[rows]], tax = integer())
  })
}

# Which rows of page L are in a computation, heading and all.
.pdf_tax_inside <- function(L) {
  inside <- logical(length(L$line))
  for (b in .pdf_tax_blocks(L)) inside[c(b$title, b$rows)] <- TRUE
  inside
}

# Every computation on the pages, as printed: the figures are not turned, for
# their sign is the tax law's. `reconciled` says it adds up: from the result
# before tax, through what is added and taken off, to the taxable income.
.pdf_tax <- function(L, big) {
  out <- NULL
  for (L1 in L) for (b in .pdf_tax_blocks(L1)) {
    i <- c(b$sum, b$tax)
    if (length(b$sum) < 2) next
    m <- .pdf_matrix(L1, i)
    if (is.null(m) || !ncol(m$V)) next
    some <- rowSums(!is.na(m$V)) > 0
    i <- i[some]
    V <- m$V[some, , drop = FALSE]
    n <- sum(i %in% b$sum)
    if (n < 2) next
    label <- L1$label[i]
    u <- .pdf_units(list(L = L1, rows = i, at = m$at, top = b$title), big[L1$doc])
    # The years may be written once at the top of the page, over the notes: the
    # nearest line above of nothing but a year for each column.
    if (all(is.na(.pdf_year(u$header)))) {
      up <- rev(which(seq_along(L1$line) < b$title))
      yrs <- lapply(L1$words[up], function(w) regmatches(w, gregexpr("20[0-9]{2}", w))[[1]])
      only <- vapply(seq_along(up), function(k) length(yrs[[k]]) == ncol(V) &&
                       !nzchar(trimws(gsub("20[0-9]{2}|note|noter|t?\\.?kr\\.?|dkk|[^[:alnum:]]", " ", tolower(L1$words[up[k]])))), NA)
      if (any(only)) u$header <- yrs[[which(only)[1]]]
    }
    r <- .pdf_reduce(V[seq_len(n), , drop = FALSE], ifelse(nzchar(label[seq_len(n)]), label[seq_len(n)], "i alt"))
    ok <- r$sum[n] && r$from[n] == 1L
    # The words over each part of it, "Permanente forskelle".
    words <- which(!L1$has & seq_along(L1$line) > b$title & seq_along(L1$line) < max(i))
    section <- vapply(i, function(x) {
      w <- words[words < x]
      if (length(w)) sub("\\W+$", "", L1$words[max(w)]) else NA_character_
    }, "")
    sums <- c(r$sum, logical(length(i) - n))
    role <- ifelse(seq_along(i) > n, "tax",
            ifelse(seq_along(i) == n, "taxable income",
            ifelse(seq_along(i) == 1L, "result before tax",
            ifelse(sums, "sum", "difference"))))
    # The beginning and the end are of no part.
    section[role %in% c("result before tax", "taxable income", "tax")] <- NA
    k <- ncol(V)
    d <- data.frame(heading = L1$words[b$title], section = rep(section, each = k),
                    line = rep(seq_along(i), each = k), label = rep(label, each = k),
                    role = rep(role, each = k), column = rep(seq_len(k), length(i)),
                    header = rep(u$header, length(i)), year = rep(.pdf_year(u$header), length(i)),
                    unit = rep(u$unit, length(i)), value = as.vector(t(V)) * rep(u$unit, length(i)),
                    reconciled = ok, page = L1$page[1])
    out <- rbind(out, d[!is.na(d$value), , drop = FALSE])
  }
  out
}

.pdf_tax_table <- function(x) {
  out <- x$tax
  if (is.null(out) || !nrow(out))
    return(tibble::tibble(id = integer(), cvr = character(), name = character(),
                          period_start = as.Date(character()), period_end = as.Date(character()),
                          report = integer(), heading = character(), section = character(),
                          line = integer(), label = character(), role = character(),
                          column = integer(), header = character(), year = integer(),
                          value = numeric(), unit = numeric(), reconciled = logical(),
                          ocr = logical(), page = integer(), file = character()))
  rownames(out) <- NULL
  tibble::as_tibble(out[c("id", "cvr", "name", "period_start", "period_end", "report", "heading",
                          "section", "line", "label", "role", "column", "header", "year", "value",
                          "unit", "reconciled", "ocr", "page", "file")])
}

# The checks of a report's computation, in this year's column of the first:
# does it add up, does it begin at the result before tax in the statement, and
# is the tax the rate of the taxable income?
.pdf_tax_checks <- function(tax, s1, notes, near, kr) {
  out <- list(ok = NA, detail = NA_character_, rate_ok = NA, rate_detail = NA_character_)
  if (is.null(tax) || !nrow(tax)) return(out)
  t <- tax[tax$file == tax$file[1] & tax$page == tax$page[1], ]
  t <- .pdf_this_year(t)
  t <- t[order(t$line), ]
  start <- t[t$role == "result before tax", ]
  taxable <- t[t$role == "taxable income", ]
  why <- character()
  if (!all(t$reconciled)) why <- c(why, "it does not add up to the taxable income")
  # The result before tax in the statement: by its name, or else the result
  # for the year with the tax added back.
  if (nrow(start) && nrow(s1)) {
    low <- tolower(s1$label)
    before <- s1[.says(.PDF_TAX_BEFORE, low), ]
    if (nrow(before)) {
      hit <- any(near(start$value, start$unit, before$value, before$unit))
      if (!hit) why <- c(why, paste(kr(start$value), "to begin with,", kr(before$value[1]),
                                    "before tax in the income statement"))
    } else if (!.says(.PDF_TAX_BEFORE, tolower(start$label))) {
      why <- c(why, paste0("it begins with \"", start$label, "\", not the result before tax"))
    }
  }
  out$ok <- !length(why)
  if (length(why)) out$detail <- paste(why, collapse = "; ")

  # The rate: said in the line of tax, "22 %", or the Danish company rate.
  if (nrow(taxable)) {
    lines <- t[t$role == "tax", ]
    said <- regmatches(c(lines$label, t$heading[1]), regexpr("[0-9]{1,2}([.,][0-9]{1,2})? ?%", c(lines$label, t$heading[1])))
    rate <- if (length(said)) as.numeric(sub(",", ".", sub(" ?%", "", said[1]))) / 100 else 0.22
    want <- max(taxable$value, 0) * rate
    # The tax at the rate in the computation, or the tax of the year in a note
    # or the statement: the current tax, which a deferred tax may hide there.
    have <- lines$value
    unit <- lines$unit
    if (!length(have)) {
      x <- rbind(notes, s1)
      x <- x[.says("skat|tax", tolower(x$label)) & !.says(.PDF_TAX_BEFORE, tolower(x$label)) &
               !.says("udskudt|deferred", tolower(x$label)), ]
      have <- x$value
      unit <- x$unit
    }
    if (length(have)) {
      room <- pmax(max(taxable$unit, unit) * rate + 1, 1.01)
      out$rate_ok <- any(abs(abs(have) - want) <= room)
      if (!out$rate_ok) out$rate_detail <- paste0(kr(taxable$value), " at ", format(rate * 100), " % is ",
                                                  kr(round(want)), "; the tax is ", kr(have[1]))
    }
  }
  out
}
