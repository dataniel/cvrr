# Columns that follow from other columns
#
# Internal accounts set the year beside the budget and the difference between
# them, or the months beside the year. Such a column is not read off the page
# but worked out from the others, and so it can be worked out again: actual less
# budget is the variance, the months come to the year, the variance over the
# budget is the per cent. That checks a table across, as its sums check it down.
# Nothing has to be called anything: the columns are found by their figures.

# Per cent and index columns are rounded as printed, often to the whole per cent.
.PDF_PCT_ROOM <- 0.51
# Lines that are no amounts: a count, a rate, a number of years.
.PDF_NO_AMOUNT <- paste0("\\bantal\\b|number of|^gennemsnitlig|^average|procent|percent|%|\\brente\\b|",
                         "levetid|brugstid|useful life|afskrivningsperiode|\\b.r\\W*$|\\byears?\\W*$")

# The tables of a report's accounts, each as a matrix of the printed figures.
.pdf_column_tables <- function(a) {
  if (!nrow(a)) return(list())
  key <- .group_id(a[c("id", "file", "statement", "part", "level", "note", "heading", "explains")])
  # One column follows from two others at the least.
  wide <- which(tabulate(key[!duplicated(.group_id(list(key, a$column)))]) >= 3)
  at <- which(key %in% wide)
  out <- list()
  for (g in split(at, key[at])) {
    d <- a[g, , drop = FALSE]
    # Group and parent may each have a table of the same name.
    parts <- if (anyDuplicated(paste(d$line, d$column))) split(seq_len(nrow(d)), d$page) else list(seq_len(nrow(d)))
    for (p in parts) {
      t <- d[p, , drop = FALSE]
      cols <- sort(unique(t$column))
      if (length(cols) < 3) next
      lines <- sort(unique(t$line))
      M <- matrix(NA_real_, length(lines), length(cols))
      at <- cbind(match(t$line, lines), match(t$column, cols))
      M[at] <- t$value / t$unit
      # Where each figure is in `a`.
      idx <- matrix(NA_integer_, length(lines), length(cols))
      idx[at] <- g[p]
      label <- t$label[match(lines, t$line)]
      M[grepl(.PDF_NO_AMOUNT, tolower(label)), ] <- NA
      head <- t$header[match(cols, t$column)]
      head <- ifelse(is.na(head) | !nzchar(head), paste("column", cols), head)
      unit <- t$unit[match(cols, t$column)]
      name <- if (t$part[1] == "statement") t$statement[1] else
        paste0("note ", ifelse(is.na(t$note[1]), "", paste0(t$note[1], " ")),
               "(", if (!is.na(t$heading[1]) && nzchar(t$heading[1])) t$heading[1] else t$explains[1], ")")
      out[[length(out) + 1L]] <- list(M = M, idx = idx, label = label, head = head, unit = unit, name = name,
                                      equity = t$statement[1] %in% "equity")
    }
  }
  out
}

# The columns of a table that follow from others, right to left, as a
# derived column stands to the right of what it is worked out from.
.pdf_column_ties <- function(t) {
  M <- t$M
  K <- ncol(M)
  if (K < 3 || K > 30) return(list())
  nz <- function(x) !is.na(x) & x != 0
  ties <- list()
  used <- list()
  # A tie within the columns of one found already says nothing more: where it
  # holds, the columns it leaves out are nothing.
  covered <- function(cols) any(vapply(used, function(u) all(cols %in% u), NA))
  for (k in rev(seq_len(K))) {
    best <- NULL
    take <- function(tie) if (is.null(best) || tie$share > best$share) best <<- tie
    # Worked out from two others: their difference, or a per cent of them.
    for (i in seq_len(K)) for (j in seq_len(K)) {
      if (length(unique(c(i, j, k))) < 3 || i > j) next
      if (covered(c(i, j, k))) next
      r <- which(!is.na(M[, i]) & !is.na(M[, j]) & !is.na(M[, k]) & (nz(M[, i]) | nz(M[, j])))
      if (length(r) < 3 || sum(nz(M[r, i])) < 2 || sum(nz(M[r, j])) < 2 || sum(nz(M[r, k])) < 2) next
      x <- M[r, i]; y <- M[r, j]; z <- M[r, k]
      # Not a column said twice, nor one of nothing but the other.
      if (sum(abs(z - x) > 1.01) < 2 || sum(abs(z - y) > 1.01) < 2) next
      if (all(t$unit[c(i, j)] == t$unit[k])) {
        # The variance: one less the other, which way round it is printed for
        # costs is the report's own, so either way on each line.
        d <- x - y
        plus <- abs(z - d) <= 1.01
        minus <- abs(z + d) <= 1.01
        back <- sum(minus) > sum(plus)
        tie <- list(k = k, from = if (back) c(j, i) else c(i, j), kind = "difference", rows = r,
                    hold = plus | minus, want = if (back) -d else d, share = mean(plus | minus))
        if (sum(tie$hold & nz(x) & nz(y) & nz(z)) >= 3 && tie$share >= 0.75) take(tie)
      }
      # A per cent: of the change, or the one of the other, each way round.
      if (max(abs(z)) <= 1000 && max(abs(c(x, y))) > 1000)
        for (o in list(c(i, j), c(j, i))) {
          a <- M[r, o[1]]; b <- M[r, o[2]]
          ok <- nz(b)
          for (kind in c("per cent", "index")) {
            p <- if (kind == "per cent") 100 * (a - b) / b else 100 * a / b
            hold <- ok & (abs(z - p) <= .PDF_PCT_ROOM | abs(z + p) <= .PDF_PCT_ROOM)
            if (sum(ok) < 4 || sum(hold) < 4 || mean(hold[ok]) < 0.75) next
            take(list(k = k, from = o, kind = kind, rows = r[ok], hold = hold[ok],
                      want = round(p[ok]), share = mean(hold[ok])))
          }
        }
    }
    # The sum of the columns next to it: the months, the quarters, the companies.
    for (run in list(if (k > 2) lapply(seq_len(k - 2), function(a) a:(k - 1)),
                     if (k < K - 1) lapply((k + 2):K, function(b) (k + 1):b))) for (s in run) {
      if (is.null(s) || any(t$unit[s] != t$unit[k])) next
      if (covered(c(s, k))) next
      # A line with a figure in one column of them, as a gain on one class
      # of assets, is no sum of them.
      r <- which(!is.na(M[, k]) & rowSums(!is.na(M[, s, drop = FALSE])) >= 2)
      if (length(r) < 3 || sum(nz(M[r, k])) < 2) next
      S <- M[r, s, drop = FALSE]
      if (!all(colSums(nz(S)) > 0)) next
      z <- M[r, k]
      if (any(colSums(abs(S - z) > 1.01, na.rm = TRUE) < 2)) next
      w <- rowSums(S, na.rm = TRUE)
      hold <- abs(z - w) <= max(1.01, 0.5 * length(s) + 0.01)
      # The capital in a statement of changes in equity is there at the start and
      # the end alone: two lines that say something are enough with the rest.
      if (sum(hold) >= 3 && sum(hold & nz(z) & rowSums(nz(S)) >= 2) >= 2 && mean(hold) >= 0.75)
        take(list(k = k, from = s, kind = "sum", rows = r, hold = hold, want = w, share = mean(hold)))
    }
    if (is.null(best)) next
    # Lines below the last that holds, two or more, are another table read as
    # part of this one, as the subsidiaries under the note on their cost.
    tail <- length(best$hold) - max(which(best$hold))
    if (tail >= 2) {
      keep <- seq_len(length(best$hold) - tail)
      best$rows <- best$rows[keep]
      best$hold <- best$hold[keep]
      best$want <- best$want[keep]
    }
    used[[length(used) + 1L]] <- c(best$from, best$k)
    ties[[length(ties) + 1L]] <- best
  }
  rev(ties)
}

# What a tie says, in words: "Afvigelse = Realiseret - Budget".
.pdf_tie_words <- function(t, tie) {
  h <- t$head
  rhs <- switch(tie$kind,
    difference = paste(h[tie$from[1]], "-", h[tie$from[2]]),
    `per cent` = paste0("(", h[tie$from[1]], " - ", h[tie$from[2]], ") / ", h[tie$from[2]], " in %"),
    index = paste0(h[tie$from[1]], " / ", h[tie$from[2]], " in %"),
    sum = if (length(tie$from) > 3) paste(h[tie$from[1]], "+ ... +", h[tie$from[length(tie$from)]]) else
      paste(h[tie$from], collapse = " + "))
  paste(h[tie$k], "=", rhs)
}

# Every tie in a report's accounts, and the lines where one does not hold.
.pdf_columns_agree <- function(a) {
  kr <- function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
  found <- character()
  bad <- character()
  for (t in .pdf_column_tables(a)) for (tie in .pdf_column_ties(t)) {
    found <- c(found, paste0(t$name, ": ", .pdf_tie_words(t, tie)))
    for (q in which(!tie$hold)) {
      r <- tie$rows[q]
      bad <- c(bad, paste0(t$name, ", ", t$head[tie$k], ", ", t$label[r], ": ",
                           kr(t$M[r, tie$k]), " where the others give ", kr(tie$want[q])))
    }
  }
  if (!length(found)) return(NULL)
  list(ok = !length(bad),
       detail = if (length(bad)) paste(utils::head(bad, 8), collapse = "; ") else paste(found, collapse = "; "))
}

# Does one line of a table, `v` over its columns, hold the tie?
.pdf_tie_row <- function(tie, v) {
  z <- v[tie$k]
  if (is.na(z)) return(FALSE)
  switch(tie$kind,
    difference = {
      d <- v[tie$from[1]] - v[tie$from[2]]
      !is.na(d) && (abs(z - d) <= 1.01 || abs(z + d) <= 1.01)
    },
    sum = abs(z - sum(v[tie$from], na.rm = TRUE)) <= max(1.01, 0.5 * length(tie$from) + 0.01),
    FALSE)
}

# Recognition misreads, and a tie across tells which figure. On a page that was
# a picture, where a line does not hold, a figure is read as it may have been
# (.pdf_misread): a single digit among amounts is first taken for the dash that
# stands for nothing, then one digit for another that looks like it, where one
# figure alone makes the line hold. A figure in a column that adds up down is
# held to be right. `corrected` marks those it changes.
#
# Then a column worked out from others, as a per cent of the budget, is
# reconciled where it holds on every line and they are reconciled.
.pdf_columns_mend <- function(a) {
  if (!nrow(a) || !all(c("ocr", "corrected", "reconciled") %in% names(a))) return(a)
  # In a report of text nothing was misread.
  scan <- unique(a$id[a$ocr %in% TRUE])
  from <- which(a$id %in% scan)
  tables <- lapply(.pdf_column_tables(a[from, , drop = FALSE]), function(t) { t$idx[] <- from[t$idx]; t })
  for (t in tables) for (tie in .pdf_column_ties(t)) {
    if (!tie$kind %in% c("difference", "sum")) next
    cols <- c(tie$k, tie$from)
    big <- stats::median(abs(t$M[, cols]), na.rm = TRUE) >= 100
    for (q in which(!tie$hold)) {
      r <- tie$rows[q]
      v <- t$M[r, ]
      dash <- NULL
      found <- list()
      for (j in cols) {
        i <- t$idx[r, j]
        if (is.na(i) || !isTRUE(a$ocr[i]) || isTRUE(a$reconciled[i]) || is.na(v[j]) || v[j] == 0) next
        for (z in .pdf_misread(v[j])) {
          w <- v
          w[j] <- z
          if (!.pdf_tie_row(tie, w)) next
          if (z == 0 && big) dash <- c(dash, i)
          found[[length(found) + 1L]] <- c(i, z)
        }
      }
      fix <- if (length(dash) == 1L) c(dash, 0) else if (length(found) == 1L) found[[1]] else NULL
      if (is.null(fix)) next
      a$value[fix[1]] <- fix[2] * a$unit[fix[1]]
      a$corrected[fix[1]] <- TRUE
    }
  }
  for (t in .pdf_column_tables(a)) for (tie in .pdf_column_ties(t)) {
    if (!all(tie$hold)) next
    src <- t$idx[tie$rows, tie$from]
    if (!all(a$reconciled[src[!is.na(src)]])) next
    own <- t$idx[, tie$k]
    a$reconciled[own[!is.na(own)]] <- TRUE
  }
  a
}
