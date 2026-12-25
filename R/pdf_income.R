# The income statement in a printed report, and the notes to it
#
# Reports for internal use have the lines a company wants, under the names it
# gives them, so neither is taken for known here. What every income statement
# has in common is that it adds up: each result is the one before it and the
# lines between. Adding up from the top finds the subtotals, the signs, and
# where the statement begins and ends. A note belongs to a line by its number
# and proves it by ending in the line's amount.

#' The income statement of a printed report, and its notes
#'
#' Reads the income statement out of a PDF line by line, with every column it
#' has, and then the notes the lines refer to. Made to work also for reports
#' that were never filed, such as a company's own accounts with
#' specifications: no line has to have a name that is known beforehand.
#'
#' The statement is found by its sums. A line that is the total of those above
#' it is marked `"sum"`, whatever it is called, and the statement ends where
#' everything has been added into the result for the year. The notes are found
#' by number, and where a report has none, by a table further on that adds up
#' to the line's amount. The lines of a note may have notes of their own, such as
#' revenue by market and one of the markets by product, and they are followed too.
#'
#' @section Signs:
#' A note on wages says 500 where the statement says -500. The note gets the
#' sign of its line in the statement, so that the two can be held together, and
#' a statement that prints its costs without a minus gets one: every sum is then
#' the plain sum of its lines, and a cost is below zero everywhere. `turned`
#' marks the figures whose sign is not the printed one. It takes a sum to know
#' which way to turn, so where `reconciled` is `FALSE` the signs are as printed.
#'
#' A page that was a picture may have lost a minus in recognition. There, and
#' only there, a figure is given the other sign where that makes a sum right to
#' the krone and the sum is either called a total or right as printed in another
#' column. So too where one digit, read as one that looks like it (3 for 8, 1 for
#' 7), or a single digit read for the dash that stands for nothing, is the only one
#' that makes a column add up. `corrected` marks those
#' figures; their `value` is not as recognised.
#' In a report that has its text, a sign is never changed this way: a wrong one
#' is the report's own.
#'
#' @section How far to trust it:
#' Amounts are given as printed and nothing is put in their place, but for the
#' signs above. `reconciled` says if they vouch for each other. For the
#' statement: do the lines add up to the result for the year? That is told
#' column by column, so that a figure misread in last year's column leaves this
#' year's reconciled. For a note: is the amount of its line in the
#' statement in it, as the sum of the lines above or under the same name? A note
#' that says something else than how the amount is made up, such as the number
#' of employees alone, is `FALSE` without being wrong. Reports with no statement that
#' could be read, or one that does not add up, are named in a warning.
#'
#' @inheritParams pdf_text
#'
#' @return A tibble with one row per figure: `id`, `cvr`, `name`, `period_start`,
#'   `period_end` and `report` as [read_pdf_reports()] finds them, `part` (`"statement"` or `"note"`), `level` (0 for the
#'   statement, 1 for a note to it, 2 for a note to a line of that note), `note` (its number,
#'   for a line of the statement the one it refers to), `heading` (of the note),
#'   `explains` (the line the note belongs to; a note to several, such as fixed
#'   assets with a column for each class, names them all with `"; "` between),
#'   `under` (the heading a line of the statement stands under), `line`
#'   (numbered down the statement or the note), `label`, `role` (`"line"` or
#'   `"sum"`), `column` (from the left), `header` (the words over the column,
#'   such as the year, budget, or group), `year` (the one in the header, `NA`
#'   for a budget), `value` (in kroner, or the
#'   currency of the report, also where it is in thousands), `turned` (was the
#'   sign changed, see below?), `unit`, `reconciled`, `corrected` (was the sign
#'   that recognition gave changed? See below), `ocr` (was the page a picture?),
#'   `page` and `file`.
#'
#' @seealso [read_pdf_reports()] for whose report it is and for files with more
#'   than one, [read_pdf_movements()] for the fixed asset note, [read_pdf_tables()]
#'   for every line of the report.
#' @examples
#' \dontrun{
#' p <- read_pdf_income("materiale/pdf")
#' p[p$part == "statement" & p$column == 1, c("note", "label", "role", "value")]
#' # What the staff costs are made up of
#' p[p$part == "note" & grepl("personale", p$explains, ignore.case = TRUE), ]
#' }
#' @keywords internal
read_pdf_income <- function(path, cores = 1) {
  .pdf_income_table(.pdf_read(path, "income", cores))
}

.pdf_income_table <- function(x) {
  out <- x$income
  if (is.null(out)) out <- .pdf_no_rows(statement = character(),
    part = character(), level = integer(), note = character(), heading = character(),
    explains = character(), under = character(), line = integer(), label = character(),
    role = character(), column = integer(), header = character(), year = integer(),
    value = numeric(), turned = logical(), unit = numeric(), reconciled = logical(), corrected = logical(),
    ocr = logical(),
    page = integer())
  main <- x$reports[!x$reports$holds %in% "notes", ]
  none <- .pdf_called(main[!main$id %in% out$id[out$statement == "income"], ])
  if (length(none))
    cli::cli_warn(c(
      "No income statement was found in {length(none)} report{?s}: {.file {none}}.",
      "i" = "{.fn read_pdf_tables} has the lines as printed.",
      "i" = "If it is the notes to another document, {.fn read_pdf_reports} shows what it was taken for."))
  # A column of per cent beside the amounts is no sum, and is not told of.
  s <- out[out$statement == "income" & out$part == "statement", , drop = FALSE]
  if (nrow(s)) {
    key <- paste(s$id, s$file, s$page, s$column)
    size <- tapply(abs(s$value / s$unit), key, max, na.rm = TRUE)[key]
    most <- tapply(abs(s$value / s$unit), paste(s$id, s$file, s$page), max, na.rm = TRUE)[paste(s$id, s$file, s$page)]
    s <- s[size >= 0.02 * most, , drop = FALSE]
  }
  off <- .pdf_called(main[main$id %in% s$id[!s$reconciled], ])
  if (length(off))
    cli::cli_warn(c(
      "The income statement does not add up as read in {length(off)} report{?s}: {.file {off}}.",
      "i" = "The lines are there with {.code reconciled = FALSE}. Hold them against the report."))
  rownames(out) <- NULL
  tibble::as_tibble(out[c("id", "cvr", "name", "period_start", "period_end", "report", "statement", "part",
                          "level", "note", "heading", "explains", "under", "line", "label", "role",
                          "column", "header", "year", "value", "turned", "unit", "reconciled", "corrected",
                          "ocr", "page", "file")])
}

.PDF_RESULT <- paste0(
  "^\\W*(.rets|periodens|regnskabs.rets|samlet|nettto?)? ?(netto)?(resultat|overskud|underskud|over-/underskud)",
  "( ?/ ?underskud)?( i ?alt| efter skat| for (.ret|perioden))?\\W*$",
  "|^\\W*(net )?(profit|loss|result|income)( ?/ ?\\(?loss\\)?)? ?(for the (year|period)|after tax)?\\W*$",
  "|^\\W*net (profit|loss|income|result)")
.PDF_SUM <- paste0("resultat|fortjeneste|d.kningsbidrag|i ?alt\\b|total|profit|loss|result|margin|ebit|overskud|^$",
                   "|ultimo|pengestr.mme fra|pengestr.mme\\W*$|cash flows? from|aktiver$|passiver$|forskydning|.ndring|balancesum")
.PDF_MONTH <- "^(jan|feb|mar|apr|ma[ij]|jun|jul|aug|sep|o[kc]t|nov|de[sc])"

# A line that is what is left at the end: the day alone will do, as recognition
# may lose the month after it.
.PDF_LEFT_AT_END <- "(ultimo|slut|udgang|\\bend\\b|year.end|\\b(28|29|30|31)\\b)"

# The statements of a report. Each is found the same way: it adds up to its last
# line. What tells them apart is the title over it and what that line is called.
.PDF_KINDS <- list(
  income = list(
    title = "resultatopg.relse|driftsregnskab|income statement|profit and loss|statement of profit",
    end = .PDF_RESULT),
  assets = list(
    title = "^\\W*(koncern|moder\\w*)?\\W*(balance|aktiver|assets|balance sheet)\\b",
    end = paste0("^\\W*(sum |i alt |samlede |total )?(aktiver|assets),?( i ?alt| total| in total)?\\W*$",
                 "|^\\W*balance(sum| i ?alt)\\W*$|^\\W*aktiver,? i ?alt")),
  liabilities = list(
    title = paste0("^\\W*(koncern|moder\\w*)?\\W*(balance|passiver|egenkapital og (g.ld|forpligtelser)",
                   "|liabilities|equity and liabilities)\\b"),
    end = paste0("^\\W*(sum |i alt |samlede )?passiver,?( i ?alt| total)?\\W*$",
                 "|^\\W*(egenkapital og (g.ld|(g.lds)?forpligtelser)|balancesum|balance)( i ?alt)\\W*$",
                 "|^\\W*(egenkapital og (g.ld|(g.lds)?forpligtelser)|balancesum)\\W*$",
                 "|^\\W*(total )?(equity(,| and)|liabilities and)[a-z, ']* ?(liabilities|equity)( total| in total)?\\W*$",
                 "|^\\W*passiver,? i ?alt")),
  `cash flow` = list(
    title = "pengestr.msopg.relse|pengestr.mme|cash flow",
    end = paste0("(likvid|beholdning|cash).*", .PDF_LEFT_AT_END, "|(ultimo|slut).*likvid")),
  equity = list(
    title = "egenkapitalopg.relse|changes in equity|bev.gelser p. egenkapital|^\\W*([0-9]{1,2}\\W*)?(note [0-9]{1,2}\\W*)?egenkapital\\W*$",
    end = paste0("^\\W*(egenkapital|saldo|balance|equity)\\b.*", .PDF_LEFT_AT_END,
                 "|^\\W*(egenkapital|saldo) (pr|ved)\\b")))

# The equity a statement of changes begins with, however it is said.
.PDF_EQUITY_START <- "egenkapital|equity|saldo|balance|primo|\\b0?1[. /-]+(jan|0?1\\b)"

# What the income statement reads into; the others need asking for.
.PDF_ALL_KINDS <- names(.PDF_KINDS)
.PDF_ANY_TITLE <- paste0("(", vapply(.PDF_KINDS, `[[`, "", "title"), ")", collapse = "|")

.pdf_all_rows <- function(pages, doc = rep(1L, length(pages))) {
  lapply(seq_along(pages), function(p) {
    l <- .pdf_rows(pages[[p]], p)
    if (!is.null(l)) l$doc <- doc[p]
    l
  })
}

.pdf_find_statements <- function(L, kinds = "income") {
  unlist(lapply(kinds, function(k) .pdf_find_kind(L, k)), recursive = FALSE)
}

.pdf_find_kind <- function(L, kind) {
  found <- list()
  skip <- 0L
  for (p in seq_along(L)) {
    if (p <= skip || is.null(L[[p]])) next
    s <- .pdf_statement(L[[p]], kind)
    # A long one goes on overleaf. It begins on the first of the two, or its
    # heading is the last thing there: "Egenkapital" in a balance sheet, or in
    # the accounting policies, is no heading for the note on staff costs that
    # comes after it.
    if (is.null(s) && p < length(L) && !is.null(L[[p + 1L]]) && .pdf_titled(L[[p]], kind)) {
      two <- .pdf_join(L[[p]], L[[p + 1L]])
      s2 <- .pdf_statement(two, kind)
      n <- length(L[[p]]$line)
      title <- max(.pdf_titles(L[[p]], kind))
      if (!is.null(s2) && s2$ok && (min(s2$rows) <= n || !any(which(L[[p]]$has) > title) &&
                                    (kind == "income" || n - title <= 3L))) {
        s <- s2
        skip <- p + 1L
      }
    }
    if (!is.null(s)) {
      s$overview <- .pdf_overview(L[[p]])
      found[[length(found) + 1L]] <- s
    }
  }
  if (!length(found)) return(found)
  # The key figures of five years add up as a balance sheet does, and are none
  # where the report has one, though that one does not add up.
  over <- vapply(found, `[[`, NA, "overview")
  if (any(over) && !all(over)) found <- found[!over]
  if (kind == "income" && length(found) > 1) {
    on <- vapply(seq_along(found), function(k) .pdf_from_other(found[[k]], found[-k]), NA)
    found <- found[!on]
  }
  ok <- vapply(found, `[[`, NA, "ok")
  some <- vapply(found, function(s) any(s$cols), NA)
  # One that adds up is one; else the first that adds up in a column, and else
  # the first that only looks like it. Only whole ones are taken to be more
  # than one, as group and parent, or two years in one file.
  if (any(ok)) found[ok] else if (any(some)) found[which(some)[1]] else found[1]
}

# Is a page the key figures of the last years?
.pdf_overview <- function(L) .pdf_once(L, "overview", {
  top <- seq_len(min(8L, length(L$words)))
  top <- top[!L$has[top] & nchar(L$words[top]) < 60]
  any(.says("hovedtal|n.gletal|hoved-? ?og n|fem.rs|key figures|financial highlights|five-year", tolower(L$words[top])))
})

# A table that begins at a subtotal of another income statement, in every
# column, and ends in an amount that statement does not have, carries that
# statement on to something else: from the result before tax to the taxable
# income, or from the operating result to the tax result of a business whose
# owner is taxed. It is no income statement, and no second report, whatever
# its heading says; it needs no name to be told. One that begins at the gross
# profit and ends in the same result as a fuller one is a copy of it, and
# .pdf_income keeps the fuller.
.pdf_from_other <- function(s, others) {
  if (is.null(s) || nrow(s$V) < 2) return(FALSE)
  first <- abs(s$V[1, ])
  live <- which(!is.na(first) & first != 0)
  last <- abs(s$V[nrow(s$V), 1])
  if (!length(live) || is.na(last)) return(FALSE)
  for (o in others) {
    if (is.null(o) || ncol(o$V) < max(live)) next
    a <- abs(o$V)
    sums <- which(o$sum)
    sums <- sums[sums > 1L]
    begins <- any(vapply(sums, function(j) all(!is.na(a[j, live]) & abs(a[j, live] - first[live]) <= 1), NA))
    if (begins && !any(abs(a[, 1] - last) <= 1, na.rm = TRUE)) return(TRUE)
  }
  FALSE
}

# `doc` says which document each page is from, where accounts are in several.
.pdf_income <- function(pages, doc = rep(1L, length(pages)),
                        L = .pdf_all_rows(pages, doc), kinds = "income",
                        found = .pdf_find_statements(L, kinds),
                        big = vapply(split(pages, doc), .pdf_in_thousands, NA)) {
  if (!length(found)) return(NULL)
  # Each document says for itself if it is in thousands, `big`.
  # One that says nothing over its columns may say it in its words: "the
  # result for the year is 4.102 t.kr." of a statement that ends in 4.102.
  told <- list()
  for (st in found) {
    dd <- L[[st$page[1]]]$doc
    if (big[dd]) next
    key <- as.character(dd)
    if (is.null(told[[key]])) told[[key]] <- .pdf_told_thousands(pages[doc == dd])
    v <- abs(st$V[, 1])
    res <- v[nrow(st$V)]
    v <- unique(v[!is.na(v) & v >= 100])
    if ((!is.na(res) && res >= 100 && res %in% told[[key]]) || sum(v %in% told[[key]]) >= 2) big[dd] <- TRUE
  }
  # The same statement may stand in the review as well. The fullest stands.
  # Assets and liabilities come to the same, and are two all the same.
  # A copy has no figure the fuller one has not: group and parent may come to
  # the same result, and are two.
  key <- vapply(found, function(s) paste(s$kind, abs(s$V[nrow(s$V), 1])), "")
  size <- vapply(found, function(s) nrow(s$V), 1L)
  figs <- lapply(found, function(s) abs(s$V[, 1][!is.na(s$V[, 1])]))
  copy <- vapply(seq_along(found), function(i) any(vapply(seq_along(found), function(j)
    j != i && key[j] == key[i] && (size[j] > size[i] || (size[j] == size[i] && j < i)) &&
      all(figs[[i]] %in% figs[[j]]), NA)), NA)
  found <- found[!copy]

  out <- NULL
  memo <- new.env()
  docs <- vapply(found, function(s) L[[s$page[1]]]$doc, 1L)
  units <- lapply(seq_along(found), function(k) .pdf_units(found[[k]], big[docs[k]]))
  # A statement that does not say what it is in, as the statement of changes
  # in equity often does not, is in what the others of the document say.
  said <- vapply(units, `[[`, NA, "said")
  for (k in which(!said)) {
    u <- unique(vapply(units[said & docs == docs[k]], function(u) u$unit[1], 0))
    if (length(u) == 1L) units[[k]]$unit[] <- u
  }
  for (k in seq_along(found)) {
    s <- found[[k]]
    out <- rbind(out, .pdf_long(s, units[[k]], "statement", s$note, NA, NA, s$cols))
    out <- rbind(out, .pdf_all_notes(s, units[[k]], L, big, memo))
  }
  # A note is read for each statement that may have a line for it, and where a
  # report has two sets of statements, for both. A copy that comes to no line is
  # the same print once more.
  if (length(found) > 1L) {
    cell <- paste(out$part, out$note, out$heading, out$page, out$line, out$column, out$label, abs(out$value))
    fine <- out$reconciled %in% TRUE
    out <- out[!(out$part == "note" & !fine & cell %in% cell[fine]), , drop = FALSE]
  }
  id <- paste(out$part, out$note, out$page, out$line, out$column, out$label, out$value)
  # One note may explain several lines: fixed assets with a column for each
  # class, debt with a column for what falls due within the year. It is kept
  # once and names them all.
  note <- out$part == "note"
  if (any(note)) {
    # It names the lines it adds up to, where there are any: one that does not
    # is not explained by it.
    k <- which(note)
    ex <- tapply(k, id[k], function(j) {
      e <- out$explains[j]
      if (any(out$reconciled[j])) e <- e[out$reconciled[j]]
      paste(unique(e[!is.na(e)]), collapse = "; ")
    })
    ok <- tapply(out$reconciled[note], id[note], any)
    out$explains[note] <- ifelse(nzchar(ex[id[note]]), ex[id[note]], NA)
    out$reconciled[note] <- ok[id[note]]
  }
  out <- out[!duplicated(id), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# The heading of a tax table is none, though "Skattem\u00e6ssig resultatopg\u00f8relse"
# says it is (see .pdf_tax).
.pdf_titles <- function(L, kind = "income") .pdf_once(L, paste("title", kind), {
  # The lines that are a heading of any kind, few on any page.
  k <- .pdf_once(L, "title", {
    k <- which(!L$has & nchar(L$words) < 70)
    k <- k[.says(.PDF_ANY_TITLE, tolower(L$words[k]))]
    k[!.says(.PDF_TAX_TITLE, tolower(L$words[k]))]
  })
  if (length(k)) k[.says(.PDF_KINDS[[kind]]$title, tolower(L$words[k]))] else k
})

.pdf_titled <- function(L, kind = "income") length(.pdf_titles(L, kind)) > 0

# The last line of any statement: where another one ends, this one cannot begin
# above. Assets end where liabilities begin, on the same page.
.pdf_ends_any <- function(L) .pdf_once(L, "ends", {
  low <- tolower(L$label)
  Reduce(`|`, lapply(.PDF_KINDS, function(k) .says(k$end, low)))
})

# The first line of the table that line `start` is in: up to the title, or to
# where the amounts stand in other columns.
.pdf_first_line <- function(L, i, V, start, kind = "income") {
  title <- .pdf_titles(L, kind)
  title <- title[title < i[start]]
  from <- if (length(title)) which(i > max(title))[1] else 1L
  cols <- sum(!is.na(V[start, ]))
  k <- start
  while (k > from) {
    v <- V[k - 1L, ]
    # A page number or a date is not a line of it.
    if (!nzchar(L$label[i[k - 1L]]) && sum(!is.na(v)) < cols) break
    if (!length(title) && i[k] - i[k - 1L] > 3) break
    if (kind != "income" && .pdf_ends_any(L)[i[k - 1L]]) break
    k <- k - 1L
  }
  # Above a title-less table there may be lines of nothing but a name.
  while (k < start && all(is.na(V[k, ]) | V[k, ] == 0)) k <- k + 1L
  k
}

# Rows i of a page as a matrix of amounts, the note column set apart.
.pdf_matrix <- function(L, i) {
  cells <- L$w[L$w$figure & L$w$line %in% L$line[i], , drop = FALSE]
  if (!nrow(cells)) return(NULL)
  col <- .pdf_columns(cells$right)
  v <- .pdf_number(cells$text)
  v[is.na(v)] <- 0
  V <- matrix(NA_real_, length(i), length(col$at))
  V[cbind(match(cells$line, L$line[i]), col$column)] <- v
  # A column of notes has small whole numbers, and some line may point to two
  # of them, "5,6": that is not five and a bit.
  many <- grepl("^[0-9]{1,2}(,[0-9]{1,2})+$", cells$text)
  small <- vapply(seq_along(col$at), function(k) {
    z <- v[col$column == k]
    t <- cells$text[col$column == k]
    m <- many[col$column == k]
    !all(m) && all(m | (z > 0 & z <= 60 & z == round(z) & !grepl("[.,()-]", t)))
  }, NA)
  note <- L$number[i]
  # Notes stand left of the amounts.
  lead <- which(small & cumsum(!small) == 0)
  if (length(lead) && length(lead) < ncol(V)) {
    for (k in lead) {
      z <- which(!is.na(V[, k]))
      said <- cells$text[col$column == k][match(L$line[i][z], cells$line[col$column == k])]
      note[z] <- ifelse(is.na(note[z]), said, note[z])
    }
    V <- V[, -lead, drop = FALSE]
    col$at <- col$at[-lead]
  }
  # A page number, or a key in the margin, is a column of one.
  n <- colSums(!is.na(V))
  keep <- n >= max(1, 0.34 * max(n))
  # A column of nothing but single digits beside amounts is no amounts: marks
  # in the margin, or rules that text recognition took for ones and sevens.
  big <- max(abs(V), 0, na.rm = TRUE)
  tiny <- vapply(seq_len(ncol(V)), function(k) {
    z <- V[!is.na(V[, k]) & V[, k] != 0, k]
    length(z) > 0 && all(abs(z) <= 9 & z == round(z))
  }, NA)
  if (big >= 1000) keep <- keep & !tiny
  list(V = V[, keep, drop = FALSE], at = col$at[keep], note = note)
}

# Adding up from the top. Each line goes on a pile; one that is the sum of the
# last few takes their place. What is left at the result for the year, if all
# went well, is that alone.
.pdf_reduce <- function(V, label, ocr = FALSE, total = FALSE) {
  V0 <- V
  V0[is.na(V0)] <- 0
  size <- apply(abs(V0), 2, max)
  # This year in kroner and last year in thousands is a common pair. A column
  # of per cent is as small, but does not follow the amounts.
  thousands <- logical(length(size))
  b <- which.max(size)
  for (k in which(size > 100 & size[b] > 200 * size & size[b] < 5000 * size)) {
    i <- V0[, k] != 0 & V0[, b] != 0
    thousands[k] <- sum(i) >= 4 &&
      isTRUE(suppressWarnings(stats::cor(abs(V0[i, k]), abs(V0[i, b]))) > 0.6)
  }
  use <- which((size >= 0.02 * max(size) | thousands) & size > 0)
  n <- nrow(V0)
  out <- list(sum = logical(n), from = seq_len(n), left = integer(n),
              parts = vector("list", n), flip = matrix(FALSE, n, ncol(V)))
  if (!length(use)) return(out)
  V0 <- V0[, use, drop = FALSE]
  thousands <- thousands[use]
  room <- ifelse(thousands | max(size) < 1e5, 3, 2)
  exact <- ifelse(thousands, 3, 0.01)
  low <- tolower(label)
  named <- grepl(.PDF_SUM, low)
  # The line a statement ends in is a total whatever it is called, sure enough
  # to turn a sign that recognition lost.
  sure <- named | total
  ends <- rep_len(total, n)
  aside <- grepl("^\\W*(heraf|of which|hvoraf)\\b", low)
  filled <- rowSums(V0 != 0)
  # A line said again, with its name and its figures, as the change in cash is
  # over cash at the end of the year: it is there once already.
  name <- gsub("[^[:alnum:]]", "", low)
  for (i in which(duplicated(name) & nzchar(name) & filled > 0)) {
    j <- which(name[seq_len(i - 1L)] == name[i])
    if (any(vapply(j, function(k) all(V0[k, ] == V0[i, ]), NA))) aside[i] <- TRUE
  }
  pile <- integer(n)
  high <- 0L
  for (i in seq_len(n)) {
    if (aside[i]) next
    v <- V0[i, ]
    hit <- 0L
    # Cash that came to nothing over the year is the sum of what came in and out.
    zero <- filled[i] == 0
    # Nothing, and called a total, after two lines of nothing: a company with no
    # cash has no change in it either, and none at the end of the year.
    if (zero && named[i] && high >= 2L && all(filled[pile[c(high - 1L, high)]] == 0)) {
      hit <- 2L
      turn <- c(1, 1)
    } else if (high && (!zero || named[i])) {
      near <- pile[high:max(1L, high - 24L)]
      # A line like the one above it is a sum if it is called one, or if it is
      # that line to the krone in every column: stock that is all raw materials,
      # provisions that are all deferred tax, a group of one in the balance
      # sheet. A column of nothing on both is like, and so are lines of nothing
      # between them, as staff costs of none between the gross profit and the
      # contribution. So is the line a statement ends in, as cash at the end of a
      # first year, which is its change alone. In a first year, with the one
      # column, "Liabilities" is what "Current liabilities" above it comes to.
      twin <- filled[i] >= 2 | (filled[i] == 1 & (!out$sum[near] | ends[i] |
                                                    (nchar(name[i]) > 4L & endsWith(name[near], name[i]))))
      s <- .pdf_adds(V0[near, , drop = FALSE], v, exact, room, named[i], filled[near] > 0, twin)
      if (!is.null(s)) {
        hit <- length(s)
        turn <- s
      }
    }
    # A minus that recognition lost: the line, or one line of what it is made
    # of, has the wrong sign in a column, and with it turned the sum is right
    # to the krone. Only on a page read from a picture: in print a wrong sign
    # is the report's own.
    if (!hit && ocr && !zero && high) for (m in seq_len(min(high, 25L))) {
      at <- pile[(high - m + 1L):high]
      z <- V0[at, , drop = FALSE]
      if (sum(rowSums(z != 0) > 0) < 2 && !sure[i]) next
      f <- .pdf_flip(z, v, exact, out$sum[at], sure[i])
      if (is.null(f)) next
      V0[at, ] <- z * f$part
      V0[i, ] <- v <- v * f$line
      out$flip[at, use] <- out$flip[at, use] | f$part < 0
      out$flip[i, use] <- out$flip[i, use] | f$line < 0
      hit <- m
      turn <- rep(1, m)
      break
    }
    if (hit) {
      # Lines of nothing just above belong to it as well.
      while (hit < high && filled[pile[high - hit]] == 0) {
        hit <- hit + 1L
        turn <- c(1, turn)
      }
      at <- pile[(high - hit + 1L):high]
      out$sum[i] <- TRUE
      out$from[i] <- min(out$from[at])
      out$parts[[i]] <- cbind(at, turn)
      high <- high - hit
    }
    high <- high + 1L
    pile[high] <- i
    out$left[i] <- high
  }
  out
}

# The sign each line needs for line `end` to be the plain sum of those before
# it. What is taken off a total is turned, with all that it is made up of.
.pdf_turns <- function(r, end) {
  turn <- rep(1, length(r$sum))
  go <- function(i, s) {
    turn[i] <<- s
    p <- r$parts[[i]]
    for (k in seq_len(NROW(p))) go(p[k, 1], s * p[k, 2])
  }
  go(end, 1)
  turn
}

# How many of the lines above `v` is the sum of, the fewest that will do, and
# the sign each needs, the furthest first; or NULL. `z` has the lines from the
# nearest and up, `live` those that are not all nothing, and `twin` those that
# alone may be the sum: a line that is like the one above it.
#
# As printed; for a line that is called a sum also with the costs printed
# without a minus, or with the signs that fit every column. To the krone first:
# 126 is not 125 where 126 less 1 is.
#
# All lengths are tried at once, for the sum of one line more is the last sum
# and that line. One at a time it was a thousand sums to the page.
.pdf_adds <- function(z, v, exact, room, named, live = rowSums(z != 0) > 0, twin = TRUE) {
  p <- nrow(z)
  count <- cumsum(live)
  zero <- all(v == 0)
  may <- count >= 2L
  if (!zero) {
    one <- which(live)[1]
    if (named) may <- count >= 1L
    else if (!is.na(one) && rep_len(twin, p)[one] && all(z[one, ] == v)) may[one] <- TRUE
  }
  if (!any(may)) return(NULL)
  k <- ncol(z)
  sums <- z
  if (p > 1L) for (j in seq_len(k)) sums[, j] <- cumsum(z[, j])
  # Which lengths come to v, in every column.
  fits <- function(s, r) {
    ok <- may
    for (j in seq_len(k)) ok <- ok & abs(s[, j] - v[j]) <= r[j]
    which(ok)
  }
  signs <- function(m, s) {
    out <- rep(1, m)
    out[rev(live[seq_len(m)])] <- s
    out
  }
  if (named) {
    # The furthest line of each length, and that less the rest of them.
    far <- cummax(ifelse(live, seq_len(p), 0L))
    less <- -sums
    less[far > 0L, ] <- 2 * z[far, , drop = FALSE] - sums[far > 0L, , drop = FALSE]
  }
  # One small column would be hit by chance.
  free <- if (named && k >= 2L && max(abs(v)) >= 500) which(live & count >= 2L & count <= 8L) else integer()
  tried <- NULL
  for (r in if (zero) list(exact) else list(exact, room)) {
    plain <- fits(sums, r)[1]
    m <- plain
    if (named) {
      first <- fits(less, r)[1]
      minus <- fits(-sums, r)[1]
      m <- suppressWarnings(min(plain, first, minus, na.rm = TRUE))
      for (f in free[free < m]) {
        if (is.null(tried)) tried <- .pdf_all_signs(z, which(live), count[free[length(free)]])
        q <- tried[[count[f]]]
        at <- which(abs(q[, 1] - v[1]) <= r[1])
        for (j in seq_len(k)[-1]) at <- at[abs(q[at, j] - v[j]) <= r[j]]
        # The number of the combination says the signs: one bit for each line,
        # the furthest first.
        if (length(at)) return(signs(f, 1 - 2 * (bitwAnd(at[1] - 1L, 2^(seq_len(count[f]) - 1L)) > 0)))
      }
      if (is.infinite(m)) next
      if (!identical(plain, m)) return(signs(m, if (identical(first, m)) c(1, rep(-1, count[m] - 1L)) else -1))
    }
    if (!is.na(m)) return(rep(1, m))
  }
  NULL
}

# The sums of the first 1, 2, ... n of the lines `at` with every choice of
# signs. One line more doubles the choices, and is the first to change sign.
.pdf_all_signs <- function(z, at, n) {
  out <- vector("list", n)
  s <- rbind(z[at[1], ], -z[at[1], ])
  for (m in seq_len(n)) {
    if (m > 1L) {
      x <- z[at[m], ]
      s <- s[rep(seq_len(nrow(s)), each = 2L), , drop = FALSE] + rep(c(1, -1), nrow(s)) * rep(x, each = 2L * nrow(s))
    }
    out[[m]] <- s
  }
  out
}

# The signs to turn for `v` to be the plain sum of the lines `z`: in each
# column the sum as printed, or with the sign of the line itself turned, or of
# one line of the sum that is not a sum itself. One column must add up as
# printed, or the line be called a total, for one sign in every column would
# make too many sums by chance.
.pdf_flip <- function(z, v, room, issum, named) {
  k <- ncol(z)
  part <- matrix(1, nrow(z), k)
  line <- rep(1, k)
  plain <- 0L
  for (j in seq_len(k)) {
    d <- v[j] - sum(z[, j])
    if (abs(d) <= room[j]) {
      if (v[j] != 0) plain <- plain + 1L
      next
    }
    if (abs(v[j]) >= 10 && abs(v[j] + sum(z[, j])) <= room[j]) {
      line[j] <- -1
      next
    }
    # Turning a line takes it off twice.
    q <- which(!issum & abs(z[, j]) >= 10 & abs(d + 2 * z[, j]) <= room[j])
    if (length(q) != 1L) return(NULL)
    part[q, j] <- -1
  }
  if (all(part == 1) && all(line == 1)) return(NULL)
  if (!plain && !named) return(NULL)
  list(part = part, line = line)
}

# Which columns add up as `r` says the lines do.
# Digits recognition takes for each other.
.PDF_LOOKALIKE <- list("0" = c("8", "6", "9"), "1" = c("7", "4"), "2" = "7",
                       "3" = c("8", "5", "9"), "4" = "1", "5" = c("6", "3", "8"),
                       "6" = c("5", "8", "0"), "7" = c("1", "2"),
                       "8" = c("3", "6", "0", "9", "5"), "9" = c("8", "3", "0"))

# What a figure may have been before recognition: the same with one digit read
# as one that looks like it, and nothing where it is a single digit, for a dash
# that stands for nothing is read as "-9" or "-1".
.pdf_misread <- function(v) {
  d <- strsplit(format(abs(v), scientific = FALSE, trim = TRUE), "")[[1]]
  if (any(d == ".")) return(numeric())
  out <- if (abs(v) <= 9) 0 else numeric()
  for (at in seq_along(d)) for (b in .PDF_LOOKALIKE[[d[at]]]) {
    if (at == 1L && b == "0") next
    e <- d
    e[at] <- b
    out <- c(out, sign(v) * as.numeric(paste(e, collapse = "")))
  }
  unique(out)
}

# The one figure in column j that, read as it may have been (see
# .pdf_misread), makes the column add up; NULL if none or more than one.
.pdf_digit <- function(V, r, j) {
  x <- V[, j]
  x[is.na(x)] <- 0
  sums <- which(r$sum)
  if (!length(sums)) return(NULL)
  holds <- function(x) all(vapply(sums, function(i) {
    p <- r$parts[[i]]
    abs(sum(x[p[, 1]] * p[, 2]) - x[i]) <= 3
  }, NA))
  found <- NULL
  for (k in which(x != 0)) for (z in .pdf_misread(x[k])) {
    y <- x
    y[k] <- z
    if (holds(y)) {
      if (!is.null(found)) return(NULL)
      found <- list(row = k, value = z)
    }
  }
  found
}

.pdf_holds <- function(V, r) {
  V[is.na(V)] <- 0
  vapply(seq_len(ncol(V)), function(j) all(vapply(which(r$sum), function(i) {
    p <- r$parts[[i]]
    abs(sum(V[p[, 1], j] * p[, 2]) - V[i, j]) <= 3
  }, NA)), NA)
}

.pdf_statement <- function(L, kind = "income") {
  s <- .pdf_once(L, kind, .pdf_find_statement(L, kind))
  # A page has one number in the file and another in its report.
  if (!is.null(s)) {
    s$page <- L$page[s$rows]
    s$L <- L
    s <- .pdf_headed(s, L)
  }
  s
}

# The heading each line of a statement stands under, `under`: "Langfristede
# g\u00e6ldsforpligtelser" above the only long term debt, which then has no sum to
# say what it is. A heading holds until the next sum. That sum, where it has no
# name of its own, is the sum of what stands under the heading, and is named so.
.pdf_headed <- function(s, L) {
  n <- length(s$rows)
  s$under <- rep(NA_character_, n)
  # What stands over the changes in equity is the names of its columns.
  if (s$kind == "equity") return(s)
  bare <- !L$has & grepl("^\\W*(note )?[0-9 ,.+&-]*[[:upper:]\u00c6\u00d8\u00c5]", L$words) & grepl("\\p{L}{4}", L$words, perl = TRUE) &
    nchar(L$words) < 70 & !grepl("20[0-9]{2}|\\bkr\\b|\\bdkk\\b|\\bnote\\W*$", tolower(L$words))
  from <- max(1L, s$rows[1] - 6L)
  title <- .pdf_titles(L, s$kind)
  if (any(title < s$rows[1])) from <- max(title[title < s$rows[1]]) + 1L
  at <- which(bare)
  at <- setdiff(at[at >= from & at < s$rows[n]], title)
  if (!length(at)) return(s)
  unnumbered <- function(x) sub("^\\W*(note )?[0-9]{1,2}([ ,.+&-]+[0-9]{1,2})* ?[.:)|]* +", "", x, ignore.case = TRUE)
  text <- trimws(sub("(\\s+[0-9]{1,2}(\\s*[,+&-]\\s*[0-9]{1,2})*)?\\W*$", "", unnumbered(L$words[at])))
  # The first part of a name that runs over two lines is none; but
  # "Tilgodehavender" above "Tilgodehavender fra salg" is one.
  below <- findInterval(at, s$rows) + 1L
  plain <- function(x) gsub("\\W", "", tolower(x))
  part <- startsWith(plain(s$label[below]), plain(text)) &
    !startsWith(plain(unnumbered(L$words[s$rows[below]])), plain(text))
  at <- at[!part]
  text <- text[!part]
  below <- below[!part]
  if (!length(at)) return(s)
  now <- NA_character_
  for (k in seq_len(n)) {
    h <- which(below == k)
    if (length(h)) now <- text[h[length(h)]]
    s$under[k] <- now
    if (s$sum[k]) {
      if (!is.na(now) && grepl("^\\W*(i ?alt|total)?\\W*$", tolower(s$label[k]))) s$label[k] <- now
      now <- NA_character_
    }
  }
  s
}

# The figures of a page as a table a statement may be in, without those of the
# tax; the same for every kind of statement. Or those of its rows `only`.
.pdf_page_table <- function(L, only = NULL) {
  i <- which(L$has)
  if (!is.null(only)) i <- i[i %in% only]
  # A tax table adds up to a result as a statement does, and is none.
  if (length(i) >= 3) i <- i[!.pdf_tax_inside(L)[i]]
  if (length(i) < 3) return(NULL)
  m <- .pdf_matrix(L, i)
  if (is.null(m)) return(NULL)
  some <- rowSums(!is.na(m$V)) > 0
  i <- i[some]
  V <- m$V[some, , drop = FALSE]
  if (length(i) < 3) return(NULL)
  # A table of contents adds up too, as page numbers may: each larger than the
  # one before it, and none large.
  v1 <- V[!is.na(V[, 1]), 1]
  if (length(v1) >= 3 && max(abs(v1)) <= 300 && all(diff(v1) >= 0) && all(v1 == round(v1))) return(NULL)
  list(i = i, V = V, label = L$label[i], at = m$at, note = m$note[some])
}

.pdf_find_statement <- function(L, kind) {
  # Without its heading only an income statement is known.
  titled <- .pdf_titled(L, kind)
  if (!titled && kind != "income") return(NULL)
  s <- .pdf_table_statement(L, kind, .pdf_once(L, "table", .pdf_page_table(L)), titled)
  if (!titled) return(s)
  # Under other tables, as the equity in a note, a statement has columns that
  # are not theirs: read by itself it may have more of its figures.
  got <- function(s) if (is.null(s)) 0L else sum(!is.na(s$V)) + sum(!is.na(s$note))
  if (isTRUE(s$ok) && got(s) >= sum(L$w$figure & L$w$line %in% L$line[s$rows])) return(s)
  rows <- .pdf_own_rows(L, kind)
  if (is.null(rows)) return(s)
  own <- .pdf_table_statement(L, kind, .pdf_page_table(L, rows), titled)
  if (isTRUE(own$ok) && (!isTRUE(s$ok) || got(own) > got(s))) own else s
}

# The rows of a page from the last heading of a statement that has a last line
# under it, to that line; or NULL where they are all the figures of the page.
.pdf_own_rows <- function(L, kind) {
  end <- which(L$has & .says(.PDF_KINDS[[kind]]$end, tolower(L$label)))
  title <- .pdf_titles(L, kind)
  title <- title[title < max(end, 0L)]
  if (!length(title)) return(NULL)
  rows <- max(title):max(end)
  if (all(which(L$has) %in% rows)) NULL else rows
}

# The statement of a kind in the table `m` of a page, or NULL.
.pdf_table_statement <- function(L, kind, m, titled) {
  income <- kind == "income"
  # None without a line it may end in: asked first, for the sums take the time.
  if (is.null(m)) return(NULL)
  i <- m$i
  V <- m$V
  label <- m$label
  ocr <- isTRUE(L$ocr)
  total <- result <- .says(.PDF_KINDS[[kind]]$end, tolower(label))
  # The last line of a statement of changes in equity may have no name of its
  # own, or only the year where "Egenkapital 31. december" stands above it.
  if (kind == "equity") result <- result | grepl("^\\W*((20)?[0-9]{2})?\\W*$", label)
  if (!any(which(result) >= if (titled) 1L else 4L)) return(NULL)
  r <- .pdf_reduce(V, label, ocr, total)
  # The last line, and is there a line above where it begins that was not
  # added in?
  last <- function(r) {
    span <- seq_along(i) - r$from + 1L
    end <- which(result & r$sum & span >= 3)
    if (!length(end)) return(NULL)
    e <- switch(kind, assets = end[1], liabilities = end[length(end)], end[which.max(span[end])])
    list(end = end, span = span, short = .pdf_first_line(L, i, V, r$from[e], kind) < r$from[e])
  }
  e <- last(r)
  cols <- rep(!is.null(e), ncol(V))
  # One figure misread in one column keeps the others from adding up with it,
  # or has them add up by chance in a way that leaves lines out. Each column is
  # tried by itself, the one that goes furthest gives how the lines add up, and
  # every column is held to that.
  if ((is.null(e) || e$short) && ncol(V) > 1) {
    best <- NULL
    for (j in seq_len(ncol(V))) {
      if (sum(!is.na(V[, j]) & V[, j] != 0) < 3) next
      rj <- .pdf_reduce(V[, j, drop = FALSE], label, ocr, result)
      ej <- last(rj)
      if (is.null(ej) || ej$short) next
      if (is.null(best) || max(ej$span[ej$end]) > best$len)
        best <- list(r = rj, len = max(ej$span[ej$end]), j = j, e = ej)
    }
    if (!is.null(best)) {
      r <- best$r
      flip <- matrix(FALSE, nrow(V), ncol(V))
      flip[, best$j] <- r$flip[, 1]
      r$flip <- flip
      e <- best$e
      cols[] <- FALSE
    }
  }
  span <- if (is.null(e)) seq_along(i) - r$from + 1L else e$span
  end <- if (is.null(e)) integer() else e$end
  V[r$flip] <- -V[r$flip]
  # A column is reconciled where it adds up: one of per cent beside the amounts
  # was never added, and is reconciled only where it follows from them (see
  # .pdf_columns_mend).
  if (length(end)) cols <- .pdf_holds(V, r)
  # Recognition takes one digit for another that looks like it, 3 for 8. Where
  # one such digit, and only one, makes a column add up, it was that digit.
  # Not in a column of per cent, which is not a sum to begin with.
  size <- apply(abs(V), 2, max, 0, na.rm = TRUE)
  if (ocr && length(end) && !all(cols)) for (j in which(!cols & size >= 0.02 * max(size))) {
    fix <- .pdf_digit(V, r, j)
    if (is.null(fix)) next
    V[fix$row, j] <- fix$value
    r$flip[fix$row, j] <- TRUE
    cols[j] <- TRUE
  }
  ok <- length(end) > 0
  if (ok) {
    # Assets come first and liabilities last where both are on one page, and
    # both may end in a "balancesum".
    end <- switch(kind, assets = end[1], liabilities = end[length(end)], end[which.max(span[end])])
    start <- r$from[end]
    # The proposed distribution and the cash flow also come to the result.
    if (income && !titled && any(.says("forslag|disponer|pengestr.m|cash flow|udbytte", tolower(label[start:end])))) return(NULL)
    if (!titled && (span[end] < 4 || !income)) return(NULL)
    # A last line with no name ends the changes in equity only where a line
    # above it is the equity at the start. Of 192 public statements (2026) 62 end
    # in such a line, and all 62 begin so. What this leaves out are the first
    # lines of an income statement, beside a list of the report's contents.
    if (kind == "equity" && !total[end] && !any(.says(.PDF_EQUITY_START, tolower(label[start:end])))) return(NULL)
    # A line above that was not added in means that something is wrong there,
    # and not that the statement begins below it.
    first <- .pdf_first_line(L, i, V, start, kind)
    if (first < start) {
      start <- first
      cols[] <- FALSE
    }
  } else {
    if (!titled || !any(result) || (ncol(V) > 4 && kind != "equity")) return(NULL)
    end <- which(result)[1]
    start <- 1L
    if (end < 3) return(NULL)
  }
  if (!ok) cols[] <- FALSE
  k <- start:end
  turn <- if (any(cols)) .pdf_turns(r, end)[k] else rep(1, length(k))
  list(V = V[k, , drop = FALSE] * turn, turned = turn < 0, level = 0L, label = label[k],
       note = m$note[k], sum = r$sum[k], kind = kind, corrected = r$flip[k, , drop = FALSE],
       ok = all(cols), cols = cols, at = m$at, page = NULL, rows = i[k])
}

# The year a column is for: 2023, 2022/23, 31.12.23. A budget is for no year
# that has been.
.pdf_year <- function(h) {
  two <- sub("^.*?(20[0-9]{2})/(20)?([0-9]{2})(?![0-9]).*$", "20\\3", h, perl = TRUE)
  day <- sub("^.*[0-9]{1,2}[./-][0-9]{1,2}[./ -]+(20)?([0-9]{2})(?![0-9]).*$", "20\\2", h, perl = TRUE)
  one <- sub("^.*(20[0-9]{2}).*$", "\\1", h)
  y <- ifelse(two != h, two, ifelse(day != h, day, ifelse(one != h | grepl("^20[0-9]{2}$", h), one, NA)))
  y[is.na(h) | grepl("budget|estimat|forecast|prognose|afvig|varians|variance|indeks|index|%", tolower(h))] <- NA
  suppressWarnings(as.integer(y))
}

# A note with a heading has its words over the columns under it.
.pdf_over <- function(L, first, at, top = NULL) {
  none <- list(header = rep(NA_character_, length(at)), above = "")
  k <- which(L$line[seq_len(first - 1L)] > L$line[first] - 9)
  stop <- k[L$has[k] & nzchar(L$words[k])]
  stop <- stop[!grepl(.PDF_THOUSANDS, tolower(L$words[stop]), perl = TRUE)]
  if (length(stop)) k <- k[k > max(stop)]
  if (!is.null(top) && top >= 1) k <- k[k > top]
  if (!length(k)) return(none)
  w <- L$w[L$w$line %in% L$line[k], , drop = FALSE]
  # A line of prose has no gaps in it.
  prose <- vapply(split(seq_len(nrow(w)), w$line), function(z)
    length(z) >= 8 && max(w$x[z[-1]] - w$right[z[-length(z)]]) < 7, NA)
  if (any(prose)) w <- w[!w$line %in% as.integer(names(prose)[prose]), , drop = FALSE]
  if (!nrow(w)) return(none)
  h <- .pdf_column_names(w, at)
  low <- tolower(w$text)
  # Group and parent are each written once, over two columns. A running head may
  # name them both as well ("Koncern- og moderselskabets \u00e5rsregnskab"): it is
  # the line nearest the table with both that stands over the columns.
  side <- ifelse(grepl("^(koncern|group)", low), 1L, ifelse(grepl("^(moder|parent)", low), 2L, 0L))
  who <- which(side > 0L & w$right > at[1] - 60)
  both <- vapply(split(side[who], w$line[who]), function(k) length(unique(k)) == 2L, NA)
  if (any(both)) who <- who[w$line[who] == as.numeric(names(both)[max(which(both))])]
  who <- who[order(w$x[who])]
  who <- who[!duplicated(side[who])]
  # Over "31.12.22 31.12.21" as well, which say their years in two figures.
  years <- .pdf_year(h)
  if (length(who) == 2 && length(at) %% 2 == 0 && !anyNA(years) && anyDuplicated(years)) {
    said <- regmatches(h, regexec("20[0-9]{2}(/[0-9]{2,4})?", h))
    years <- ifelse(lengths(said) > 0, vapply(said, `[`, "", 1L), years)
    h <- paste(rep(w$text[who], each = length(at) / 2), years)
  }
  list(header = h, above = paste(low, collapse = " "))
}

# The words that end on the edge of a column or stand in the middle of it, from
# the nearest line and up for as long as there are any.
.pdf_column_names <- function(w, at) {
  out <- rep("", length(at))
  # A word with no place, or a column with no edge, says nothing of where a
  # heading stands. In a run of 1,322 internal reports (2026) one such stopped
  # the whole run.
  w <- w[!is.na(w$x) & !is.na(w$right), , drop = FALSE]
  edge <- at[!is.na(at)]
  if (!length(edge) || !nrow(w)) return(rep(NA_character_, length(at)))
  wide <- if (length(edge) > 1) min(diff(sort(edge))) else 80
  low <- tolower(w$text)
  year <- grepl("^(20[0-9]{2}(/[0-9]{2,4})?|t?\\.?(kr|dkk)\\.?)$", low)
  got <- FALSE
  for (l in rev(split(seq_len(nrow(w)), w$line))) {
    l <- l[!w$figure[l]]
    if (!length(l)) { if (got) break else next }
    # Two years a space apart are two headings all the same.
    gap <- w$x[l[-1]] - w$right[l[-length(l)]]
    part <- cumsum(c(TRUE, gap > 6 | (year[l[-1]] & gap > 4)))
    any <- FALSE
    for (g in split(l, part)) {
      from <- min(w$x[g])
      end <- max(w$right[g])
      k <- which.min(abs(at - end))
      mid <- (from + end) / 2
      over <- abs(at[k] - end) <= 6 || (end <= at[k] + 10 && mid > at[k] - min(wide, 60) && end - from < wide)
      if (over && end - from < max(wide, 60) * 1.2 && length(g) <= 4) {
        out[k] <- trimws(paste(paste(w$text[g], collapse = " "), out[k]))
        any <- TRUE
      }
    }
    if (got && !any) break
    got <- got || any
  }
  ifelse(nzchar(out), gsub("(\\p{L})- (?=\\p{Ll})", "\\1", out, perl = TRUE), NA_character_)
}

# The unit of each column of a table: what stands over the column, or over the
# table. One that does not say is in the units of `like`, the statement it is a
# note to, and else in what the report is in, `in_thousands`.
.pdf_units <- function(s, in_thousands, like = NULL, over = .pdf_over(s$L, s$rows[1], s$at, s$top), at = s$at) {
  money <- "\\b(kr|dkk|usd|eur|nok|sek|gbp)\\b"
  each <- tolower(ifelse(is.na(over$header), "", over$header))
  big <- grepl(.PDF_THOUSANDS, each, perl = TRUE) | grepl("\\bt\\.? ?(dkk|kr|usd|eur|nok|sek|gbp)", each)
  plain <- !big & grepl(money, each)
  all <- grepl(.PDF_THOUSANDS, over$above, perl = TRUE) && !any(plain)
  said <- any(big) || any(plain) || all || grepl(money, over$above)
  unit <- if (!said) .pdf_units_like(over$header, at, like)
  if (is.null(unit)) unit <- ifelse(big | ((all || (!said && in_thousands)) & !plain), 1000, 1)
  list(header = over$header, unit = unit, at = at, said = said)
}

# The units of a statement for the columns of a note to it: this year may be in
# kroner and last year in thousands. The columns of a note go by where they
# stand, for one of them may be empty; those for classes of assets are all this
# year's.
.pdf_units_like <- function(header, at, like) {
  u <- like$unit
  n <- length(header)
  if (!length(u)) return(NULL)
  classes <- any(grepl("[[:alpha:]]{4}", header)) && all(is.na(.pdf_year(header)))
  if (classes || length(unique(u)) == 1L) return(rep(u[1], n))
  if (length(at) == n && length(like$at)) {
    near <- vapply(at, function(x) { d <- abs(like$at - x); if (min(d) <= 12) which.min(d) else NA_integer_ }, 1L)
    if (!anyNA(near) && !anyDuplicated(near)) return(u[near])
  }
  if (length(u) == n) u else NULL
}

.pdf_long <- function(s, u, part, note, heading, explains, ok) {
  n <- nrow(s$V)
  k <- ncol(s$V)
  d <- data.frame(statement = if (is.null(s$kind)) "income" else s$kind,
                  part = part, note = rep(note, length.out = n), heading = heading,
                  explains = explains, line = seq_len(n), label = s$label,
                  role = ifelse(s$sum, "sum", "line"), page = s$page, level = s$level,
                  under = if (is.null(s$under)) NA_character_ else s$under)
  d <- d[rep(seq_len(n), each = k), , drop = FALSE]
  d$column <- rep(seq_len(k), n)
  d$turned <- rep(rep(s$turned, length.out = n), each = k)
  d$header <- rep(u$header, n)
  d$year <- rep(.pdf_year(u$header), n)
  d$unit <- rep(u$unit, n)
  v <- as.vector(t(s$V))
  # A count of people is a count also in a report in thousands.
  count <- grepl("\\bantal\\b|number of|^gennemsnitlig|^average", tolower(d$label)) & !is.na(v) & abs(v) < 1e4
  d$unit[count] <- 1
  # People are not turned with the wages.
  v[count & d$turned] <- -v[count & d$turned]
  d$turned <- d$turned & !count & !is.na(v) & v != 0
  d$value <- v * d$unit
  d$reconciled <- rep(ok, length.out = k)[d$column]
  d$corrected <- if (is.null(s$corrected)) FALSE else as.vector(t(s$corrected))
  d[!is.na(d$value), , drop = FALSE]
}

# The notes to a statement, and the notes to those: revenue by market in a
# note, and one of the markets by product further on.
.pdf_all_notes <- function(s, unit, L, in_thousands, memo = new.env()) {
  own <- unique(s$page)
  after <- vapply(L, function(l) !is.null(l) && l$page[1] > own[1] && !all(l$page %in% own), NA)
  rest <- L[after]
  # Specifications may begin right under the statement.
  here <- L[[own[length(own)]]]
  low <- if (length(own) == 1) max(s$rows) else max(s$rows) - length(L[[own[1]]]$line)
  if (low < length(here$line)) rest <- c(list(.pdf_below(here, low)), rest)
  if (!length(rest)) return(NULL)
  heads <- do.call(rbind, lapply(seq_along(rest), function(p) .pdf_note_heads(rest[[p]], p)))

  out <- NULL
  used <- character()
  todo <- list(list(s = s, unit = unit))
  while (length(todo)) {
    now <- todo[[1]]
    todo <- todo[-1]
    for (r in .pdf_notes_to(now$s, now$unit, rest, heads, in_thousands, used, memo)) {
      key <- paste(r$page, (if (is.null(r$L$own)) r$L$line else r$L$own)[r$rows])
      if (any(key %in% used) && now$s$level > 0L) next
      used <- c(used, key)
      r$level <- now$s$level + 1L
      r$kind <- now$s$kind
      out <- rbind(out, .pdf_long(r, r$unit, "note", r$number, r$heading, r$explains,
                                       if (is.null(r$cols)) r$ok else r$ok & r$cols))
      if (r$ok && r$level < 4L) {
        r$note <- r$refs
        todo[[length(todo) + 1L]] <- list(s = r, unit = r$unit)
      }
    }
  }
  out
}

# What stands under row `low` of a page.
.pdf_below <- function(L, low) {
  k <- seq_along(L$line) > low
  w <- L$w[L$w$line %in% L$line[k], , drop = FALSE]
  list(w = w, line = L$line[k], has = L$has[k], words = L$words[k], label = L$label[k],
       number = L$number[k], page = L$page[k], doc = L$doc)
}

# The notes to the lines of one table: by number, and else by amount.
.pdf_notes_to <- function(s, unit, rest, heads, in_thousands, used, memo = new.env()) {
  out <- list()
  tied <- NULL
  top <- s$level == 0L
  doc <- vapply(rest, `[[`, 1L, "doc")
  # Another document may be in other units than the statement and not say so.
  # A thousand times the amount is no accident, so both are tried there.
  other <- list(unit = ifelse(unit$unit == 1000, 1, 1000))
  refs <- strsplit(ifelse(is.na(s$note), "", s$note), ",")
  for (j in seq_along(refs)) {
   mine <- integer()
   for (n in as.integer(refs[[j]])) {
    for (z in .pdf_note_blocks(n, heads, rest, s$label[j], strict = !top)) {
      d <- z$L$doc
      r <- .pdf_note_read(z, s, j, unit, in_thousands[d])
      if (!isTRUE(r$ok)) {
        both <- .pdf_note_overleaf(z, n, heads, rest)
        both <- if (!is.null(both)) .pdf_note_read(both, s, j, unit, in_thousands[d])
        if (isTRUE(both$ok)) r <- both
      }
      if (d > 1L && !is.null(r) && !r$ok) {
        r2 <- .pdf_note_read(z, s, j, unit, in_thousands[d], like = other)
        if (r2$ok) r <- r2
        # Note 3 of another document need not be note 3 of this one.
        else if (!.alike(z$heading, s$label[j])) next
      }
      if (is.null(r) || (!top && !r$ok)) next
      r$number <- as.character(n)
      r$heading <- z$heading
      r$explains <- s$label[j]
      out[[length(out) + 1L]] <- r
      mine <- c(mine, length(out))
      if (r$ok) tied <- rbind(tied, c(j, d))
    }
   }
   # A line with two notes, as the depreciation with one note on intangible
   # and one on tangible assets: a line of each, together, is the line.
   if (length(unique(refs[[j]])) > 1 && length(mine) > 1 &&
       !any(vapply(out[mine], `[[`, NA, "ok"))) {
     both <- .pdf_notes_together(out[mine], s$V[j, 1] * unit$unit[1], s$label[j])
     if (!is.null(both)) for (k in seq_along(mine)) {
       out[[mine[k]]]$ok <- TRUE
       out[[mine[k]]]$cols <- seq_len(ncol(out[[mine[k]]]$V)) %in% both[[k]]
       tied <- rbind(tied, c(j, out[[mine[k]]]$L$doc))
     }
   }
  }
  # A line that has its note in the accounts may be specified further in another
  # document, so each is gone through.
  for (d in unique(doc)) for (j in setdiff(
    if (d == 1L) which(is.na(s$note) | !top) else seq_along(refs), tied[tied[, 2] == d, 1])) {
    # The results are the statement's own sums, and a note's total is its line.
    if (s$sum[j] && (!top || (j > 1 && .says(.PDF_RESULT, tolower(s$label[j]))))) next
    r <- .pdf_note_by_amount(s, j, unit, rest[doc == d], in_thousands[d], used, memo)
    if (is.null(r) && d > 1L)
      r <- .pdf_note_by_amount(s, j, unit, rest[doc == d], in_thousands[d], used, memo, like = other)
    if (!is.null(r)) {
      r$explains <- s$label[j]
      out[[length(out) + 1L]] <- r
    }
  }
  out
}

# One line from each of the notes, in this year's column or across the classes
# of a note, that together are `want`. The columns of each note that do it, or
# NULL.
.pdf_notes_together <- function(notes, want, name) {
  if (is.na(want) || want == 0 || length(notes) > 3) return(NULL)
  cand <- lapply(notes, function(r) {
    a <- sweep(r$V, 2, r$unit$unit, "*")
    a[is.na(a)] <- 0
    # Only lines like the line, or what is left at the end of the year.
    like <- vapply(r$label, .alike, NA, b = name) |
      grepl(paste0("regnskabsm.ssig|bogf.rt|ultimo|carrying|", .PDF_LAST_DAY), tolower(r$label))
    a[!like, ] <- 0
    rbind(data.frame(v = a[, 1], cols = I(rep(list(1L), nrow(a)))),
          if (ncol(a) > 1 && length(unique(stats::na.omit(.pdf_year(r$unit$header)))) <= 1)
            data.frame(v = rowSums(a), cols = I(rep(list(seq_len(ncol(a))), nrow(a)))))
  })
  room <- if (any(unlist(lapply(notes, function(r) r$unit$unit)) == 1000)) 1000 * length(notes) else length(notes)
  grid <- expand.grid(lapply(cand, function(d) seq_len(nrow(d))))
  tot <- Reduce(`+`, lapply(seq_along(cand), function(k) abs(cand[[k]]$v[grid[[k]]])))
  zero <- Reduce(`|`, lapply(seq_along(cand), function(k) cand[[k]]$v[grid[[k]]] == 0))
  hit <- which(abs(tot - abs(want)) <= room & !zero)
  if (!length(hit)) return(NULL)
  lapply(seq_along(cand), function(k) cand[[k]]$cols[[grid[[k]][hit[1]]]])
}

# Lines that may be the heading of a numbered note: the number in front, or
# alone to the right.
.pdf_note_heads <- function(L, p) {
  h <- .pdf_once(L, "heads", .pdf_find_note_heads(L))
  if (is.null(h)) NULL else cbind(p = p, h)
}

.pdf_find_note_heads <- function(L) {
  n <- suppressWarnings(as.integer(ifelse(!L$has, L$number, NA)))
  text <- L$words
  k <- which(!is.na(n))
  text[k] <- sub("^\\W*(note )?[0-9]{1,2} ?[.:)|]* +", "", L$words[k], ignore.case = TRUE)
  lone <- which(L$has & nzchar(L$words) & nchar(L$words) < 90)
  # A line whose one figure is a number of one or two digits.
  f <- which(L$w$figure)
  at <- match(L$w$line[f], L$line)
  one <- f[!at %in% at[duplicated(at)] & at %in% lone & grepl("^[0-9]{1,2}$", L$w$text[f])]
  n[match(L$w$line[one], L$line)] <- as.integer(L$w$text[one])
  # A line of a statement whose name runs over two, with its note in front, is
  # no heading: its figures stand on the next line, under the rest of the name.
  for (i in which(!is.na(n) & !L$has)) {
    nx <- i + 1L
    if (nx <= length(L$has) && L$has[nx] && nzchar(text[i]) &&
        startsWith(L$label[nx], text[i]) && L$label[nx] != text[i] &&
        L$label[nx] != L$words[nx]) n[i] <- NA
  }
  # Columns of years beside the heading make no figures: "2. Personale 2023 2022".
  i <- which(!is.na(n))
  if (!length(i)) return(NULL)
  data.frame(i = i, n = n[i], text = trimws(sub("( +(20[0-9]{2}(/[0-9]{2,4})?|t?\\.?kr\\.?|t?dkk))+$", "", text[i], ignore.case = TRUE)),
             lone = i %in% lone)
}

.alike <- function(a, b) {
  f <- function(t) { t <- strsplit(gsub("[^[:alpha:] ]", " ", tolower(t)), " +")[[1]]; substr(t[nchar(t) > 3], 1, 6) }
  a <- f(a); b <- f(b)
  length(a) && length(b) && any(a %in% b)
}

# Where note n stands: from its heading to the next.
.pdf_note_blocks <- function(n, heads, rest, label, strict = FALSE) {
  if (is.null(heads)) return(NULL)
  h <- heads[heads$n == n, , drop = FALSE]
  if (!nrow(h)) return(NULL)
  alike <- vapply(h$text, .alike, NA, b = label)
  if (any(alike) || strict) h <- h[alike, , drop = FALSE]
  else h <- h[!h$lone, , drop = FALSE]
  out <- list()
  for (k in seq_len(nrow(h))) {
    L <- rest[[h$p[k]]]
    later <- heads$i[heads$p == h$p[k] & heads$i > h$i[k] & heads$n > n & heads$n <= n + 4]
    to <- if (length(later)) min(later) - 1L else length(L$line)
    if (to > h$i[k]) out[[length(out) + 1L]] <-
      list(L = L, rows = (h$i[k] + 1L):to, heading = h$text[k], p = h$p[k], last = !length(later))
  }
  out
}

# The last note of a page may go on overleaf, with no heading there: its rows
# on both pages, to where the next note begins. NULL where there is no more.
.pdf_note_overleaf <- function(z, n, heads, rest) {
  p <- z$p + 1L
  if (!z$last || p > length(rest) || is.null(rest[[p]]) || !identical(rest[[p]]$doc, z$L$doc)) return(NULL)
  b <- rest[[p]]
  later <- heads$i[heads$p == p & heads$n > n & heads$n <= n + 4]
  to <- if (length(later)) min(later) - 1L else length(b$line)
  if (!any(b$has[seq_len(to)])) return(NULL)
  z$rows <- c(z$rows, length(z$L$line) + seq_len(to))
  z$L <- .pdf_join(z$L, b)
  z
}

# The note ends where the name of another line stands as a heading: the
# specification of that one, which has no number. It stands where the names
# do; over a column, "anl\u00e6gsaktiver" is the last word of what the column is.
.pdf_note_read <- function(z, s, j, unit, in_thousands, like = unit, up = TRUE) {
  plain <- function(t) gsub("[^[:alpha:]]", "", tolower(t))
  next_one <- which(!z$L$has[z$rows] & nzchar(plain(z$L$words[z$rows])) &
                      plain(z$L$words[z$rows]) %in% setdiff(plain(s$label), plain(s$label[j])))
  if (length(next_one)) {
    begins <- function(k) vapply(k, function(k) min(z$L$w$x[z$L$w$line == z$L$line[k]]), 0)
    names <- z$rows[z$L$has[z$rows]]
    if (length(names)) next_one <- next_one[begins(z$rows[next_one]) <= min(begins(names)) + 40]
  }
  if (length(next_one)) z$rows <- z$rows[seq_len(next_one[1] - 1L)]
  # A tax table ends the note, and is no note itself: it is read for itself
  # (see .pdf_tax). Where the note begins with one, as a note on the tax may
  # with the computation of taxable income, the note is what comes after it:
  # the tax at the rate, and what is added to that.
  blocks <- .pdf_tax_blocks(z$L)
  tax <- .pdf_tax_inside(z$L, blocks = blocks)
  if (length(z$rows) && z$rows[1] > 1L && tax[z$rows[1] - 1L]) return(NULL)
  if (any(tax[z$rows])) {
    at <- which(tax[z$rows])[1]
    if (any(z$L$has[z$rows[seq_len(at - 1L)]])) z$rows <- z$rows[seq_len(at - 1L)] else {
      b <- blocks[[which(vapply(blocks, function(b) z$rows[at] %in% b$all, NA))[1]]]
      rest <- z$rows[z$rows > max(b$core)]
      other <- which(tax[rest] & !rest %in% b$all)
      if (length(other)) rest <- rest[seq_len(other[1] - 1L)]
      z$rows <- rest
    }
  }
  i <- z$rows[z$L$has[z$rows]]
  # The number at the foot of the page.
  while (length(i) && .foot(z$L, utils::tail(i, 1))) i <- utils::head(i, -1)
  if (!length(i)) return(NULL)
  m <- .pdf_matrix(z$L, i)
  if (is.null(m)) return(NULL)
  some <- rowSums(!is.na(m$V)) > 0
  i <- i[some]
  V <- m$V[some, , drop = FALSE]
  if (!length(i)) return(NULL)
  label <- z$L$label[i]
  # The numbers of people under the staff costs are not part of the sum; each
  # table of the note is added up by itself.
  # "Of which within a year" just above a total with no name is taken off:
  # the debt, less what falls due within the year, is the rest.
  named_as <- ifelse(nzchar(label), label, "i alt")
  off <- grepl("^\\W*(heraf|hvoraf|of which)\\b", tolower(named_as)) & c(!nzchar(label)[-1], FALSE)
  named_as[off] <- sub("^\\W*(heraf|hvoraf|of which)\\s*", "", named_as[off], ignore.case = TRUE)
  r <- .pdf_reduce(V, named_as)
  b <- list(V = V, label = label, sum = r$sum, at = m$at, page = z$L$page[i], rows = i, L = z$L,
            top = if (!is.null(z$heading)) z$rows[1] - 1L,
            refs = m$note[some], off = off)
  b$unit <- .pdf_units(b, in_thousands, like)
  hit <- .pdf_same(V, b$unit$unit, s$V[j, ], unit$unit)
  # A numbered note can contain specifications of its own lines after its
  # total. End this table before the first such heading, leaving those rows
  # available to the recursive note reader instead of marking them used.
  if (identical(s$kind, "income") && any(hit & r$sum)) {
    end <- which(hit & r$sum)[1]
    parts <- which(seq_along(label) < end & !r$sum)
    keys <- .pdf_label_key(label[parts])
    subnote <- z$rows[!z$L$has[z$rows] & z$rows > i[end] &
                       .pdf_label_key(z$L$words[z$rows]) %in% keys[nzchar(keys)]]
    if (length(subnote)) {
      z$rows <- z$rows[z$rows < subnote[1]]
      return(.pdf_note_read(z, s, j, unit, in_thousands, like, up))
    }
  }
  # The amount is in the note: as the sum of the lines above, as the first of
  # them, or under the name it has in the statement.
  # A note to the balance sheet, the cash flow or the equity ends in the amount:
  # what is left at the end of the year, after the movements.
  ending <- !identical(s$kind, "income") & !is.null(s$kind) &
    (seq_along(label) == length(label) |
       grepl(paste0("ultimo|regnskabsm.ssig|bogf.rt|i ?alt|carrying|end of|saldo|", .PDF_LAST_DAY), tolower(label)))
  # A note on fixed assets has a column for each class and one for them all,
  # and this year's amount stands in that.
  if (!any(hit & ending) && any(ending)) {
    want <- s$V[j, 1] * unit$unit[1]
    before <- if (ncol(s$V) > 1) s$V[j, 2] * unit$unit[min(2, length(unit$unit))] else NA
    # A class that is gone this year, sold or split off: what it was at the
    # start of the year is last year's amount, and at the end there is none.
    if (!is.na(want) && want == 0 && !is.na(before) && before != 0) {
      a <- sweep(V, 2, b$unit$unit, "*")
      a[is.na(a)] <- 0
      room <- if (any(b$unit$unit == 1000) || unit$unit[1] == 1000) 1000 else 1
      low <- tolower(label)
      start <- grepl(paste0("primo|begin|", .PDF_FIRST_DAY), low)
      end <- ending & grepl(paste0("ultimo|regnskabsm.ssig|bogf.rt|end of|", .PDF_LAST_DAY), low)
      gone <- vapply(seq_len(ncol(a)), function(k)
        any(start & abs(abs(a[, k]) - abs(before)) <= room) && any(end & a[, k] == 0), NA)
      if (any(gone)) hit <- hit | end
    }
    if (!is.na(want) && want != 0) {
      a <- sweep(V, 2, b$unit$unit, "*")
      a[is.na(a)] <- 0
      room <- if (any(b$unit$unit == 1000) || unit$unit[1] == 1000) 1000 else 1
      years <- unique(stats::na.omit(.pdf_year(b$unit$header)))
      hit <- hit | (ending & apply(abs(abs(a) - abs(want)) <= room, 1, any))
      # Columns for classes, and not years: the line may be all of them where
      # there is no column for the total, or the debt less what falls due
      # within the year.
      if (!any(hit & ending) && ncol(a) > 1 && length(years) <= 1) {
        whole <- abs(abs(rowSums(a)) - abs(want)) <= room * ncol(a)
        pair <- apply(a, 1, function(x) {
          d <- outer(x, x, "-")
          any(abs(abs(d[upper.tri(d)]) - abs(want)) <= room & x[row(d)[upper.tri(d)]] != 0 & x[col(d)[upper.tri(d)]] != 0)
        })
        hit <- hit | (ending & (whole | pair))
      }
      # Debt this year, what of it falls due within the year, after five
      # years, and debt last year: the long-term part is the first less the
      # second, though the columns are not all classes.
      if (!any(hit & ending) && ncol(a) > 2) {
        less <- apply(a, 1, function(x) any(x[1] != 0 & x[-1] != 0 &
                                               abs(abs(x[1] - x[-1]) - abs(want)) <= room))
        hit <- hit | (ending & less)
      }
      # The classes in two tables, one under the other: the line is what they
      # are all worth at the end of the year.
      worth <- grepl("regnskabsm.ssig|bogf.rt|carrying", tolower(label))
      if (!any(hit & ending) && sum(worth) >= 2 && length(years) <= 1 &&
          abs(sum(abs(a[worth, , drop = FALSE])) - abs(want)) <= room * sum(a[worth, ] != 0))
        hit <- hit | worth
    }
  }
  # A total under a rule often has no name, and the last line of a note is
  # where it ends. Where a line above has lost last year's figure, the columns
  # do not all add up; this year's must.
  foot <- !grepl("[[:alpha:]]{3}", label) | seq_along(label) == length(label)
  # A line of the note by name with the line's amounts of both years, as what
  # of the debt falls due within the year: that is the line.
  named <- !foot & (sum(s$V[j, ] != 0, na.rm = TRUE) >= 2 |
    grepl("0 ?- ?1 \u00e5r|inden for (1|et|12)|kortfrist|n\u00e6ste \u00e5r|within (one|1) year", tolower(label)))
  if (any(hit & foot & !r$sum))
    foot <- foot & .pdf_reduce(V[, 1, drop = FALSE], named_as)$sum
  b$ok <- any(hit & (r$sum | cumsum(!r$sum) <= 1 | ending | foot | named |
                       vapply(label, .alike, NA, b = s$label[j])))
  # Lines with no total under them: together they are the line, in every
  # column it has.
  if (!b$ok && nrow(V) >= 2) {
    a <- sweep(V, 2, b$unit$unit, "*")
    a[is.na(a)] <- 0
    want <- s$V[j, ] * unit$unit
    k <- seq_len(min(ncol(a), length(want)))
    room <- ifelse(b$unit$unit[k] == 1000 | unit$unit[k] == 1000, 1000 * nrow(a), 1)
    live <- !is.na(want[k]) & want[k] != 0
    if (any(live) && all(abs(abs(colSums(a)[k]) - abs(want[k])) <= room | !live[k]) &&
        all(abs(colSums(a)[k][live]) > room[live])) {
      b$ok <- TRUE
      turn <- if (sign(sum(a[, k[live][1]])) != sign(want[k[live][1]])) -1 else 1
      b$V <- b$V * turn
      b$turned <- rep(turn < 0, nrow(V))
      b$unit$header <- .pdf_like_statement(b, unit$header)
      return(b)
    }
  }
  # This year's column alone, where last year's in the note is not the
  # statement's: that column is reconciled, and the others are not.
  if (!b$ok && ncol(V) > 1 && ncol(s$V) > 1) {
    one <- .pdf_reduce(V[, 1, drop = FALSE], named_as)
    first <- .pdf_same(V[, 1, drop = FALSE], b$unit$unit[1], s$V[j, 1], unit$unit[1]) & one$sum
    if (any(first)) {
      b$ok <- TRUE
      b$cols <- seq_len(ncol(V)) == 1L
      hit <- first
      r <- one
    }
  }
  b$unit$header <- .pdf_like_statement(b, unit$header)
  if (!b$ok && identical(s$kind, "assets") &&
      .pdf_net_ties(b, s$V[j, ] * unit$unit, if (any(b$unit$unit == 1000) || unit$unit[1] == 1000) 1000 else 1)) {
    b$ok <- TRUE
    b$turned <- FALSE
    return(b)
  }
  # A note to the first line of a group in the balance sheet, as the share
  # capital, may be on all of it: the equity, from the start of the year to the
  # end. It ends in the total the line is part of.
  if (!b$ok && up && !identical(s$kind, "income") && !is.null(s$sum)) {
    total <- which(s$sum & seq_along(s$sum) > j)[1]
    if (!is.na(total)) {
      again <- .pdf_note_read(z, s, total, unit, in_thousands, like, up = FALSE)
      if (!is.null(again) && again$ok) return(again)
    }
  }
  if (b$ok) .pdf_turn_note(b, r, hit, s$V[j, ]) else { b$turned <- FALSE; b }
}

# A note on fixed assets may leave out what they are worth. The line is then
# the cost at the end of the year less the depreciation then, of one class or
# of them all; or, where nothing is left of it, that at the start is last
# year's amount. `want` is the line, this year first.
.pdf_net_ties <- function(b, want, room) {
  low <- tolower(b$label)
  if (any(.says(.PDF_WORDS$carrying, low))) return(FALSE)
  a <- abs(sweep(b$V, 2, b$unit$unit, "*"))
  a[is.na(a)] <- 0
  layer <- ifelse(.says(.PDF_WORDS$depreciation, low), "depreciation",
                  ifelse(.says(.PDF_WORDS$cost, low), "cost", ifelse(.says(.PDF_WORDS$revaluation, low), "revaluation", "")))
  net <- function(when) {
    at <- .says(.PDF_WORDS[[when]], low)
    row <- function(what) which(at & layer == what)[1]
    if (is.na(row("cost")) || is.na(row("depreciation"))) return(NULL)
    a[row("cost"), ] - a[row("depreciation"), ] + if (is.na(row("revaluation"))) 0 else a[row("revaluation"), ]
  }
  is <- function(x, v) !is.null(x) &&
    (any(abs(x - abs(v)) <= room & x != 0) || abs(sum(x) - abs(v)) <= room * length(x))
  end <- net("closing")
  if (is.null(end) || is.na(want[1])) return(FALSE)
  if (want[1] != 0) return(is(end, want[1]))
  all(end <= room) && length(want) > 1L && !is.na(want[2]) && want[2] != 0 && is(net("opening"), want[2])
}

# A note on costs says what was spent, and the statement what it took off the
# result. The note gets the sign of the statement, all of it: a refund in a
# note on costs is then income, as it is in the statement.
.pdf_turn_note <- function(b, r, hit, v) {
  i <- which(hit)
  i <- c(i[b$sum[i]], i)[1]
  # Sales less returns, printed without the minus.
  turn <- if (r$sum[i]) .pdf_turns(r, i) else rep(1, nrow(b$V))
  k <- which(!is.na(b$V[i, ]) & b$V[i, ] != 0)[1]
  # The note may have the parent's columns only; the sign is the same.
  w <- v[!is.na(v) & v != 0]
  # A line of nothing, as a class that is gone, says nothing of the sign.
  if (is.na(k)) { b$turned <- FALSE; return(b) }
  same <- if (k <= length(v) && !is.na(v[k]) && v[k] != 0) v[k] else w[1]
  # What is taken off has its minus whatever the line it is.
  if (sign(b$V[i, k]) != sign(same) && !isTRUE(b$off[i])) turn <- -turn
  b$turned <- turn < 0
  b$V <- b$V * turn
  b
}

# The years are often written once at the top of a page of notes. A note whose
# amounts are the statement's has the statement's columns.
.pdf_like_statement <- function(b, header) {
  own <- b$unit$header
  if (b$ok && length(own) == length(header) && !all(grepl("[0-9]{2}", own))) header else own
}

.foot <- function(L, i) i >= length(L$line) - 1L && nchar(L$words[i]) < 60 &&
  { t <- L$w$text[L$w$line == L$line[i] & L$w$figure]; length(t) <= 2 && all(nchar(gsub("[^0-9]", "", t)) <= 2) }

# Rows with the amounts of a line of the statement, with or without the minus,
# and rounded where one of the two is in thousands.
.pdf_same <- function(V, unit, v, unit_v) {
  n <- nrow(V)
  b <- v * unit_v
  b[is.na(b)] <- 0
  if (!any(b != 0)) return(logical(n))
  a <- V * rep(unit, each = n)
  a[is.na(a)] <- 0
  k <- min(ncol(a), length(b))
  # Columns p of the rows against columns q of the line, all rows at once.
  try <- function(p, q) {
    if (!any(b[q] != 0)) return(logical(n))
    r <- ifelse(unit[p] == 1000 | unit_v[q] == 1000, 1000, 1)
    as_is <- turned <- rep(TRUE, n)
    some <- logical(n)
    for (c in seq_along(p)) {
      x <- a[, p[c]]
      as_is <- as_is & abs(x - b[q[c]]) <= r[c]
      turned <- turned & abs(x + b[q[c]]) <= r[c]
      some <- some | abs(x) > r[c]
    }
    (as_is | turned) & some
  }
  hit <- try(seq_len(k), seq_len(k))
  # The parent's columns, where the note has only those.
  if (length(b) > ncol(a)) hit <- hit | try(seq_len(k), seq(length(b) - k + 1L, length(b)))
  hit
}

# The figures of page L as a table that may specify a line, with its units;
# nothing where the page is another statement, which adds up to the same lines
# and is no note.
.pdf_loose_table <- function(L, in_thousands, like) {
  i <- which(L$has)
  if (!length(i)) return(list(m = NULL))
  other <- .pdf_once(L, "other", {
    top <- utils::head(L$words, 8)
    top <- top[nchar(top) < 60]
    any(.says("^\\W*(koncern)?(pengestr.m|cash flow|hoved- og|hovedtal|n.gletal|egenkapitalopg|balance|aktiver|passiver|assets|equity and|resultatopg.relse\\W*$|income statement\\W*$)",
              tolower(top)))
  })
  if (other) return(list(m = NULL))
  m <- .pdf_once(L, "matrix", .pdf_matrix(L, i))
  if (is.null(m)) return(list(m = NULL))
  over <- .pdf_once(L, "over", .pdf_over(L, i[1], m$at))
  list(i = i, m = m, u = .pdf_units(NULL, in_thousands, like, over, m$at))
}

# A specification with no number: a table that adds up to the line's amount.
.pdf_note_by_amount <- function(s, j, unit, rest, in_thousands, used, memo = new.env(), like = unit) {
  v <- abs(s$V[j, ] * unit$unit)
  if (!any(v > 0, na.rm = TRUE)) return(NULL)
  # The same pages are looked through for every line: each is made a table once.
  units <- paste(like$unit, collapse = ",")
  for (L in rest) {
    key <- paste(L$doc, L$page[1], L$line[1], units)
    if (is.null(memo[[key]])) memo[[key]] <- .pdf_loose_table(L, in_thousands, like)
    m <- memo[[key]]$m
    if (is.null(m)) next
    u <- memo[[key]]$u
    hit <- which(.pdf_same(m$V, u$unit, s$V[j, ], unit$unit))
    if (!length(hit)) next
    i <- memo[[key]]$i
    label <- L$label[i]
    r <- memo[[key]]$r
    if (is.null(r)) {
      r <- .pdf_reduce(m$V, ifelse(nzchar(label), label, "i alt"))
      memo[[key]]$r <- r
    }
    tax <- .pdf_tax_inside(L)
    for (h in hit) {
      if (!r$sum[h]) next
      k <- r$from[h]:h
      if (any(paste(L$page[i[k]], L$line[i[k]]) %in% used)) next
      # The tax at the rate is no specification of the tax.
      if (any(tax[i[k]])) next
      over <- which(!L$has & seq_along(L$has) < i[k[1]] & seq_along(L$has) > i[k[1]] - 9)
      title <- over[!is.na(vapply(L$words[over], .pdf_title, ""))]
      title <- if (length(title)) utils::tail(title, 1) else NA
      heading <- if (is.na(title)) NA else sub("^\\W*(note )?[0-9]{1,2} ?[.:)|]* +", "", L$words[title], ignore.case = TRUE)
      same <- .alike(paste(heading, label[h]), s$label[j])
      # By its name; or by enough lines coming to an amount that is not any.
      if (!same && (length(k) < 4 || max(v, na.rm = TRUE) < 1000)) next
      if (same && length(k) < 2) next
      b <- list(V = m$V, label = label, sum = r$sum, at = m$at, page = L$page[i], rows = i,
                L = L, refs = m$note, number = if (is.na(title)) NA else L$number[title],
                heading = heading, ok = TRUE)
      b$unit <- .pdf_units(list(L = L, rows = i[k], at = m$at), in_thousands, u)
      b$unit$header <- .pdf_like_statement(b, unit$header)
      b <- .pdf_turn_note(b, r, seq_along(i) == h, s$V[j, ])
      for (x in c("label", "sum", "page", "rows", "refs", "turned")) b[[x]] <- b[[x]][k]
      b$V <- b$V[k, , drop = FALSE]
      return(b)
    }
  }
  NULL
}
