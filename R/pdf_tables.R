# Reading the printed report
#
# A PDF has no table in it, only words with a place on the page. What makes a
# table of them is that a line's words stand at the same height and a column's
# figures end at the same edge. That is all this file uses; what the figures
# mean is for the reader, or for read_pdf_movements(), which lets the
# arithmetic of the note decide.

#' The tables of a printed report
#'
#' Reads every line with a figure in it out of a PDF, with the words beside it
#' and the column it stands in. For what the XBRL file does not have: notes
#' that are printed and not tagged, and reports there is only a PDF of.
#'
#' The figures come without element names, so a line is known by its words. For
#' the fixed asset note [read_pdf_movements()] does the reading for you, and
#' checks it.
#'
#' A scanned report is a picture and has no words in it. With the package
#' tesseract its pages are recognised on this machine, as described under
#' scanned reports in [pdf_verify()]; without it, such a file is named in
#' a warning and gives no rows. A digit read wrong looks like any other digit,
#' so a table read this way is to be checked by its sums before it is trusted.
#'
#' @param path PDF files, or a folder of them, such as [fetch_reports()] fills
#'   with `type = "pdf"`.
#' @inheritParams pdf_text
#'
#' @return A tibble with one row per figure: `id`, `cvr`, `period_end` and `report`
#'   as [read_pdf_reports()] finds them, `page`, `table` (numbered down the page),
#'   `title` (the nearest line of words over it), `line` (on the page), `label` (the words of the line, with those of
#'   the lines above it that had no figures and ran on into it), `role` (`"sum"`
#'   for a line that is the total of those above it, else `"line"`), `column` (from
#'   left to right within a run of lines), `header` (the words printed above
#'   the column), `value` as printed, and `file`. An amount in parentheses, or
#'   with a minus before or after it, is below zero. Whether a table is in
#'   thousands is in its `header`, or in the words above it.
#'
#' @seealso [read_pdf_movements()] for the fixed asset note, [xbrl_note_tables()]
#'   for tables inside the XBRL file.
#' @examples
#' \dontrun{
#' fetch_reports("12345678", 2023, "materiale/pdf", type = "pdf")
#' t <- read_pdf_tables("materiale/pdf")
#' t[grepl("personale|gager", t$label, ignore.case = TRUE), ]
#' }
#' @export
read_pdf_tables <- function(path, cores = 1) {
  x <- .pdf_read(path, "tables", cores)
  out <- x$tables
  if (is.null(out)) out <- .pdf_no_rows(
    page = integer(), table = integer(), title = character(), line = integer(),
    label = character(), role = character(), column = integer(),
    header = character(), value = numeric())
  tibble::as_tibble(out[c("id", "cvr", "period_end", "report", "page", "table", "title",
                          "line", "label", "role", "column", "header", "value", "file")])
}

# A report in English may print 1,234,567. In a Danish one a comma is a decimal
# sign, so the language is settled first.
.pdf_points <- function(pages) {
  # Some fonts join f and i into one sign, and some programs leave signs of no
  # width behind.
  pages <- lapply(pages, function(p) {
    p <- .pdf_tabs(p)
    k <- grep("[\ufb00-\ufb03\u200b-\u200d\ufeff]", p$text, perl = TRUE)
    if (length(k)) p$text[k] <- gsub("\ufb00", "ff", gsub("\ufb01", "fi", gsub("\ufb02", "fl", gsub(
      "\ufb03", "ffi", gsub("[\u200b\u200c\u200d\ufeff]", "", p$text[k])))))
    # And some set a word in pieces: "Kredit inst it ut t er".
    .pdf_mend_words(p[nzchar(p$text), , drop = FALSE])
  })
  words <- tolower(unlist(lapply(pages, `[[`, "text")))
  if (sum(words %in% c("the", "of", "and")) <= sum(words %in% c("og", "af", "til")))
    return(.pdf_bare_figures(pages, words))
  lapply(pages, function(p) {
    i <- grepl("^[-\u2212(]*[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]{2})?[)]?[-\u2212]?$", p$text)
    p$text[i] <- chartr(",.", ".,", p$text[i])
    p
  })
}

# A figure a PDF has set in pieces: "21 .801", "109.39 6". What begins with a
# point and three digits, or fills up the last group of the figure before it, is
# the rest of that figure. Four of 360 public reports (2026) had such figures,
# and one read 21 for 21.801. Done as a page is made ready and not in
# pdf_text(), so that text saved before is mended too.
.pdf_mend_figures <- function(w) {
  n <- nrow(w)
  k <- grep(".", w$text, fixed = TRUE)
  if (n < 2L || !length(k)) return(w)
  rest <- k[grepl("^(\\.[0-9]{3})+(,[0-9]{1,2})?\\)?[-\u2212]?$", w$text[k])]
  open <- k[k < n & grepl("^[-\u2212(]?[0-9]{1,3}(\\.[0-9]{3})*\\.[0-9]{1,2}$", w$text[k])]
  if (length(open)) {
    lacks <- 3L - nchar(sub("^.*\\.", "", w$text[open]))
    fills <- grepl("^[0-9]{1,2}(\\.[0-9]{3})*(,[0-9]{1,2})?\\)?[-\u2212]?$", w$text[open + 1L]) &
      nchar(sub("[^0-9].*$", "", w$text[open + 1L])) == lacks
    rest <- c(rest, open[fills] + 1L)
  }
  rest <- sort(rest[rest > 1L])
  close <- abs(w$y[rest] - w$y[rest - 1L]) < 1.5 & abs(w$x[rest] - w$x[rest - 1L] - w$width[rest - 1L] - 1) < 3
  drop <- logical(n)
  into <- seq_len(n)
  for (j in rest[close %in% TRUE]) {
    i <- into[j - 1L]
    if (!grepl("^[-\u2212(]?[0-9]{1,3}(\\.[0-9]{3})*(\\.[0-9]{1,2})?$", w$text[i])) next
    w$text[i] <- paste0(w$text[i], w$text[j])
    w$width[i] <- w$x[j] + w$width[j] - w$x[i]
    drop[j] <- TRUE
    into[j] <- i
  }
  if (!any(drop)) return(w)
  out <- w[!drop, , drop = FALSE]
  attr(out, "ocr") <- attr(w, "ocr")
  out
}

# Reports straight out of a bookkeeping system may print 1 234 567 or 1234567.
# Only where the report has next to no 1.234.567: elsewhere four digits are a
# year, and two numbers side by side are two numbers.
.pdf_bare_figures <- function(pages, words) {
  if (sum(grepl("[0-9]\\.[0-9]{3}", words)) >= 10) return(pages)
  lapply(pages, function(p) {
    p$text <- gsub("[\u00a0\u202f]", "", p$text)
    n <- nrow(p)
    k <- 1L
    drop <- logical(n)
    # 1 234 567 comes as three words with a space between.
    while (k < n) {
      j <- k
      while (j < n && grepl("^[-\u2212(]?[0-9]{1,3}(\\.[0-9]{3})*$", p$text[k]) &&
             grepl("^[0-9]{3}(,[0-9]{1,2})?[)]?[-\u2212]?$", p$text[j + 1L]) &&
             abs(p$y[j + 1L] - p$y[k]) < 2 &&
             p$x[j + 1L] > p$x[j] && p$x[j + 1L] - p$x[j] - p$width[j] < 4) {
        j <- j + 1L
        p$text[k] <- paste0(p$text[k], ".", p$text[j])
        p$width[k] <- p$x[j] + p$width[j] - p$x[k]
        drop[j] <- TRUE
      }
      k <- j + 1L
    }
    p <- p[!drop, , drop = FALSE]
    whole <- sub("^[-\u2212(]*([0-9]*).*$", "\\1", p$text)
    i <- grepl("^[-\u2212(]?[0-9]{4,10}(,[0-9]{1,2})?[)]?[-\u2212]?$", p$text) &
      !(grepl("^(19|20)[0-9]{2}$", p$text))
    for (m in which(i))
      p$text[m] <- sub(whole[m], format(as.numeric(whole[m]), big.mark = ".",
                                        decimal.mark = ",", scientific = FALSE),
                       p$text[m], fixed = TRUE)
    p
  })
}

# 12345678_2023-12-31.pdf, as fetch_reports() names them.
.pdf_key <- function(f) {
  m <- regmatches(basename(f), regexec("^(\\d{8})(?:_(\\d{4}-\\d{2}-\\d{2}))?", basename(f), perl = TRUE))[[1]]
  data.frame(cvr = if (length(m)) m[2] else NA_character_,
             period_end = as.Date(if (length(m) && nzchar(m[3])) m[3] else NA))
}

# With \u00f8re or without, as 1.234.567,89.
.PDF_FIGURE <- "^[-\u2212(]?\\(?[0-9]{1,3}(\\.[0-9]{3})*(,[0-9]{1,2})?\\)?[-\u2212]?$"

.pdf_number <- function(t) {
  below <- grepl("^[-\u2212(]|[-\u2212)]$", t)
  v <- suppressWarnings(as.numeric(sub(",", ".", gsub("[^0-9,]", "", t), fixed = TRUE)))
  ifelse(below, -v, v)
}

# Words into lines. Each word keeps its place; `line` numbers the lines.
#
# Everything that reads a page begins here, and a page was made into lines five
# times over in one reading. So a page that has been through .pdf_prepare() has
# its lines with it.
.pdf_lines <- function(w) {
  if (is.null(w)) return(NULL)
  if (!is.null(attr(w, "lines"))) return(attr(w, "lines"))
  if (!nrow(w)) return(NULL)
  # Signing services print a key up the margin, and some reports a rule of dots
  # or underscores between the words and the figures.
  text <- gsub("_{2,}|\\.{3,}|\u2026+|\u00ad", "", w$text)
  up <- nchar(text) > 2 & w$height > 1.5 * w$width
  # By the middle of the word: a figure may be set in another size.
  mid <- w$y + w$height / 2
  # A word with no place is on no line.
  k <- which(nzchar(text) & !up & !is.na(mid) & !is.na(w$x) & !is.na(w$width))
  if (!length(k)) return(NULL)
  k <- k[order(mid[k], w$x[k])]
  m <- mid[k]
  line <- integer(length(k))
  at <- -Inf
  n <- 0L
  for (j in seq_along(m)) {
    if (m[j] - at > 3.5) { n <- n + 1L; at <- m[j] }
    line[j] <- n
  }
  o <- order(line, w$x[k])
  k <- k[o]
  line <- line[o]
  text <- text[k]
  x <- w$x[k]
  right <- x + w$width[k]
  is_figure <- grepl(.PDF_FIGURE, text)

  # A minus or a parenthesis set apart from its figure.
  lone <- which(text %in% c("-", "\u2212", "(") & line == c(line[-1], 0L) &
                  c(is_figure[-1], FALSE) & c(x[-1], Inf) - right < 4)
  if (length(lone)) {
    text[lone + 1L] <- paste0("-", text[lone + 1L])
    is_figure[lone + 1L] <- grepl(.PDF_FIGURE, text[lone + 1L])
    k <- k[-lone]
    line <- line[-lone]
    text <- text[-lone]
    x <- x[-lone]
    right <- right[-lone]
    is_figure <- is_figure[-lone]
  }

  figure <- .pdf_figures(text, line, x, right, is_figure | text %in% c("-", "\u2212", "\u2013"))
  out <- lapply(w, `[`, k)
  out$text <- text
  out$right <- right
  out$mid <- mid[k]
  out$line <- line
  out$figure <- figure
  attr(out, "row.names") <- .set_row_names(length(k))
  class(out) <- "data.frame"
  out
}

# Which of the words that look like figures are figures of the table. A figure
# stands to the right of the words, clear of them. "1" in "note 1" and the day
# in "31 december" do not: a word follows them, or they follow a word at the
# distance of a space.
.pdf_figures <- function(text, line, x, right, looks) {
  figure <- looks
  # A line with nothing that looks like a figure has none.
  with <- which(line %in% line[looks])
  for (i in split(with, line[with])) {
    fig <- looks[i]
    n <- length(i)
    # A mark in the margin, a speck that recognition took for "R" or "nm", is
    # not a word the figures stand before.
    word <- !fig
    for (e in n:1) {
      if (!word[e] || e == 1L || nchar(text[i[e]]) > 3 || !fig[e - 1L] ||
          x[i[e]] - right[i[e - 1L]] < 20 ||
          grepl("^(t\\.?)?(kr|dkk|eur|usd|mio|pct)\\.?$|%", tolower(text[i[e]]))) break
      word[e] <- FALSE
    }
    last <- if (any(word)) max(which(word)) else 0L
    if (last) fig[seq_len(last)] <- FALSE
    # What is left after the last word; the first may still belong to it.
    k <- which(fig)
    if (last && length(k) && x[i[k[1]]] - right[i[last]] < 4 &&
        nchar(text[i[k[1]]]) <= 3) fig[k[1]] <- FALSE
    # The words may have run past the figures: a unit, a margin note.
    if (last && !any(fig)) {
      t <- text[i]
      # Not "1.000 DKK" over a column: that is a unit.
      unit <- grepl("^(t\\.? ?)?(kr|dkk)\\.?$", tolower(c(t[-1], "")))
      raw <- grepl("\\.[0-9]{3}(,[0-9]{1,2})?\\)?$", t) & looks[i] & !unit
      word <- !looks[i] & grepl("[[:alpha:]]", t)
      if (any(raw) && any(word)) {
        first <- min(which(raw))
        if (first > min(which(word)) && x[i[first]] - right[i[first - 1L]] > 12) fig <- raw
      }
    }
    figure[i] <- fig
  }
  # A short figure close on a word, as where a paragraph of the law is quoted
  # in between, is one after all where it ends on the edge of the column.
  edges <- right[figure]
  n <- length(text)
  for (k in which(!figure & looks & c(line[-1] != line[-n], TRUE) & c(FALSE, line[-1] == line[-n]) &
                  grepl("^[(-]?[0-9]{1,3}\\)?$", text)))
    if (sum(abs(edges - right[k]) < 1.5) >= 3) figure[k] <- TRUE
  # "DKK 1.000" over each column is the unit, and no line of figures: read as
  # one, it is the first line of the table, and the headings above it are lost.
  thousand <- grepl("^\x27?1\\.?000$|^\x27000$", text)
  k <- which(figure & thousand)
  if (length(k)) {
    code <- line[grepl("^(t\\.?)?(kr|dkk)\\.?$", tolower(text))]
    k <- k[line[k] %in% code & !line[k] %in% line[figure & !thousand]]
    figure[k] <- FALSE
  }
  figure
}

# One row per figure, with the label and the column.
.pdf_cells <- function(w) {
  if (is.null(w) || !any(w$figure)) return(NULL)
  by <- split(w, w$line)
  has <- vapply(by, function(l) any(l$figure), NA)
  label <- vapply(by, function(l) paste(l$text[!l$figure & .before(l)], collapse = " "), "")
  top <- vapply(by, function(l) min(l$y), 1)

  # A run of lines with figures, with no more than two lines of words between,
  # is one table.
  run <- cumsum(c(TRUE, diff(which(has)) > 3))
  out <- lapply(seq_len(max(run)), function(t) {
    k <- which(has)[run == t]
    cells <- do.call(rbind, lapply(k, function(j) {
      l <- by[[j]]
      data.frame(line = as.integer(names(by)[j]), label = .pdf_wrapped(j, label, has, top),
                 value = .pdf_number(l$text[l$figure]), right = l$right[l$figure])
    }))
    cells$value[is.na(cells$value)] <- 0
    edge <- .pdf_columns(cells$right)
    cells$column <- edge$column
    above <- which(!has & as.integer(names(by)) < cells$line[1] &
                     as.integer(names(by)) >= cells$line[1] - 8)
    cells$header <- .pdf_headers(w[w$line %in% as.integer(names(by))[above], ],
                                 edge$at)[cells$column]
    cells$table <- t
    cells$title <- .pdf_title(label[above])
    # Which lines are the sum of those above them.
    at <- sort(unique(cells$line))
    V <- matrix(NA_real_, length(at), length(edge$at))
    V[cbind(match(cells$line, at), cells$column)] <- cells$value
    name <- cells$label[match(at, cells$line)]
    sum <- .pdf_reduce(V, ifelse(nzchar(name), name, "i alt"))$sum
    cells$role <- ifelse(sum[match(cells$line, at)], "sum", "line")
    cells[c("table", "title", "line", "label", "role", "column", "header", "value")]
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

# The nearest line of words over a table that is a name, and not a year, a unit
# or a sentence.
.pdf_title <- function(words) {
  w <- words[nzchar(words) & nchar(words) < 80 & grepl("[[:alpha:]]{4}", words) &
               !grepl("[.,;]$", words) &
               !grepl("^\\W*(note|noter|notes|koncern\\w*|moder\\w*|group|parent\\w*)?( ?\\W*(t?\\.?kr\\.?|t?dkk|20[0-9]{2}(/[0-9]+)?))*\\W*$", tolower(words))]
  if (length(w)) utils::tail(w, 1) else NA_character_
}

# The label of line j with the lines of words straight above that it finishes:
# those it goes on from in small letters, with a date, or after a hyphen.
.pdf_wrapped <- function(j, label, has, top) {
  up <- j - 1L
  words <- label[[j]]
  on <- "^([[:lower:](]|$|[0-9]{1,2}[. ]+(jan|feb|mar|apr|ma[ij]|jun|jul|aug|sep|o[kc]t|nov|de[sc])|[0-9]{1,2}[-./][0-9])"
  while (up >= 1 && !has[[up]] && j - up <= 4 && top[[up + 1]] - top[[up]] < 18 &&
         nchar(label[[up]]) && (grepl(on, words) || grepl("-$", label[[up]]))) {
    words <- if (grepl("[[:alpha:]]-$", label[[up]]) && grepl("^[[:lower:]]", words) &&
                 !grepl("^(og|and|eller)\\b", words))
      paste0(sub("-$", "", label[[up]]), words) else paste(label[[up]], words)
    up <- up - 1L
  }
  trimws(words)
}

# The words left of the first figure.
.before <- function(l) if (any(l$figure)) l$x < min(l$x[l$figure]) else rep(TRUE, nrow(l))

# Figures ending at the same edge, give or take a parenthesis.
.pdf_columns <- function(right, room = 9) {
  o <- order(right)
  g <- cumsum(c(TRUE, diff(right[o]) > room))
  column <- integer(length(right))
  column[o] <- g
  list(column = column, at = as.vector(tapply(right, column, stats::median)))
}

# The words above a column: each goes to the column whose edge it ends nearest.
.pdf_headers <- function(h, at, word = "[[:alpha:]]") {
  out <- rep(NA_character_, length(at))
  if (!nrow(h)) return(out)
  first <- at[1] - if (length(at) > 1) 1.1 * min(diff(at)) else 110
  h <- h[h$right > first & grepl(word, h$text), , drop = FALSE]
  if (!nrow(h)) return(out)
  # Words of one line standing together are one heading's, so the last of them
  # decides for all.
  apart <- c(TRUE, diff(h$line) != 0 | h$x[-1] - h$right[-nrow(h)] > 7)
  group <- cumsum(apart)
  end <- as.vector(tapply(h$right, group, max))
  near <- vapply(end, function(e) which.min(abs(at - e) + (e - at > 14) * 50), 1L)[group]
  for (k in unique(near)) {
    t <- paste(h$text[near == k], collapse = " ")
    out[k] <- gsub("(\\p{L})- (?=\\p{Ll})", "\\1", t, perl = TRUE)
  }
  out
}
