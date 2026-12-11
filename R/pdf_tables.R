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
#' A scanned report is a picture and has no words in it. Such a file is named
#' in a warning and gives no rows. Text recognition is not attempted: a digit
#' read wrong looks like any other digit.
#'
#' @param path PDF files, or a folder of them, such as [fetch_reports()] fills
#'   with `type = "pdf"`.
#'
#' @return A tibble with one row per figure: `cvr`, `period_end` and `report`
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
read_pdf_tables <- function(path) {
  pages <- .pdf_pages(path)
  each <- .pdf_each(pages, function(report) {
    do.call(rbind, lapply(seq_along(report), function(p) {
      cells <- .pdf_cells(.pdf_lines(report[[p]]))
      if (is.null(cells)) NULL else cbind(page = p, cells)
    }))
  })
  out <- do.call(rbind, lapply(each, `[[`, "rows"))
  if (is.null(out))
    out <- cbind(.pdf_sets(list(), "x")[0, ], data.frame(
      page = integer(), table = integer(), title = character(), line = integer(),
      label = character(), role = character(), column = integer(),
      header = character(), value = numeric(), file = character()))
  tibble::as_tibble(out[c("cvr", "period_end", "report", "page", "table", "title", "line",
                          "label", "role", "column", "header", "value", "file")])
}

# The words of each page, per file. A scanned file is named and left out.
.pdf_pages <- function(path, call = parent.frame()) {
  force(call)
  if (!requireNamespace("pdftools", quietly = TRUE))
    cli::cli_abort(c("Reading a PDF needs the package {.pkg pdftools}.",
                     "i" = "Install it with {.code install.packages(\"pdftools\")}."),
                   call = call)
  if (!is.character(path) || !length(path) || anyNA(path))
    cli::cli_abort("{.arg path} must be PDF files, or a folder of them.", call = call)
  gone <- path[!file.exists(path)]
  if (length(gone))
    cli::cli_abort("{cli::qty(length(gone))}File{?s} not found: {.file {gone}}.", call = call)
  files <- unlist(lapply(path, function(p) if (dir.exists(p))
    list.files(p, "\\.pdf$", full.names = TRUE, recursive = TRUE, ignore.case = TRUE) else p))
  if (!length(files))
    cli::cli_abort("There are no PDF files in {.file {path}}.", call = call)

  bad <- character()
  out <- lapply(stats::setNames(nm = files), function(f) tryCatch(
    lapply(suppressMessages(pdftools::pdf_data(f)), as.data.frame),
    error = function(e) { bad <<- c(bad, f); NULL }))
  if (length(bad))
    cli::cli_warn("{length(bad)} file{?s} could not be read as PDF: {.file {basename(bad)}}.")
  out <- lapply(out[!vapply(out, is.null, NA)], .pdf_points)
  words <- vapply(out, function(p) sum(vapply(p, nrow, 1L)), 1L)
  scan <- names(out)[words < 20 * lengths(out)]
  if (length(scan))
    cli::cli_warn(c(
      "{length(scan)} file{?s} {?is/are} scanned and {?has/have} no text to read: {.file {basename(scan)}}.",
      "i" = "The figures are a picture. They are left out."))
  out[setdiff(names(out), scan)]
}

# A report in English may print 1,234,567. In a Danish one a comma is a decimal
# sign, so the language is settled first.
.pdf_points <- function(pages) {
  # Some fonts join f and i into one sign, and some programs leave signs of no
  # width behind.
  pages <- lapply(pages, function(p) {
    p$text <- gsub("\ufb00", "ff", gsub("\ufb01", "fi", gsub("\ufb02", "fl", gsub(
      "\ufb03", "ffi", gsub("[\u200b\u200c\u200d\ufeff]", "", p$text)))))
    p[nzchar(p$text), , drop = FALSE]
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
.pdf_lines <- function(w) {
  if (is.null(w) || !nrow(w)) return(NULL)
  # Signing services print a key up the margin, and some reports a rule of dots
  # or underscores between the words and the figures.
  w$text <- gsub("_{2,}|\\.{3,}|\u2026+|\u00ad", "", w$text)
  up <- nchar(w$text) > 2 & w$height > 1.5 * w$width
  w <- w[nzchar(w$text) & !up, , drop = FALSE]
  if (!nrow(w)) return(NULL)
  w$right <- w$x + w$width
  # By the middle of the word: a figure may be set in another size.
  w$mid <- w$y + w$height / 2
  w <- w[order(w$mid, w$x), , drop = FALSE]
  line <- integer(nrow(w))
  at <- -Inf
  n <- 0L
  for (k in seq_len(nrow(w))) {
    if (w$mid[k] - at > 3.5) { n <- n + 1L; at <- w$mid[k] }
    line[k] <- n
  }
  w$line <- line
  w <- w[order(w$line, w$x), , drop = FALSE]

  # A minus or a parenthesis set apart from its figure.
  lone <- which(w$text %in% c("-", "\u2212", "(") & w$line == c(w$line[-1], 0L) &
                  grepl(.PDF_FIGURE, c(w$text[-1], "")) &
                  c(w$x[-1], Inf) - w$right < 4)
  if (length(lone)) {
    w$text[lone + 1L] <- paste0("-", w$text[lone + 1L])
    w <- w[-lone, , drop = FALSE]
  }

  # A figure stands to the right of the words, clear of them. "1" in "note 1"
  # and the day in "31 december" do not: a word follows them, or they follow a
  # word at the distance of a space.
  w$figure <- grepl(.PDF_FIGURE, w$text) | w$text %in% c("-", "\u2212", "\u2013")
  for (i in split(seq_len(nrow(w)), w$line)) {
    fig <- w$figure[i]
    last <- if (any(!fig)) max(which(!fig)) else 0L
    if (last) fig[seq_len(last)] <- FALSE
    # What is left after the last word; the first may still belong to it.
    k <- which(fig)
    if (last && length(k) && w$x[i][k[1]] - w$right[i][last] < 4 &&
        nchar(w$text[i][k[1]]) <= 3) fig[k[1]] <- FALSE
    # The words may have run past the figures: a unit, a margin note.
    if (last && !length(which(fig))) {
      raw <- grepl("\\.[0-9]{3}(,[0-9]{1,2})?\\)?$", w$text[i]) & w$figure[i]
      word <- !w$figure[i] & grepl("[[:alpha:]]", w$text[i])
      if (sum(raw) >= 1 && any(word) &&
          min(which(raw)) > min(which(word)) &&
          w$x[i][min(which(raw))] - w$right[i][min(which(raw)) - 1L] > 12)
        fig <- raw
    }
    w$figure[i] <- fig
  }
  # A short figure close on a word, as where a paragraph of the law is quoted
  # in between, is one after all where it ends on the edge of the column.
  edges <- w$right[w$figure]
  for (k in which(!w$figure & grepl("^[(-]?[0-9]{1,3}\\)?$", w$text))) {
    last <- k == nrow(w) || w$line[k + 1L] != w$line[k]
    if (last && k > 1 && w$line[k - 1L] == w$line[k] && sum(abs(edges - w$right[k]) < 1.5) >= 3)
      w$figure[k] <- TRUE
  }
  w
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
