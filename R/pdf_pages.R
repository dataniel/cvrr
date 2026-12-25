# A page made ready to be read
#
# pdftools gives a page as words and their places. Before any statement is
# looked for, a page is put in the order it is meant to be read in: words that
# hold several are parted, the number of the page is taken out of the figures,
# and two pages printed side by side are laid after one another. Then it is made
# into lines and rows, once, for all the parts of the reader.

# Pages with their lines and rows on them, for all the parts of the reader.
.pdf_prepare <- function(pages) {
  pages[] <- lapply(pages, function(w) {
    w <- .pdf_mend_figures(.pdf_tabs(w))
    attr(w, "lines") <- .pdf_lines(w)
    w
  })
  pages <- .pdf_running(pages)
  pages[] <- lapply(pages, .pdf_ready)
  pages
}

.pdf_ready <- function(w) {
  attr(w, "rows") <- .pdf_make_rows(w)
  attr(w, "text") <- .pdf_text(w)
  attr(w, "low") <- .pdf_page_words(w)
  w
}

# One word may hold several, "Bruttoresultat<tab>-867<tab>-1.427": where the
# minus of a figure is a hyphen that does not break, what stands before it on
# the line is read as one with it. The first of them begins where the word does,
# the last ends where it ends, and those between end where the other figures of
# the page do.
.pdf_tabs <- function(w) {
  k <- grep("[\u2010-\u2012]", w$text)
  if (length(k)) w$text[k] <- gsub("[\u2010-\u2012]", "-", w$text[k])
  k <- grep("[\t\n\r\v]", w$text)
  if (!length(k)) return(w)
  edge <- w$x + w$width
  at <- .pdf_columns(c(edge[k], edge[grepl(.PDF_FIGURE, w$text)]))$at
  # How wide a letter is.
  letter <- if (length(k) < nrow(w)) stats::median(w$width[-k] / nchar(w$text[-k])) else 5
  parts <- lapply(k, function(i) {
    t <- strsplit(w$text[i], "[\t\n\r\v]")[[1]]
    said <- which(nzchar(t))
    n <- length(said)
    if (!n) return(NULL)
    size <- nchar(t[said]) * letter
    right <- rep(NA_real_, n)
    if (said[1] == 1L) right[1] <- w$x[i] + size[1]
    # Tabs behind the last of them are part of the word's width.
    behind <- grepl("[\t\n\r\v]$", w$text[i])
    if (!behind) right[n] <- edge[i]
    open <- which(is.na(right))
    if (length(open)) {
      from <- if (said[1] == 1L) right[1] else w$x[i]
      to <- if (behind) edge[i] + 5 else edge[i] - 5
      c <- at[at > from + 5 & at < to]
      right[open] <- if (length(c) >= length(open)) utils::tail(c, length(open)) else
        from + (to - from) * seq_along(open) / (length(open) + 1)
    }
    data.frame(i = i, text = t[said], x = right - size, width = size)
  })
  parts <- do.call(rbind, parts)
  out <- w[c(setdiff(seq_len(nrow(w)), k), parts$i), , drop = FALSE]
  m <- nrow(out) - NROW(parts) + seq_len(NROW(parts))
  out[m, c("text", "x", "width")] <- parts[c("text", "x", "width")]
  rownames(out) <- NULL
  attr(out, "ocr") <- attr(w, "ocr")
  out
}

# The number of the page, at the edge of every page, is no figure of the table
# that comes near it. It counted as one where a balance sheet goes on overleaf:
# "Company A/S - Annual report 2024   34" came between the lines, in the column
# of the last year. Known by its number, which goes up with the pages while the
# words beside it stay the same. Such a line has no figures.
.pdf_running <- function(pages) {
  lines <- lapply(pages, attr, "lines")
  near <- lapply(lines, function(l) {
    n <- if (is.null(l)) 0L else l$line[nrow(l)]
    if (n) which(l$line <= 2L | l$line > n - 2L) else integer()
  })
  p <- rep(seq_along(lines), lengths(near))
  if (length(unique(p)) < 2L) return(pages)
  k <- unlist(near)
  text <- unlist(Map(function(l, i) l$text[i], lines, near))
  id <- paste(p, unlist(Map(function(l, i) l$line[i], lines, near)))
  one <- grepl("^[^0-9]*[0-9]{1,3}[^0-9]*$", text) &
    !id %in% id[grepl("[0-9][.,][0-9]{3}", text)]
  if (!any(one)) return(pages)
  same <- vapply(split(gsub("[0-9]+", "#", text), id), paste, "", collapse = " ")[id[one]]
  number <- as.integer(gsub("[^0-9]", "", text[one]))
  # A page of the file may be a spread, with two pages of the report on it.
  running <- lapply(1:2, function(step) {
    key <- paste(same, number - step * p[one])
    pages_of <- tapply(p[one], key, function(x) length(unique(x)))[key]
    id[one][pages_of >= 3L | (pages_of == 2L & nchar(gsub("[^[:alpha:]]", "", same)) >= 4L)]
  })
  hit <- id %in% unlist(running)
  for (q in unique(p[hit])) {
    i <- k[hit & p == q]
    attr(pages[[q]], "running") <- unique(lines[[q]]$line[i])
    attr(pages[[q]], "lines")$figure[i] <- FALSE
  }
  pages
}

# Pages as sheets to be read one by one: a page with two tables, or two pages,
# side by side is two sheets, the left one first. Attribute "of" says which page
# each sheet is from.
.pdf_sheets <- function(pages) {
  sheets <- lapply(pages, .pdf_halves)
  of <- rep(seq_along(pages), lengths(sheets))
  out <- unlist(sheets, recursive = FALSE)
  attr(out, "of") <- of
  out
}

# The halves of a page are one page again in what is returned, and what was
# found on them has to be told apart still: the first line of a table to the
# left is not that of a table to the right. Tables with a number are numbered
# on, and a table of the same kind and name as one to the left of it has its
# lines numbered from a thousand. `r$page` is the sheet, `of` the page of each.
.pdf_apart <- function(r, of) {
  if (!anyDuplicated(of) || !nrow(r) || is.null(r$line)) return(r)
  page <- of[r$page]
  if (!is.null(r$table)) {
    t <- match(paste(r$page, r$table), unique(paste(r$page, r$table)))
    r$table <- as.integer(t - stats::ave(t, page, FUN = min) + 1L)
    return(r)
  }
  kind <- intersect(c("kind", "statement", "part", "note", "heading", "section", "explains"), names(r))
  name <- do.call(paste, c(list(page), r[kind], sep = "\r"))
  turn <- stats::ave(r$page, name, FUN = function(s) match(s, sort(unique(s))))
  if (all(turn == 1)) return(r)
  before <- stats::ave(ifelse(turn == 1, r$line, -Inf), name, FUN = max)
  again <- turn > 1 & stats::ave(r$line, name, turn, FUN = min) <= before
  r$line[again] <- as.integer(r$line[again] + 1000 * (turn[again] - 1))
  r
}

# Where a table ends and another of its kind begins, by the numbers of the
# lines: they go down, or on from a thousand on the other half of the page.
.pdf_new_table <- function(line) c(FALSE, diff(line) < 0 | diff(line) >= 500)

# Assets to the left and liabilities to the right, on a spread or in the old way
# of drawing up an account; notes in two columns. Read across, "Buildings 100
# Share capital 50" is one line of four figures. They are parted where names
# begin at one and the same place to the right of figures, and nothing crosses.
.pdf_halves <- function(w, deep = 2L) {
  l <- attr(w, "lines")
  if (is.null(l) || nrow(l) < 40L) return(list(w))
  looks <- grepl(.PDF_FIGURE, l$text)
  if (sum(looks) < 10L) return(list(w))
  word <- grepl("[[:alpha:]]{3}", l$text)
  again <- function(x) {
    x <- x[intersect(names(w), names(x))]
    attr(x, "ocr") <- attr(w, "ocr")
    attr(x, "lines") <- .pdf_lines(x)
    x
  }
  cut <- if (deep > 0L) .pdf_gutter(l, looks, word)
  if (is.null(cut) && deep > 0L) cut <- .pdf_gutter_free(l, looks, word)
  if (is.null(cut)) {
    lift <- .pdf_margin(l, looks, word)
    return(list(if (is.null(lift)) w else .pdf_ready(again(.pdf_lift(l, lift)))))
  }
  # The number of the page is on neither.
  keep <- !l$line %in% attr(w, "running")
  across <- l$line %in% l$line[l$x < cut & l$right > cut + 1]
  right <- l$x >= cut & !across
  unlist(lapply(list(l[keep & !right, ], l[keep & right, ]),
                function(h) .pdf_halves(.pdf_ready(again(h)), deep - 1L)), recursive = FALSE)
}

# Where the right half of a page begins, or NULL where it has none: names under
# each other with figures after them, five and more and not the same one, three
# of them with a figure before them on their line as well. The halves need not
# share more lines than that: notes in two columns have their lines at heights
# of their own.
.pdf_gutter <- function(l, looks, word) {
  n <- nrow(l)
  k <- which(word & c(FALSE, l$line[-1L] == l$line[-n]) & c(FALSE, looks[-n]))
  last <- integer(max(l$line))
  last[l$line[looks]] <- which(looks)
  k <- k[last[l$line[k]] > k]
  if (length(k) < 3L) return(NULL)
  x <- l$x[k]
  most <- x[which.max(rowSums(abs(outer(x, x, "-")) <= 3))]
  k <- k[abs(x - most) <= 3]
  if (length(k) < 3L) return(NULL)
  begins <- min(l$x[k])
  # The number of a note may stand before the name. What is left of that is the
  # last amount of the left half.
  left <- l$line %in% l$line[k] & l$right < begins
  if (length(unique(l$line[left & word])) < 3L) return(NULL)
  amount <- left & looks & nchar(gsub("[^0-9]", "", l$text)) >= 4L
  edge <- max(l$right[if (any(amount)) amount else left & looks])
  cut <- edge + 1
  across <- unique(l$line[l$x < cut & l$right > cut + 1])
  if (any(l$line[k] %in% across) || length(across) > .2 * length(unique(l$line))) return(NULL)
  k <- which(abs(l$x - most) <= 3 & word & !l$line %in% across)
  k <- k[last[l$line[k]] > k]
  if (length(k) < 5L) return(NULL)
  right <- l$x >= begins & !looks
  names <- .pdf_paste_lines(l$text, l$line, max(l$line), right)[l$line[k]]
  if (length(unique(names)) < 4L) return(NULL)
  cut
}

# The same where the halves have no line of figures in common: each has its
# lines at heights of its own, or there is text to the left and a table to the
# right. Names begin under each other near the middle of the page with figures
# after them, hardly a line goes past the place, and no name to the left of it
# has its figures to the right, as in a table over the whole page.
.pdf_gutter_free <- function(l, looks, word) {
  n <- nrow(l)
  side <- min(l$x)
  wide <- max(l$right) - side
  m <- max(l$line)
  last <- integer(m)
  last[l$line[looks]] <- which(looks)
  clear <- c(TRUE, l$line[-1L] != l$line[-n] | l$x[-1L] - l$right[-n] > 12)
  k <- which(word & clear & l$x > side + .35 * wide & l$x < side + .65 * wide)
  k <- k[last[l$line[k]] > k]
  if (length(k) < 5L) return(NULL)
  x <- l$x[k]
  most <- x[which.max(rowSums(abs(outer(x, x, "-")) <= 3))]
  k <- k[abs(x - most) <= 3]
  if (length(k) < 5L || length(unique(l$text[k])) < 4L) return(NULL)
  # The number of a note stands before its name, and is not the last figure of
  # the table to the left, which has others above and below it.
  no <- which(abs(l$x - most) <= 3)
  no <- no[no > 1L] - 1L
  no <- no[l$line[no] == l$line[no + 1L] & grepl("^[0-9]{1,2}[.:)]?$", l$text[no]) & l$x[no + 1L] - l$right[no] < 30]
  if (length(no)) {
    amounts <- l$right[looks & nchar(l$text) >= 4L]
    no <- no[vapply(l$right[no], function(r) sum(abs(amounts - r) <= 3), 1L) < 3L]
  }
  # Text in the right half may begin a few points before the names of its table.
  cut <- min(l$x[c(k, no, which(clear & l$x < most & l$x > most - 8))]) - 2
  right <- l$x >= cut
  used <- length(unique(l$line))
  if (length(unique(l$line[!right & l$right > cut - 6])) > .1 * used) return(NULL)
  first <- which(right)
  first <- first[!duplicated(l$line[first])]
  first <- l$line[first[looks[first]]]
  words <- tabulate(l$line[!right & word], m)
  figures <- tabulate(l$line[!right & looks], m)
  if (sum(words[first] > 0 & figures[first] == 0) > 2L) return(NULL)
  if (sum(words > 0 & figures > 0) < 5L && sum(words >= 5) < 10L) return(NULL)
  cut
}

# The heading may stand in a margin of its own to the left of the table:
# "Balance", "Aktiver" beside the lines. Read across it is part of their names.
# The words are told by standing clear of where the names of nearly all lines
# begin, on few lines, with no amounts.
.pdf_margin <- function(l, looks, word) {
  rows <- unique(l$line[looks])
  if (length(rows) < 6L) return(NULL)
  n <- nrow(l)
  # A run of words with no more than a space or two between them.
  run <- cumsum(c(TRUE, l$line[-1L] != l$line[-n] | l$x[-1L] - l$right[-n] > 15))
  k <- which(!duplicated(run) & word & l$line %in% rows)
  if (length(k) < 6L) return(NULL)
  x <- l$x[k]
  most <- which.max(rowSums(abs(outer(x, x, "-")) <= 4))
  k <- k[abs(x - x[most]) <= 4]
  if (length(k) < max(6, .6 * length(rows))) return(NULL)
  begins <- min(l$x[k])
  if (begins - min(l$x) < .2 * (max(l$right) - min(l$x))) return(NULL)
  out <- which(l$right < begins - 40 & run %in% run[word] &
                 l$line >= min(l$line[k]) & l$line <= max(l$line[k]))
  if (!length(out) || length(unique(l$line[out])) > length(rows) / 2 ||
      any(grepl("[0-9][.,][0-9]{3}", l$text[out]))) return(NULL)
  out
}

# Words i of a page to the top of it, over the table. A word set in two lines
# there is put together: "Pengestr\u00f8ms-", "opg\u00f8relse".
.pdf_lift <- function(l, i) {
  m <- length(i)
  j <- which(grepl("[[:alpha:]]-$", l$text[i[-m]]) & grepl("^[[:lower:]]", l$text[i[-1L]]) &
               l$line[i[-m]] != l$line[i[-1L]])
  for (a in rev(j)) {
    l$text[i[a]] <- paste0(sub("-$", "", l$text[i[a]]), l$text[i[a + 1L]])
    l$text[i[a + 1L]] <- ""
  }
  l$y[i] <- l$y[i] - 1e4
  l[nzchar(l$text), ]
}

# A page as rows: the label, the amounts by column, and the number of a note
# where the row refers to one. What is worked out from the rows further on is
# kept in `memo` (see .pdf_once).
.pdf_rows <- function(w, page = 1L) {
  L <- attr(w, "rows")
  if (is.null(L)) L <- .pdf_make_rows(w)
  if (!is.null(L)) L$page <- rep(page, length(L$line))
  L
}

.pdf_make_rows <- function(w) {
  ocr <- isTRUE(attr(w, "ocr"))
  w <- .pdf_lines(w)
  if (is.null(w)) return(NULL)
  lines <- unique(w$line)
  n <- length(lines)
  at <- match(w$line, lines)
  has <- logical(n)
  has[at[w$figure]] <- TRUE
  words <- .pdf_paste_lines(w$text, at, n, .pdf_before(w, at, n))
  o <- order(at, w$y)
  top <- w$y[o][!duplicated(at[o])]
  label <- words
  # The number in front is the note's, and not part of the name.
  number <- .pdf_note_number(words)
  bare <- words
  k <- which(!is.na(number))
  bare[k] <- sub("^\\W*(note )?[0-9]{1,2}([ ,.+&-]+[0-9]{1,2})* ?[.:)|]* +", "", words[k], ignore.case = TRUE)
  label[has] <- trimws(bare[has])
  # Few lines go on from the one above, and only those are looked at one by one.
  for (j in which(has & c(FALSE, !has[-n]) & c(FALSE, diff(top) < 18) & c(FALSE, nzchar(bare[-n])))) {
    label[j] <- .pdf_wrapped(j, bare, has, top)
    # The number may stand on the first line of a label that runs over.
    k <- j
    while (is.na(number[j]) && k > 1 && !has[k - 1L] && label[j] != bare[j] &&
           grepl(bare[k - 1L], label[j], fixed = TRUE) && nzchar(bare[k - 1L])) {
      k <- k - 1L
      if (!is.na(number[k])) number[j] <- number[k]
    }
  }
  list(w = w, line = lines, has = has, words = words, label = label, number = number,
       page = rep(1L, n), ocr = ocr, memo = new.env(parent = emptyenv()))
}

# The words of each line that are no figure and stand left of the first one.
.pdf_before <- function(w, at, n) {
  f <- which(w$figure)
  f <- f[!duplicated(at[f])]
  first <- rep(Inf, n)
  first[at[f]] <- w$x[f]
  !w$figure & w$x < first[at]
}

# The words of n lines as text, `at` being the line of each.
.pdf_paste_lines <- function(text, at, n, keep = TRUE) {
  k <- which(rep_len(keep, length(text)))
  out <- character(n)
  z <- split(text[k], at[k])
  out[as.integer(names(z))] <- vapply(z, paste, "", collapse = " ")
  out
}

# A page is asked the same by many: whether a table on it is for the tax, what
# its figures are as a table, where the headings are. Each is worked out once
# and kept with the page. Over 360 public reports (2026) that, trying a page
# only for the statements it has a heading or a last line for, and adding up
# with whole vectors, took a report from 2.1 to 0.44 seconds of processor time.
.pdf_once <- function(L, what, value) {
  if (is.null(L$memo)) return(value)
  if (!exists(what, envir = L$memo, inherits = FALSE)) assign(what, value, envir = L$memo)
  get(what, envir = L$memo, inherits = FALSE)
}

# All the words of a page as one line, in small letters. The words are made
# small one by one: on Windows tolower() is slow with a long text.
.pdf_page_words <- function(w) {
  low <- attr(w, "low")
  if (is.null(low)) paste(tolower(w$text), collapse = " ") else low
}

# "3 Skat", "3. Skat", "Note 3: Skat", and not "31. december" or "2 biler".
.pdf_note_number <- function(t) {
  out <- rep(NA_character_, length(t))
  k <- grep("^\\W*(note )?[0-9]", t, perl = TRUE, ignore.case = TRUE)
  m <- regmatches(t[k], regexec("^\\W*(note )?([0-9]{1,2}([ ,+&-]+[0-9]{1,2})*) ?[.:)|]* +(\\p{L}.*)$",
                                t[k], perl = TRUE, ignore.case = TRUE))
  out[k] <- vapply(m, function(x) {
    if (!length(x) || grepl(.PDF_MONTH, tolower(x[5]))) return(NA_character_)
    if (!grepl("^\\p{Lu}", x[5], perl = TRUE)) return(NA_character_)
    gsub("[ ,+&-]+", ",", x[3])
  }, "")
  out
}

# Two pages as one. The lines are numbered on; `own` is what they were.
.pdf_join <- function(a, b) {
  up <- max(a$line)
  b$w$line <- b$w$line + up
  own <- function(L) if (is.null(L$own)) L$line else L$own
  list(w = rbind(a$w, b$w), line = c(a$line, b$line + up), own = c(own(a), own(b)), has = c(a$has, b$has),
       words = c(a$words, b$words), label = c(a$label, b$label),
       number = c(a$number, b$number), page = c(a$page, b$page), doc = a$doc,
       ocr = isTRUE(a$ocr) || isTRUE(b$ocr), memo = new.env(parent = emptyenv()))
}

