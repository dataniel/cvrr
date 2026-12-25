# Pages of a report as pdf_text() gives them: words, each with its place.
#
# Written straight as words and not drawn as a PDF, so that a test says to the
# point where things stand, and takes no time. A line is a vector: the words to
# the left, then what ends at each of the edges; "" leaves a place empty. A line
# may bring its own place with `at()`.

text_page <- function(lines, edges = c(430, 530), left = 60, top = 40, step = 15, letter = 4.5) {
  y <- top
  out <- lapply(lines, function(l) {
    here <- attr(l, "y")
    if (!is.null(here)) y <<- here
    x0 <- if (is.null(attr(l, "left"))) left else attr(l, "left")
    ends <- if (is.null(attr(l, "edges"))) edges else attr(l, "edges")
    words <- function(cell, x = NULL, right = NULL) {
      w <- strsplit(cell, " ", fixed = TRUE)[[1]]
      w <- w[nzchar(w)]
      if (!length(w)) return(NULL)
      size <- nchar(w) * letter
      from <- cumsum(c(0, size[-length(size)] + 3))
      if (is.null(x)) x <- right - (from[length(from)] + size[length(size)])
      data.frame(width = size, height = 9, x = x + from, y = y, space = seq_along(w) < length(w), text = w)
    }
    row <- c(list(words(l[1], x = x0)),
             lapply(seq_along(l)[-1], function(k) words(l[k], right = ends[k - 1])))
    y <<- y + step
    do.call(rbind, row)
  })
  do.call(rbind, out)
}

# A line somewhere else than the rest: its height, where its words begin, and
# where its figures end.
at <- function(line, y = NULL, left = NULL, edges = NULL) {
  attr(line, "y") <- y
  attr(line, "left") <- left
  attr(line, "edges") <- edges
  line
}

# What pdf_text() returns, of the pages given. A list is a page of lines.
text_of <- function(..., file = "internt.pdf") {
  pages <- lapply(list(...), function(p) if (is.data.frame(p)) p else text_page(p))
  attr(pages, "ocr") <- integer()
  attr(pages, "focus") <- FALSE
  structure(list(files = tibble::tibble(file = file, pages = length(pages), scanned = 0L, state = "ok"),
                 pages = stats::setNames(list(pages), file)),
            class = "cvrr_pdf_text")
}

# Pages made ready to be read, as the reader has them.
sheets_of <- function(...) .pdf_sheets(.pdf_prepare(text_of(...)$pages[[1]]))
