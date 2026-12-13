# Pages that are a picture
#
# A scanned report, or one printed to PDF as an image, has no words in it, only
# a picture of them. Text recognition makes words of it again, with a place on
# the page, and from there everything is read as any other page. A digit read
# wrong looks like any other digit, so nothing is taken on trust: what does not
# add up is not verified, and every figure from such a page says so in `ocr`.
# The pictures are made in a temporary folder and gone again at once, and
# nothing leaves the machine.

# Can pages be recognised here? The package tesseract, with Danish or English.
.pdf_can_ocr <- function() {
  if (!requireNamespace("tesseract", quietly = TRUE)) return(FALSE)
  have <- tryCatch(tesseract::tesseract_info()$available, error = function(e) character())
  any(c("dan", "eng") %in% have)
}

.pdf_ocr_language <- function() {
  have <- tesseract::tesseract_info()$available
  paste(intersect(c("dan", "eng"), have), collapse = "+")
}

# The words of pages p of file f, in the form pdftools::pdf_data() gives them:
# in points from the top left, with a width and a height. `psm` is how
# tesseract is to take the page (6 one block, as the package has it, 3 as it
# finds it, 4 one column),
# and `ink` makes the picture black and white first, for a grey scan.
.pdf_ocr_pages <- function(f, p, dpi = 300, psm = 6, ink = FALSE) {
  # Its complaints of lines too thin to read go nowhere.
  quiet <- if (.Platform$OS.type == "windows") "NUL" else "/dev/null"
  engine <- tesseract::tesseract(.pdf_ocr_language(), options = list(
    debug_file = quiet, tessedit_pageseg_mode = as.character(psm)))
  dir <- tempfile("cvrr-ocr-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  lapply(p, function(k) {
    png <- file.path(dir, paste0("page-", k, ".png"))
    # The file name is taken for a pattern, and it says so.
    suppressWarnings(suppressMessages(pdftools::pdf_convert(f, "png", pages = k, dpi = dpi, filenames = png, verbose = FALSE)))
    if (ink && requireNamespace("png", quietly = TRUE)) .pdf_ocr_ink(png)
    d <- tesseract::ocr_data(png, engine = engine)
    unlink(png)
    if (!nrow(d)) return(data.frame(width = numeric(), height = numeric(), x = numeric(),
                                    y = numeric(), space = logical(), text = character()))
    b <- matrix(as.numeric(unlist(strsplit(d$bbox, ","))), ncol = 4, byrow = TRUE) * 72 / dpi
    # Recognition sees a long dash, or a minus set apart, where print has a minus.
    # Rules and specks come out as signs of their own, or stuck to a word, as
    # "_tkr." for "t.kr.". In front of a figure a rule is a rule; after one it may
    # be the last digit, "397.49|", so figures are mended before what is left
    # behind is taken off. A dash alone is kept: it is a nil in a table.
    text <- gsub("[\u2014\u2013\u2212]", "-", d$word)
    text <- gsub("^[_~|`'\u2018\u2019\u201c\u201d]+", "", text)
    text <- .pdf_ocr_figures(text)
    text <- gsub("[_~|`\u2018\u2019\u201c\u201d]+$", "", text)
    keep <- nzchar(text) & !grepl("^[|_~:;,.`'\"*\u2018\u2019\u201c\u201d]+$", text)
    d <- d[keep, , drop = FALSE]; b <- b[keep, , drop = FALSE]; text <- text[keep]
    .pdf_ocr_straighten(data.frame(width = b[, 3] - b[, 1], height = b[, 4] - b[, 2], x = b[, 1], y = b[, 2],
               space = TRUE, text = text))
  })
}

# A page is seldom scanned quite straight. Half a per cent is two points across
# a page, enough for the last column to fall onto a line of its own. Words that
# stand side by side on one line say how far the page leans: the median slope
# between them. The words are set straight by it.
.pdf_ocr_straighten <- function(p) {
  if (nrow(p) < 10) return(p)
  mid <- p$y + p$height / 2
  cx <- p$x + p$width / 2
  h <- stats::median(p$height)
  # At most 400 words are enough to tell, and keep the pairs few.
  use <- unique(round(seq(1, nrow(p), length.out = min(nrow(p), 400))))
  i <- utils::combn(use, 2)
  dx <- cx[i[2, ]] - cx[i[1, ]]
  dy <- mid[i[2, ]] - mid[i[1, ]]
  k <- abs(dx) > 40 & abs(dy) < 0.8 * h
  if (sum(k) < 20) return(p)
  slope <- stats::median(dy[k] / dx[k])
  # More than a few per cent is no scan but a table set at an angle.
  if (!is.finite(slope) || abs(slope) > 0.05) return(p)
  p$y <- p$y - slope * cx
  p
}

# What recognition makes of a figure: a comma for the point between thousands,
# and letters and signs that look like digits. Only in a word that is a figure
# already but for them, so that words are left as they are. "6.565,387" is
# 6.565.387, for a comma has two decimals after it and not three; "397.49]" is
# 397.491. The language is settled afterwards, so this is for Danish figures.
.pdf_ocr_figures <- function(text) {
  like <- "[0-9OoIl|\\]SB]"
  cand <- grepl(paste0("^[-(]?(", like, "{1,3})([.,]", like, "{3})*([,.][0-9]{1,2})?[)]?[-]?$"), text, perl = TRUE) &
    nchar(gsub("[^0-9]", "", text)) >= 2
  t <- text[cand]
  t <- chartr("OoIl|]SB", "00111158", t)
  # A comma before three digits, and not last but one, is between thousands.
  t <- gsub(",([0-9]{3})(?=([.,][0-9]{3})*([,][0-9]{1,2})?[)]?-?$)", ".\\1", t, perl = TRUE)
  text[cand] <- t
  text
}

# Grey to black and white, at the middle between paper and print: a pale scan
# has print that is grey, and specks that are paler still.
.pdf_ocr_ink <- function(file) {
  m <- png::readPNG(file)
  g <- if (length(dim(m)) == 3) (m[, , 1] + m[, , 2] + m[, , 3]) / 3 else m
  paper <- stats::quantile(g, 0.9)
  dark <- stats::quantile(g, 0.01)
  png::writePNG((g > (paper + dark) / 2) * 1, file)
}

# Another way to read a page, while one does not add up: closer, as one block,
# and in black and white.
.PDF_OCR_AGAIN <- list(list(dpi = 400, psm = 6, ink = FALSE),
                       list(dpi = 300, psm = 4, ink = FALSE),
                       list(dpi = 400, psm = 6, ink = TRUE),
                       list(dpi = 300, psm = 3, ink = FALSE))

# How well a page reads as statements: what adds up in all its columns, then
# in some. `again` says if it is worth reading again: a statement that was
# found and does not add up, or a title over a table of figures where none was
# found. A table of contents, or words about the accounts, has a title too, and
# few lines of figures.
.pdf_ocr_score <- function(l, kinds = .PDF_ALL_KINDS) {
  if (is.null(l)) return(list(score = 0, again = FALSE))
  kinds <- kinds[vapply(kinds, function(k) .pdf_titled(l, k), NA)]
  s <- lapply(kinds, function(k) .pdf_statement(l, k))
  s <- s[!vapply(s, is.null, NA)]
  score <- sum(vapply(s, function(x) 10 * x$ok + 5 * mean(x$cols), 1))
  again <- if (length(s)) !all(vapply(s, `[[`, NA, "ok")) else length(kinds) > 0 && sum(l$has) >= 8
  list(score = score, again = again)
}

# A page read from a picture that has a statement on it that does not add up
# is read again in other ways until one does. A reading is taken only where
# more adds up with it: the sums are what tells, nothing else knows which
# reading is right.
.pdf_ocr_again <- function(f, raw, pic, kinds = .PDF_ALL_KINDS) {
  if (!length(pic)) return(raw)
  for (p in pic) {
    now <- .pdf_ocr_score(.pdf_ocr_rows(raw, p), kinds)
    for (v in .PDF_OCR_AGAIN) {
      if (!now$again) break
      try <- raw
      try[[p]] <- .pdf_ocr_pages(f, p, v$dpi, v$psm, v$ink)[[1]]
      new <- .pdf_ocr_score(.pdf_ocr_rows(try, p), kinds)
      if (new$score > now$score) {
        raw <- try
        now <- new
      }
    }
  }
  raw
}

# The rows of page p as the reader would see them.
.pdf_ocr_rows <- function(raw, p) {
  w <- .pdf_points(raw[p])[[1]]
  attr(w, "ocr") <- TRUE
  .pdf_rows(w, p)
}

# The income statement and its notes, and no more: all pages are first read
# coarsely, which is quick and enough to tell where the income statement is.
# That page and the next, and the pages after it with figures on them, are read
# well, but for the other statements; and the front page and the page about the
# company, for whose report it is. The rest stay as coarsely read. Where no
# income statement is to be seen, all is read well.
.pdf_ocr_focus <- function(f, raw, pic) {
  low <- .pdf_ocr_pages(f, pic, dpi = 100)
  try <- raw
  try[pic] <- low
  L <- lapply(pic, function(p) .pdf_ocr_rows(try, p))
  figs <- vapply(L, function(l) if (is.null(l)) 0L else sum(l$has), 1L)
  inc <- vapply(L, function(l) !is.null(l) && .pdf_titled(l, "income") && sum(l$has) >= 5, NA)
  if (!any(inc)) return(.pdf_ocr_pages(f, pic))
  others <- setdiff(.PDF_ALL_KINDS, "income")
  other <- !inc & vapply(L, function(l) !is.null(l) && any(vapply(others, function(k)
    .pdf_titled(l, k) && !is.null(.pdf_statement(l, k)), NA)), NA)
  text <- tolower(vapply(L, function(l) if (is.null(l)) "" else paste(l$words, collapse = " "), ""))
  k <- seq_along(pic)
  first <- which(inc)[1]
  want <- inc | k == 1L | k == first + 1L |
    grepl("cvr|selskabsoplysninger|virksomhedsoplysninger|company details", text) |
    (k > first & figs >= 3 & !other)
  out <- low
  out[want] <- .pdf_ocr_pages(f, pic[want])
  out
}

