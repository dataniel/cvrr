# Pages that are a picture
#
# A scanned report, or one printed to PDF as an image, has no words in it, only
# a picture of them. Text recognition makes words of it again, with a place on
# the page, and from there everything is read as any other page. A digit read
# wrong looks like any other digit, so nothing is taken on trust: what does not
# add up is not verified, and every figure from such a page says so in `ocr`.
# The pictures are made in a temporary folder and gone again at once, and
# nothing leaves the machine.
#
# What was recognised is kept, so that a report is recognised once: by default
# in the session's temporary folder, gone when R closes, since the words of
# internal accounts are not to lie about. options(cvrr.ocr_cache = "<folder>")
# keeps it there between sessions, and FALSE keeps nothing.

# Where recognised pages are kept, or NULL.
.pdf_ocr_cache <- function() {
  o <- getOption("cvrr.ocr_cache")
  if (isFALSE(o)) return(NULL)
  if (is.character(o) && length(o) == 1L && nzchar(o)) return(o)
  file.path(tempdir(), "cvrr-ocr")
}

# A file is known by what is in it, and not by its name.
.pdf_hashes <- new.env(parent = emptyenv())
.pdf_file_hash <- function(f) {
  key <- normalizePath(f, mustWork = FALSE)
  info <- file.info(f)
  stamp <- paste(key, info$size, as.numeric(info$mtime))
  if (!is.null(.pdf_hashes[[stamp]])) return(.pdf_hashes[[stamp]])
  h <- unname(tools::md5sum(f))
  assign(stamp, h, envir = .pdf_hashes)
  h
}

# Two engines recognise pages. tesseract is the default: an R package, with
# Danish. RapidOCR reads scans better, and somewhat faster: no faster a page,
# but a page needs reading again less often (dev/ocr_bench: of 24 scanned
# reports, 84 per cent of the filed figures found against 80, 24 pages read
# again against 130, and 37 seconds a report against 43). It is Python,
# reached through reticulate. Both run on the machine, and both are free to use
# for any purpose (Apache 2.0).
.PDF_OCR_ENGINES <- c("tesseract", "rapidocr")

# `ocr` as given, as the engine to use or FALSE. TRUE is the default engine,
# options(cvrr.ocr_engine = "rapidocr") to change it.
.pdf_ocr_engine <- function(ocr, call = parent.frame()) {
  if (isFALSE(ocr)) return(FALSE)
  if (isTRUE(ocr)) ocr <- getOption("cvrr.ocr_engine", "tesseract")
  if (!is.character(ocr) || length(ocr) != 1L || !ocr %in% .PDF_OCR_ENGINES)
    cli::cli_abort(c("{.arg ocr} must be {.code TRUE}, {.code FALSE}, {.val tesseract} or {.val rapidocr}.",
                     "x" = "It is {.obj_type_friendly {ocr}}{if (is.character(ocr)) paste0(': ', ocr[1])}."),
                   call = call)
  ocr
}

# Can pages be recognised here, with this engine? tesseract with Danish or
# English; RapidOCR with Python and the module, which reticulate fetches.
.pdf_can_ocr <- function(engine = "tesseract") {
  if (isFALSE(engine)) return(FALSE)
  if (identical(engine, "rapidocr")) return(.pdf_rapid_ready())
  if (!requireNamespace("tesseract", quietly = TRUE)) return(FALSE)
  have <- tryCatch(tesseract::tesseract_info()$available, error = function(e) character())
  any(c("dan", "eng") %in% have)
}

# What to install, said as the engine needs it.
.pdf_ocr_install <- function(engine) {
  if (identical(engine, "rapidocr"))
    "Install the package {.pkg reticulate} to read them with RapidOCR; it fetches Python and RapidOCR the first time. Nothing leaves the machine."
  else "Install the package {.pkg tesseract} to read them; nothing leaves the machine."
}

# RapidOCR, once a session: reticulate fetches Python and the module the first
# time (py_require), and RapidOCR its models. That is all that comes over the
# net; the pages are read here. Where Python was started already without it, it
# cannot be added, and RapidOCR is not to be had in this session.
.pdf_rapid <- new.env(parent = emptyenv())
.pdf_rapid_ready <- function() {
  if (!is.null(.pdf_rapid$ok)) return(.pdf_rapid$ok)
  ok <- requireNamespace("reticulate", quietly = TRUE) && tryCatch({
    reticulate::py_require(c("rapidocr", "onnxruntime"))
    reticulate::py_module_available("rapidocr")
  }, error = function(e) FALSE)
  .pdf_rapid$ok <- isTRUE(ok)
  .pdf_rapid$ok
}

# The version, for the cache: a new one may read otherwise.
.pdf_rapid_version <- function() {
  if (is.null(.pdf_rapid$version)) .pdf_rapid$version <- tryCatch(
    reticulate::import("importlib.metadata")$version("rapidocr"), error = function(e) "0")
  .pdf_rapid$version
}

# The words of a page as tesseract::ocr_data() gives them: word, confidence
# (0 to 100), and bbox, "x1,y1,x2,y2" in pixels.
.pdf_rapid_words <- function(file) {
  if (is.null(.pdf_rapid$read)) {
    # Also in a process of its own, where nothing was asked for before.
    if (!.pdf_rapid_ready()) cli::cli_abort("RapidOCR could not be started: {.pkg reticulate} and Python are needed.")
    py <- reticulate::import_from_path("rapidocr_words", system.file("python", package = "cvrr"))
    .pdf_rapid$read <- py$read
  }
  r <- .pdf_rapid$read(file)
  data.frame(word = as.character(unlist(r$word)), confidence = as.numeric(unlist(r$confidence)),
             bbox = as.character(unlist(r$bbox)))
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
#
# The engine is the one .pdf_words() was asked for: option cvrr.ocr_engine, set
# there for the file it reads.
.pdf_ocr_pages <- function(f, p, dpi = 300, psm = 6, ink = FALSE) {
  cache <- .pdf_ocr_cache()
  engine <- getOption("cvrr.ocr_engine", "tesseract")
  if (identical(engine, "rapidocr")) {
    # psm is tesseract's alone.
    psm <- 0
    lang <- "rapidocr"
    version <- gsub("[^A-Za-z0-9]+", "_", paste("grey", lang, .pdf_rapid_version()))
  } else {
    lang <- .pdf_ocr_language()
    version <- gsub("[^A-Za-z0-9]+", "_", paste("grey", utils::packageVersion("tesseract"), lang))
  }
  keys <- if (!is.null(cache)) file.path(cache, paste0(
    .pdf_file_hash(f), "-", p, "-", dpi, "-", psm, "-", ink, "-", version, ".rds"))
  got <- lapply(keys, function(k) if (file.exists(k)) tryCatch(readRDS(k), error = function(e) NULL))
  if (!length(got)) got <- vector("list", length(p))
  todo <- which(vapply(got, is.null, NA))
  # Why a scanned file went quickly: its pages were recognised before.
  if (length(p) > length(todo) + 1L)
    .progress_say(sprintf("%d pages recognised before%s", length(p) - length(todo),
                          if (length(todo)) sprintf(", %d to go", length(todo)) else ""))
  if (length(todo)) {
    new <- .pdf_ocr_run(f, p[todo], dpi, psm, ink, lang, .pdf_ocr_doing(p[todo], dpi, psm, ink))
    got[todo] <- new
    if (!is.null(cache)) {
      dir.create(cache, showWarnings = FALSE, recursive = TRUE)
      for (i in seq_along(todo)) try(saveRDS(new[[i]], keys[todo[i]]), silent = TRUE)
    }
  }
  lapply(got, function(d) {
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

# What recognition of pages p is doing, for the progress bar: a first glance at
# all of them, the pages read in full, or one read again in another way. "%s"
# is where the page goes: "7", "3 of 20". psm 0 is RapidOCR's, which has none.
.pdf_ocr_doing <- function(p, dpi, psm, ink) {
  if (dpi < 300) "glancing over page %s"
  else if (dpi == 300 && psm %in% c(0, 6) && !ink) "recognising page %s"
  else paste("reading page %s again,",
             if (ink) "in black and white" else if (dpi > 300) "closer" else "as columns")
}

# Recognition of pages k of file f, as tesseract gives it. The pages are
# shared between processes where this session reads one file alone and has
# cores to spare (see .pdf_read); otherwise they are recognised here, one
# after the other.
.pdf_ocr_run <- function(f, k, dpi, psm, ink, lang, say = NULL) {
  n <- min(getOption("cvrr.ocr_cores", 1L), length(k))
  if (n <= 1L || !requireNamespace("mirai", quietly = TRUE))
    return(.pdf_ocr_recognise(f, k, dpi, psm, ink, lang, say))
  if (!is.null(say))
    .progress_say(sub("page %s", sprintf("%d pages on %d processes", length(k), n), say, fixed = TRUE))
  if (!isTRUE(.pdf_ocr_pool$up)) {
    mirai::daemons(getOption("cvrr.ocr_cores"), .compute = "cvrr-ocr")
    mirai::everywhere(quote({ .libPaths(lib); loadNamespace("cvrr") }),
                      lib = .libPaths(), .compute = "cvrr-ocr")
    .pdf_ocr_pool$up <- TRUE
  }
  # Every other page to each, so that a run of pages of prose and one of tables
  # are shared alike.
  part <- split(seq_along(k), seq_along(k) %% n)
  # Quoted, for `run` is bound in the other process and not here.
  work <- quote(run(f, k, dpi, psm, ink, lang))
  jobs <- lapply(part, function(i) mirai::mirai(
    work,
    run = .pdf_ocr_recognise, f = f, k = k[i], dpi = dpi, psm = psm, ink = ink, lang = lang, .compute = "cvrr-ocr"))
  out <- vector("list", length(k))
  for (j in seq_along(part)) {
    r <- mirai::call_mirai(jobs[[j]])$data
    if (mirai::is_error_value(r)) return(.pdf_ocr_recognise(f, k, dpi, psm, ink, lang, say))
    out[part[[j]]] <- r
  }
  out
}

# The processes that recognise pages, while a file is read: started when the
# first page is to be recognised, and closed by .pdf_read.
.pdf_ocr_pool <- new.env(parent = emptyenv())
.pdf_ocr_close <- function() {
  if (isTRUE(.pdf_ocr_pool$up)) mirai::daemons(0, .compute = "cvrr-ocr")
  .pdf_ocr_pool$up <- FALSE
}

# The page is drawn as grey, one byte a dot, in a file of the plainest kind
# (PGM): packing it as a PNG took longer than recognising it.
#
# `lang` "rapidocr" is RapidOCR, which reads the same file; otherwise tesseract.
.pdf_ocr_recognise <- function(f, k, dpi, psm, ink, lang, say = NULL) {
  rapid <- identical(lang, "rapidocr")
  # Its complaints of lines too thin to read go nowhere.
  quiet <- if (.Platform$OS.type == "windows") "NUL" else "/dev/null"
  engine <- if (!rapid) tesseract::tesseract(lang, options = list(
    debug_file = quiet, tessedit_pageseg_mode = as.character(psm)))
  file <- tempfile("cvrr-ocr-", fileext = ".pgm")
  on.exit(unlink(file), add = TRUE)
  lapply(seq_along(k), function(i) {
    p <- k[i]
    # One page alone is said by its number; of more, how far.
    if (!is.null(say))
      .progress_say(sprintf(say, if (length(k) == 1L) p else sprintf("%d of %d", i, length(k))))
    b <- suppressWarnings(suppressMessages(
      pdftools::pdf_render_page(f, page = p, dpi = dpi, numeric = FALSE)))
    # Green is as good a grey as any: a scan is grey to begin with.
    g <- as.vector(b[if (dim(b)[1] >= 3) 2L else 1L, , ])
    if (ink) g <- .pdf_ocr_ink(g)
    con <- file(file, "wb")
    writeBin(charToRaw(sprintf("P5\n%d %d\n255\n", dim(b)[2], dim(b)[3])), con)
    writeBin(g, con)
    close(con)
    if (rapid) .pdf_rapid_words(file) else tesseract::ocr_data(file, engine = engine)
  })
}

# Grey to black and white, at the middle between paper and print: a pale scan
# has print that is grey, and specks that are paler still.
.pdf_ocr_ink <- function(g) {
  v <- as.integer(g)
  share <- cumsum(tabulate(v + 1L, 256L)) / length(v)
  paper <- which(share >= 0.9)[1] - 1L
  dark <- which(share >= 0.01)[1] - 1L
  out <- rep(as.raw(0L), length(v))
  out[v > (paper + dark) / 2] <- as.raw(255L)
  out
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
.pdf_ocr_again <- function(f, raw, pic, kinds = .PDF_ALL_KINDS, text = NULL) {
  if (!length(pic)) return(raw)
  ways <- .PDF_OCR_AGAIN
  # RapidOCR has no ways of taking a page: only closer, and black and white.
  if (identical(getOption("cvrr.ocr_engine"), "rapidocr"))
    ways <- ways[vapply(ways, function(v) v$psm == 6, NA)]
  for (p in pic) {
    now <- .pdf_ocr_score(.pdf_ocr_rows(raw, p), kinds)
    for (v in ways) {
      if (!now$again) break
      try <- raw
      try[[p]] <- .pdf_ocr_merge(if (!is.null(text)) text[[p]], .pdf_ocr_pages(f, p, v$dpi, v$psm, v$ink)[[1]])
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
  try[pic] <- Map(.pdf_ocr_merge, raw[pic], low)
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

# The words printed as text on a page, and those recognised where there are
# none: a word recognised where a printed one stands is the printed one.
.pdf_ocr_merge <- function(text, seen) {
  if (is.null(text) || !nrow(text)) return(seen)
  if (!nrow(seen)) return(text)
  cx <- seen$x + seen$width / 2
  cy <- seen$y + seen$height / 2
  over <- vapply(seq_len(nrow(seen)), function(i) any(
    cx[i] >= text$x - 1 & cx[i] <= text$x + text$width + 1 &
      cy[i] >= text$y - 1 & cy[i] <= text$y + text$height + 1), NA)
  cols <- c("width", "height", "x", "y", "space", "text")
  rbind(as.data.frame(text)[cols], seen[!over, cols, drop = FALSE])
}

# Pages with words that are partly a picture: a table pasted in as one, under a
# heading in text, or a scan with a stamp on it. Drawn small, a picture of text
# has lines of ink where the page has no words; a logo or a rule has few. Only
# pages with few words, and few figures among them, are looked at: a table in
# text has its figures there, and a page of prose with a photograph on it is no
# table.
.pdf_pictured <- function(f, raw, skip = integer(), dpi = 50) {
  look <- setdiff(seq_along(raw), skip)
  look <- look[vapply(raw[look], function(w)
    nrow(w) < 60 && sum(grepl("^[-(]?[0-9][0-9.,]*[)]?$", w$text)) < 15, NA)]
  s <- dpi / 72
  look[vapply(look, function(p) {
    b <- tryCatch(pdftools::pdf_render_page(f, page = p, dpi = dpi, numeric = FALSE),
                  error = function(e) NULL)
    if (is.null(b)) return(FALSE)
    g <- (as.integer(b[1, , ]) + as.integer(b[2, , ]) + as.integer(b[3, , ])) / 3
    dark <- matrix(g < 140, dim(b)[2], dim(b)[3])
    w <- raw[[p]]
    for (i in seq_len(nrow(w))) {
      x <- max(1, floor(w$x[i] * s) - 1):min(nrow(dark), ceiling((w$x[i] + w$width[i]) * s) + 1)
      y <- max(1, floor(w$y[i] * s) - 1):min(ncol(dark), ceiling((w$y[i] + w$height[i]) * s) + 1)
      dark[x, y] <- FALSE
    }
    # A line of text is a band a few pixels high with many specks of ink in it.
    specks <- colSums(dark[-1, , drop = FALSE] & !dark[-nrow(dark), , drop = FALSE])
    inky <- colSums(dark) >= 6 & specks >= 4
    r <- rle(inky)
    sum(r$values & r$lengths >= 3 & r$lengths <= 14) >= 8
  }, NA)]
}

# A page whose words are no words: a font that has no letters to give, so that
# the text comes out as signs of its own, or as signs that are no letters.
.pdf_garbled <- function(w) {
  if (nrow(w) < 20) return(FALSE)
  text <- paste(w$text, collapse = "")
  odd <- nchar(gsub("[^\ue000-\uf8ff\ufffd\u0001-\u0008\u000e-\u001f]", "", text))
  none <- mean(!grepl("[\\p{L}\\p{N}]", w$text, perl = TRUE))
  odd > 0.2 * nchar(text) || none > 0.5
}

