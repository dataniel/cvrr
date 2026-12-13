# What a line is in the XBRL taxonomy
#
# A line in printed accounts has a name, and the name says what it is, more or
# less: "Andre eksterne omkostninger", "\u00d8vrige eksterne udgifter". The public
# reports have both the print and the XBRL, so for each figure in the print the
# filing tells which element it is. Over many reports that gives a dictionary
# from the names of lines to elements, learned and not written by hand, and it
# is what makes internal accounts, which have no XBRL, comparable with each
# other and with the filings. It is in R/sysdata.rda and is made by
# dev/pdf_ordbog.R from public reports; only names used by more than one
# company are in it.
#
# The same reports give the words accounts are written in, which mends words a
# PDF has broken in two ("langfrist et" for "langfristet").

# A line's name with what does not tell what it is taken off: numbers, dates,
# signs, the note, and the spaces, so that a word a PDF has broken in two is
# the same word. Letters are taken without their accents, as a PDF may give an
# accent as a sign of its own.
.pdf_label_key <- function(x) {
  x <- tolower(enc2utf8(as.character(x)))
  x <- gsub("\\p{M}", "", x, perl = TRUE)
  x <- chartr("\u00e5\u00e9\u00e8\u00fc\u00f6\u00e4\u00f8", "aeeuoao", x)
  x <- gsub("\u00e6", "ae", x)
  x <- gsub("[0-9]+", " ", x)
  x <- gsub(paste0("\\b(januar|februar|marts|april|maj|juni|juli|august|september|oktober|",
                   "november|december|jan|feb|mar|apr|jun|jul|aug|sep|sept|okt|nov|dec)\\b"), " ", x)
  x <- gsub("[^\\p{L}]+", " ", x, perl = TRUE)
  x <- gsub("\\b(note|noter|kr|t|dkk|tkr)\\b", " ", x)
  gsub(" +", "", x)
}

# The element each figure is, where the dictionary knows its line: first as a
# line of the same kind of statement or note, else by its name alone.
.pdf_elements <- function(d, e = .pdf_dictionary()) {
  out <- rep(NA_character_, nrow(d))

  if (is.null(e) || !nrow(d)) return(out)
  key <- .pdf_label_key(d$label)
  kind <- paste(d$part, d$statement)
  by_kind <- e$element[match(paste(kind, key), paste(e$kind, e$label))]
  plain <- e[e$kind == "", , drop = FALSE]
  by_name <- plain$element[match(key, plain$label)]
  out <- ifelse(is.na(by_kind), by_name, by_kind)
  out[!nzchar(key)] <- NA
  out
}

.pdf_dictionary <- function() {
  if (exists(".PDF_DICTIONARY", inherits = TRUE)) get(".PDF_DICTIONARY", inherits = TRUE) else NULL
}

.pdf_vocabulary <- function() {
  if (exists(".PDF_VOCABULARY", inherits = TRUE)) get(".PDF_VOCABULARY", inherits = TRUE) else character()
}

# Words a PDF has broken in two or more on one line: "Kredit inst it ut t er".
# Pieces close together are joined where together they are a word of accounts
# and not all of them are words already, so that "et del" stays two words.
.pdf_mend_words <- function(w, words = .pdf_vocabulary()) {
  n <- nrow(w)
  if (n < 2 || !length(words)) return(w)
  low <- tolower(gsub("[^\\p{L}]", "", w$text, perl = TRUE))
  known <- low %in% words
  piece <- grepl("^\\p{L}+[,.:;]?$", w$text, perl = TRUE)
  open <- piece & !grepl("[,.:;]$", w$text)
  # Closer after the one before than words on the page are, on its line, and
  # going on in small letters. "for aaret" set tight is two words.
  line <- abs(diff(w$y)) < 1.5 & diff(w$x) > 0
  gap <- (w$x[-1] - (w$x + w$width)[-n]) / pmax(w$height[-n], 1)
  if (sum(line) < 20) return(w)
  tight <- min(0.2, 0.75 * stats::median(gap[line]))
  on <- c(FALSE, line & gap < tight &
            grepl("^\\p{Ll}", w$text[-1], perl = TRUE)) & piece
  end <- rep(0L, n)
  for (len in 7:2) {
    if (n < len) next
    i <- seq_len(n - len + 1L)
    ok <- open[i]
    joined <- low[i]
    all_known <- known[i]
    for (k in seq_len(len - 1L)) {
      j <- i + k
      ok <- ok & on[j] & (k == len - 1L | open[j])
      joined <- paste0(joined, low[j])
      all_known <- all_known & known[j]
    }
    hit <- i[ok & !all_known & end[i] == 0L]
    hit <- hit[joined[hit] %in% words]
    for (h in hit) if (all(end[h:(h + len - 1L)] == 0L)) end[h:(h + len - 1L)] <- c(h + len - 1L, rep(-1L, len - 1L))
  }
  for (h in which(end > 0L)) {
    e <- end[h]
    w$text[h] <- paste(w$text[h:e], collapse = "")
    w$width[h] <- w$x[e] + w$width[e] - w$x[h]
  }
  w[end >= 0L, , drop = FALSE]
}

