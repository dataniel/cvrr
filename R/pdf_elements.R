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
# company are in it. Behind it are the names the taxonomy gives its elements,
# for the statements, with the totals each element is under.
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
# line of the same kind of statement or note, else by its name alone. Where
# the reports have not taught it the name, the taxonomy's own names are asked
# the same way, and where a name is several elements there, the total the line
# is under tells which.
.pdf_elements <- function(d, e = .pdf_dictionary(), tx = .pdf_taxonomy()) {
  out <- rep(NA_character_, nrow(d))
  if (!nrow(d)) return(out)
  key <- .pdf_label_key(d$label)
  kind <- paste(d$part, d$statement)
  if (!is.null(e) && nrow(e)) {
    by_kind <- e$element[match(paste(kind, key), paste(e$kind, e$label))]
    plain <- e[e$kind == "", , drop = FALSE]
    out <- ifelse(is.na(by_kind), plain$element[match(key, plain$label)], by_kind)
  }
  if (!is.null(tx) && nrow(tx)) {
    # Only in the statements: in the notes its names were wrong as often as
    # right, and no name is better than a wrong one.
    ask <- which(is.na(out) & nzchar(key) & d$part %in% "statement")
    if (length(ask)) {
      under <- .pdf_under(d)
      # The taxonomy tries the totals first, so that a line under one may ask it.
      ask <- ask[order(!d$role[ask] %in% "sum")]
      up <- strsplit(tx$parents, " ")
      # Of several, the one under the line's total, and the newest of those.
      pick <- function(rows, total) {
        if (is.na(total)) return(NA_character_)
        rows <- rows[vapply(up[rows], function(p) total %in% p, NA)]
        if (!length(rows)) return(NA_character_)
        rows <- rows[tx$version[rows] == max(tx$version[rows])]
        el <- unique(tx$element[rows])
        if (length(el) == 1L) el else NA_character_
      }
      for (two in 1:2) for (i in ask) {
        if (!is.na(out[i])) next
        # The taxonomy is asked for the kind of statement the line is in, and
        # not by name alone: "Egenkapital 1. januar" is not the equity.
        rows <- which(tx$kind == kind[i] & tx$label == key[i])
        # The taxonomy names a total without "i alt".
        if (!length(rows)) rows <- which(tx$kind == kind[i] & tx$label == sub("ialt$", "", key[i]))
        if (!length(rows)) next
        total <- if (is.na(under[i])) NA_character_ else out[under[i]]
        el <- unique(tx$element[rows])
        if (length(el) > 1L) el <- pick(rows, total)
        # A total in the taxonomy on a line that is none in the report is the
        # part of it under the line's total: "Anden g\u00e6ld" under the short term
        # debt is the short term part.
        if (length(el) == 1L && !is.na(el) && !d$role[i] %in% "sum" && !is.na(total)) {
          # Under it in the taxonomy, or named as it and more, as a newer element
          # may be: "Anden g\u00e6ld, herunder skyldige skatter mv. (kortfristet)".
          kids <- which(tx$kind == kind[i] & (vapply(up, function(p) el %in% p, NA) |
                          (startsWith(tx$label, key[i]) & tx$label != key[i])))
          if (length(kids)) {
            sub_el <- pick(kids, total)
            if (!is.na(sub_el)) el <- sub_el
          }
        }
        out[i] <- el
      }
    }
  }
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


# The names the taxonomy itself gives its elements, for lines the reports
# have not taught the dictionary: an internal account may have a line no
# public report has. Taken from the statements of ordinary annual reports
# only, and not from those for schools, insurers, banks and pension funds,
# whose names would be found in the wrong places, nor from the statement of
# changes in equity, where a column and not a line is the element. A name may
# be several elements, as "Anden g\u00e6ld" is both short and long term debt; each
# is kept with the totals it is under, in the latest taxonomy that has the
# name, so that the total a line is under can tell which it is.
.pdf_taxonomy_names <- function(x) {
  x <- x[!is.na(x$elementid) & !is.na(x$code), ]
  # The totals each line is under: the lines whose code begins its own.
  x$id <- paste(x$version, x$entry, x$statement)
  parents <- character(nrow(x))
  for (g in split(seq_len(nrow(x)), x$id)) {
    code <- x$code[g]
    el <- x$elementid[g]
    parents[g] <- vapply(code, function(c) {
      up <- el[startsWith(c, paste0(code, ".")) & code != c]
      paste(unique(up), collapse = " ")
    }, "")
  }
  x$parents <- parents
  x <- x[!x$abstract %in% TRUE & !is.na(x$label) & !is.na(x$balance), ]
  st <- x$statement
  kind <- rep(NA_character_, nrow(x))
  sheet <- grepl("^BalanceSheet(AccountForm|ReporttForm|AccountByCurrentAndLongtermForm)$", st)
  kind[grepl("^IncomeStatementBy(Nature|Function)$", st)] <- "statement income"
  kind[sheet & x$balance == "debit"] <- "statement assets"
  kind[sheet & x$balance == "credit"] <- "statement liabilities"
  kind[st == "CashFlowStatement"] <- "statement cash flow"
  kind[st == "DisclosureOfIncomeStatement"] <- "note income"
  kind[st == "DisclosureOfAssets"] <- "note assets"
  kind[st %in% c("DisclosureOfLiabilitiesOtherThanProvisions", "DisclosureOfProvisions")] <- "note liabilities"
  x$kind <- kind
  x <- x[!is.na(x$kind), ]
  # "Anden g\u00e6ld (kortfristet)" is what a report calls "Anden g\u00e6ld": the
  # name in brackets is the taxonomy's, and the total under it tells the rest.
  bare <- sub("\\s*\\([^)]*\\)\\s*$", "", x$label)
  y <- x[bare != x$label, ]
  y$label <- bare[bare != x$label]
  x <- rbind(x, y)
  x$key <- .pdf_label_key(x$label)
  x <- x[nzchar(x$key), ]
  latest <- function(d) {
    v <- as.numeric(d$version)
    d <- d[v == stats::ave(v, d$key, FUN = max), ]
    d <- d[order(d$key, d$elementid), ]
    # One row for each element a name may be, with all the totals it is under.
    k <- paste(d$key, d$elementid)
    up <- tapply(d$parents, k, function(p) paste(unique(unlist(strsplit(p, " "))), collapse = " "))
    d <- d[!duplicated(k), ]
    d$parents <- unname(up[paste(d$key, d$elementid)])
    d
  }
  by_kind <- do.call(rbind, lapply(split(x, x$kind), latest))
  plain <- latest(x)
  plain$kind <- ""
  out <- rbind(by_kind, plain)
  data.frame(kind = out$kind, label = out$key, element = out$elementid, parents = out$parents,
             version = as.integer(out$version), stringsAsFactors = FALSE)
}

.pdf_taxonomy <- function() {
  if (exists(".PDF_TAXONOMY", inherits = TRUE)) get(".PDF_TAXONOMY", inherits = TRUE) else NULL
}

# The total each line is under: the first sum after it in its table.
.pdf_under <- function(d) {
  out <- rep(NA_integer_, nrow(d))
  if (!all(c("file", "page", "line", "role") %in% names(d))) return(out)
  block <- paste(d$file, d$page, d$part, d$statement, d$note, d$explains, d$heading)
  for (g in split(seq_len(nrow(d)), block)) {
    ln <- d$line[g]
    sums <- sort(unique(ln[d$role[g] %in% "sum"]))
    if (!length(sums)) next
    nxt <- vapply(ln, function(l) { s <- sums[sums > l]; if (length(s)) s[1] else NA_real_ }, 1)
    at <- match(paste(nxt), paste(ln))
    out[g] <- g[at]
  }
  out
}
