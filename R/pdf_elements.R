# What a line is in the XBRL taxonomy
#
# A line in printed accounts has a name, and the name says what it is, more or
# less: "Andre eksterne omkostninger", "\u00d8vrige eksterne udgifter". The public
# reports have both the print and the XBRL, so for each figure in the print the
# filing tells which element it is. Over many reports that gives a dictionary
# from the names of lines to elements, learned and not written by hand, and it
# is what makes internal accounts, which have no XBRL, comparable with each
# other and with the filings. It is in R/sysdata.rda and is made by
# dev/pdf_ordbog.R from public reports, scanned ones among them; only names
# used by more than one company are in it. Behind it are the names the taxonomy
# gives its elements in Danish and English, for the statements, with the
# totals each element is under.
#
# A name neither of them has is asked again, a little looser each time: by the
# stems of its words, as a known name with a letter wrong, and in a statement
# as a piece of a known name. Which of several elements a name is, the heading
# or the total it stands under tells. No name is better than a wrong one, so
# each step stops where the names it finds are not one element.
#
# With each company held out of the learning in turn, over 330 reports, 97 of
# 100 figures in the statements and 77 of 100 in the notes got an element, and
# of those the filing could tell 97 of 100 were right in both.
#
# The same reports give the words accounts are written in, which mends words a
# PDF has broken in two ("langfrist et" for "langfristet").

# A line's name with what does not tell what it is taken off: numbers, dates,
# signs, the note, and the spaces, so that a word a PDF has broken in two is
# the same word. Letters are taken without their accents, as a PDF may give an
# accent as a sign of its own.
.pdf_label_key <- function(x) {
  # A line has a figure in each column, and its name is the same for them all.
  given <- as.character(x)
  each <- unique(given)
  if (length(each) < length(given)) return(.pdf_label_key(each)[match(given, each)])
  x <- tolower(enc2utf8(given))
  x <- gsub("\\p{M}", "", x, perl = TRUE)
  x <- chartr("\u00e5\u00e9\u00e8\u00fc\u00f6\u00e4\u00f8", "aeeuoao", x)
  x <- gsub("\u00e6", "ae", x)
  x <- gsub("[0-9]+", " ", x)
  x <- gsub(paste0("\\b(januar|februar|marts|april|maj|juni|juli|august|september|oktober|",
                   "november|december|jan|feb|mar|apr|jun|jul|aug|sep|sept|okt|nov|dec)\\b"), " ", x)
  x <- gsub("[^\\p{L}]+", " ", x, perl = TRUE)
  # "t.kr." is a unit. A "t" alone is a piece of a word: "G\u00e6ld t il banker".
  x <- gsub("\\b(note|noter|t kr|t dkk|kr|dkk|tkr)\\b", " ", x)
  gsub(" +", "", x)
}

# A name by the stems of its words: "Varebeholdning" and "Varebeholdninger",
# "Kapitalandele i associeret virksomhed" and "Kapitalandele i associerede
# virksomheder", "\u00d8vrige tilgodehavender" and "Andre tilgodehavender" are
# the same line said in other words. The endings go, and so do the small words
# and what a total is called ("i alt"); "udgifter" and "omkostninger",
# "\u00f8vrige" and "andre" and the names for a company in the group are one.
# Looked up only where the name itself is not known. With each company held out
# of the learning in turn, over 360 public reports, it named another 0.6 of 100
# figures in the statements and 2.1 in the notes, as often right as the names
# themselves (97.6 and 96.8 in 100).
.pdf_label_stem <- function(x) {
  given <- as.character(x)
  each <- unique(given)
  if (length(each) < length(given)) return(.pdf_label_stem(each)[match(given, each)])
  x <- tolower(enc2utf8(given))
  x <- gsub("\\p{M}", "", x, perl = TRUE)
  x <- chartr("\u00e5\u00e9\u00e8\u00fc\u00f6\u00e4\u00f8", "aeeuoao", x)
  x <- gsub("\u00e6", "ae", x)
  x <- gsub("[^\\p{L}]+", " ", x, perl = TRUE)
  x <- gsub(paste0("\\b(januar|februar|marts|april|maj|juni|juli|august|september|oktober|november|",
                   "december|jan|feb|mar|apr|jun|jul|aug|sep|sept|okt|nov|dec|note|noter|t kr|t dkk|kr|dkk|tkr|",
                   "og|samt|eller|af|til|i|for|fra|pa|ved|med|mv|v|m|mm|incl|inkl|the|of|and|from|in|to|",
                   "ialt|alt|total|samlede|s)\\b"), " ", x)
  x <- gsub("\\b(ovrige?|ovrigt|anden|andet)\\b", "andre", x)
  x <- gsub("udgift(er|erne)?\\b", "omkostninger", x)
  x <- gsub("\\b(dattervirksomhed|datterselskab|koncernvirksomhed|koncernselskab)(er|erne)?\\b",
            "tilknyttede virksomheder", x)
  x <- gsub("\\bselskab(er|erne)?\\b", "virksomheder", x)
  # An asset being built is "under opf\u00f8relse" or "under udf\u00f8relse".
  x <- gsub("\\bopforelse\\b", "udforelse", x)
  # An ending may hide another: "aktiviteter", "aktivitet".
  for (k in 1:3) x <- gsub("(\\p{L}{4,}?)(erne|ede|er|en|et|es|e|s)\\b", "\\1", x, perl = TRUE)
  # "Pengestr\u00f8mme" and "Pengestr\u00f8m", "ejendomme" and "ejendom".
  x <- gsub("(\\p{L})\\1\\b", "\\1", x, perl = TRUE)
  gsub(" +", "", x)
}

# A name with a letter wrong, printed or read so: "Anl\u00e6gaktiver", "G\u00e6ldforpligtelser",
# and from a scanned page "Geeldsforpligtelser" and "Omseetningsaktiver". It is the
# known name one letter away (two, in a name of twenty letters or more), and
# that name is returned, to be looked up as if it had been printed right: what
# "Anden geld" is, the heading over it may have to tell. Where several names
# are as near, they must be one element. The first three letters must be the
# same: "Immaterielle anl\u00e6gsaktiver" is two letters from "Materielle".
#
# So is "Salg af immaterielle anl\u00e6gsaktiver" from the sale of the tangible
# ones, and every word of it is a word. `sure` marks names with no word that
# could be misspelled: they are one letter from a name at most.
.pdf_near_names <- function(key, names, elements, sure = rep(FALSE, length(key))) {
  out <- rep(NA_character_, length(key))
  use <- nchar(names) >= 8L
  names <- names[use]
  elements <- elements[use]
  ask <- which(nchar(key) >= 8L)
  if (!length(ask) || !length(names)) return(out)
  first <- substr(names, 1, 3)
  # A letter lost may be the two of "\u00e6".
  short <- function(x) gsub("ae", "\u00e6", x, fixed = TRUE)
  for (i in ask) {
    room <- if (nchar(key[i]) >= 20L && !sure[i]) 2L else 1L
    at <- which(first == substr(key[i], 1, 3) & abs(nchar(names) - nchar(key[i])) <= room + 1L)
    if (!length(at)) next
    far <- pmin(as.vector(utils::adist(key[i], names[at])), as.vector(utils::adist(short(key[i]), short(names[at]))))
    at <- at[far == min(far) & far <= room]
    if (!length(at)) next
    # One element, or one name: that may be several, or known to say nothing.
    if (length(unique(names[at])) == 1L ||
        (!anyNA(elements[at]) && length(unique(sub("Longterm|Shortt?erm", "", elements[at]))) == 1L))
      out[i] <- names[at][1]
  }
  out
}

# Is every word of a name one that accounts are written in? Then none of them
# is misspelled. Words of three letters or fewer are not in the vocabulary.
.pdf_all_words <- function(label, words = .pdf_vocabulary()) {
  w <- strsplit(tolower(enc2utf8(as.character(label))), "[^\\p{L}]+", perl = TRUE)
  vapply(w, function(v) all(v[nchar(v) > 3L] %in% words), NA)
}

# A name that is a piece of a known one: "Handelsvarer" of "Fremstillede varer
# og handelsvarer", "Driftsmateriel og inventar" of "Andre anl\u00e6g,
# driftsmateriel og inventar". Where all the names it is a piece of are one
# element, it is that.
.pdf_part_of_names <- function(key, names, elements) {
  vapply(key, function(k) {
    if (nchar(k) < 8L) return(NA_character_)
    el <- unique(elements[!is.na(elements) & grepl(k, names, fixed = TRUE)])
    if (length(el) && length(unique(sub("Longterm|Shortt?erm", "", el))) == 1L) el[1] else NA_character_
  }, "", USE.NAMES = FALSE)
}

# The element each figure is, where the dictionary knows its line: first as a
# line of the same kind of statement or note, else by its name alone. Where
# the reports have not taught it the name, the taxonomy's own names are asked
# the same way, and where a name is several elements there, the total the line
# is under tells which. What neither knows is asked again by its stems, and
# last as a known name with a letter wrong.
.pdf_elements <- function(d, e = .pdf_dictionary(), tx = .pdf_taxonomy()) {
  out <- rep(NA_character_, nrow(d))
  if (!nrow(d)) return(out)
  key <- .pdf_label_key(d$label)
  stem <- .pdf_label_stem(d$label)
  kind <- paste(d$part, d$statement)
  has <- !is.null(e) && nrow(e) > 0L
  # `as` is "" for the names themselves and "stem " for their stems.
  look <- function(key, as = "") {
    by_kind <- e$element[match(paste0(as, kind, "\r", key), paste0(e$kind, "\r", e$label))]
    plain <- e[e$kind == as, , drop = FALSE]
    ifelse(is.na(by_kind), plain$element[match(key, plain$label)], by_kind)
  }
  if (has) {
    out <- look(key)
    # The Danish act has said "dattervirksomheder" since 2016 where it said
    # "tilknyttede virksomheder", and the taxonomy and many reports still do:
    # one element. A name the dictionary does not know is asked the other way.
    old <- gsub("dattervirksomhed", "tilknyttedevirksomhed", key, fixed = TRUE)
    again <- is.na(out) & old != key
    if (any(again)) out[again] <- look(old)[again]
    out[!.pdf_type_fits(out, kind)] <- NA
  }
  headed <- .pdf_heading_elements(d, e, tx)
  if (!is.null(tx) && nrow(tx)) out <- .pdf_taxonomy_elements(d, out, kind, key, tx, "label", headed)
  if (has && any(startsWith(e$kind, "stem "))) {
    ask <- is.na(out) & nzchar(stem) & nzchar(key)
    by_stem <- look(stem, "stem ")
    by_stem[!.pdf_type_fits(by_stem, kind)] <- NA
    out[ask] <- by_stem[ask]
  }
  if (!is.null(tx) && "stem" %in% names(tx)) out <- .pdf_taxonomy_elements(d, out, kind, stem, tx, "stem", headed)
  if (has) {
    # Not the names it knows to say nothing: a carrying amount at the end of
    # the year is that of whatever asset the note is about.
    says_nothing <- paste(kind, key) %in% paste(e$kind, e$label)[is.na(e$element)]
    left <- which(is.na(out) & nzchar(key))
    left <- left[!duplicated(paste(kind[left], key[left]))]
    mended <- rep("", nrow(d))
    for (k in unique(kind[left])) {
      i <- left[kind[left] == k & !says_nothing[left]]
      own <- e[e$kind == k, c("label", "element"), drop = FALSE]
      if (!is.null(tx) && nrow(tx)) own <- rbind(own, tx[tx$kind == k & !tx$label %in% own$label, c("label", "element")])
      near <- .pdf_near_names(key[i], own$label, own$element, .pdf_all_words(d$label[i]))
      for (j in which(!is.na(near))) mended[is.na(out) & kind == k & key == key[i[j]]] <- near[j]
    }
    if (any(nzchar(mended))) {
      again <- look(mended)
      again[!nzchar(mended) | !.pdf_type_fits(again, kind)] <- NA
      out <- ifelse(is.na(out), again, out)
      if (!is.null(tx) && nrow(tx)) out <- .pdf_taxonomy_elements(d, out, kind, mended, tx, "label", headed)
    }
    if (!is.null(tx) && nrow(tx)) for (k in grep("^statement", unique(kind[left]), value = TRUE)) {
      i <- left[kind[left] == k & is.na(out[left])]
      if (!length(i)) next
      own <- rbind(e[e$kind == k, c("label", "element")], tx[tx$kind == k, c("label", "element")])
      in_it <- .pdf_part_of_names(key[i], own$label, own$element)
      for (j in which(!is.na(in_it))) out[is.na(out) & kind == k & key == key[i[j]]] <- in_it[j]
    }
  }
  out[!nzchar(key)] <- NA
  # A sum with no name in the changes in equity is the equity at that date.
  out[d$part %in% "statement" & d$statement %in% "equity" & d$role %in% "sum" & !nzchar(key)] <- "Equity"
  out <- .pdf_term(d, out, unique(c(if (!is.null(e)) e$element, if (!is.null(tx)) tx$element)))
  # Cash in the cash flow is the cash flow's own element, at the start and at
  # the end, as the filings have it.
  flows <- d$statement %in% "cash flow"
  low <- tolower(d$label)
  cash <- flows & is.na(out) & grepl("likvid|\\bcash\\b", low)
  cash[cash] <- nzchar(.pdf_balance_at(low[cash], NA, NA))
  out[cash] <- "CashAndCashEquivalents"
  out[flows & out %in% "CashAndCashEquivalents"] <- "CashAndCashEquivalentsConcerningCashflowStatement"
  out[!flows & out %in% "CashAndCashEquivalentsConcerningCashflowStatement"] <- "CashAndCashEquivalents"
  out[.pdf_tax_differences(d, out)] <- NA
  out <- .pdf_note_totals_named(d, out)
  out[.pdf_another_amount(d, out)] <- NA
  out
}

# What the heading over a line of a statement is, as an element: that of the
# total it would have. The only long term debt of a report often has no total.
.pdf_heading_elements <- function(d, e, tx) {
  out <- rep(NA_character_, nrow(d))
  has <- which(!is.na(d$under))
  if (!length(has)) return(out)
  each <- unique(data.frame(label = d$under[has], part = "statement", statement = d$statement[has], role = "sum",
                            stringsAsFactors = FALSE))
  el <- .pdf_elements(each, e, tx)
  out[has] <- el[match(paste(d$statement[has], d$under[has]), paste(each$statement, each$label))]
  out
}

# The lines the dictionary did not know, asked of the taxonomy's names in
# `column`: the names as they are ("label"), or their stems. `headed` are the
# elements of the headings over them.
.pdf_taxonomy_elements <- function(d, out, kind, key, tx, column, headed = rep(NA_character_, nrow(d))) {
  # Only in the statements: in the notes its names were wrong as often as
  # right, and no name is better than a wrong one.
  ask <- which(is.na(out) & nzchar(key) & d$part %in% "statement")
  if (!length(ask)) return(out)
  names <- tx[[column]]
  rows_of <- split(seq_len(nrow(tx)), paste(tx$kind, names, sep = "\r"))
  # The taxonomy names a total without "i alt".
  at <- paste(kind[ask], key[ask], sep = "\r")
  short <- sub("ialt$", "", at)
  at <- ifelse(at %in% names(rows_of), at, short)
  known <- at %in% names(rows_of)
  ask <- ask[known]
  if (!length(ask)) return(out)
  rows_for <- stats::setNames(rows_of[at[known]], ask)
  under <- .pdf_under(d)
  # The taxonomy tries the totals first, so that a line under one may ask it.
  ask <- ask[order(!d$role[ask] %in% "sum")]
  up <- strsplit(tx$parents, " ")
  under_of <- split(rep(seq_along(up), lengths(up)), unlist(up))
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
    rows <- rows_for[[as.character(i)]]
    # The heading is nearer the line than its total may be; but it may be one
    # the taxonomy does not have the line under.
    total <- if (is.na(under[i])) NA_character_ else out[under[i]]
    over <- unique(c(headed[i], total))
    over <- over[!is.na(over)]
    first <- function(rows) {
      for (o in over) {
        el <- pick(rows, o)
        if (!is.na(el)) return(el)
      }
      NA_character_
    }
    el <- unique(tx$element[rows])
    if (length(el) > 1L) el <- first(rows)
    # A total in the taxonomy on a line that is none in the report is the
    # part of it under the line's total: "Anden g\u00e6ld" under the short term
    # debt is the short term part.
    if (length(el) == 1L && !is.na(el) && !d$role[i] %in% "sum" && length(over)) {
      # Under it in the taxonomy, or named as it and more, as a newer element
      # may be: "Anden g\u00e6ld, herunder skyldige skatter mv. (kortfristet)".
      kids <- which(tx$kind == kind[i] & (seq_along(up) %in% under_of[[el]] |
                      (startsWith(names, key[i]) & names != key[i])))
      if (length(kids)) {
        sub_el <- first(kids)
        if (!is.na(sub_el)) el <- sub_el
      }
    }
    out[i] <- el
  }
  out
}

# The lines of a note that have the name of a line of the statements and
# another amount
#
# An element is one amount in one year, and the statement has it. The work done
# on contracts at its sales value, in the note to contract work in progress, is
# the contract work before what was invoiced on account; "Anden g\u00e6ld" in the
# note to other debt is what is left when the rest of it has a name. Over 360
# public reports (2026) 16 of the 46 lines of a balance sheet that differed
# from the filing were such lines of a note, and 15 of the 27 of an income
# statement, some of them a thousand times too large.
.pdf_another_amount <- function(d, el) {
  if (!all(c("part", "value", "unit") %in% names(d))) return(rep(FALSE, nrow(d)))
  id <- if ("id" %in% names(d)) d$id else rep(1L, nrow(d))
  yr <- if ("year" %in% names(d)) d$year else rep(NA_integer_, nrow(d))
  st <- which(d$part %in% "statement" & !is.na(el) & !is.na(d$value))
  nt <- which(d$part %in% "note" & !is.na(el) & !is.na(d$value))
  nt <- nt[paste(id[nt], el[nt]) %in% paste(id[st], el[st])]
  if (!length(nt)) return(rep(FALSE, nrow(d)))
  # The amounts of the statement: this year's for this year's, and those of any
  # year where a column does not say its own.
  by <- split(st, paste(id[st], el[st]))
  key <- paste(id[nt], el[nt])
  other <- vapply(seq_along(nt), function(k) {
    i <- nt[k]
    s <- by[[key[k]]]
    if (!is.na(yr[i]) && any(yr[s] %in% yr[i])) s <- s[yr[s] %in% yr[i]]
    room <- ifelse(d$unit[i] == 1000 | d$unit[s] == 1000, 1000, 1.01)
    !any(abs(abs(d$value[s]) - abs(d$value[i])) <= room)
  }, NA)
  seq_len(nrow(d)) %in% nt[other]
}

# The lines of a note on deferred tax that have the names of other lines
#
# The note sets the tax out by where the differences are: "Materielle
# anl\u00e6gsaktiver", "Tilgodehavender". Those are the names of lines in the
# balance sheet, and the amounts are not: a panel had fixed assets of -444,000
# and receivables of -70,000 from it. Over the panel of 360 public reports,
# the four figures taken from a note that the filings could tell were wrong
# were all from this one, and the three that were right were from others. The
# tax itself keeps its name there.
.pdf_tax_differences <- function(d, el) {
  if (!all(c("part", "explains", "heading") %in% names(d))) return(rep(FALSE, nrow(d)))
  about <- grepl("udskud(t|te)\\s+skat|deferred\\s+tax", paste(d$explains, d$heading), ignore.case = TRUE)
  d$part %in% "note" & about & !is.na(el) & !grepl("Tax", el, fixed = TRUE)
}

# The total of a note is the line it explains: the amount of that line, as
# the sum at the end of a specification, often with no name of its own. It is
# given the line's element, so that the two are one fact standing in two places.
.pdf_note_totals_named <- function(d, el) {
  need <- c("part", "role", "explains", "value", "label")
  if (!all(need %in% names(d))) return(el)
  i <- which(d$part %in% "note" & d$role %in% "sum" & !is.na(d$explains) & !grepl("; ", d$explains))
  if (!length(i)) return(el)
  id <- if ("id" %in% names(d)) d$id else rep(1L, nrow(d))
  yr <- if ("year" %in% names(d)) d$year else rep(NA_integer_, nrow(d))
  st <- which(d$part %in% "statement" & !is.na(el))
  key_st <- paste(id[st], d$label[st], yr[st], d$value[st])
  hit <- match(paste(id[i], d$explains[i], yr[i], d$value[i]), key_st)
  el[i[!is.na(hit)]] <- el[st[hit[!is.na(hit)]]]
  el
}

# A line of the income statement, or of a note to it, is a flow over the year;
# a line of the balance sheet is what stands at its end. The taxonomy says the
# same of every element (`periodtype`). An element of the other type was
# learned from an amount that stood in both places, or is the name of a class
# in a note by class: the depreciation of buildings is not the buildings.
# Over the 149 public reports of dev/pdf_facit.R this took the name off 168
# of 22,686 figures. Of the 30 the filings could tell, 14 had been named wrong,
# and 16 were the current tax named as the tax payable, which is the same
# amount only where nothing was paid on account. The cash flow has cash at the
# start and end of the year among its flows, and the proposed distribution of
# the result, read as a note to it, has the dividend that stands in the equity
# at the end: elements of those are not held to a type. FALSE where an element
# is of the other type than the kind of line `kind`.
#
# Nor is a line among the assets an element of the other side of the balance
# sheet: "Passiver i alt" is always the amount of the assets, and "Udskudt
# skat" is an asset on one side and a provision on the other.
.pdf_type_fits <- function(el, kind) {
  want <- ifelse(kind %in% c("statement income", "note income"), "duration",
                 ifelse(kind %in% c("statement assets", "statement liabilities"), "instant", NA))
  type <- .pdf_period_type(el)
  other <- kind %in% "statement assets" & .pdf_element_side(el) %in% "liabilities" |
    kind %in% "statement liabilities" & .pdf_element_side(el) %in% "assets"
  (is.na(want) | is.na(type) | type == want) & !other
}

# The side of the balance sheet an element is on, by the total it is under in
# the taxonomy; NA for one on neither or on both.
.pdf_element_side <- function(el) {
  if (is.null(.pdf_types$side)) {
    x <- as.data.frame(cvrr::cvrr_line)[c("version", "code", "elementid")]
    x <- x[!is.na(x$elementid) & startsWith(x$code, "40"), ]
    form <- paste(x$version, substr(x$code, 1, 3))
    under <- function(total) {
      top <- x$elementid == total
      startsWith(x$code, x$code[top][match(form, form[top])]) %in% TRUE
    }
    a <- unique(x$elementid[under("Assets")])
    l <- unique(x$elementid[under("LiabilitiesAndEquity")])
    .pdf_types$side <- c(stats::setNames(rep("assets", length(a)), a), stats::setNames(rep("liabilities", length(l)), l))[
      c(!a %in% l, !l %in% a)]
  }
  unname(.pdf_types$side[el])
}

.pdf_types <- new.env(parent = emptyenv())

# The type of each element, "duration" or "instant"; NA where the taxonomy
# does not know it, gives it both, or has it in the distribution of the result.
.pdf_period_type <- function(el) {
  if (is.null(.pdf_types$map)) {
    x <- cvrr::cvrr_line
    id <- sub("^.*[:_]", "", x$elementid)
    has <- !is.na(id) & !is.na(x$periodtype)
    map <- tapply(x$periodtype[has], id[has], function(p) {
      p <- unique(p)
      if (length(p) == 1L) p else NA_character_
    })
    map[names(map) %in% id[x$statement %in% "ProposedDistributionOfResults"]] <- NA
    .pdf_types$map <- stats::setNames(as.vector(map), names(map))
  }
  unname(.pdf_types$map[el])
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
  # Closer after the one before than words on the page are, on its line, and
  # going on in small letters. "for aaret" set tight is two words.
  line <- abs(diff(w$y)) < 1.5 & diff(w$x) > 0
  if (sum(line) < 20) return(w)
  gap <- (w$x[-1] - (w$x + w$width)[-n]) / pmax(w$height[-n], 1)
  tight <- min(0.2, 0.75 * stats::median(gap[line]))
  near <- which(line & gap < tight) + 1L
  # Most pages have no such words, and are left as they are.
  near <- near[grepl("^\\p{Ll}+[,.:;]?$", w$text[near], perl = TRUE)]
  near <- near[grepl("^\\p{L}+$", w$text[near - 1L], perl = TRUE)]
  if (!length(near)) return(w)
  at <- sort(unique(c(near - 1L, near)))
  low <- character(n)
  low[at] <- tolower(gsub("[^\\p{L}]", "", w$text[at], perl = TRUE))
  known <- logical(n)
  known[at] <- low[at] %in% words
  open <- logical(n)
  open[at] <- grepl("^\\p{L}+$", w$text[at], perl = TRUE)
  on <- logical(n)
  on[near] <- TRUE
  end <- rep(0L, n)
  for (len in 7:2) {
    i <- near[near - 1L <= n - len + 1L] - 1L
    ok <- rep(TRUE, length(i))
    joined <- low[i]
    all_known <- known[i]
    for (k in seq_len(len - 1L)) {
      j <- i + k
      ok <- ok & on[j] & (k == len - 1L | open[j])
      joined <- paste0(joined, low[j])
      all_known <- all_known & known[j]
    }
    hit <- which(ok & !all_known & end[i] == 0L)
    hit <- i[hit[joined[hit] %in% words]]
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
  x$stem <- .pdf_label_stem(x$label)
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
             version = as.integer(out$version), stem = out$stem, stringsAsFactors = FALSE)
}

.pdf_taxonomy <- function() {
  if (exists(".PDF_TAXONOMY", inherits = TRUE)) get(".PDF_TAXONOMY", inherits = TRUE) else NULL
}

# The total each line is under: the nearest sum it is a part of. A sum is
# what stands just above it, a sum above it counting once for all its own
# lines, so the lines of a total are found by adding up from it until the
# amount is reached. The first sum after a line is not always its total: long
# term debt of one line and no total of its own is no part of the short term
# debt below it. The amount is to be reached in every column at once: with a
# loan paid off, this year's debt is reached without the long term debt, and
# last year's is not. Where no line does that, the one that reaches it in most
# columns is taken, and where no sum of a table can be traced, as with no
# figures in its columns, the first sum after a line.
.pdf_under <- function(d) {
  out <- rep(NA_integer_, nrow(d))
  if (!all(c("file", "page", "line", "role") %in% names(d))) return(out)
  # A line of a statement refers to its own note; the note is the table only of
  # a note.
  in_note <- d$part %in% "note"
  block <- paste(d$file, d$page, d$part, d$statement, ifelse(in_note, paste(d$note, d$explains, d$heading), ""))
  first <- if ("column" %in% names(d)) d$column else rep(1L, nrow(d))
  v <- if (all(c("value", "unit") %in% names(d))) d$value / d$unit else rep(NA_real_, nrow(d))
  for (g in split(seq_len(nrow(d)), block)) {
    ln <- sort(unique(d$line[g]))
    n <- length(ln)
    cols <- unique(sort(first[g]))
    X <- matrix(NA_real_, n, max(length(cols), 1L))
    # Of two figures in one place the first counts.
    r <- rev(g[!is.na(first[g]) & !is.na(d$line[g])])
    X[cbind(match(d$line[r], ln), match(first[r], cols))] <- v[r]
    is_sum <- ln %in% d$line[g][d$role[g] %in% "sum"]
    start <- rep(NA_integer_, n)
    for (u in which(is_sum)) {
      x <- X[, !is.na(X[u, ]), drop = FALSE]
      if (!ncol(x)) next
      x[is.na(x)] <- 0
      total <- x[u, ]
      acc <- 0
      best <- 0L
      j <- u - 1L
      while (j >= 1L) {
        acc <- acc + x[j, ]
        j <- if (is_sum[j] && !is.na(start[j])) start[j] - 1L else j - 1L
        there <- abs(acc - total) <= 3
        if (!any(there)) next
        # That one line of nought comes to nought tells nothing.
        told <- sum(there & (total != 0 | acc != 0 | j + 1L < u - 1L))
        if (told > best) {
          best <- told
          start[u] <- j + 1L
        }
        if (best && all(there)) {
          start[u] <- j + 1L
          break
        }
      }
    }
    traced <- any(!is.na(start))
    up <- vapply(seq_len(n), function(i) {
      s <- which(is_sum & seq_len(n) > i)
      if (!length(s)) return(NA_integer_)
      if (!traced) return(s[1])
      s <- s[!is.na(start[s]) & start[s] <= i]
      if (length(s)) s[1] else NA_integer_
    }, 1L)
    at <- match(ln[up], d$line[g])
    out[g] <- g[at][match(d$line[g], ln)]
  }
  out
}

# Long or short term, by the totals a line is under. The dictionary knows
# "Anden g\u00e6ld" as the short term debt, as it is in most reports, and the
# same line under the long term debt is the long term part. So each line whose
# element has a twin of the other term is given the term of the first total
# above it that says one: its own section, or the section that is under. A note
# has the term of the line it explains.
.PDF_LONG <- paste0("langfrist|anl.gsaktiver|long-?term|non-?current|fixed assets|",
                    "efter (1|et|mere end et) ?.r|after (one|1) year")
.PDF_SHORT <- paste0("kortfrist|oms.tningsaktiver|short-?term|current (assets|liabilities)|",
                     "inden for (1|et) ?.r|within (one|1) year")

.pdf_term <- function(d, el, tx_elements) {
  if (!nrow(d) || !all(c("label", "part", "statement") %in% names(d))) return(el)
  # Two pairs are not spelled alike in the taxonomy: "ShorttermPayablesTo
  # ParticipatingInterest" without its s, and "ShortermDerivative...".
  same <- function(x) sub("s$", "", sub("Longterm|Shortt?erm", "", x))
  term_of <- function(x) ifelse(grepl("Longterm", x) & !grepl("Shortt?erm", x), "Longterm",
                                ifelse(grepl("Shortt?erm", x) & !grepl("Longterm", x), "Shortterm", NA))
  known <- paste(term_of(tx_elements), same(tx_elements))
  mine <- term_of(el)
  long <- tx_elements[match(paste("Longterm", same(el)), known)]
  short <- tx_elements[match(paste("Shortterm", same(el)), known)]
  # An element that says no term, as DebtToBanks, has both of the others.
  can <- which(!is.na(el) & !is.na(long) & !is.na(short) & d$statement %in% c("assets", "liabilities") &
                 !(is.na(mine) & grepl("Shortt?erm|Longterm", el)))
  if (!length(can)) return(el)
  under <- .pdf_under(d)
  low <- tolower(d$label)
  # The only long term debt has no total, and may have a heading over it.
  head <- if ("under" %in% names(d)) tolower(d$under) else rep(NA_character_, nrow(d))
  headed <- ifelse(grepl(.PDF_LONG, head), "Longterm", ifelse(grepl(.PDF_SHORT, head), "Shortterm", NA))
  side <- function(i) {
    if (!is.na(headed[i])) return(headed[i])
    for (step in 1:6) {
      i <- under[i]
      if (is.na(i)) return(NA_character_)
      if (grepl(.PDF_LONG, low[i])) return("Longterm")
      if (grepl(.PDF_SHORT, low[i])) return("Shortterm")
    }
    NA_character_
  }
  term <- rep(NA_character_, nrow(d))
  st <- can[d$part[can] == "statement"]
  term[st] <- vapply(st, side, "")
  # A line's own name may say it: "Langfristet g\u00e6ld til kreditinstitutter".
  own <- ifelse(grepl(.PDF_LONG, low), "Longterm", ifelse(grepl(.PDF_SHORT, low), "Shortterm", NA))
  term[can] <- ifelse(is.na(own[can]), term[can], own[can])
  nt <- can[d$part[can] == "note"]
  if (length(nt) && "explains" %in% names(d)) {
    id <- if ("id" %in% names(d)) d$id else rep(1L, nrow(d))
    lines <- which(d$part == "statement" & !is.na(term))
    for (i in nt) {
      if (!is.na(term[i])) next
      hit <- lines[id[lines] == id[i] & d$label[lines] %in% strsplit(as.character(d$explains[i]), "; ", fixed = TRUE)[[1]]]
      if (length(unique(term[hit])) == 1L) term[i] <- term[hit][1]
    }
  }
  swap <- can[!is.na(term[can]) & (is.na(mine[can]) | mine[can] != term[can])]
  el[swap] <- ifelse(term[swap] == "Longterm", long[swap], short[swap])
  el
}
