# The fixed asset note in a printed report
#
# Auditors set the note up in much the same way and word it in their own: cost
# at the start, what came and went, cost at the end, the same for depreciation,
# and what is left. So the place in the order says what a line is, the words
# only which of the movements it is, and the sums whether it was read right.

#' The fixed asset note of a printed report
#'
#' Reads the note on fixed assets out of a PDF and checks it: the cost rolls
#' forward, the depreciation rolls forward, and the one less the other is the
#' carrying amount. For classes the note in the XBRL file leaves out, see
#' `movements_missing` in [read_reports()], and for telling purchases from
#' sales, which [xbrl_movements()] cannot where it works a class out.
#'
#' @section How far to trust it:
#' A figure in a PDF has no name, so `reconciled` is what there is to go by. It
#' is `TRUE` for a class where all three sums hold. A digit misread, a column
#' taken for another or a line left out breaks one of them.
#'
#' The sums do not see a wrong `unit`, since they hold in thousands as well as in
#' kroner, nor a wrong `class`. The carrying amount is also in the balance sheet:
#' compare the two before the figures are used beside others.
#'
#' Danish and English reports are read, and those in both languages. The words
#' and the set-up are those of companies under the Danish Financial Statements
#' Act; banks, insurers and IFRS groups have not been tried. A report that has
#' fixed assets in its balance sheet and no note that could be read is named in
#' a warning, and so is one where a class was left out because its sums do not
#' hold. No rows and no warning means no fixed assets were seen.
#'
#' @param path PDF files, or a folder of them, such as [fetch_reports()] fills
#'   with `type = "pdf"`.
#' @inheritParams pdf_text
#' @param reconciled_only Return only classes whose sums hold? `TRUE` by
#'   default. With `FALSE` the others come too, to see what was read.
#'
#' @return A tibble in the shape of [xbrl_movements()], one row per line of the
#'   note and class: `id` and `cvr`, `period_end`, `report` (its number in the file, see
#'   [read_pdf_reports()]), `basis` (`"parent"` or `"consolidated"`, by the
#'   words over the columns, `NA` where they do not say), `category`, `class` (the taxonomy's
#'   name, `NA` where the heading was not recognised), `heading` (as printed),
#'   `layer`, `item`, `label` (as printed), `value`, with a disposal below zero,
#'   and in kroner also where the note is in thousands, `unit` (1 or 1,000),
#'   `reconciled`, `page`, `table` (which note on the page), `column` (which
#'   column of it) and `file`. The total column is left out.
#'
#' @seealso [read_pdf_tables()] for everything else in the report.
#' @examples
#' \dontrun{
#' d <- read_reports("materiale/xbrl")
#' lacks <- d$panel[!is.na(d$panel$movements_missing), ]
#' fetch_reports(lacks$cvr, 2023, "materiale/pdf", type = "pdf")
#' read_pdf_movements("materiale/pdf")
#' }
#' @keywords internal
read_pdf_movements <- function(path, reconciled_only = TRUE, cores = 1) {
  .pdf_movements_table(.pdf_read(path, "movements", cores), reconciled_only)
}

.pdf_movements_table <- function(x, reconciled_only = TRUE) {
  out <- x$movements
  if (is.null(out)) out <- .pdf_no_rows(
    basis = character(), category = character(), class = character(), heading = character(),
    layer = character(), item = character(), label = character(),
    value = numeric(), unit = numeric(), reconciled = logical(), page = integer(),
    table = integer(), column = integer())
  .pdf_unread(x$reports, out, reconciled_only)
  if (reconciled_only) out <- out[out$reconciled %in% TRUE, , drop = FALSE]
  tibble::as_tibble(out[c("id", "cvr", "period_end", "report", "basis", "category", "class", "heading",
                          "layer", "item", "label", "value", "unit", "reconciled", "page", "table", "column",
                          "file")])
}

# No rows may mean no fixed assets, or a note that was not understood. The
# balance sheet tells the two apart, and the second is said aloud. The balance
# sheet and the note may be in two documents.
.pdf_unread <- function(reports, rows, reconciled_only) {
  main <- reports[!reports$holds %in% "notes", ]
  got <- main$id %in% if (reconciled_only) rows$id[rows$reconciled] else rows$id
  owns <- main$id %in% reports$id[reports$owns %in% TRUE]
  none <- .pdf_called(main[!got & owns, ])
  if (length(none))
    cli::cli_warn(c(
      "{length(none)} report{?s} {?has/have} fixed assets in the balance sheet, but no note that could be read: {.file {none}}.",
      "i" = "They are not in the result. {.fn read_pdf_tables} has the lines as printed."))
  part <- .pdf_called(main[got & main$id %in% rows$id[!rows$reconciled], ])
  if (reconciled_only && length(part))
    cli::cli_warn(c(
      "{length(part)} report{?s} {?has/have} classes whose sums do not hold: {.file {part}}.",
      "i" = "Those classes are left out. See them with {.code reconciled_only = FALSE}."))
  invisible()
}

# A line for tangible or intangible assets with an amount for the year.
.pdf_fixed_assets <- function(pages) {
  for (p in pages) {
    l <- .pdf_lines(p)
    if (is.null(l) || !any(l$figure)) next
    l <- list(text = l$text, figure = l$figure, line = match(l$line, unique(l$line)))
    words <- .pdf_paste_lines(l$text, l$line, max(l$line), !l$figure)
    named <- which(.says(
      "^\\W*(\\d+\\.? )?((im)?materielle anl.gsaktiver|(in)?tangible (fixed )?assets|property, plant and equipment)\\b",
      tolower(words)))
    for (k in named) {
      v <- .pdf_number(l$text[l$line == k & l$figure])
      v[is.na(v)] <- 0
      n <- length(v)
      # One small figure alone is the number of a note.
      if (!n || (n == 1 && abs(v) < 1000)) next
      if (v[max(1, n - 1)] != 0) return(TRUE)
    }
  }
  FALSE
}

# What the class is called in print, by the taxonomy's name. The first that
# fits is it, so the particular stand before the general.
.PDF_CLASSES <- c(
  total = "^\\W*i ?alt\\b|^\\W*total\\b",
  RightofuseAssets = "right-of-use|brugsret",
  DevelopmentProjectsInProgressAndPrepaymentsForIntangibleAssets =
    "(udvikling|immater).*(\\bunder (ud|op|kon|arb)|igangv|forudbe)|under udvikling|igangv.rende udvik|(development|intangible).*(progress|construction)",
  PropertyPlantAndEquipmentInProgressAndPrepaymentsForPropertyPlantAndEquipment =
    "under udf|under opf|igangv.rende|forudbe|under construction|in progress|prepayment",
  CompletedDevelopmentProjects = "udvikling|development",
  Goodwill = "goodwill",
  LeaseholdImprovements = "indretning|lejede lokaler|leasehold",
  InvestmentProperty = "investeringsejendom|investment propert",
  Ships = "skib|trawl|fart.j|kutter|b.de\\b|\\bships?\\b|vessel",
  Planes = "fly\\b|heli[kc]opter|aircraft",
  FixturesFittingsToolsAndEquipment = "inventar|drifts ?-?materiel|driftsm|andre an|biler|k.ret.j|edb|fixtures|fittings|tools|vehicles|other plant|operating equipment",
  PlantAndMachinery = "produktion|maskin|tekniske anl|machinery",
  LandAndBuildings = "\\bgrund|bygning|ejendom|\\bland\\b|building|\\bpropert(y|ies)\\b(?!, plant)",
  AcquiredIntangibleAssets = "licens|rettighed|software|koncession|patent|immater|licen[cs]e|\\brights|trademark|intangible")

.PDF_INTANGIBLE <- c("DevelopmentProjectsInProgressAndPrepaymentsForIntangibleAssets",
                     "CompletedDevelopmentProjects",
                     "Goodwill", "AcquiredIntangibleAssets")
.PDF_FIXED <- c(setdiff(names(.PDF_CLASSES), "total"), "PropertyPlantAndEquipment", "IntangibleAssets")

# Some fonts leave a gap after a t: "kost pris", "drift smat eriel". A pattern
# is looked for in the words as they are and with such gaps closed.
.says <- function(pattern, text) {
  hit <- grepl(pattern, text, perl = TRUE)
  k <- which(!hit)
  k <- k[grepl("t [[:lower:]]", text[k], perl = TRUE)]
  if (length(k))
    hit[k] <- grepl(pattern, gsub("t (?=[[:lower:]])", "t", text[k], perl = TRUE), perl = TRUE)
  hit
}

.pdf_class <- function(text) {
  t <- tolower(gsub("\\bt?\\.? ?kr\\.?|\\bt\\.? ?dkk\\b|\\bdkk\\b|\\btkr\\b", " ", text, ignore.case = TRUE))
  t <- gsub("- +", "", t)
  hit <- which(vapply(.PDF_CLASSES, .says, NA, text = trimws(t)))
  if (length(hit)) names(.PDF_CLASSES)[hit[1]] else NA_character_
}

.PDF_WORDS <- list(
  cost = "^(samlet )?(kostpris|anskaffelse|kostv.rdi)|^saldo primo|berettiget saldo|^(acquisition )?cost\\b(?! of)",
  revaluation = "opskrivning|v.rdiregulering|reguler\\w*( \\w+)? dagsv.rdi|revaluation|value adjustment",
  carrying = "(regnskabsm.ssig|bogf.rt) ?v.rdi|carrying (amount|value)|book value",
  depreciation = "afskriv|nedskriv|depreciation|amorti[sz]ation|impairment",
  opening = "primo|\\b0?1[. ]+(jan|feb|mar|apr|maj|jun|jul|aug|sep|okt|nov|dec|may|oct)|\\b0?1[-./]\\d{1,2}\\b|begyndelse|beginning|(january|april|july|october) 1\\b",
  closing = "ultimo|\\b(28|29|30|31)[. ]+(jan|feb|mar|apr|maj|jun|jul|aug|sep|okt|nov|dec|may|oct)|\\b(28|29|30|31)[-./]\\d{1,2}\\b|slutning|\\bend of|(december|march|june|september) 3[01]\\b")

# The notes of one report.
.pdf_notes <- function(pages, whole = .pdf_in_thousands(pages)) {
  out <- NULL
  for (p in seq_along(pages)) {
    w <- .pdf_lines(pages[[p]])
    if (is.null(w) || !.says("kostpris|anskaffelse|saldo|\\bcost\\b|tilgang|afskrivning|additions|depreciation",
                             .pdf_page_words(pages[[p]]))) next
    L <- .pdf_note_lines(w)
    if (is.null(L)) next
    # The depreciation for tax has the lines of a note, and is none (see .pdf_tax).
    tax <- .pdf_rows(pages[[p]], p)
    tax <- if (is.null(tax)) integer() else tax$line[.pdf_tax_inside(tax)]
    blocks <- .pdf_blocks(L)
    over <- NULL
    for (b in seq_along(blocks)) {
      i <- blocks[[b]]
      if (any(L$line[i] %in% tax)) next
      r <- .pdf_block_read(i, L, w, whole, over)
      if (is.null(r)) next
      over <- r$over
      if (!is.null(r$rows)) out <- rbind(out, cbind(r$rows, page = p, table = b))
    }
  }
  if (is.null(out)) return(NULL)
  # A note that runs over the page is printed once, but some reports repeat
  # the parent's note in the group's. The first stands.
  id <- paste(out$basis, out$category, out$heading, out$class, out$layer, out$item, out$value)
  out[!duplicated(id), , drop = FALSE]
}

# The page as lines: label, figures, and what kind of line it is. The label
# takes with it lines of words above that did not end. NULL where no line is a
# carrying amount, a cost, or one at the start of the year, for then there is no
# note on fixed assets.
.pdf_note_lines <- function(w) {
  lines <- unique(w$line)
  n <- length(lines)
  at <- match(w$line, lines)
  words <- .pdf_paste_lines(w$text, at, n, .pdf_before(w, at, n))
  low <- tolower(words)
  has <- logical(n)
  has[at[w$figure]] <- TRUE
  full <- words
  full[has] <- trimws(words[has])
  danish <- "kostpris|anskaffelse|af- og ned|ned- og af|regnskabsm|bogf.rt|tilbagef|opskriv"
  english <- "^cost\\b|impairment|depreciation|^reversal|^carrying"
  # In a report in two languages the line under the figures is the translation
  # of the one with them, not the beginning of the next.
  figured <- low[has]
  starts <- if (sum(grepl(danish, figured)) >= sum(grepl(english, figured))) danish else english
  begins <- !has & grepl(starts, low)
  hold <- ""
  for (j in seq_along(words)) {
    if (has[j]) {
      if (nzchar(hold)) full[j] <- trimws(paste(hold, words[j]))
      hold <- ""
    } else if (begins[j] || nzchar(hold)) {
      hold <- trimws(paste(hold, words[j]))
      if (nchar(hold) > 120) hold <- ""
    }
  }
  k <- which(has)
  t <- tolower(full[k])
  is <- function(what) .says(.PDF_WORDS[[what]], t)
  carrying <- is("carrying")
  cost <- is("cost")
  starts <- is("opening")
  if (!any(carrying | cost | starts)) return(NULL)
  layer <- rep(NA_character_, n)
  layer[k] <- ifelse(cost, "cost", ifelse(carrying, "carrying",
              ifelse(is("depreciation"), "depreciation", ifelse(is("revaluation"), "revaluation", ""))))
  ends <- is("closing")
  # A year ends with the last of a month. "Kostpris 29. oktober 2019", over a
  # line of 31 December 2020, is the day the company began.
  on <- .pdf_label_day(t)
  odd <- (ends & on$day < c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)[on$month] & !grepl("ultimo|slutning", t)) %in% TRUE
  founded <- odd & layer[k] %in% layer[k][ends & !odd]
  opening <- closing <- logical(n)
  opening[k] <- starts | founded
  closing[k] <- ends & !founded
  data.frame(line = lines, label = full, words = words, has = has, layer = layer,
             opening = opening, closing = closing)
}

# Not "DKK TDKK", which is this year in kroner and last year in thousands.
# The words of thousands, over a column or a statement: "t.kr.", "TDKK", "USD'000".
# "DKK 1.000 DKK" is the same as "DKK TDKK": kroner, and beside it thousands.
.PDF_THOUSANDS <- paste0("(?<!dkk )(?<!kr )(?<!kr\\. )(\\bt\\.? ?(kr|dkk|usd|eur|nok|sek|gbp|chf|isk)|1\\.?000 ?(kr|dkk|usd|eur|nok|sek|gbp)|",
                        "(kr|dkk|usd|eur|nok|sek|gbp)\\.? ?1\\.?000(?! ?(kr|dkk|usd|eur|nok|sek|gbp)\\b))|",
                        "hele tusind|(dkk|usd|eur|nok|sek|gbp) ?['\u2019]000|",
                        "(dkk|usd|eur|nok|sek|gbp) thousands?|in thousands")

# A report in thousands says so over its statements, and not always over each
# note. What counts is a short line with the unit in it, as over a column; a
# sentence may well give an amount in thousands in a report that is in kroner,
# and so may the table of key figures.
.pdf_in_thousands <- function(pages) {
  all <- vapply(pages, .pdf_page_words, "")
  statement <- .says("aktiver i ?alt|passiver i ?alt|^.{0,200}resultatopg.relse|total assets|^.{0,200}income statement", all) &
    !.says("hoved- og n.gletal|hovedtal|financial highlights|key figures", all)
  lines <- unlist(lapply(pages[statement], function(p) {
    l <- .pdf_lines(p)
    if (is.null(l)) return(NULL)
    # Over columns there are no figures but the years and the thousand itself:
    # "0 - 2.000 t.kr." in the accounting policies is a limit, not a unit.
    at <- match(l$line, unique(l$line))
    other <- grepl("[0-9]", l$text) & !grepl("^(20[0-9]{2}(/[0-9]{2,4})?|\x27?1\\.?000|\x27000)$", l$text)
    keep <- tabulate(at) <= 8
    keep[at[other]] <- FALSE
    tolower(vapply(split(l$text[keep[at]], at[keep[at]]), paste, "", collapse = " "))
  }))
  big <- grepl(.PDF_THOUSANDS, lines, perl = TRUE)
  plain <- !big & grepl("\\b(kr|dkk|usd|eur|nok|sek|gbp)\\b", lines)
  any(big) && sum(big) > sum(plain)
}

# The amounts the words of a document give in thousands: "4.102 t.kr.".
.pdf_told_thousands <- function(pages) {
  txt <- paste(vapply(pages, .pdf_page_words, ""), collapse = " ")
  if (!grepl("t\\.? ?kr|tdkk|t\\. ?dkk|tusinde kr", txt, perl = TRUE)) return(numeric())
  m <- regmatches(txt, gregexpr(paste0("(?<![0-9.,])-?[0-9]{1,3}(\\.[0-9]{3})*(?= ?(t\\.? ?kr|tkr|tdkk|t\\. ?dkk|",
                                       "tusinde kr))"), txt, perl = TRUE))[[1]]
  unique(abs(as.numeric(gsub(".", "", m, fixed = TRUE))))
}

# Where each note begins and ends, as rows of L, and of which kind it is, in
# attribute "kind". Three are met with. Most go from a line of cost to the
# carrying amount ("whole"). Some leave that out, as where there is none left,
# and in internal accounts, and end with the cost or the depreciation ("open");
# the line with figures after that, in attribute "after", may be the carrying
# amount by another name: "Grunde og bygninger i alt". And some only follow the
# carrying amount from the start of the year to its end: "Saldo primo", what was
# bought and written off, "Saldo ultimo" ("saldo").
.pdf_blocks <- function(L) {
  out <- list()
  n <- nrow(L)
  figured <- which(L$has)
  cost <- which(L$layer %in% "cost")
  from <- 1L
  back <- function(s) {
    # An asset bought in the year has no opening line: the note begins with the
    # purchase.
    if (!L$opening[s] || L$closing[s])
      while (s > from && L$has[s - 1L] && grepl("tilgang|afgang|overf|addition|disposal|transfer", tolower(L$label[s - 1L])))
        s <- s - 1L
    s
  }
  for (e in c(which(L$layer %in% "carrying"), n + 1L)) {
    here <- cost[cost >= from & cost < e]
    if (length(here)) {
      # A cost that begins once more, or ends once more, after one that has come
      # to its end, is that of the next note.
      starts <- back(here[1])
      for (a in here[-1L]) {
        since <- utils::tail(starts, 1):(a - 1L)
        ended <- L$layer[since] %in% "cost" & L$closing[since]
        if (!any(ended)) next
        if (L$opening[a] && !L$closing[a]) starts <- c(starts, a)
        else if (L$closing[a] && !any(L$layer[since] %in% "depreciation")) starts <- c(starts, max(back(a), max(since[ended]) + 1L))
      }
      for (j in seq_along(starts)) {
        s <- starts[j]
        if (j == length(starts) && e <= n) {
          out[[length(out) + 1L]] <- structure(s:e, kind = "whole")
          next
        }
        to <- if (j < length(starts)) starts[j + 1L] - 1L else n
        at <- s:to
        at <- at[L$has[at]]
        dep <- at[L$layer[at] %in% "depreciation"]
        ends <- at[L$layer[at] %in% c("cost", "depreciation", "revaluation") & L$closing[at]]
        if (any(L$layer[ends] == "cost") && (!length(dep) || any(L$layer[ends] == "depreciation"))) {
          after <- figured[figured > max(ends)][1]
          out[[length(out) + 1L]] <- structure(s:max(ends), kind = "open", after = after)
        }
      }
    }
    from <- e + 1L
  }
  free <- !seq_len(n) %in% unlist(out) & !L$layer %in% "cost"
  shut <- which(free & L$closing)
  for (o in which(free & L$opening & !L$closing)) {
    e <- shut[shut > o][1]
    if (is.na(e)) next
    between <- figured[figured > o & figured < e]
    if (length(between) && length(between) <= 12 && all(free[between]) && !any(L$opening[between]))
      out[[length(out) + 1L]] <- structure(o:e, kind = "saldo")
  }
  out[order(vapply(out, `[`, 1L, 1L))]
}

# One of them read. The line after a note with no carrying amount is that where
# the sums say so.
.pdf_block_read <- function(i, L, w, in_thousands = FALSE, over = NULL) {
  kind <- attr(i, "kind")
  after <- attr(i, "after")
  if (kind == "open" && !is.na(after)) {
    M <- L
    M$layer[after] <- "carrying"
    r <- .pdf_block(M[c(i, after), , drop = FALSE], M, w, in_thousands, over)
    if (any(r$rows$reconciled)) return(r)
  }
  .pdf_block(L[i, , drop = FALSE], L, w, in_thousands, over, kind)
}

# A note as rows, and what stands over its columns, for the notes below it on
# the page. `over` is that of the note above, `kind` as in .pdf_blocks().
.pdf_block <- function(B, L, w, in_thousands = FALSE, over = NULL, kind = "whole") {
  B <- B[B$has, , drop = FALSE]
  # A sentence about cost with an amount in it is not a line of a note.
  if (nrow(B) < 2 || any(nchar(B$label) > 130)) return(NULL)
  cells <- w[w$line %in% B$line & w$figure, , drop = FALSE]
  col <- .pdf_columns(cells$right)
  # A real column has a figure on most lines; a key in the margin does not.
  n <- tabulate(col$column)
  keep <- which(n >= max(2, 0.5 * max(n)))
  V <- matrix(NA_real_, nrow(B), length(keep))
  for (k in seq_along(keep)) {
    i <- col$column == keep[k]
    j <- match(cells$line[i], B$line)
    v <- .pdf_number(cells$text[i])
    V[j, k] <- ifelse(is.na(v), 0, v)
  }
  V[is.na(V)] <- 0

  role <- if (kind == "saldo") .pdf_saldo_roles(B) else .pdf_roles(B)

  # The words above the columns, down from the heading of the note.
  prev <- L$line[L$has & L$line < B$line[1]]
  top <- max(c(B$line[1] - 12, prev), -Inf)
  head <- w[w$line < B$line[1] & w$line > top, , drop = FALSE]
  # A sentence over the note is not a heading: many words and no gap in them.
  prose <- vapply(split(head, head$line), function(z)
    nrow(z) >= 8 && max(z$x[-1] - z$right[-nrow(z)]) < 7, NA)
  head <- head[!head$line %in% as.integer(names(prose)[prose]), , drop = FALSE]
  # What stands well clear above the rest is the top of the page: its menu, or
  # the name of the auditor.
  y <- tapply(head$y, head$line, min)
  far <- which(diff(y) > 40)
  if (length(far)) head <- head[head$line > as.integer(names(y)[max(far)]), , drop = FALSE]
  header <- .pdf_heading_words(.pdf_headers(head, col$at)[keep])
  title <- vapply(split(head$text, head$line), paste, "", collapse = " ")
  names(title) <- NULL
  above <- paste(title, collapse = " ")
  over <- .pdf_note_over(head, col$at[keep], over)
  # The unit stands over the columns, or at the top of the page.
  near <- paste(c(above, utils::head(L$label[L$line < B$line[1] & !L$has & nchar(L$label) < 60], 4)),
                collapse = " ")

  solved <- lapply(seq_len(ncol(V)), function(k) (if (kind == "saldo") .pdf_saldo_solve else .pdf_solve)(V[, k], role))
  # The columns may be this year and last: what one ends with the other began
  # with. Then the class is in the heading, and the first column is the year's.
  first <- function(k, layer, item) {
    z <- V[role$layer == layer & role$item == item, k]
    if (length(z)) z[1] else NA_real_
  }
  main <- if (kind == "saldo") "carrying" else "cost"
  goes_on <- function(k) isTRUE(first(k, main, "opening") == first(k + 1L, main, "closing")) &&
    isTRUE(abs(first(k, "depreciation", "opening")) == abs(first(k + 1L, "depreciation", "closing")) ||
             !any(role$layer == "depreciation")) && is.na(.pdf_class(header[k + 1L]))
  # A restated year breaks that, and then the headings tell: none over the
  # columns names a class, and the one over the note does.
  n <- length(keep)
  named <- vapply(header, .pdf_class, "")
  bare <- all(is.na(named))
  whose <- over$basis
  apart <- !anyNA(whose) && length(unique(whose)) > 1
  use <- seq_len(n)
  if (!anyNA(over$year) && length(unique(over$year)) > 1) {
    # The years stand over the columns: only this year's are taken. Where each
    # year of each company is there once, there is one class, and a word of it
    # over a column is the end of the title.
    use <- which(over$year == max(over$year))
    if (!anyDuplicated(paste(over$year, whose))) bare <- TRUE
    if (!bare) {
      # A class over a pair of years stands over either of them.
      pair <- cumsum(c(TRUE, over$year[-1] == over$year[1]))
      header <- vapply(split(header, pair), function(z) paste(z[!is.na(z)], collapse = " "), "")[pair]
      header[!nzchar(header)] <- NA_character_
    }
  } else if (n == 2 && !apart && (bare && !is.na(.pdf_class(above)) || goes_on(1L))) {
    use <- 1L
  } else if (n == 4 && bare && any(V[, c(1, 3)] != 0) && goes_on(1L) && goes_on(3L)) {
    # Group and parent beside each other, this year and last of each.
    use <- c(1L, 3L)
  }
  # One class, in a column for each year or for group and parent: it is in the
  # heading of the note.
  one <- length(use) == 1 && (n > 1 || is.na(named[use])) || bare && apart && !anyDuplicated(whose[use])
  whole <- .pdf_note_title(title)
  big <- function(t) grepl(.PDF_THOUSANDS, tolower(t), perl = TRUE)
  thousand <- big(above) ||
    (!grepl("\\b(kr|dkk)\\b", tolower(above)) && (big(near) || in_thousands) &&
       max(abs(V)) < 1e7)

  out <- lapply(use, function(k) {
    heading <- if (one) whole else header[k]
    class <- .pdf_class(heading)
    # "Grunde og bygninger i alt" is what is left, and says of what.
    if (is.na(class) && one && kind == "whole") {
      left <- B$label[role$layer == "carrying"][1]
      class <- .pdf_class(left)
      if (!is.na(class) && is.na(heading)) heading <- left
    }
    # A heading of the whole note is not a class of it.
    if (identical(class, "total") && length(use) > 1) return(NULL)
    # Nothing of it this year: the column of last year has the figures.
    if (!any(V[, k] != 0)) return(NULL)
    # Shares and deposits have a note of the same shape, and are not here: not
    # "Kapitalandel i Ejendomsselskabet ..." either.
    if (grepl(.PDF_NOT_FIXED, tolower(if (is.na(class)) paste(heading, above) else heading))) return(NULL)
    if (length(use) > 1 && !one && k == length(use) && .is_total(V, k)) return(NULL)
    s <- solved[[k]]
    unit <- if (thousand) 1000 else 1
    intangible <- class %in% .PDF_INTANGIBLE || (is.na(class) && grepl("immater|intangible", tolower(near)))
    # With no line for the carrying amount it is what is left of the cost.
    left <- if (kind == "open") data.frame(layer = "carrying", item = "closing")
    data.frame(basis = whose[k], category = if (intangible) "intangible" else "tangible", class = class,
               heading = heading, layer = c(role$layer, left$layer), item = c(role$item, left$item),
               label = c(B$label, if (kind == "open") NA), value = c(s$value, if (kind == "open") s$left) * unit,
               unit = unit, reconciled = s$ok, column = k)
  })
  list(rows = do.call(rbind, out), over = over)
}

# The year of each column and whose it is, by the words over them: "Koncern"
# over two years and "Moderselskab" over two more. They stand at the top of the
# page, and a note further down has them too, where its columns end at the same
# places.
.pdf_note_over <- function(head, at, above = NULL) {
  n <- length(at)
  out <- list(at = at, year = rep(NA_integer_, n), basis = rep(NA_character_, n))
  if (nrow(head)) {
    out$year <- .pdf_year(.pdf_column_names(head, at))
    who <- which(grepl("^\\W*(koncern(en)?|moder(selskab(et)?|virksomhed(en)?)?|group|parent|consolidated)\\W*$", tolower(head$text)))
    # In a sentence it is a word among others.
    many <- table(head$line[grepl("[[:alpha:]]{2}", head$text)])
    who <- who[many[as.character(head$line[who])] <= 6]
    if (length(who)) {
      who <- who[order(head$x[who])]
      basis <- ifelse(grepl("^\\W*(moder|parent)", tolower(head$text[who])), "parent", "consolidated")
      out$basis <- if (length(unique(basis)) == 1) rep(basis[1], n) else
        basis[pmax(1L, findInterval(at, head$x[who]))]
    }
  }
  if (!is.null(above) && length(above$at) == n && all(abs(above$at - at) < 6)) {
    if (all(is.na(out$year))) out$year <- above$year
    if (all(is.na(out$basis))) out$basis <- above$basis
  }
  out
}

.PDF_NOT_FIXED <- paste0("finansiel|kapitalandel|deposit|v.rdipapir|tilgodehav|(associerede|tilknyttede) virksomhed|",
                         "investments? in|subsidiar|associate|receivable|securities")

# What a note is called, by the lines of words over it: not the unit, the
# years, or whose the columns are.
.PDF_NOT_HEADING <- paste0(
  "\\b(t\\.? ?kr\\b\\.?|t\\.? ?dkk\\b|tkr\\b\\.?|kr\\b\\.?|dkk\\b|1\\.000\\b|20[0-9]{2}(/[0-9]{2,4})?\\b|",
  "[0-9]{1,2}[./-][0-9]{1,2}\\b[./-]?( ?20[0-9]{2}\\b)?|koncern(en)?\\b|moder(selskab(et)?|virksomhed(en)?)?\\b|",
  "group\\b|parent\\b|noter?\\b|notes?\\b|forts(at|\\.)?\\b)")

.pdf_heading_words <- function(x) {
  x <- gsub(.PDF_NOT_HEADING, " ", x, perl = TRUE, ignore.case = TRUE)
  x <- gsub("(^|\\s)[^[:alnum:]\\s]+(?=\\s|$)", " ", x, perl = TRUE)
  x <- trimws(gsub("\\s+", " ", x))
  ifelse(grepl("[[:alpha:]]", x), x, NA_character_)
}

.pdf_note_title <- function(title) {
  t <- .pdf_heading_words(title)
  t <- gsub("^\\W*\\d+\\W+", "", paste(t[!is.na(t)], collapse = " "))
  if (nzchar(t)) t else NA_character_
}

# Which of the notes with fewer sums are of fixed assets
#
# A note with no carrying amount of its own has it worked out here, and one that
# follows the carrying amount through the year has but one sum. Other tables are
# made the same way: provisions, loans, the pools of the depreciation for tax.
# The balance sheet says which is which. What such a note ends with is a line of
# the fixed assets, column by column or all together, and what it began with is
# that line the year before. Where it is not, the note is left out.
.pdf_movements_judge <- function(m, accounts, basis) {
  if (is.null(m) || !nrow(m)) return(m)
  tab <- paste(m$id, m$file, m$page, m$table)
  worked <- m$layer == "carrying" & (m$item == "closing" & is.na(m$label) | m$item == "opening")
  if (!any(worked)) return(m)
  own <- accounts$part == "statement" & accounts$statement == "assets" & !is.na(accounts$value) &
    (is.na(accounts$element) | accounts$element %in% .PDF_FIXED)
  drop <- logical(nrow(m))
  for (t in unique(tab[worked])) {
    i <- which(tab == t)
    a <- accounts[own & accounts$id %in% m$id[i[1]], , drop = FALSE]
    now <- .pdf_this_year(a)
    before <- a[a$year %in% (now$year[1] - 1L), , drop = FALSE]
    # Its columns one by one, or the sum of them; in thousands perhaps, where
    # the note does not say so.
    holds <- function(item, lines) {
      k <- i[m$layer[i] == "carrying" & m$item[i] == item]
      v <- abs(m$value[k])
      u <- m$unit[k[1]]
      among <- function(x) vapply(x, function(z) any(abs(abs(lines$value) - z) <= pmax(1.01, .501 * ifelse(pmax(lines$unit, u) > 1, pmax(lines$unit, u), 0))) ||
                                    u == 1 && any(abs(abs(lines$value) - 1000 * z) <= 501), NA)
      real <- v >= 20 * u
      if (!any(real)) return(NA)
      by <- m$basis[k]
      all(among(v[real])) || all(among(tapply(v, ifelse(is.na(by), "", by), sum)))
    }
    fits <- holds("closing", now)
    if (any(m$item[i] == "opening" & m$layer[i] == "carrying")) {
      if (nrow(before)) {
        then <- holds("opening", before)
        fits <- if (is.na(fits)) then else fits && !isFALSE(then)
      }
    } else if (is.na(fits)) {
      # All of it written off: the cost and the depreciation end with the same
      # amount, and that is a third sum.
      fits <- all(m$value[i][m$layer[i] == "carrying"] == 0) && !anyNA(m$class[i]) &&
        any(m$layer[i] == "depreciation") && any(m$value[i] != 0)
    }
    drop[i] <- !isTRUE(fits)
  }
  m[!drop, , drop = FALSE]
}

# What the words over the columns do not tell, told by the balance sheet
#
# A heading may be set on end, or parted so that it cannot be put together
# again: "ret rl leje to nd" is all there is of one. But the carrying amount of
# a class is a line of the balance sheet, and that line has a name. So has
# whose balance sheet it is: a note that does not say if it is the group's or
# the parent's is that of the one with its amounts in it. `basis` is whose each
# row of `accounts` is.
.pdf_movements_name <- function(m, accounts, basis) {
  if (!nrow(m)) return(m)
  st <- which(accounts$part == "statement" & accounts$statement == "assets" & !accounts$role %in% "sum" &
                !is.na(accounts$value) & accounts$id %in% m$id)
  st_of <- split(st, accounts$id[st])
  carry <- which(m$layer == "carrying" & m$item == "closing" & (is.na(m$class) | is.na(m$basis)))
  col <- paste(m$id, m$file, m$page, m$table, m$column)
  rows <- split(seq_along(col), col)
  for (i in carry[!duplicated(col[carry])]) {
    v <- abs(m$value[i])
    s <- st_of[[as.character(m$id[i])]]
    # A few thousand are the few thousand of many lines.
    if (!length(s) || v < 20 * m$unit[i]) next
    a <- .pdf_this_year(cbind(accounts[s, c("year", "column", "value", "unit", "label", "element")], basis = basis[s]))
    if (!is.na(m$basis[i]) && m$basis[i] %in% a$basis) a <- a[a$basis == m$basis[i], , drop = FALSE]
    a <- a[abs(abs(a$value) - v) <= pmax(1.01, .501 * ifelse(pmax(a$unit, m$unit[i]) > 1, pmax(a$unit, m$unit[i]), 0)), , drop = FALSE]
    if (!nrow(a)) next
    k <- rows[[col[i]]]
    if (is.na(m$basis[i]) && length(unique(a$basis)) == 1) m$basis[k] <- a$basis[1]
    if (is.na(m$class[i]) && length(unique(.pdf_label_key(a$label))) == 1) {
      m$class[k] <- a$element[1]
      m$heading[k] <- a$label[1]
      if (a$element[1] %in% .PDF_INTANGIBLE) m$category[k] <- "intangible"
    }
  }
  # The columns of a table are of one company, where they do not say otherwise;
  # and where there is no group, all is the parent's.
  tab <- paste(m$id, m$file, m$page, m$table)
  one <- tapply(m$basis, tab, function(b) { b <- unique(b[!is.na(b)]); if (length(b) == 1) b else NA_character_ })
  m$basis <- ifelse(is.na(m$basis), as.vector(one[tab]), m$basis)
  m$basis[is.na(m$basis) | !m$id %in% accounts$id[basis == "consolidated"] & m$basis %in% "consolidated" &
            !m$id %in% m$id[m$basis %in% "parent"]] <- "parent"
  m
}

# The last column is the sum of the others on every line.
.is_total <- function(V, k) {
  s <- rowSums(abs(V[, -k, drop = FALSE]))
  any(s > 0) && sum(rowSums(V[, -k, drop = FALSE] != 0) > 1) > 0 &&
    all(abs(rowSums(V[, -k, drop = FALSE]) - V[, k]) <= ncol(V))
}

# Which line is which: within cost and within depreciation the first is where
# the year began, the last where it ended, and the rest is what happened.
.pdf_roles <- function(B) {
  t <- tolower(B$label)
  t <- ifelse(.says("t (?=[[:lower:]])", t), paste(t, gsub("t (?=[[:lower:]])", "t", t, perl = TRUE)), t)
  n <- nrow(B)
  layer <- B$layer
  base <- which(layer == "cost")
  carry <- which(layer == "carrying")[1]
  if (is.na(carry)) carry <- n + 1L
  # "Kostpris ultimo" once more, after the depreciation has begun, is the end of
  # that by a slip of the pen; the sums tell if it is not.
  slip <- base[B$closing[base] & !B$opening[base]]
  slip <- slip[-1L][vapply(slip[-1L], function(j) any(layer[slip[1]:j] == "depreciation"), NA)]
  layer[slip] <- "depreciation"
  base <- setdiff(base, slip)
  last_cost <- max(base[!B$opening[base] | B$closing[base]], base[1])
  # With no line for the cost at the end, the cost runs from its start to
  # where the depreciation or the carrying amount begins.
  if (last_cost == base[1] && B$opening[base[1]]) {
    nxt <- which(seq_len(n) > base[1] & layer %in% c("depreciation", "revaluation", "carrying"))[1]
    if (!is.na(nxt)) last_cost <- nxt - 1L
  }
  after <- seq_len(n) > last_cost & seq_len(n) < carry
  layer[seq_len(last_cost)] <- "cost"

  # Revaluations stand between cost and depreciation, and have their own sum.
  dep <- which(after & layer == "depreciation")
  rev <- which(after & layer == "revaluation" & seq_len(n) < min(c(dep, carry)))
  if (length(rev)) layer[rev[1]:(min(c(dep, carry)) - 1L)] <- "revaluation"
  layer[after & seq_len(n) >= min(c(dep, carry))] <- "depreciation"
  if (any(layer == "")) layer[layer == ""] <- "depreciation"

  item <- character(n)
  for (la in c("cost", "revaluation", "depreciation")) {
    i <- which(layer == la)
    if (!length(i)) next
    # The closing line is the last; the opening one says so, or is followed by
    # more and is not itself a movement.
    moves <- grepl("tilgang|afgang|.rets|overf|tilbagef|afh.nd|reguler|kurs|for the year|addition|disposal|transfer|revers|adjust|exchange", t[i])
    # "Regulering dagsv\u00e6rdi 1. januar" is what the write-ups had come to.
    if (la == "revaluation" && B$opening[i[1]] && !B$closing[i[1]] && !grepl(".rets", t[i[1]])) moves[1] <- FALSE
    item[i] <- "move"
    end <- utils::tail(i[!moves | B$closing[i]], 1)
    if (!length(end)) end <- utils::tail(i, 1)
    # A layer that starts and then only moves has no end of its own in print:
    # it is worked out, and what is left at the end tells if it was read right.
    if (length(i) > 1 && end == i[1] && B$opening[i[1]] && !B$closing[i[1]]) {
      item[i[1]] <- "opening"
      next
    }
    item[end] <- "closing"
    if (i[1] != end && !moves[1] && (B$opening[i[1]] || !B$closing[i[1]]))
      item[i[1]] <- "opening"
    if (any(i > end)) item[i[i > end]] <- "move"
  }
  mv <- item == "move"
  item[mv] <- ifelse(grepl("overf|transfer|reclass", t[mv]), "transfers",
              ifelse(layer[mv] == "cost" & grepl("afgang|afh.nd|udg.et|salg|disposal|sold|sales?\\b", t[mv]), "disposals",
              ifelse(layer[mv] == "cost" & grepl("tilgang|k.b|forbedring|addition|purchase|acqui", t[mv]), "additions",
              ifelse(layer[mv] == "depreciation" & grepl("tilbagef|afh.nd|afgang|solgte|udg.et|revers|disposal|sold", t[mv]), "reversals",
              ifelse(layer[mv] == "depreciation" & grepl("afskriv|nedskriv|depreciation|amorti|impairment", t[mv]), "charge",
              ifelse(layer[mv] == "revaluation" & grepl("tilbagef|afgang|afh.nd|solgte|revers|disposal|sold", t[mv]), "reversals",
              ifelse(layer[mv] == "revaluation" & grepl("reguler|opskriv|revaluation|adjust", t[mv]), "revaluations",
                     "adjustments")))))))
  item[layer == "carrying"] <- "closing"
  data.frame(layer = layer, item = item)
}

# The three sums of one column, and the signs they need: some print
# depreciation below zero, some a disposal above it.
.pdf_solve <- function(v, role) {
  # Amounts in thousands are rounded one by one.
  room <- if (max(abs(v)) >= 1e5) 3 else 2
  value <- v
  end <- c(cost = 0, revaluation = 0, depreciation = 0)
  ok <- TRUE
  for (la in names(end)) {
    i <- which(role$layer == la)
    if (!length(i)) next
    if (la == "depreciation") {
      ends <- i[role$item[i] %in% c("opening", "closing")]
      if (all(v[ends] <= 0)) value[i] <- -v[i]
    }
    z <- value[i]
    it <- role$item[i]
    open <- sum(z[it == "opening"])
    close <- sum(z[it == "closing"])
    mv <- which(!it %in% c("opening", "closing"))
    # As printed, then by the usual direction, then any that fits.
    down <- it[mv] %in% c("disposals", "reversals")
    usual <- ifelse(down, -abs(z[mv]), z[mv])
    # With no end in print, the end is the start and what moved, the usual way.
    if (!any(it == "closing")) {
      z[mv] <- usual
      value[i] <- z
      end[la] <- open + sum(usual)
      next
    }
    if (abs(open + sum(z[mv]) - close) > room) {
      if (abs(open + sum(usual) - close) <= room) z[mv] <- usual
      else {
        fit <- if (length(mv) && length(mv) <= 8) .sign_fits(z[mv], close - open, room)
        if (length(fit)) z[mv] <- z[mv] * as.numeric(unlist(fit[[1]])) else ok <- FALSE
      }
    }
    value[i] <- z
    end[la] <- close
  }
  left <- end[["cost"]] + end[["revaluation"]] - end[["depreciation"]]
  carry <- value[role$layer == "carrying"][1]
  # Where the note does not print what is left, there is no third sum, and the
  # balance sheet has to say (see .pdf_movements_judge).
  ok <- ok && any(v != 0) && if (is.na(carry)) left >= -room else abs(left - carry) <= room
  list(value = value, ok = ok, left = left)
}

# The lines of a note that follows the carrying amount through the year.
.pdf_saldo_roles <- function(B) {
  t <- tolower(B$label)
  n <- nrow(B)
  item <- ifelse(grepl("overf|transfer|reclass", t), "transfers",
          ifelse(grepl("afskriv|nedskriv|depreciation|amorti|impairment", t), "charge",
          ifelse(grepl("afgang|afh.nd|udg.et|salg|solgt|disposal|sold|sales?\\b", t), "disposals",
          ifelse(grepl("tilgang|k.b|forbedring|addition|purchase|acqui", t), "additions", "adjustments"))))
  item[c(1L, n)] <- c("opening", "closing")
  data.frame(layer = rep("carrying", n), item = item)
}

# Its one sum, and the signs it needs.
.pdf_saldo_solve <- function(v, role) {
  room <- if (max(abs(v)) >= 1e5) 3 else 2
  n <- length(v)
  mv <- seq_len(n)[-c(1L, n)]
  z <- v[mv]
  usual <- ifelse(role$item[mv] %in% c("disposals", "charge"), -abs(z), z)
  gap <- v[n] - v[1]
  ok <- TRUE
  if (abs(sum(usual) - gap) <= room) z <- usual
  else if (abs(sum(z) - gap) > room) {
    fit <- if (length(z) <= 8) .sign_fits(z, gap, room)
    if (length(fit)) z <- z * as.numeric(unlist(fit[[1]])) else ok <- FALSE
  }
  v[mv] <- z
  # Nothing came or went: any two lines with the same amount would do.
  list(value = v, ok = ok && any(z != 0))
}
