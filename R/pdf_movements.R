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
#'   [read_pdf_reports()]), `category`, `class` (the taxonomy's
#'   name, `NA` where the heading was not recognised), `heading` (as printed),
#'   `layer`, `item`, `label` (as printed), `value`, with a disposal below zero,
#'   and in kroner also where the note is in thousands, `unit` (1 or 1,000),
#'   `reconciled`, `page` and `file`. The total column is left out.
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
    category = character(), class = character(), heading = character(),
    layer = character(), item = character(), label = character(),
    value = numeric(), unit = numeric(), reconciled = logical(), page = integer())
  .pdf_unread(x$reports, out, reconciled_only)
  if (reconciled_only) out <- out[out$reconciled %in% TRUE, , drop = FALSE]
  tibble::as_tibble(out[c("id", "cvr", "period_end", "report", "category", "class", "heading",
                          "layer", "item", "label", "value", "unit", "reconciled", "page", "file")])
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
    if (is.null(l)) next
    for (z in split(l, l$line)) {
      v <- .pdf_number(z$text[z$figure])
      v[is.na(v)] <- 0
      n <- length(v)
      # One small figure alone is the number of a note.
      if (!n || (n == 1 && abs(v) < 1000)) next
      if (v[max(1, n - 1)] != 0 && .says(
        "^\\W*(\\d+\\.? )?((im)?materielle anl.gsaktiver|(in)?tangible (fixed )?assets|property, plant and equipment)\\b",
        tolower(paste(z$text[!z$figure], collapse = " ")))) return(TRUE)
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
    "(udvikling|immater).*(under|igangv)|(development|intangible).*(progress|construction)",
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

# Some fonts leave a gap after a t: "kost pris", "drift smat eriel". A pattern
# is looked for in the words as they are and with such gaps closed.
.says <- function(pattern, text) {
  closed <- gsub("t (?=[[:lower:]])", "t", text, perl = TRUE)
  grepl(pattern, text, perl = TRUE) | grepl(pattern, closed, perl = TRUE)
}

.pdf_class <- function(text) {
  t <- tolower(gsub("\\bt?\\.? ?kr\\.?|\\bt\\.? ?dkk\\b|\\bdkk\\b|\\btkr\\b", " ", text, ignore.case = TRUE))
  t <- gsub("- +", "", t)
  hit <- which(vapply(.PDF_CLASSES, .says, NA, text = trimws(t)))
  if (length(hit)) names(.PDF_CLASSES)[hit[1]] else NA_character_
}

.PDF_WORDS <- list(
  cost = "^(samlet )?(kostpris|anskaffelse|kostv.rdi)|^saldo primo|berettiget saldo|^(acquisition )?cost\\b(?! of)",
  revaluation = "opskrivning|v.rdiregulering|revaluation|value adjustment",
  carrying = "(regnskabsm.ssig|bogf.rt) ?v.rdi|carrying (amount|value)|book value",
  depreciation = "afskriv|nedskriv|depreciation|amorti[sz]ation|impairment",
  opening = "primo|\\b0?1[. ]+(jan|feb|mar|apr|maj|jun|jul|aug|sep|okt|nov|dec|may|oct)|\\b0?1[-./]\\d{1,2}\\b|begyndelse|beginning|(january|april|july|october) 1\\b",
  closing = "ultimo|\\b(28|29|30|31)[. ]+(jan|feb|mar|apr|maj|jun|jul|aug|sep|okt|nov|dec|may|oct)|\\b(28|29|30|31)[-./]\\d{1,2}\\b|slutning|\\bend of|(december|march|june|september) 3[01]\\b")

# The notes of one report.
.pdf_notes <- function(pages) {
  out <- NULL
  whole <- .pdf_in_thousands(pages)
  for (p in seq_along(pages)) {
    w <- .pdf_lines(pages[[p]])
    if (is.null(w) || 
        !.says("kostpris|anskaffelse|saldo primo|\\bcost\\b", tolower(paste(w$text, collapse = " ")))) next
    L <- .pdf_note_lines(w)
    # The depreciation for tax has the lines of a note, and is none (see .pdf_tax).
    tax <- .pdf_rows(pages[[p]], p)
    tax <- if (is.null(tax)) integer() else tax$line[.pdf_tax_inside(tax)]
    for (b in .pdf_blocks(L)) {
      if (any(L$line[b] %in% tax)) next
      r <- .pdf_block(L[b, , drop = FALSE], L, w, whole)
      if (!is.null(r)) out <- rbind(out, cbind(r, page = p))
    }
  }
  if (is.null(out)) return(NULL)
  # A note that runs over the page is printed once, but some reports repeat
  # the parent's note in the group's. The first stands.
  id <- paste(out$category, out$heading, out$class, out$layer, out$item, out$value)
  out[!duplicated(id), , drop = FALSE]
}

# The page as lines: label, figures, and what kind of line it is. The label
# takes with it lines of words above that did not end.
.pdf_note_lines <- function(w) {
  by <- split(w, w$line)
  words <- vapply(by, function(l) paste(l$text[!l$figure & .before(l)], collapse = " "), "")
  has <- vapply(by, function(l) any(l$figure), NA)
  full <- words
  danish <- "kostpris|anskaffelse|af- og ned|ned- og af|regnskabsm|bogf.rt|tilbagef|opskriv"
  english <- "^cost\\b|impairment|depreciation|^reversal|^carrying"
  # In a report in two languages the line under the figures is the translation
  # of the one with them, not the beginning of the next.
  figured <- tolower(words[has])
  starts <- if (sum(grepl(danish, figured)) >= sum(grepl(english, figured))) danish else english
  hold <- ""
  for (j in seq_along(words)) {
    if (has[j]) { full[j] <- trimws(paste(hold, words[j])); hold <- "" }
    else if (grepl(starts, tolower(words[j])) || nzchar(hold)) hold <- trimws(paste(hold, words[j]))
    if (nchar(hold) > 120) hold <- ""
  }
  t <- tolower(full)
  is <- function(k) .says(.PDF_WORDS[[k]], t)
  layer <- ifelse(!has, NA, ifelse(is("carrying") & !is("cost"), "carrying",
           ifelse(is("cost"), "cost",
           ifelse(is("depreciation"), "depreciation",
           ifelse(is("revaluation"), "revaluation", "")))))
  data.frame(line = as.integer(names(by)), label = full, words = words, has = has, layer = layer,
             opening = is("opening"), closing = is("closing"), row.names = NULL)
}

# Not "DKK TDKK", which is this year in kroner and last year in thousands.
# The words of thousands, over a column or a statement: "t.kr.", "TDKK", "USD'000".
.PDF_THOUSANDS <- paste0("(?<!dkk )(?<!kr )(?<!kr\\. )(\\bt\\.? ?(kr|dkk|usd|eur|nok|sek|gbp|chf|isk)|1\\.?000 ?(kr|dkk|usd|eur|nok|sek|gbp)|",
                        "(kr|dkk|usd|eur|nok|sek|gbp)\\.? ?1\\.?000)|hele tusind|(dkk|usd|eur|nok|sek|gbp) ?['\u2019]000|",
                        "(dkk|usd|eur|nok|sek|gbp) thousands?|in thousands")

# A report in thousands says so over its statements, and not always over each
# note. What counts is a short line with the unit in it, as over a column; a
# sentence may well give an amount in thousands in a report that is in kroner,
# and so may the table of key figures.
.pdf_in_thousands <- function(pages) {
  all <- vapply(pages, function(p) tolower(paste(p$text, collapse = " ")), "")
  statement <- .says("aktiver i ?alt|passiver i ?alt|^.{0,200}resultatopg.relse|total assets|^.{0,200}income statement", all) &
    !.says("hoved- og n.gletal|hovedtal|financial highlights|key figures", all)
  lines <- unlist(lapply(pages[statement], function(p) {
    l <- .pdf_lines(p)
    if (is.null(l)) return(NULL)
    # Over columns there are no figures but the years and the thousand itself:
    # "0 - 2.000 t.kr." in the accounting policies is a limit, not a unit.
    vapply(split(l, l$line), function(z) if (nrow(z) > 8 || any(grepl("[0-9]", z$text) & !grepl("^(20[0-9]{2}(/[0-9]{2,4})?|\x27?1\\.?000|\x27000)$", z$text))) "" else
      tolower(paste(z$text, collapse = " ")), "")
  }))
  big <- grepl(.PDF_THOUSANDS, lines, perl = TRUE)
  plain <- !big & grepl("\\b(kr|dkk|usd|eur|nok|sek|gbp)\\b", lines)
  any(big) && sum(big) > sum(plain)
}

# The amounts the words of a document give in thousands: "4.102 t.kr.".
.pdf_told_thousands <- function(pages) {
  txt <- tolower(paste(vapply(pages, function(p) paste(p$text, collapse = " "), ""), collapse = " "))
  m <- regmatches(txt, gregexpr(paste0("(?<![0-9.,])-?[0-9]{1,3}(\\.[0-9]{3})*(?= ?(t\\.? ?kr|tkr|tdkk|t\\. ?dkk|",
                                       "tusinde kr))"), txt, perl = TRUE))[[1]]
  unique(abs(as.numeric(gsub(".", "", m, fixed = TRUE))))
}

# Where each note begins and ends: from a line of cost to the carrying amount.
.pdf_blocks <- function(L) {
  out <- list()
  ends <- which(L$layer %in% "carrying")
  from <- 1L
  for (e in ends) {
    if (e < from) next
    cost <- which(L$layer %in% "cost")
    cost <- cost[cost >= from & cost < e]
    if (length(cost)) {
      s <- cost[1]
      # An asset bought in the year has no opening line: the note begins with
      # the purchase.
      if (!L$opening[s] || L$closing[s])
        while (s > from && L$has[s - 1L] && grepl("tilgang|addition", tolower(L$label[s - 1L]))) s <- s - 1L
      out[[length(out) + 1L]] <- s:e
    }
    from <- e + 1L
  }
  out
}

.pdf_block <- function(B, L, w, in_thousands = FALSE) {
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

  role <- .pdf_roles(B)
  if (is.null(role)) return(NULL)

  # The words above the columns, down from the heading of the note.
  prev <- L$line[L$has & L$line < B$line[1]]
  top <- max(c(B$line[1] - 9, prev), -Inf)
  head <- w[w$line < B$line[1] & w$line > top, , drop = FALSE]
  # A sentence over the note is not a heading: many words and no gap in them.
  prose <- vapply(split(head, head$line), function(z)
    nrow(z) >= 8 && max(z$x[-1] - z$right[-nrow(z)]) < 7, NA)
  head <- head[!head$line %in% as.integer(names(prose)[prose]), , drop = FALSE]
  header <- .pdf_headers(head, col$at)[keep]
  title <- vapply(split(head$text, head$line), paste, "", collapse = " ")
  names(title) <- NULL
  above <- paste(title, collapse = " ")
  # The unit stands over the columns, or at the top of the page.
  near <- paste(c(above, utils::head(L$label[L$line < B$line[1] & !L$has & nchar(L$label) < 60], 4)),
                collapse = " ")

  solved <- lapply(seq_len(ncol(V)), function(k) .pdf_solve(V[, k], role))
  # The columns may be this year and last: what one ends with the other began
  # with. Then the class is in the heading, and the first column is the year's.
  first <- function(k, layer, item) {
    z <- V[role$layer == layer & role$item == item, k]
    if (length(z)) z[1] else NA_real_
  }
  # A restated year breaks that, and then the headings tell: none over the
  # columns names a class, and the one over the note does.
  named <- vapply(header, .pdf_class, "")
  years <- length(keep) == 2 && all(is.na(named)) &&
    !is.na(.pdf_class(above)) || length(keep) == 2 &&
    isTRUE(first(1, "cost", "opening") == first(2, "cost", "closing")) &&
    isTRUE(abs(first(1, "depreciation", "opening")) == abs(first(2, "depreciation", "closing")) ||
             !any(role$layer == "depreciation")) &&
    is.na(.pdf_class(header[2]))
  use <- if (years) 1L else seq_along(keep)
  whole <- gsub("^\\s*\\d+\\.?\\s*", "", above)
  big <- function(t) grepl(.PDF_THOUSANDS, tolower(t), perl = TRUE)
  thousand <- big(above) ||
    (!grepl("\\b(kr|dkk)\\b", tolower(above)) && (big(near) || in_thousands) &&
       max(abs(V)) < 1e7)

  out <- lapply(use, function(k) {
    heading <- if (years || length(use) == 1 && is.na(.pdf_class(header[k]))) whole else header[k]
    class <- .pdf_class(heading)
    # A heading of the whole note is not a class of it.
    if (identical(class, "total") && length(use) > 1) return(NULL)
    # Shares and deposits have a note of the same shape, and are not here.
    if (is.na(class) && grepl("finansiel|kapitalandel|deposit|v.rdipapir|tilgodehav|investments? in|subsidiar|receivable|securities",
                              tolower(paste(heading, above)))) return(NULL)
    if (length(use) > 1 && k == length(use) && .is_total(V, k)) return(NULL)
    s <- solved[[k]]
    unit <- if (thousand) 1000 else 1
    intangible <- class %in% .PDF_INTANGIBLE || (is.na(class) && grepl("immater|intangible", tolower(near)))
    data.frame(category = if (intangible) "intangible" else "tangible", class = class,
               heading = heading, layer = role$layer, item = role$item, label = B$label,
               value = s$value * unit, unit = unit, reconciled = s$ok)
  })
  do.call(rbind, out)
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
  last_cost <- max(base[!B$opening[base] | B$closing[base]], base[1])
  carry <- which(layer == "carrying")[1]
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
              ifelse(layer[mv] == "revaluation" & grepl("tilbagef|afgang|revers|disposal", t[mv]), "reversals",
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
  carry <- value[role$layer == "carrying"][1]
  ok <- ok && any(v != 0) &&
    abs(end[["cost"]] + end[["revaluation"]] - end[["depreciation"]] - carry) <= room
  list(value = value, ok = ok)
}
