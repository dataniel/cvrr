# Whose report it is, for which period, and how many there are in the file
#
# Files from fetch_reports() say so in their names. Others do not, and may be
# two reports bound together: the one that was filed and the one for the
# board, or two companies' or two years'. The front page says who and when,
# and a second income statement after a second front page is a second report.
# Which documents belong together is found in pdf_read.R.

#' The reports in a PDF: whose, and for which period
#'
#' Finds the company and the accounting period in the text of a printed report,
#' and tells the reports apart where several are bound together in one file.
#' [read_pdf_income()] and [read_pdf_movements()] do this by themselves; use this
#' function to see what they go by.
#'
#' @details
#' The CVR number is one that says it is one, has a valid check digit, and does
#' not stand beside the auditor's name, whose own number is in most reports.
#' The period is the one the report mentions most often.
#'
#' A file is split where there is an income statement on both sides of a new
#' front page, or of page numbers that begin again, and where a second income
#' statement follows in full some pages after the first, as when specifications
#' are bound in behind the accounts. The statements of a group and of its parent
#' are in one report and stay together. A part that does not say whose it is
#' gets the company and the period of the one before it.
#'
#' A document with no income statement of its own is taken to be the notes to
#' one that has, for the same company and period. See the section on accounts in
#' several documents in [pdf_verify()].
#'
#' Where the file holds one report and has a name such as
#' `12345678_2023-12-31.pdf`, the name decides.
#'
#' @inheritParams pdf_text
#'
#' @return A tibble with one row per report and document: `id` (the same for
#'   documents that are put together), `cvr`, `name`, `period_start`,
#'   `period_end`, `holds` (`"statement"`, `"notes"` to the one with the same
#'   `id`, or `"no statement"`), `report` (its number in the file), `first_page`, `last_page`
#'   and `file`. What the text does not say is `NA`.
#'
#' @seealso [read_pdf_income()], [read_pdf_movements()]
#' @examples
#' \dontrun{
#' read_pdf_reports("internt/regnskab og specifikationer.pdf")
#' }
#' @keywords internal
read_pdf_reports <- function(path, cores = 1) {
  .pdf_reports_table(.pdf_read(path, cores = cores))
}

.pdf_reports_table <- function(x) {
  tibble::as_tibble(x$reports[order(x$reports$id), c(
    "id", "cvr", "name", "period_start", "period_end", "holds", "report",
    "first_page", "last_page", "file")])
}

.pdf_sets <- function(pages, f) {
  text <- lapply(pages, .pdf_text)
  start <- .pdf_starts(pages, text)
  last <- c(start[-1] - 1L, length(pages))
  out <- do.call(rbind, lapply(seq_along(start), function(k) {
    t <- text[start[k]:last[k]]
    # The front page against the rest. Where they differ, one of them was not
    # brought forward from last year.
    p <- .pdf_period(t[1])
    all <- .pdf_period(t)
    if (is.na(p[2]) || (!is.na(all[2]) && all[2] > p[2])) p <- all
    who <- .pdf_company(t)
    who$name <- .pdf_whole_name(who$name, utils::head(pages[start[k]:last[k]], 6))
    money <- .pdf_currency(t)
    data.frame(cvr = who$cvr, name = who$name, period_start = p[1], period_end = p[2],
               report = k, first_page = start[k], last_page = last[k],
               currency = money$currency, unit_said = money$unit)
  }))
  named <- .pdf_key(f)
  if (nrow(out) == 1) {
    if (!is.na(named$cvr)) out$cvr <- named$cvr
    if (!is.na(named$period_end) && !identical(out$period_end, named$period_end)) {
      out$period_end <- named$period_end
      out$period_start <- as.Date(NA)
    }
  } else {
    for (k in seq_len(nrow(out))[-1]) {
      t <- text[start[k]:last[k]]
      loose <- start[k] %in% attr(start, "bare")
      # A part with no front page belongs to the one before it, unless it says
      # otherwise at once. Numbers further in are the parent's or the auditor's.
      if ((loose && is.na(.pdf_company(utils::head(t, 2))$cvr)) || (is.na(out$cvr[k]) && is.na(out$name[k])))
        out[k, c("cvr", "name")] <- out[k - 1L, c("cvr", "name")]
      if ((loose && is.na(.pdf_period(t[1])[2])) || is.na(out$period_end[k]))
        out[k, c("period_start", "period_end")] <-
          .pdf_same_year(out$period_start[k - 1L], out$period_end[k - 1L], unlist(utils::head(t, 2)))
    }
    # A number said once counts for a report of the same company bound in with it.
    same <- is.na(out$cvr) & !is.na(out$name)
    for (k in which(same)) {
      m <- which(tolower(out$name) == tolower(out$name[k]) & !is.na(out$cvr))
      if (length(m)) out$cvr[k] <- out$cvr[m[1]]
    }
  }
  out
}

# The period of the part before, moved to the year over the columns here.
.pdf_same_year <- function(from, to, text) {
  out <- data.frame(period_start = from, period_end = to)
  y <- as.integer(unlist(regmatches(text, gregexpr("(?<![0-9.])20[0-9]{2}(?![0-9.])", text, perl = TRUE))))
  now <- as.integer(format(to, "%Y"))
  if (!length(y) || is.na(to)) return(out)
  # A year across two calendar years may be known by the first of them.
  first <- if (is.na(from)) now else as.integer(format(from, "%Y"))
  if (max(y) %in% first:(now + 1L) || abs(max(y) - now) > 5) return(out)
  move <- function(d) if (is.na(d)) d else seq(d + 1, by = paste(max(y) - now, "years"), length.out = 2)[2] - 1
  data.frame(period_start = if (is.na(from)) from else seq(from, by = paste(max(y) - now, "years"), length.out = 2)[2],
             period_end = move(to))
}

# The currency a report is in, and the unit it says over its figures. The
# report says it in two ways: in a sentence, that it is presented in Danish
# kroner or in US dollars, and over its columns, as "t.kr.", "TDKK" or
# "USD'000". The sentence is the surer and is taken first; else the code
# printed most often over a column; else, where the columns say only their
# years, the code most often in the text, as "4.102 t.kr." in a note. "kr." is
# Danish kroner here: the reports are Danish, Greenlandic or Faroese.
.PDF_CURRENCIES <- c("DKK", "USD", "EUR", "NOK", "SEK", "GBP", "ISK", "CHF", "JPY", "CNY", "CAD", "AUD", "PLN")
.PDF_CURRENCY_WORDS <- c(
  DKK = "danske kroner|danish kroner|danish krone|dkr\\b", USD = "amerikanske dollar|us ?dollars?|u\\.s\\. dollars?",
  EUR = "\\beuro\\b", NOK = "norske kroner|norwegian kroner", SEK = "svenske kroner|swedish kronor",
  GBP = "britiske pund|pounds? sterling", ISK = "islandske kroner|icelandic kr")
.PDF_MILLIONS <- paste0("\\bmio\\.? ?(kr|dkk|usd|eur|nok|sek|gbp)\\b|\\b(dkk|usd|eur|nok|sek|gbp) ?(m|mio|mn|million)\\b|",
                        "in millions|i millioner|(dkk|usd|eur) millions?")
.pdf_currency <- function(text) {
  none <- list(currency = NA_character_, unit = NA_real_)
  l <- unlist(text)
  if (!length(l)) return(none)
  over <- l[.pdf_heading_line(l)]
  unit <- .pdf_unit_said(over)
  # In a sentence: "i danske kroner", "presented in USD".
  said <- l[grepl("pr.sent|presentation|funktionel|functional|aflagt i|afl.gges i|opgjort i|reported in|presented in",
                  l, ignore.case = TRUE, perl = TRUE)]
  low <- tolower(said)
  for (cur in names(.PDF_CURRENCY_WORDS))
    if (any(grepl(.PDF_CURRENCY_WORDS[[cur]], low))) return(list(currency = cur, unit = unit))
  for (cur in .PDF_CURRENCIES)
    if (any(grepl(paste0("\\b", cur, "\\b"), said))) return(list(currency = cur, unit = unit))
  # The code with "T" or "t." before it for thousands, or "mio." for millions,
  # and "kr." for Danish kroner.
  count <- function(lines) {
    n <- vapply(.PDF_CURRENCIES, function(cur)
      sum(grepl(paste0("(\\b|\\bT|\\bt\\.? ?|\\bmio\\.? ?)", cur, "\\b"), lines, perl = TRUE)), 1L)
    n[["DKK"]] <- n[["DKK"]] + sum(grepl("\\b(t\\.? ?|1\\.000 )?kr\\b\\.?|\\btkr\\b|\\bkroner\\b",
                                         tolower(lines), perl = TRUE))
    n
  }
  n <- count(over)
  if (!any(n > 0)) n <- count(l)
  if (!any(n > 0)) return(none)
  list(currency = names(n)[which.max(n)], unit = unit)
}

# Lines that may be over a column: short, and with no figures but years and
# the thousand itself. "200 mio. kr." in a sentence on the going concern is an
# amount, and says nothing of the unit of the figures.
.pdf_heading_line <- function(l) {
  short <- nchar(l) <= 60
  k <- which(short & grepl("[0-9]", l))
  rest <- gsub("(?<![0-9.])(20[0-9]{2}(/[0-9]{2,4})?|1\\.?000|'000|\u2019000)(?![0-9])", " ", l[k], perl = TRUE)
  short[k] <- !grepl("[0-9]", rest)
  short
}

# The unit said in the lines over the figures: 1,000 or 1,000,000 or 1,
# whichever is said most often; NA where none is said.
.pdf_unit_said <- function(over) {
  head <- tolower(over)
  th <- grepl(.PDF_THOUSANDS, head, perl = TRUE)
  mio <- grepl(.PDF_MILLIONS, head, perl = TRUE)
  plain <- !th & !mio & grepl(paste0("\\b(", paste(tolower(.PDF_CURRENCIES), collapse = "|"), "|kr)\\b"), head, perl = TRUE)
  n <- c(sum(plain), sum(th), sum(mio))
  if (!any(n > 0)) return(NA_real_)
  c(1, 1000, 1e6)[which.max(n)]
}

# The lines of a page as text.
.pdf_text <- function(w) {
  if (!is.null(attr(w, "text"))) return(attr(w, "text"))
  l <- .pdf_lines(w)
  if (is.null(l)) return(character())
  unname(vapply(split(l$text, l$line), paste, "", collapse = " "))
}

# A long name is set in two lines on the front page, and only the one with the
# form was read: "ApS", or "Ejendomsudvikling ApS". The line right above is the
# rest of it where it is in letters of the same size, larger than most on the
# page, so no name need be known. A name that ends in a dash goes on below in
# the same way. Of 330 public reports (2026) 14 had such a name.
.pdf_whole_name <- function(name, pages) {
  if (is.na(name)) return(name)
  plain <- function(x) tolower(gsub("\\s+", " ", trimws(x)))
  for (w in pages) {
    if (is.null(w) || !nrow(w)) next
    w <- w[order(w$y, w$x), ]
    row <- cumsum(c(TRUE, diff(w$y) > 3))
    lines <- split(seq_len(nrow(w)), row)
    # What stands apart on a line is something else: "\u00c5rsrapport 2021".
    lines <- unlist(lapply(lines, function(i) {
      i <- i[order(w$x[i])]
      gap <- w$x[i][-1L] - (w$x[i] + w$width[i])[-length(i)]
      split(i, cumsum(c(TRUE, gap > 1.5 * w$height[i][-1L])))
    }), recursive = FALSE)
    text <- vapply(lines, function(i) paste(w$text[i], collapse = " "), "")
    at <- which(plain(text) == plain(name))
    if (!length(at)) next
    at <- at[1L]
    size <- vapply(lines, function(i) stats::median(w$height[i]), 0)
    y <- vapply(lines, function(i) stats::median(w$y[i]), 0)
    from <- vapply(lines, function(i) min(w$x[i]), 0)
    to <- vapply(lines, function(i) max(w$x[i] + w$width[i]), 0)
    h <- size[at]
    if (h < 1.15 * stats::median(w$height)) return(name)
    low <- tolower(text)
    alike <- abs(size - h) <= 0.1 * h & from < to[at] & to > from[at] & !grepl(.PDF_AUDITOR, low) &
      !grepl("rapport|regnskab|report|cvr|\\b(19|20)[0-9]{2}$", low)
    above <- which(alike & y < y[at] & y[at] - y <= 1.4 * h & !grepl(.PDF_FORM, low, perl = TRUE))
    below <- which(alike & y > y[at] & y - y[at] <= 1.4 * h)
    if (length(above) == 1L) name <- paste(text[above], name)
    if (length(below) == 1L && grepl("[-\u2013&]$", name)) name <- paste(name, text[below])
    return(name)
  }
  name
}

.valid_cvr <- function(x) {
  d <- as.integer(strsplit(x, "")[[1]])
  length(d) == 8 && d[1] > 0 && sum(d * c(2, 7, 6, 5, 4, 3, 2, 1)) %% 11 == 0
}

.PDF_AUDITOR <- "revis|audit|statsaut|accountant|deloitte|kpmg|pwc|pricewater|\\bbdo\\b|beierholm|\\bey\\b|ernst|\\brsm\\b|indsender"
.PDF_FORM <- "\\b(aps|a/s|i/s|p/s|k/s|ivs|a\\.?m\\.?b\\.?a\\.?|s\\.?m\\.?b\\.?a\\.?|fonden|foreningen|holding)(\\b|$)"

.pdf_company <- function(text) {
  cvr <- name <- NA_character_
  for (t in text) {
    low <- tolower(t)
    m <- regmatches(low, regexec(
      "(?:cvr|\\bse\\b|registration|reg\\.|company)[^0-9]{0,25}([0-9]{2}[ .]?[0-9]{2}[ .]?[0-9]{2}[ .]?[0-9]{2})(?![0-9])",
      low, perl = TRUE))
    for (i in which(lengths(m) > 0)) {
      n <- gsub("[^0-9]", "", m[[i]][2])
      # The auditor's stands under the auditor's name.
      near <- low[max(1, i - 3):i]
      near <- near[!grepl("revisor:|revision:", near) | seq_along(near) == length(near)]
      if (.valid_cvr(n) && !any(grepl(.PDF_AUDITOR, near))) { cvr <- n; break }
    }
    if (!is.na(cvr)) break
  }
  for (t in utils::head(text, 6)) {
    low <- tolower(t)
    i <- which(grepl(.PDF_FORM, low, perl = TRUE) & !grepl(.PDF_AUDITOR, low) & nchar(t) < 80 &
                 !grepl("[.:;,]$", t))
    if (length(i)) {
      name <- t[i[1]]
      name <- sub("\\s*([|\u00b7\u2022].*|\u2013 .*)$", "", name)
      name <- sub("\\s+([\u00c5\u00e5]rsrapport|[\u00c5\u00e5]rsregnskab|CVR|annual report).*$", "", name, ignore.case = TRUE)
      name <- sub("^.*(rapport|regnskab|report) (for|of) ", "", name, ignore.case = TRUE)
      name <- sub("^[\u00c5\u00e5]rsrapport(en)? (20[0-9]{2} )?", "", name)
      # A page number and a rule about the name, in a running head.
      name <- sub("^([0-9]{1,3} )?(.*[^ \u2013-]) *[\u2013-]{2,}$", "\\2", name)
      # The number of the page beside it.
      name <- sub("((?i:a/s|aps|k/s|i/s|p/s|ivs|a\\.m\\.b\\.a\\.?|amba))\\s+[0-9]{1,3}$", "\\1", name, perl = TRUE)
      break
    }
  }
  list(cvr = cvr, name = name)
}

.PDF_MONTHS <- c(jan = 1, feb = 2, mar = 3, apr = 4, maj = 5, may = 5, jun = 6, jul = 7,
                 aug = 8, sep = 9, okt = 10, oct = 10, nov = 11, dec = 12)

# First and last day of the year the report is for.
.pdf_period <- function(text) {
  none <- as.Date(c(NA, NA))
  # Line by line: tolower() took five times as long with it all in one text.
  t <- paste(tolower(unlist(text)), collapse = " ")
  if (!nzchar(t)) return(none)
  t <- gsub("(\\p{Ll})- (\\p{Ll})", "\\1\\2", t, perl = TRUE)
  name <- paste0("(?:", paste(names(.PDF_MONTHS), collapse = "|"), ")[a-z]*\\.?")
  # 1. januar 2023, 01.01.2023, 1/1 2023, 1/1-23; the year may be left out.
  date <- paste0("([0-9]{1,2})(?:st|th|\\.)?[ ./-]{1,2}(", name, "|[0-9]{1,2})(?:[ ,./-]{1,3}((?:19|20)[0-9]{2}|[0-9]{2}(?![0-9. ])))?")
  range <- paste0("(?<![0-9.])", date, " ?(?:-|\u2013|\u2212|til|to|through|until)(?: den)? ?", date)
  hit <- regmatches(t, gregexpr(range, t, perl = TRUE))[[1]]
  title <- regmatches(t, regexec("(?:rsrapport|rsregnskab|regnskab|annual report|regnskabs.ret)(?: for)?(?: .ret)? ((?:19|20)[0-9]{2})(?![0-9])", t, perl = TRUE))[[1]][2]
  day <- function(d, m, y) {
    m <- if (grepl("^[0-9]", m)) as.integer(m) else .PDF_MONTHS[[substr(m, 1, 3)]]
    y <- as.integer(y)
    if (is.na(y)) return(as.Date(NA))
    if (y < 100) y <- y + 2000L
    as.Date(sprintf("%d-%02d-%02d", y, m, as.integer(d)), optional = TRUE)
  }
  # The same period is on many a page: each way it is written is read once.
  said <- unique(hit)
  times <- tabulate(match(hit, said), length(said))
  found <- lapply(said, function(h) {
    x <- regmatches(h, regexec(range, h, perl = TRUE))[[1]]
    if (length(x) < 7) return(NULL)
    to_year <- if (nzchar(x[7])) x[7] else title
    to <- day(x[5], x[6], to_year)
    if (is.na(to)) return(NULL)
    from <- if (nzchar(x[4])) day(x[2], x[3], x[4]) else {
      y <- as.integer(format(to, "%Y"))
      z <- day(x[2], x[3], y)
      if (!is.na(z) && z > to) day(x[2], x[3], y - 1L) else z
    }
    if (is.na(from) || to - from < 20 || to - from > 560) return(NULL)
    # An accounting year ends with a month.
    if (format(to + 1, "%d") != "01") return(NULL)
    c(from, to)
  })
  times <- times[lengths(found) > 0]
  found <- found[lengths(found) > 0]
  if (length(found)) {
    key <- vapply(found, function(x) paste(x, collapse = " "), "")
    n <- tapply(times, key, sum)
    # The most often mentioned; of equals the latest.
    best <- names(n)[n == max(n)]
    ends <- vapply(best, function(b) as.character(as.Date(strsplit(b, " ")[[1]][2])), "")
    return(as.Date(strsplit(best[which.max(as.Date(ends))], " ")[[1]]))
  }
  # Else a date the balance is drawn up at.
  one <- regmatches(t, gregexpr(paste0("(?:balance|stilling|status)[a-z ]{0,20}(?:pr\\.?|per|at|as of)? ?", date), t, perl = TRUE))[[1]]
  for (h in one) {
    x <- regmatches(h, regexec(date, h, perl = TRUE))[[1]]
    to <- day(x[2], x[3], if (nzchar(x[4])) x[4] else title)
    if (!is.na(to) && format(to + 1, "%d") == "01") return(c(as.Date(NA), to))
  }
  none
}

# The pages where a report begins.
.pdf_starts <- function(pages, text) {
  if (length(pages) < 4) return(1L)
  L <- lapply(seq_along(pages), function(p) .pdf_rows(pages[[p]], p))
  st <- lapply(L, function(l) if (!is.null(l)) .pdf_statement(l))
  size <- vapply(seq_along(st), function(p) {
    s <- st[[p]]
    # One that adds up in a column alone says too little to begin a report, and
    # one that carries another on, as to the taxable income, is none.
    if (is.null(s) || .pdf_from_other(s, st[-p])) 0L else if (s$ok) nrow(s$V) else if (any(s$cols)) 0L else 1L
  }, 1L)
  has <- which(size > 0)
  full <- size[has] >= 5
  if (length(has) < 2) return(1L)
  words <- vapply(text, function(t) sum(lengths(strsplit(t, " +"))), 1)
  front <- vapply(seq_along(text), function(p) {
    t <- tolower(text[[p]])
    words[p] > 2 && words[p] < 130 && sum(L[[p]]$has) < 4 &&
      any(grepl("^\\W*(intern[te]?s?|specifi\\w*|.rs|annual|perspektiv\\w*)?\\W?(rapport|regnskab|.rsrapport|.rsregnskab|report|accounts|specifikation\\w*)\\b", t) & nchar(t) < 90) &&
      any(grepl("cvr|20[0-9]{2}|aps\\b|a/s\\b", t)) &&
      !any(grepl("^\\W*(indhold|contents|p.tegning|ledelsesp|den uafh|ledelsesberetning|noter?\\b|anvendt|selskabsoplysninger|virksomhedsoplysninger)", t))
  }, NA)
  number <- vapply(seq_along(text), function(p) .pdf_page_number(text[[p]]), 1L)
  out <- 1L
  bare <- integer()
  for (k in seq_along(has)[-1]) {
    a <- has[k - 1L]
    b <- has[k]
    between <- (a + 1L):b
    f <- between[front[between]]
    if (length(f)) { out <- c(out, f[1]); next }
    # Page numbers that begin again, with the pages before the first of them.
    run <- which(!is.na(number))
    follows <- c(number[run][-1] == number[run][-length(run)] + 1L, TRUE)
    back <- run[-1][diff(number[run]) < -2 & number[run][-1] %in% 1:4 & follows[-1]]
    back <- back[back %in% between]
    if (length(back)) {
      prev <- max(run[run < back[1]])
      out <- c(out, max(prev + 1L, back[1] - number[back[1]]))
      next
    }
    # Neither, as where specifications are bound in behind the accounts: a
    # second statement in full, and not the parent's beside the group's.
    group <- any(grepl("\\b(koncern|modervirk|modersel|group|parent)",
                       tolower(unlist(text[c(a, b)]))) & nchar(unlist(text[c(a, b)])) < 90)
    if (b - a >= 3 && !group && full[k - 1L] && full[k]) {
      up <- b
      if (words[b - 1L] < 130 && sum(L[[b - 1L]]$has) < 4) up <- b - 1L
      out <- c(out, up)
      bare <- c(bare, up)
    }
  }
  structure(unique(out), bare = bare)
}

.pdf_page_number <- function(t) {
  t <- c(utils::tail(t, 2), utils::head(t, 1))
  m <- regmatches(t, regexec("^(?:.{0,80}\\b(?:side|page)\\W+|\\W*|.{3,80} )([0-9]{1,2})(?: ?(?:af|of|/) ?[0-9]{1,2})?\\W*$",
                             t, perl = TRUE, ignore.case = TRUE))
  n <- vapply(m, function(x) if (length(x)) as.integer(x[2]) else NA_integer_, 1L)
  n[!is.na(n)][1]
}
