# The dates of an accounting year as they are printed
#
# An accounting year begins with the first of a month and ends with the last of
# one, and not always with January and December: of 329 public reports (2026)
# 69 end in another month. "1. januar" and "31. december" as the only names of a
# beginning and an end lost whole cash flow statements, and took the opening
# balance of a note for the closing one. So a line is held against the report's
# own period where that is known, and else any first or last of a month will do.

.PDF_MONTH_NAMES <- c(jan = 1, feb = 2, mar = 3, apr = 4, maj = 5, may = 5, jun = 6, jul = 7,
                      aug = 8, sep = 9, okt = 10, oct = 10, nov = 11, dec = 12, des = 12)
# A month as a word of its own, and not the start of one: "separat" is none.
.PDF_MONTH_WORD <- paste0("\\b(jan(uar|uary)?|feb(ruar|ruary)?|mar(ts|ch)?|apr(il)?|maj|may|jun[ie]?|",
                         "jul[iy]?|aug(ust)?|sep(t|tember)?|o[kc]t(ober)?|nov(ember)?|de[cs](ember)?)\\b\\.?")

# The first of a month, and the last of one. "1-5 \u00e5r" is no date.
.PDF_FIRST_DAY <- paste0("\\b0?1[.,]? ?", sub("^\\\\b", "", .PDF_MONTH_WORD),
                         "|\\b0?1/(0?[1-9]|1[0-2])\\b|\\b01[.-](0[1-9]|1[0-2])\\b",
                         "|\\b0?1[.-](0?[1-9]|1[0-2])[.-](20)?[0-9]{2}\\b")
.PDF_LAST_DAY <- paste0("\\b(28|29|30|31)[.,]? ?", sub("^\\\\b", "", .PDF_MONTH_WORD),
                        "|\\b(28|29|30|31) ?[./-] ?(0?[1-9]|1[0-2])\\b")

# The words of a line that is a balance at the start of the period, or at its
# end, where no date says so.
.PDF_AT_START <- "primo|begyndelse|beginning|opening|start of"
.PDF_AT_END <- "ultimo|\\bslut|end of|closing"

# Is a line a balance at the start of the period or at its end? Its words say
# so, or its date does: "Egenkapital 01-01-2023", or "Likvider 1. maj" where
# the year begins then. The first of another month is something that happened.
# `start` and `end` are the period of each line; without one, the first and the
# last of any month will do.
.pdf_balance_at <- function(low, start, end) {
  start <- as.Date(start)
  end <- as.Date(end)
  # A line has its name once for each column: each name is read once.
  names <- unique(low)
  k <- match(low, names)
  on <- .pdf_label_date(names)[k]
  day <- lapply(.pdf_label_day(names), `[`, k)
  from <- as.POSIXlt(start)
  to <- as.POSIXlt(end)
  # The end of February is the 28th or the 29th.
  first <- ifelse(is.na(on), day$month == from$mon + 1L & day$day == from$mday, on == start | on == start - 1)
  last <- ifelse(is.na(on), day$month == to$mon + 1L & day$day >= pmin(to$mday, 28L), on == end)
  first <- first %in% TRUE
  last <- last %in% TRUE
  said <- function(words) grepl(words, names)[k]
  said_first <- said(.PDF_AT_START) | (is.na(start) & said(.PDF_FIRST_DAY))
  said_last <- said(.PDF_AT_END) | (is.na(end) & said(.PDF_LAST_DAY))
  at_start <- first | (said_first & !said_last & !last)
  ifelse(at_start, "start", ifelse(last | said_last, "end", ""))
}

# Does a line name the last day of the accounting year, of this one or another?
# Without a period the last of any month will do. A capital increase of
# "31.08.2015" is no balance where the year ends in December.
.pdf_at_year_end <- function(low, end = NA) {
  end <- as.Date(end)
  if (is.na(end)) return(grepl(.PDF_LAST_DAY, low))
  day <- .pdf_label_day(low)
  (day$month == as.POSIXlt(end)$mon + 1L & day$day >= 28L) %in% TRUE
}

# The day and the month a line names: "1. oktober 2023", "1/10", "01.10".
.pdf_label_day <- function(low) {
  out <- data.frame(day = rep(NA_integer_, length(low)), month = rep(NA_integer_, length(low)))
  k <- grep("[0-9]", low)
  if (!length(k)) return(out)
  words <- regmatches(low[k], regexec(paste0("\\b([0-9]{1,2})[.,]? ?", .PDF_MONTH_WORD), low[k]))
  num <- regmatches(low[k], regexec("\\b([0-9]{1,2})(/|[.-](?=[0-9]{2}\\b))([0-9]{1,2})\\b", low[k], perl = TRUE))
  hit <- lengths(words) > 0
  out$day[k[hit]] <- vapply(words[hit], function(m) as.integer(m[2]), 1L)
  out$month[k[hit]] <- vapply(words[hit], function(m)
    as.integer(.PDF_MONTH_NAMES[substr(m[3], 1, 3)]), 1L)
  hit <- !hit & lengths(num) > 0
  out$day[k[hit]] <- vapply(num[hit], function(m) as.integer(m[2]), 1L)
  out$month[k[hit]] <- vapply(num[hit], function(m) as.integer(m[4]), 1L)
  out
}

# The date a line names, as "31-12-2023", "1.1.2023", "31/12 2023" or "1. maj
# 2022".
.pdf_label_date <- function(low) {
  out <- rep(as.Date(NA), length(low))
  # A date has a day and a year.
  some <- grep("[0-9].*[0-9]{2}", low)
  if (length(some) < length(low)) {
    if (length(some)) out[some] <- .pdf_label_date(low[some])
    return(out)
  }
  num <- regmatches(low, regexec("\\b([0-9]{1,2})[-./]([0-9]{1,2})(?:[-./]| (?=(?:19|20)[0-9]{2}))((?:19|20)?[0-9]{2})\\b", low, perl = TRUE))
  words <- regmatches(low, regexec(paste0("\\b([0-9]{1,2})\\.? ?", .PDF_MONTH_WORD, " ?((19|20)[0-9]{2})\\b"), low))
  for (i in which(lengths(num) > 0 | lengths(words) > 0)) {
    if (length(num[[i]])) {
      y <- as.integer(num[[i]][4])
      d <- c(as.integer(num[[i]][2]), as.integer(num[[i]][3]), if (y < 100) 2000L + y else y)
    } else {
      w <- words[[i]]
      m <- .PDF_MONTH_NAMES[substr(gsub("[^a-z\u00e6\u00f8\u00e5]", "", w[3]), 1, 3)]
      d <- c(as.integer(w[2]), as.integer(m), as.integer(w[length(w) - 1L]))
    }
    if (!anyNA(d)) out[i] <- as.Date(sprintf("%04d-%02d-%02d", d[3], d[2], d[1]), format = "%Y-%m-%d")
  }
  out
}

# The same day so many years later; the end of a month stays the end of one,
# so that the year to the end of February is that in a leap year too.
.pdf_years_later <- function(d, y) {
  d <- as.Date(d)
  y <- rep_len(as.integer(y), length(d))
  out <- rep(as.Date(NA), length(d))
  ok <- !is.na(d) & !is.na(y)
  if (!any(ok)) return(out)
  lt <- as.POSIXlt(d[ok])
  first <- as.Date(sprintf("%04d-%02d-01", lt$year + 1900L + y[ok], lt$mon + 1L))
  last <- as.Date(.pdf_months_later(first, 1L), origin = "1970-01-01") - 1
  month_end <- as.integer(format(d[ok] + 1, "%d")) == 1L
  out[ok] <- pmin(first + lt$mday - 1L, last)
  out[ok][month_end] <- last[month_end]
  out
}

# The first of the month m months after the month of d.
.pdf_months_later <- function(d, m) {
  d <- as.Date(d)
  m <- rep_len(as.integer(m), length(d))
  out <- rep(NA_real_, length(d))
  ok <- !is.na(d) & !is.na(m)
  if (!any(ok)) return(out)
  lt <- as.POSIXlt(d[ok])
  mo <- lt$mon + m[ok]
  out[ok] <- as.numeric(as.Date(sprintf("%04d-%02d-01", lt$year + 1900L + mo %/% 12L, mo %% 12L + 1L)))
  out
}

