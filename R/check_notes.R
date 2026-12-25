# Do the notes add up
#
# Two places outside the statements are sums as well: the notes that itemise a
# line of the income statement -- staff costs into wages, pensions and social
# security, the finance items, the tax -- and the distribution of the result,
# which is the result for the year divided between dividends, reserves and what
# is carried forward. No line is named here: the taxonomy says what lies under
# what, and any total reported with parts is held against them.
#
# Of 4,304 filings 2,803 have such a total. The parts come to it in 1,554 of
# 1,556 notes on staff costs, 965 of 969 on finance items, 613 of 629 on tax,
# and in 1,856 of the 1,867 distributions that say where the result went.

.NOTE_SUMS <- c("ProposedDistributionOfResults", "DisclosureOfIncomeStatement")

# One row per total that has parts, with what the parts come to.
.check_notes <- function(d) {
  d <- .plain(d, c("file", "basis", "statement", "code", "elementid", "label",
                   "value", "is_line", "balance", "decimals", "abstract",
                   "period", "period_end"))
  d <- d[which(d$statement %in% .NOTE_SUMS & d$is_line %in% TRUE & !is.na(d$value) &
                 !d$abstract %in% TRUE & d$period == d$period_end), , drop = FALSE]
  if (!nrow(d)) return(.NO_NOTES)
  s <- as.data.frame(check_statement(d, by = c("file", "basis")))
  s <- s[!s$verdict %in% c("sides agree", "sides differ"), , drop = FALSE]
  if (!nrow(s)) return(.NO_NOTES)
  # The taxonomy puts the distribution under the notes as well, so its total
  # comes twice. It is the distribution's.
  s <- s[order(match(s$statement, .NOTE_SUMS)), , drop = FALSE]
  s <- s[!duplicated(s[c("file", "basis", "elementid", "total", "specified")]), , drop = FALSE]

  s$adds_up <- s$verdict %in% c("complete", "two groupings")
  s$residual[s$adds_up] <- 0
  open <- which(!s$adds_up)
  if (length(open)) {
    at <- c("file", "basis", "statement")
    rows <- split(seq_len(nrow(d)), .row_key(d[at], sep = "\r"))
    here <- .row_key(s[open, at], sep = "\r")
    for (k in seq_along(open)) {
      j <- open[k]
      g <- d[rows[[here[k]]], , drop = FALSE]
      g <- g[!duplicated(g$code), , drop = FALSE]
      parts <- .nearest_children(g, s$code[j])
      # A proposed dividend of nought and not a word on the rest is no
      # distribution to check: 13 of the 24 that did not add up were that.
      if (all(parts$value == 0) && s$total[j] != 0) {
        s$adds_up[j] <- NA
        next
      }
      top <- match(s$code[j], g$code)
      room <- .room("decimals", c(g$decimals[top], parts$decimals),
                    c(s$total[j], parts$value))
      s$specified[j] <- .nearest_sum(parts$value, s$total[j])
      s$residual[j] <- s$total[j] - s$specified[j]
      s$adds_up[j] <- abs(s$residual[j]) <= room
      if (s$adds_up[j]) s$residual[j] <- 0
    }
  }
  s <- s[!is.na(s$adds_up), names(.NO_NOTES), drop = FALSE]
  rownames(s) <- NULL
  s
}

.NO_NOTES <- data.frame(
  file = character(), basis = character(), statement = character(),
  elementid = character(), label = character(), total = numeric(),
  specified = numeric(), residual = numeric(), adds_up = logical())

# What these amounts come to, each taken with one sign or the other, where that
# is nearest `total`. A part may be written either way: refunds and costs
# carried to the balance sheet are deducted, a loss carried forward is tagged
# below zero by one filer and above it by the next, and some write a whole note
# as costs. With more than ten there is nearly always some way that fits, and
# it would mean nothing, so those are added as they stand.
.nearest_sum <- function(v, total) {
  if (length(v) > 10) return(sum(v))
  sums <- v[1]
  for (x in v[-1]) sums <- c(sums + x, sums - x)
  sums <- c(sum(v), sums, -sums)
  sums[which.min(abs(sums - total))]
}

# Per filing, whether every note adds up, and whether the distribution does,
# with the largest difference of each. For the files given and in that order.
.note_verdicts <- function(notes, basis, files) {
  n <- notes[notes$basis %in% basis, , drop = FALSE]
  one <- function(k) {
    m <- n[k, , drop = FALSE]
    m <- m[order(-abs(m$residual)), , drop = FALSE]
    i <- match(files, m$file)
    list(ok = m$residual[i] == 0, gap = m$residual[i])
  }
  dist <- n$statement == "ProposedDistributionOfResults"
  notes <- one(!dist)
  distribution <- one(dist)
  list(notes_add_up = notes$ok, notes_gap = notes$gap,
       distribution_adds_up = distribution$ok, distribution_gap = distribution$gap)
}
