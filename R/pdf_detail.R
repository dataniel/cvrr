# A statement as far down as it goes
#
# A statement says staff costs; its note says wages and pensions; a note to
# the note may say more. For analysis the most detailed figures are wanted,
# but only where they are the line: a note that does not come to its line
# tells something else, or was misread, and taking it would break the sum.
# So a line is replaced by the lines of its note only where they add up to it,
# and the result is a set of figures that adds up to the total of the
# statement, as far down as the report goes.

#' A statement in full detail, and what passed
#'
#' @description
#' The income statement or the balance sheet of each report with every line
#' replaced by the lines of its note, and those by the lines of theirs, as far
#' down as they go, so that the details add up to the result for the year, or
#' to the total of assets and of liabilities; and beside it, for each report,
#' what passed and what failed.
#'
#' A line is replaced by its note only where the lines of the note add up to
#' it. A note that tells a part of its line, or another thing, or that was
#' read wrong, is left out and the line stands as printed; `status` names it.
#' So the details always come to the statement's own lines, and these to its
#' total, wherever the statement itself adds up.
#'
#' A note to a line of the income statement may end in the line's amount and
#' still not add up to it: the specification may be incomplete, added wrong, or
#' partly unread. The available lines are kept, with a detail
#' named `"Residual"` for the rest of the line, so that the details come to it.
#' The note's own total must agree with the statement line. This is
#' never in the balance sheet or the cash flow, whose notes end in the line's
#' amount by chance more often than they add up wrong. The lines of such a
#' note are not verified, nor is the residual, and `residual` marks it.
#'
#' A note of how a line moved over the year, as the cost and depreciation of
#' fixed assets, is no breakdown of it: that is in [pdf_movements()].
#'
#' @section Why it exists:
#' [pdf_lines()] gives every fact, statement and notes alike, and the totals
#' of notes beside their lines: summed as they are, they count the same
#' amount twice. Taking only the lines that add up, and each at the lowest
#' level that does, gives a table that can be summed, pivoted or put beside
#' another company's without knowing how either report was set out.
#'
#' @param x What [pdf_verify()] returned.
#' @param statement `"income"` (default) or `"balance"`: assets and
#'   liabilities, each to its total, and the two equal.
#' @param scenario `"actual"` (default), `"budget"` or `"variance"`.
#' @param comparative Also the earlier years printed beside a report's own,
#'   where no report of their own was read? By default only the year each
#'   report is for. A statement is always set out as one report printed it,
#'   as the next report may print last year with other lines.
#'
#' @return A list of two tibbles:
#' \describe{
#'   \item{`status`}{one row per company, year and basis: `copies` (the
#'     number of reports for it that were read; the same accounts read twice,
#'     as a draft and the signed copy, or the public report and the internal
#'     one that sets out the costs, are set out once, from the best: one whose
#'     statement adds up, then the one with most lines, then the verified;
#'     a line the best has no note to is set out by the note of another
#'     copy, where that comes to it, and `file` and `page` in `lines` say so),
#'     `differ` (do those copies give other figures for the lines they both
#'     print, as a draft and the final report? Which is the last cannot be
#'     told from them; a warning names them), `verified` and
#'     `failed` as in [pdf_verify()], `printed` (does the statement add
#'     up as printed: `"adds up"`, `"does not add up"`, `"not found"`...),
#'     `notes` (do the notes come to their lines: `"add up"`, `"do not add
#'     up"` or `"none"`), `details` (the rows in `lines` but the totals),
#'     `expanded` (statement lines replaced by their notes), `residual` (of
#'     those, the lines whose note ends in them without adding up, and is made
#'     up by a residual), `kept` (statement
#'     lines with a note that does not come to them, and so kept as printed,
#'     by name), `total` (the result for the year, or the total of assets),
#'     `adds_up` (do the details come to the total, and for the balance sheet
#'     are assets and liabilities equal? `FALSE` where the statement was not
#'     read), `difference` (the largest by which they do not),
#'     `unverified` (details that are not verified), and `file` (the report
#'     set out).}
#'   \item{`lines`}{one row per figure: the key and `basis`, `scenario`,
#'     `statement` (`"income"`, `"assets"` or `"liabilities"`), `kind`
#'     (`"detail"`, or `"total"` for the result for the year or the total of
#'     a side of the balance sheet), `depth` (0 a line of the statement, 1 of
#'     its note, 2 of a note to that), `statement_line` (the line of the
#'     statement it is part of), `detail_1` (the line of its note), `detail_2`
#'     (of the note to that), and so on as deep as any goes, `NA` below the
#'     depth of a figure; then `label` (its own line), `element`, `value`,
#'     `residual` (is it the rest of a line its note does not come to?),
#'     `verified`, `confirmed`, `note`, `page` and `file`. The details of a
#'     statement add up to its total where `adds_up` is `TRUE`.}
#' }
#'
#' @seealso [pdf_movements()] for how fixed assets and equity moved over the
#'   year, [pdf_lines()] for every fact, [pdf_panel()] for named variables,
#'   [pdf_verify()] for what is read.
#' @examples
#' \dontrun{
#' a <- pdf_verify(pdf_text("internt"))
#' d <- pdf_detail(a)
#' d$status
#'
#' # The details of the reports that add up, and the result
#' ok <- d$status[d$status$adds_up, c("cvr", "name", "period_end")]
#' x <- merge(d$lines, ok)
#' x[c("name", "period_end", "statement_line", "detail_1", "detail_2", "value")]
#'
#' # The balance sheet the same way
#' b <- pdf_detail(a, "balance")
#' b$lines[b$lines$statement == "assets", ]
#' }
#' @keywords internal
pdf_detail <- function(x, statement = c("income", "balance", "cash_flow"), scenario = "actual",
                       comparative = FALSE) {
  if (!is.list(x) || !all(c("reports", "accounts", "checks") %in% names(x)))
    cli::cli_abort("{.arg x} must be what {.fn pdf_verify} returned.")
  statement <- match.arg(statement)
  scenario <- match.arg(scenario, c("actual", "budget", "variance"))
  if (!isTRUE(comparative) && !isFALSE(comparative))
    cli::cli_abort("{.arg comparative} must be {.code TRUE} or {.code FALSE}.")
  sides <- switch(statement, income = "income", balance = c("assets", "liabilities"), cash_flow = "cash flow")

  # Each report as it printed it: its own places, with what is known of each fact.
  l <- pdf_lines(x, scenario, .places = TRUE)
  l <- l[l$statement %in% sides & is.na(l$member), , drop = FALSE]
  # A flow is over the year; the balance sheet is at its end.
  if (statement == "income") l <- l[!is.na(l$period_start), , drop = FALSE]
  r <- x$reports
  ch <- x$checks
  acc <- x$accounts
  own <- acc$statement %in% sides & acc$part %in% "statement" &
    acc$year %in% as.integer(format(r$period_end[match(acc$id, r$id)], "%Y"))
  # The same accounts read twice, as the copy for the board and the signed
  # one, or the public report and the internal one with the costs set out,
  # are one report: the best of them, the others counted. The best is one
  # whose statement adds up, then the one with most lines, then the verified:
  # 7 of 8 companies with two reports for a year among 68 internal ones (2026)
  # had a public report from the gross profit and an internal one from the
  # revenue, and the notes of the longer one are more often against it.
  size <- tabulate(match(acc$id[own], r$id), nrow(r))
  r <- r[order(!r[[statement]] %in% c("adds up", "adds up this year"), -size, !r$verified %in% TRUE,
               -r$figures), , drop = FALSE]
  who_r <- paste(ifelse(is.na(r$cvr), paste0("name:", r$name), r$cvr), r$period_end)
  copies <- as.vector(table(who_r)[who_r])
  # Copies with other figures for the lines they both print, as a draft and
  # the final report: which is the last cannot be told from the figures, so
  # it is said. Lines one of them has and the other not are no difference.
  mine <- acc[own, c("id", "label", "value", "unit"), drop = FALSE]
  mine$key <- .pdf_label_key(mine$label)
  mine <- mine[nzchar(mine$key) & !is.na(mine$value), , drop = FALSE]
  apart <- function(ids) {
    s <- lapply(ids, function(i) {
      z <- mine[mine$id %in% i, , drop = FALSE]
      z[!duplicated(z$key), , drop = FALSE]
    })
    for (p in seq_along(s)[-1]) {
      both <- intersect(s[[1]]$key, s[[p]]$key)
      if (!length(both)) return(TRUE)
      a1 <- s[[1]][match(both, s[[1]]$key), ]
      a2 <- s[[p]][match(both, s[[p]]$key), ]
      if (any(abs(a1$value - a2$value) > pmax(1.01, 0.501 * pmax(a1$unit, a2$unit)))) return(TRUE)
    }
    FALSE
  }
  differ <- as.vector(tapply(r$id, who_r, function(ids) length(ids) > 1 && apart(ids))[who_r])
  keep <- !duplicated(who_r)
  if (any(differ[keep])) {
    d <- r[keep & differ, , drop = FALSE]
    # Ten by name, and the rest counted: a run of 1,322 reports may have many.
    shown <- utils::head(d, 10)
    cli::cli_warn(c(
      "{nrow(d)} compan{?y has/ies have} reports for the same year with other figures:",
      stats::setNames(.cli_literal(sprintf("%s %s: set out from %s", shown$name, format(shown$period_end),
                                           basename(shown$file))), rep("*", nrow(shown))),
      if (nrow(d) > 10) c(" " = "... and {nrow(d) - 10} more: see {.field copies} in {.field status}."),
      "i" = "A draft and the final report? Leave the draft out, or see {.field file} in {.field status}."))
  }
  # The other copies of each, whose notes may set out what the best leaves as
  # it is: the public report has a note on the staff costs that the internal
  # one, with its costs set out, may not repeat.
  others <- split(r$id, who_r)
  differ <- differ[keep]
  r <- r[keep, , drop = FALSE]
  who_r <- who_r[keep]
  copies <- copies[keep]
  rows <- list()
  stat <- list()
  for (k in seq_len(nrow(r))) {
    mine <- l[l$id %in% r$id[k], , drop = FALSE]
    # Not from a draft: copies that give other figures are not one report.
    theirs <- if (differ[k]) l[0, , drop = FALSE] else
      l[l$id %in% setdiff(others[[who_r[k]]], r$id[k]) & l$part %in% "note", , drop = FALSE]
    # A statement is set out as one report printed it: the next report may
    # have other lines for the same year. Earlier years only where no report
    # of their own was read.
    ends <- r$period_end[k]
    # A report whose period was read wrong: its own year is the last it prints.
    printed <- mine$period_end[mine$part == "statement"]
    if (length(printed) && !ends %in% printed) ends <- max(printed)
    if (comparative) {
      read_ends <- x$reports$period_end[if (is.na(r$cvr[k])) x$reports$name %in% r$name[k] else x$reports$cvr %in% r$cvr[k]]
      ends <- c(ends, setdiff(unique(printed), read_ends))
    }
    ends <- sort(ends[!is.na(ends)], decreasing = TRUE)
    nb <- ch$ok[ch$id == r$id[k] & ch$check == "notes add up"]
    notes <- if (!length(nb) || is.na(nb)) "none" else if (nb) "add up" else "do not add up"
    base <- data.frame(cvr = r$cvr[k], name = r$name[k], period_start = r$period_start[k],
                       period_end = r$period_end[k], basis = NA_character_, copies = copies[k],
                       differ = differ[k], verified = r$verified[k], failed = r$failed[k],
                       printed = r[[statement]][k], notes = notes, details = 0L, expanded = 0L, residual = 0L,
                       kept = NA_character_, total = NA_real_, adds_up = FALSE, difference = NA_real_,
                       unverified = 0L, file = r$file[k], stringsAsFactors = FALSE)
    before <- length(stat)
    # Over the positions, as a loop over dates loses their class.
    for (j in seq_along(ends)) for (b in unique(mine$basis)) {
      e <- ends[j]
      d <- mine[mine$period_end == e & mine$basis == b, , drop = FALSE]
      got <- lapply(sides, function(side) {
        s <- d[d$statement == side & d$part == "statement", , drop = FALSE]
        if (!nrow(s)) return(NULL)
        s <- s[order(s$line), , drop = FALSE]
        if (side == "cash flow") return(.pdf_detail_cash(s, mine, d, e, b))
        # The last line is the total, whether it was read as a sum or not.
        tot <- s[nrow(s), , drop = FALSE]
        out <- .pdf_detail_one(s[-nrow(s), , drop = FALSE],
                               .pdf_detail_lend(d[d$statement == side & d$part == "note", , drop = FALSE],
                                                theirs[theirs$period_end == e & theirs$basis %in% b &
                                                         theirs$statement == side, , drop = FALSE], s),
                               residual = side == "income")
        det <- out$lines
        diff <- sum(det$value) - tot$value
        list(lines = rbind(det, .pdf_detail_row(tot, "total", 0L, tot$label, tot$label)),
             det = det, total = tot, expanded = out$expanded, kept = out$kept,
             residuals = out$residuals, ok = abs(diff) <= .pdf_detail_room(c(det$value, tot$value)), diff = diff)
      })
      got <- got[!vapply(got, is.null, NA)]
      if (!length(got)) next
      totals <- vapply(got, function(g) g$total$value, 1)
      diffs <- vapply(got, `[[`, 1, "diff")
      ok <- all(vapply(got, `[[`, NA, "ok"))
      if (statement == "balance") {
        # Both sides, and the two the same.
        ok <- ok && length(got) == 2 && abs(totals[1] - totals[2]) <= .pdf_detail_room(totals)
        diffs <- c(diffs, if (length(got) == 2) totals[1] - totals[2])
      }
      for (g in got) rows[[length(rows) + 1L]] <- g$lines
      det <- do.call(rbind, lapply(got, `[[`, "det"))
      kept <- unique(unlist(lapply(got, `[[`, "kept")))
      row <- base
      row$period_start <- got[[1]]$total$period_start
      row$period_end <- e
      row$basis <- b
      row$details <- nrow(det)
      row$expanded <- sum(vapply(got, `[[`, 1L, "expanded"))
      row$residual <- sum(vapply(got, `[[`, 1L, "residuals"))
      row$kept <- if (length(kept)) paste(kept, collapse = "; ") else NA_character_
      row$total <- totals[1]
      row$adds_up <- ok
      row$difference <- diffs[which.max(abs(diffs))]
      row$unverified <- sum(!det$verified)
      stat[[length(stat) + 1L]] <- row
    }
    # A report with the statement not read is told of too.
    if (length(stat) == before) stat[[length(stat) + 1L]] <- base
  }
  lines <- if (length(rows)) do.call(rbind, rows) else
    .pdf_detail_row(l[0, , drop = FALSE], character(), integer(), character(), character())
  status <- if (length(stat)) do.call(rbind, stat) else data.frame(
    cvr = character(), name = character(), period_start = as.Date(character()),
    period_end = as.Date(character()), basis = character(), copies = integer(), differ = logical(),
    verified = logical(), failed = character(), printed = character(), notes = character(),
    details = integer(), expanded = integer(), residual = integer(), kept = character(),
    total = numeric(),
    adds_up = logical(), difference = numeric(), unverified = integer(), file = character(),
    stringsAsFactors = FALSE)
  lines <- .pdf_detail_columns(lines)
  rownames(lines) <- NULL
  rownames(status) <- NULL
  list(status = tibble::as_tibble(status), lines = tibble::as_tibble(lines))
}

# The cash flow: what flowed over the year, line by line, comes to the cash at
# its end less the cash at its start. Where neither is printed, the flows come
# to the last of them, the change in cash.
.pdf_detail_cash <- function(s, mine, d, e, b) {
  flows <- s[!is.na(s$period_start), , drop = FALSE]
  if (!nrow(flows)) return(NULL)
  at <- mine[mine$statement == "cash flow" & mine$part == "statement" & is.na(mine$period_start) &
               mine$basis == b, , drop = FALSE]
  at <- at[order(at$line), , drop = FALSE]
  opening <- at[at$period_end == flows$period_start[1] - 1, , drop = FALSE][1, , drop = FALSE]
  closing <- at[at$period_end == e, , drop = FALSE]
  closing <- closing[nrow(closing), , drop = FALSE]
  notes <- d[d$statement == "cash flow" & d$part == "note", , drop = FALSE]
  if (nrow(closing) && nrow(opening) && !is.na(opening$value)) {
    # The cash at the start, where recognition lost the day before the month,
    # is no flow: "Likvider januar 2020" for "Likvider 1. januar 2020".
    flows <- flows[!(grepl("likvid|cash|liquid", tolower(flows$label)) & flows$value %in% opening$value &
                       seq_len(nrow(flows)) == nrow(flows)), , drop = FALSE]
    out <- .pdf_detail_one(flows, notes)
    det <- out$lines
    total <- closing
    total$value <- closing$value - opening$value
    # The cash at the start belongs to the year it starts.
    opening$period_start <- flows$period_start[1]
    opening$period_end <- e
    closing$period_start <- flows$period_start[1]
    lines <- rbind(.pdf_detail_row(opening, "opening", 0L, opening$label, opening$label), det,
                   .pdf_detail_row(closing, "closing", 0L, closing$label, closing$label))
  } else {
    total <- flows[nrow(flows), , drop = FALSE]
    out <- .pdf_detail_one(flows[-nrow(flows), , drop = FALSE], notes)
    det <- out$lines
    lines <- rbind(det, .pdf_detail_row(total, "total", 0L, total$label, total$label))
  }
  diff <- sum(det$value) - total$value
  list(lines = lines, det = det, total = total, expanded = out$expanded, kept = out$kept,
       residuals = out$residuals,
       ok = abs(diff) <= .pdf_detail_room(c(det$value, total$value)), diff = diff)
}

# The notes `n` of the copy set out, with those of another copy of the same
# accounts, `t`, to the lines it has no note to: a note to a line of the
# statement is to the line as this copy names it, and is taken only where it
# comes to this copy's amount (.pdf_detail_one), so a note that is of other
# figures stays out. Each figure keeps the file and page it was read on.
.pdf_detail_lend <- function(n, t, s) {
  if (!nrow(t)) return(n)
  key <- .pdf_label_key
  t <- t[!paste(t$level, key(t$explains)) %in% paste(n$level, key(n$explains)), , drop = FALSE]
  top <- t$level == 1L
  m <- match(key(t$explains[top]), key(s$label))
  t$explains[top] <- ifelse(is.na(m), t$explains[top], s$label[m])
  rbind(n, t)
}

# The way down from the line of the statement, a column for each step:
# detail_1 the line of its note, detail_2 of the note to that, and so on.
.pdf_detail_columns <- function(lines) {
  steps <- strsplit(lines$path, "\r", fixed = TRUE)
  deep <- max(2L, lengths(steps) - 1L)
  at <- match("path", names(lines))
  cols <- lapply(seq_len(deep), function(k)
    vapply(steps, function(z) if (length(z) > k) z[k + 1L] else NA_character_, ""))
  names(cols) <- paste0("detail_", seq_len(deep))
  cbind(lines[seq_len(at - 1L)], as.data.frame(cols, stringsAsFactors = FALSE),
        lines[-seq_len(at)], stringsAsFactors = FALSE)
}

# What a note leaves out of its line, or added wrong, where the note itself
# says what the line is: the label of the residual detail that makes it up.
.RESIDUAL <- "Residual"

# Lines of a note that tell of a part of the sum, or are no amount.
.PDF_ASIDE <- paste0("^\\W*(heraf|hvoraf|deraf|herunder|of which|including|af dette)\\b|\\bantal\\b|number of|",
                     "^\\W*gennemsnitlig|^\\W*average")
# A note of how a line moved over the year is no breakdown of it.
.PDF_MOVED <- paste0("kostpris|regnskabsm\u00e6ssig v\u00e6rdi|carrying amount|\\bcost\\b|\\btilgang|",
                     "\\bafgang|additions|disposals")

# The room for rounding where figures in thousands are added up.
.pdf_detail_room <- function(v) {
  v <- v[!is.na(v) & v != 0]
  # Each printed amount is rounded to the whole krone or thousand.
  if (length(v) && all(v %% 1000 == 0)) 500 * length(v) + 1 else max(1.01, 0.5 * length(v))
}

.pdf_detail_row <- function(f, kind, depth, top, path, top_element = f$element, residual = FALSE) {
  data.frame(cvr = f$cvr, name = f$name, period_start = f$period_start, period_end = f$period_end,
             basis = f$basis, scenario = f$scenario, statement = f$statement,
             kind = rep(kind, nrow(f)), depth = rep(depth, nrow(f)),
             statement_line = rep(top, length.out = nrow(f)), path = rep(path, length.out = nrow(f)),
             label = f$label, element = f$element,
             line_element = rep(top_element, length.out = nrow(f)), value = f$value,
             residual = rep(residual, length.out = nrow(f)), verified = f$verified,
             confirmed = f$confirmed, note = f$note, page = f$page, file = f$file,
             stringsAsFactors = FALSE)
}

# One statement, its lines replaced by their notes where these add up, and
# with `residual`, where a note ends in its line without adding up to it.
.pdf_detail_one <- function(s, n, residual = FALSE) {
  expanded <- 0L
  kept <- character()
  residuals <- 0L
  # The lines of a note to `label` at `level` that come to `value`, if any.
  note_for <- function(label, level, value) {
    m <- n[n$level == level & n$explains %in% label & n$role %in% "line", , drop = FALSE]
    had <- FALSE
    short <- NULL
    # A line may have its note twice, from two documents: each by itself.
    for (g in split(seq_len(nrow(m)), paste(m$note, m$heading, m$file))) {
      z <- m[g, , drop = FALSE]
      z <- z[order(z$line), , drop = FALSE]
      low <- tolower(z$label)
      if (any(grepl(.PDF_MOVED, low) | grepl(.PDF_AT_START, low) | grepl(.PDF_AT_END, low))) next
      had <- TRUE
      # Added from the top until they come to the line: what stands after
      # it, as the number of employees or the fee to the board, is told
      # beside the sum and is no part of it, and so is a line of which.
      part <- which(!grepl(.PDF_ASIDE, low))
      if (!length(part)) next
      run <- cumsum(z$value[part])
      room <- vapply(seq_along(part), function(i) .pdf_detail_room(c(z$value[part[seq_len(i)]], value)), 1)
      hit <- which(abs(run - value) <= room)
      if (length(hit)) return(list(rows = z[part[seq_len(hit[1])], , drop = FALSE], had = TRUE))
      if (residual && is.null(short)) short <- .pdf_note_short(z, part, value)
    }
    # No note comes to the line, but one ends in it: a summing error in
    # the note, or a line of it not read.
    if (!is.null(short)) return(list(rows = short, had = TRUE))
    list(rows = NULL, had = had)
  }
  down <- function(f, depth, top, path, te = f$element) {
    z <- note_for(f$label, depth + 1L, f$value)
    if (is.null(z$rows)) {
      if (z$had && depth == 0L) kept <<- c(kept, f$label)
      return(.pdf_detail_row(f, "detail", depth, top, path, te))
    }
    if (depth == 0L) expanded <<- expanded + 1L
    rest <- if ("residual" %in% names(z$rows)) z$rows$residual else logical(nrow(z$rows))
    if (any(rest)) residuals <<- residuals + 1L
    do.call(rbind, lapply(seq_len(nrow(z$rows)), function(i) {
      g <- z$rows[i, , drop = FALSE]
      if (rest[i]) return(.pdf_detail_row(g, "detail", depth + 1L, top,
                                          paste(path, g$label, sep = "\r"), te, residual = TRUE))
      down(g, depth + 1L, top, paste(path, g$label, sep = "\r"), te)
    }))
  }
  leaf <- s[s$role %in% "line", , drop = FALSE]
  lines <- do.call(rbind, lapply(seq_len(nrow(leaf)), function(i)
    down(leaf[i, , drop = FALSE], 0L, leaf$label[i], leaf$label[i])))
  if (is.null(lines)) lines <- .pdf_detail_row(s[0, , drop = FALSE], character(), integer(), character(), character())
  list(lines = lines, expanded = expanded, kept = unique(kept), residuals = residuals)
}

# A note to a line of the income statement whose total is the line, with
# the lines above it not coming to it: an incomplete specification, a wrong
# amount, or an unread line. Those lines are the details, and a residual is the
# rest of the line, so that the details still come to it. Two lines at the
# least, one specified amount and its total. The total is the line's amount with
# or without the minus: a note that does not add up has not been given the
# sign of its line (see .pdf_turn_note), and is given it here.
#
# Only the income statement, with the note's own total matching its line.
# An incomplete specification may leave most of that total unexplained, so
# the residual has no upper bound: the note is kept and the residual marked,
# to be looked at by hand where it is large. Under the earlier rule (three
# lines at the least, a residual under half the line), over 342 public
# reports (2020-2024), residuals recovered one staff note: 1 % of the line,
# with the filing showing a digit lost in reading (27,000 for 257,000), so
# the residual is that, and the lines are `verified = FALSE`. The looser
# rule is not yet measured against them. Let loose on the balance sheet and
# the cash flow it
# took 20 notes, none a breakdown of its line: work in progress (the sales
# value less what was invoiced), deferred tax as it moved, the share
# capital as it was paid in. A line of such a note had the line's amount by
# chance, and the residual was from 18 % to 38 times the line.
# The lines of the note, with `residual`, or NULL.
.pdf_note_short <- function(z, part, value) {
  if (is.na(value) || value == 0 || length(part) < 2) return(NULL)
  v <- z$value[part]
  at <- which(seq_along(part) >= 2 & !is.na(v) &
                abs(abs(v) - abs(value)) <= .pdf_detail_room(c(v, value)))
  if (!length(at)) return(NULL)
  at <- at[1]
  rows <- z[part[seq_len(at - 1L)], , drop = FALSE]
  if (anyNA(rows$value)) return(NULL)
  if (sign(v[at]) != sign(value)) rows$value <- -rows$value
  rest <- z[part[at], , drop = FALSE]
  rest$label <- .RESIDUAL
  rest$element <- NA_character_
  rest$value <- value - sum(rows$value)
  # Worked out, not printed; the specification is not independently reconciled.
  rest$verified <- FALSE
  rows$verified <- FALSE
  rest$confirmed <- FALSE
  rows$residual <- FALSE
  rest$residual <- TRUE
  rbind(rows, rest)
}
