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
#' Each detail has its place twice: where the report printed it (`depth`,
#' `statement_line`, `detail_1` and on), and in one plan for all reports
#' (`level_1`, `level_2` and on), so that the staff costs are at one level
#' whatever the report. See the section on levels in [pdf_extract()].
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
#' @param place Where lines with names of the company's own belong in the
#'   levels, as `c("Fremmed arbejde" = "Vareforbrug")`; see [pdf_extract()].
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
#'     `unverified` (details that are not verified), `by_place` (details
#'     whose level was told only by where they stand and their sign), and
#'     `file` (the report set out).}
#'   \item{`lines`}{one row per figure: the key and `basis`, `scenario`,
#'     `statement` (`"income"`, `"assets"` or `"liabilities"`), `kind`
#'     (`"detail"`, or `"total"` for the result for the year or the total of
#'     a side of the balance sheet), `depth` (0 a line of the statement, 1 of
#'     its note, 2 of a note to that), `statement_line` (the line of the
#'     statement it is part of), `detail_1` (the line of its note), `detail_2`
#'     (of the note to that), and so on as deep as any goes, `NA` below the
#'     depth of a figure; `level_1` (the group), `level_2` (the line of the
#'     act), `level_3` and on (what is told under it), the same for every
#'     report, and `placed`, how that was found; then `label` (its own line),
#'     `element`, `value`,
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
                       comparative = FALSE, place = NULL) {
  if (!is.list(x) || !all(c("reports", "accounts", "checks") %in% names(x)))
    cli::cli_abort("{.arg x} must be what {.fn pdf_verify} returned.")
  statement <- .one_of(statement, c("income", "balance", "cash_flow"), arg = "statement")
  scenario <- .one_of(scenario, c("actual", "budget", "variance"), arg = "scenario")
  if (!isTRUE(comparative) && !isFALSE(comparative))
    cli::cli_abort("{.arg comparative} must be {.code TRUE} or {.code FALSE}.")
  if (length(place)) .level_target(place, .level_plan(statement))
  # Each report as it printed it: its own places, with what is known of each fact.
  .pdf_detail_of(x, pdf_lines(x, scenario, .places = TRUE), statement, comparative, place, tell = TRUE)
}

# The same from the lines, where the caller has them already. With `tell`,
# copies of a report that give other figures are warned of.
#
# The lines are worked on by their row numbers and set up as a table once, at
# the end: a table for each figure took most of the time this step had.
.pdf_detail_of <- function(x, l, statement, comparative = FALSE, place = NULL, tell = FALSE) {
  sides <- switch(statement, income = "income", balance = c("assets", "liabilities"), cash_flow = "cash flow")
  # A flow is over the year; the balance sheet is at its end.
  l <- l[l$statement %in% sides & is.na(l$member) & (statement != "income" | !is.na(l$period_start)), , drop = FALSE]
  L <- .pdf_detail_lines(l)
  r <- .pdf_detail_reports(x, statement, sides, tell)
  others <- r$others
  r <- r$reports
  nb <- x$checks[x$checks$check == "notes add up", c("id", "ok")]
  nb <- nb$ok[match(r$id, nb$id)]
  notes <- ifelse(is.na(nb), "none", ifelse(nb, "add up", "do not add up"))
  by_id <- split(seq_along(L$id), L$id)
  read_end <- as.numeric(x$reports$period_end)
  rows <- list()
  stat <- list()
  for (k in seq_len(nrow(r))) {
    mine <- by_id[[as.character(r$id[k])]]
    # Not from a draft: copies that give other figures are not one report.
    theirs <- if (r$differ[k]) integer() else
      unlist(by_id[as.character(setdiff(others[[r$who[k]]], r$id[k]))], use.names = FALSE)
    theirs <- theirs[L$is_note[theirs]]
    # A statement is set out as one report printed it: the next report may
    # have other lines for the same year. Earlier years only where no report
    # of their own was read.
    ends <- as.numeric(r$period_end[k])
    # A report whose period was read wrong: its own year is the last it prints.
    printed <- L$end[mine[!L$is_note[mine]]]
    if (length(printed) && !ends %in% printed) ends <- max(printed)
    if (comparative) {
      of <- if (is.na(r$cvr[k])) x$reports$name %in% r$name[k] else x$reports$cvr %in% r$cvr[k]
      ends <- c(ends, setdiff(unique(printed), read_end[of]))
    }
    ends <- sort(ends[!is.na(ends)], decreasing = TRUE)
    before <- length(stat)
    for (e in ends) for (b in unique(L$basis[mine])) {
      d <- mine[L$end[mine] == e & L$basis[mine] == b]
      got <- lapply(sides, function(side) {
        s <- d[L$statement[d] == side & !L$is_note[d]]
        if (!length(s)) return(NULL)
        s <- s[order(L$line[s])]
        n <- d[L$statement[d] == side & L$is_note[d]]
        if (side == "cash flow") return(.pdf_detail_cash(L, s, mine, n, e, b))
        # The last line is the total, whether it was read as a sum or not.
        tot <- s[length(s)]
        t <- theirs[L$end[theirs] == e & L$basis[theirs] == b & L$statement[theirs] == side]
        lent <- .pdf_detail_lend(L, n, t, s)
        out <- .pdf_detail_one(L, s[-length(s)], lent$rows, lent$explains, residual = side == "income")
        det <- out$lines
        diff <- sum(det$value) - L$value[tot]
        list(lines = list(det, .pdf_detail_row(L, tot, "total")), det = det, total = L$value[tot],
             start = L$start[tot], expanded = out$expanded, kept = out$kept, residuals = out$residuals,
             ok = abs(diff) <= .pdf_detail_room(c(det$value, L$value[tot])), diff = diff)
      })
      got <- got[!vapply(got, is.null, NA)]
      if (!length(got)) next
      totals <- vapply(got, function(g) g$total, 1)
      diffs <- vapply(got, `[[`, 1, "diff")
      ok <- all(vapply(got, `[[`, NA, "ok"))
      if (statement == "balance") {
        # Both sides, and the two the same.
        ok <- ok && length(got) == 2 && abs(totals[1] - totals[2]) <= .pdf_detail_room(totals)
        diffs <- c(diffs, if (length(got) == 2) totals[1] - totals[2])
      }
      for (g in got) rows <- c(rows, g$lines)
      kept <- unique(unlist(lapply(got, `[[`, "kept")))
      stat[[length(stat) + 1L]] <- list(
        k = k, start = got[[1]]$start, end = e, basis = b,
        details = sum(vapply(got, function(g) length(g$det$row), 1L)),
        expanded = sum(vapply(got, `[[`, 1L, "expanded")), residual = sum(vapply(got, `[[`, 1L, "residuals")),
        kept = if (length(kept)) paste(kept, collapse = "; ") else NA_character_, total = totals[1],
        adds_up = ok, difference = diffs[which.max(abs(diffs))],
        unverified = sum(vapply(got, function(g) sum(!g$det$verified), 1L)))
    }
    # A report with the statement not read is told of too.
    if (length(stat) == before) stat[[length(stat) + 1L]] <- list(
      k = k, start = as.numeric(r$period_start[k]), end = as.numeric(r$period_end[k]), basis = NA_character_,
      details = 0L, expanded = 0L, residual = 0L, kept = NA_character_, total = NA_real_, adds_up = FALSE,
      difference = NA_real_, unverified = 0L)
  }
  lines <- .pdf_detail_columns(.pdf_detail_table(l, rows), statement, place)
  s <- as.data.frame(data.table::rbindlist(stat))
  if (!nrow(s)) s <- data.frame(k = integer(), start = numeric(), end = numeric(), basis = character(),
                                details = integer(), expanded = integer(), residual = integer(), kept = character(),
                                total = numeric(), adds_up = logical(), difference = numeric(), unverified = integer())
  k <- s$k
  day <- function(v) as.Date(v, origin = "1970-01-01")
  status <- data.frame(cvr = r$cvr[k], name = r$name[k], period_start = day(s$start), period_end = day(s$end),
                       basis = s$basis, copies = r$copies[k], differ = r$differ[k], verified = r$verified[k],
                       failed = r$failed[k], printed = as.character(r[[statement]][k]), notes = as.character(notes[k]),
                       s[c("details", "expanded", "residual", "kept", "total", "adds_up", "difference", "unverified")],
                       file = r$file[k], stringsAsFactors = FALSE)
  # How many of them were placed by where they stand, and not by a name.
  by <- table(paste(lines$cvr, lines$name, lines$period_end, lines$basis)[lines$placed %in% "place"])
  status$by_place <- as.integer(by[paste(status$cvr, status$name, status$period_end, status$basis)])
  status$by_place[is.na(status$by_place)] <- 0L
  rownames(lines) <- NULL
  rownames(status) <- NULL
  list(status = tibble::as_tibble(status), lines = tibble::as_tibble(lines))
}

# The lines as columns, with what the search for a note asks of each name.
.pdf_detail_lines <- function(l) {
  L <- as.list(as.data.frame(l))
  L$start <- as.numeric(L$period_start)
  L$end <- as.numeric(L$period_end)
  L$is_note <- L$part %in% "note"
  L$el <- ifelse(is.na(L$element), "", L$element)
  names <- unique(L$label[L$is_note])
  low <- tolower(names)
  k <- match(L$label, names)
  # Not in a sum: a note of how a line moved, and a line told beside the others.
  L$moved <- (grepl(.PDF_MOVED, low) | nzchar(.pdf_balance_at(low, rep(NA, length(low)), rep(NA, length(low)))))[k]
  L$aside <- grepl(.PDF_ASIDE, low)[k]
  L$table <- .group_id(L[c("note", "heading", "file")])
  L
}

# The reports to set out: of the same accounts read twice, as the copy for the
# board and the signed one, or the public report and the internal one with the
# costs set out, the best, with the ids of them all in `others`. The best is
# one whose statement adds up, then the one with most lines, then the verified:
# 7 of 8 companies with two reports for a year among 68 internal ones (2026)
# had a public report from the gross profit and an internal one from the
# revenue, and the notes of the longer one are more often against it.
.pdf_detail_reports <- function(x, statement, sides, tell) {
  r <- as.data.frame(x$reports)
  acc <- x$accounts
  own <- which(acc$statement %in% sides & acc$part %in% "statement")
  own <- own[(acc$year[own] == data.table::year(r$period_end[match(acc$id[own], r$id)])) %in% TRUE]
  size <- tabulate(match(acc$id[own], r$id), nrow(r))
  r <- r[order(!r[[statement]] %in% c("adds up", "adds up this year"), -size, !r$verified %in% TRUE,
               -r$figures), , drop = FALSE]
  r$who <- paste(ifelse(is.na(r$cvr), paste0("name:", r$name), r$cvr), r$period_end)
  others <- split(r$id, r$who)
  r$copies <- as.vector(table(r$who)[r$who])
  # Copies with other figures for the lines they both print, as a draft and
  # the final report: which is the last cannot be told from the figures, so
  # it is said. Lines one of them has and the other not are no difference.
  r$differ <- rep(FALSE, nrow(r))
  if (any(r$copies > 1)) {
    mine <- as.data.frame(acc[own[acc$id[own] %in% r$id[r$copies > 1]], c("id", "label", "value", "unit")])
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
    for (w in unique(r$who[r$copies > 1])) r$differ[r$who == w] <- apart(r$id[r$who == w])
  }
  r <- r[!duplicated(r$who), , drop = FALSE]
  if (tell && any(r$differ)) {
    d <- r[r$differ, , drop = FALSE]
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
  list(reports = r, others = others)
}

# The cash flow: what flowed over the year, line by line, comes to the cash at
# its end less the cash at its start. Where neither is printed, the flows come
# to the last of them, the change in cash.
.pdf_detail_cash <- function(L, s, mine, n, e, b) {
  flows <- s[!is.na(L$start[s])]
  if (!length(flows)) return(NULL)
  first <- L$start[flows[1]]
  at <- mine[!L$is_note[mine] & is.na(L$start[mine]) & L$basis[mine] == b]
  at <- at[order(L$line[at])]
  opening <- at[L$end[at] == first - 1][1]
  closing <- at[L$end[at] == e]
  closing <- closing[length(closing)]
  if (length(closing) && !is.na(opening) && !is.na(L$value[opening])) {
    # The cash at the start, where recognition lost the day before the month,
    # is no flow: "Likvider januar 2020" for "Likvider 1. januar 2020".
    last <- flows[length(flows)]
    if (grepl("likvid|cash|liquid", tolower(L$label[last])) && L$value[last] %in% L$value[opening])
      flows <- flows[-length(flows)]
    out <- .pdf_detail_one(L, flows, n, L$explains[n])
    total <- L$value[closing] - L$value[opening]
    # The cash at the start belongs to the year it starts.
    lines <- list(.pdf_detail_row(L, opening, "opening", start = first, end = e), out$lines,
                  .pdf_detail_row(L, closing, "closing", start = first))
    start <- first
  } else {
    last <- flows[length(flows)]
    out <- .pdf_detail_one(L, flows[-length(flows)], n, L$explains[n])
    total <- L$value[last]
    lines <- list(out$lines, .pdf_detail_row(L, last, "total"))
    start <- L$start[last]
  }
  det <- out$lines
  diff <- sum(det$value) - total
  list(lines = lines, det = det, total = total, start = start, expanded = out$expanded, kept = out$kept,
       residuals = out$residuals, ok = abs(diff) <= .pdf_detail_room(c(det$value, total)), diff = diff)
}

# The notes `n` of the copy set out, with those of another copy of the same
# accounts, `t`, to the lines it has no note to: a note to a line of the
# statement is to the line as this copy names it, and is taken only where it
# comes to this copy's amount (.pdf_detail_one), so a note that is of other
# figures stays out. Each figure keeps the file and page it was read on.
.pdf_detail_lend <- function(L, n, t, s) {
  if (!length(t)) return(list(rows = n, explains = L$explains[n]))
  key <- .pdf_label_key
  t <- t[!paste(L$level[t], key(L$explains[t])) %in% paste(L$level[n], key(L$explains[n]))]
  to <- L$explains[t]
  top <- which(L$level[t] == 1L)
  m <- match(key(to[top]), key(L$label[s]))
  to[top] <- ifelse(is.na(m), to[top], L$label[s][m])
  list(rows = c(n, t), explains = c(L$explains[n], to))
}

# The way down from the line of the statement, a column for each step:
# detail_1 the line of its note, detail_2 of the note to that, and so on.
# Before them the levels that are the same for every report (utils_levels.R).
.pdf_detail_columns <- function(lines, what, place = NULL) {
  steps <- .level_split(lines$path)
  deep <- max(2L, length(steps) - 1L)
  cols <- lapply(seq_len(deep), function(k)
    if (length(steps) > k) steps[[k + 1L]] else rep(NA_character_, nrow(lines)))
  names(cols) <- paste0("detail_", seq_len(deep))
  levels <- .levels(lines, what, place)
  hidden <- c("path", "els", "over", "zone")
  first <- seq_len(match("depth", names(lines)) - 1L)
  printed <- c("depth", "statement_line")
  cbind(lines[first], levels, lines[printed], as.data.frame(cols, stringsAsFactors = FALSE),
        lines[setdiff(names(lines)[-first], c(printed, hidden))], stringsAsFactors = FALSE)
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

# The same for the first figure of `v`, the first two and so on, each of them
# held against `value`.
.pdf_detail_rooms <- function(v, value) {
  some <- !is.na(v) & v != 0
  one <- !is.na(value) && value != 0
  n <- cumsum(some) + one
  odd <- cumsum(some & v %% 1000 != 0) + (one && value %% 1000 != 0)
  ifelse(n > 0 & odd == 0, 500 * n + 1, pmax(1.01, 0.5 * n))
}

# Rows of the result: which row of the lines each figure is, and what is said
# of it here. `path` is the names on the way down to it and `els` their
# elements, and `over` and `zone` what .level_stand() says of the line of the
# statement it is under.
.pdf_detail_row <- function(L, i, kind, depth = 0L, top = L$label[i], path = L$label[i], els = L$el[i],
                            top_element = L$element[i], value = L$value[i], verified = L$verified[i],
                            confirmed = L$confirmed[i], label = L$label[i], element = L$element[i], residual = FALSE,
                            over = NA_character_, zone = NA_character_, start = L$start[i], end = L$end[i]) {
  n <- length(i)
  list(row = i, start = rep_len(start, n), end = rep_len(end, n), kind = rep_len(kind, n), depth = rep_len(depth, n),
       top = rep_len(top, n), path = rep_len(path, n), els = rep_len(els, n), over = rep_len(over, n),
       zone = rep_len(zone, n), label = rep_len(label, n), element = rep_len(element, n),
       top_element = rep_len(top_element, n), value = rep_len(value, n), residual = rep_len(residual, n),
       verified = rep_len(verified, n), confirmed = rep_len(confirmed, n))
}

# The rows of the whole result as a table.
.pdf_detail_table <- function(l, rows) {
  l <- as.data.frame(l)
  if (!length(rows)) rows <- list(.pdf_detail_row(.pdf_detail_lines(l[0, , drop = FALSE]), integer(), character()))
  d <- data.table::rbindlist(rows)
  f <- lapply(l[c("cvr", "name", "basis", "scenario", "statement", "note", "page", "file")], `[`, d$row)
  day <- function(v) as.Date(v, origin = "1970-01-01")
  data.frame(cvr = f$cvr, name = f$name, period_start = day(d$start), period_end = day(d$end), basis = f$basis,
             scenario = f$scenario, statement = f$statement, kind = d$kind, depth = d$depth, statement_line = d$top,
             path = d$path, els = d$els, over = d$over, zone = d$zone, label = d$label, element = d$element,
             line_element = d$top_element, value = d$value, residual = d$residual, verified = d$verified,
             confirmed = d$confirmed, note = f$note, page = f$page, file = f$file, stringsAsFactors = FALSE)
}

# One statement, its lines `s` replaced by their notes where these add up, and
# with `residual`, where a note ends in its line without adding up to it. `n`
# are the rows of the notes, and `explains` the line each is a note to.
.pdf_detail_one <- function(L, s, n, explains, residual = FALSE) {
  expanded <- 0L
  kept <- character()
  residuals <- 0L
  is_line <- L$role[n] %in% "line"
  to <- paste(L$level[n], explains, sep = "\r")[is_line]
  n <- n[is_line]
  # The lines of a note to `label` at `level` that come to `value`, if any.
  note_for <- function(label, level, value) {
    m <- n[to == paste(level, label, sep = "\r")]
    if (!length(m)) return(NULL)
    had <- FALSE
    short <- NULL
    # A line may have its note twice, from two documents: each by itself.
    for (g in unique(L$table[m])) {
      z <- m[L$table[m] == g]
      if (any(L$moved[z])) next
      had <- TRUE
      z <- z[order(L$line[z])]
      # Added from the top until they come to the line: what stands after
      # it, as the number of employees or the fee to the board, is told
      # beside the sum and is no part of it, and so is a line of which.
      z <- z[!L$aside[z]]
      if (!length(z)) next
      v <- L$value[z]
      hit <- which(abs(cumsum(v) - value) <= .pdf_detail_rooms(v, value))
      if (length(hit)) {
        z <- z[seq_len(hit[1])]
        return(list(rows = z, value = L$value[z], verified = L$verified[z]))
      }
      if (residual && is.null(short)) short <- .pdf_note_short(L, z, value)
    }
    # No note comes to the line, but one ends in it: a summing error in
    # the note, or a line of it not read.
    if (!is.null(short)) return(short)
    if (had) list(rows = integer()) else NULL
  }
  out <- list()
  add <- function(...) out[[length(out) + 1L]] <<- .pdf_detail_row(L, ...)
  # From a line of the statement down, as far as its notes come to it.
  down <- function(i, value, verified, depth, path, els, at) {
    z <- note_for(L$label[i], depth + 1L, value)
    if (!length(z$rows)) {
      if (!is.null(z) && depth == 0L) kept <<- c(kept, L$label[i])
      return(add(i, "detail", depth, at$label, path, els, at$element, value, verified, over = at$over, zone = at$zone))
    }
    if (depth == 0L) expanded <<- expanded + 1L
    for (q in seq_along(z$rows)) {
      g <- z$rows[q]
      down(g, z$value[q], z$verified[q], depth + 1L, paste(path, L$label[g], sep = "\r"),
           paste(els, L$el[g], sep = "\r"), at)
    }
    if (is.null(z$rest)) return()
    residuals <<- residuals + 1L
    # Worked out, not printed; the specification is not independently reconciled.
    add(z$rest, "detail", depth + 1L, at$label, paste(path, .RESIDUAL, sep = "\r"), paste0(els, "\r"), at$element,
        value - sum(z$value), FALSE, FALSE, .RESIDUAL, NA_character_, TRUE, over = at$over, zone = at$zone)
  }
  leaf <- s[L$role[s] %in% "line"]
  if (!length(leaf)) return(list(lines = .pdf_detail_row(L, integer(), character()), expanded = 0L, kept = kept,
                                 residuals = 0L))
  stand <- .level_stand(lapply(L[c("statement", "label", "element", "role", "value", "under")], `[`, s),
                        switch(L$statement[s[1]], income = "income", `cash flow` = "cash_flow", "balance"))
  stand <- lapply(stand, `[`, L$role[s] %in% "line")
  noted <- paste(1L, L$label[leaf], sep = "\r") %in% to
  # Those with no note stand as they are, all at once.
  for (g in split(seq_along(leaf), cumsum(noted | c(FALSE, utils::head(noted, -1))))) {
    i <- leaf[g]
    if (noted[g[1]]) {
      down(i, L$value[i], L$verified[i], 0L, L$label[i], L$el[i],
           list(label = L$label[i], element = L$element[i], over = stand$over[g], zone = stand$zone[g]))
    } else add(i, "detail", over = stand$over[g], zone = stand$zone[g])
  }
  list(lines = lapply(data.table::rbindlist(out), identity), expanded = expanded, kept = unique(kept), residuals = residuals)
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
# The rows of its lines with their amounts, and the row of its total as `rest`,
# or NULL.
.pdf_note_short <- function(L, z, value) {
  if (is.na(value) || value == 0 || length(z) < 2) return(NULL)
  v <- L$value[z]
  at <- which(seq_along(z) >= 2 & !is.na(v) & abs(abs(v) - abs(value)) <= .pdf_detail_room(c(v, value)))
  if (!length(at)) return(NULL)
  own <- seq_len(at[1] - 1L)
  if (anyNA(v[own])) return(NULL)
  list(rows = z[own], value = if (sign(v[at[1]]) != sign(value)) -v[own] else v[own],
       verified = rep(FALSE, length(own)), rest = z[at[1]])
}
