# The income statement as far down as it goes
#
# A statement says staff costs; its note says wages and pensions; a note to
# the note may say more. For analysis the most detailed figures are wanted,
# but only where they are the line: a note that does not come to its line
# tells something else, or was misread, and taking it would break the sum.
# So a line is replaced by the lines of its note only where they add up to it,
# and the result is a set of figures that adds up to the result for the year,
# as far down as the report goes.

#' The income statement in full detail, and what passed
#'
#' @description
#' The income statement of each report with every line replaced by the lines
#' of its note, and those by the lines of theirs, as far down as they go, so
#' that the details add up to the result for the year; and beside it, for
#' each report, what passed and what failed.
#'
#' A line is replaced by its note only where the lines of the note add up to
#' it. A note that tells a part of its line, or another thing, or that was
#' read wrong, is left out and the line stands as printed; `status` names it.
#' So the details always come to the statement's own lines, and these to the
#' result, wherever the statement itself adds up.
#'
#' @section Why it exists:
#' [pdf_lines()] gives every fact, statement and notes alike, and the totals
#' of notes beside their lines: summed as they are, they count the same
#' amount twice. Taking only the lines that add up, and each at the lowest
#' level that does, gives a table that can be summed, pivoted or put beside
#' another company's without knowing how either report was set out.
#'
#' @param x What [read_pdf_accounts()] returned.
#' @param scenario `"actual"` (default), `"budget"` or `"variance"`.
#' @param comparative Also the earlier years printed beside a report's own,
#'   where no report of their own was read? By default only the year each
#'   report is for. A statement is always set out as one report printed it,
#'   as the next report may print last year with other lines.
#'
#' @return A list of two tibbles:
#' \describe{
#'   \item{`status`}{one row per company, year and basis: `copies` (the
#'     number of reports for it that were read; the same report read twice,
#'     as a draft and the signed copy, is set out once, from the best: the
#'     verified, then the one whose statement adds up), `differ` (do those
#'     copies give other figures, as a draft and the final report? Which is
#'     the last cannot be told from them; a warning names them), `verified` and
#'     `failed` as in [read_pdf_accounts()], `income` (does the statement add
#'     up?), `notes` (do the notes come to their lines: `"add up"`, `"do not
#'     add up"` or `"none"`), `details` (the rows in `lines` but the result),
#'     `expanded` (statement lines replaced by their notes), `kept`
#'     (statement lines with a note that does not come to them, and so kept
#'     as printed, by name), `result`, `adds_up` (do the details come to
#'     the result? `FALSE` where no income statement was read), `difference`,
#'     `unverified` (details that are not verified), and `file` (the report
#'     set out).}
#'   \item{`lines`}{one row per figure: the key and `basis`, `scenario`,
#'     `kind` (`"detail"`, or `"result"` for the result for the year),
#'     `depth` (0 a line of the statement, 1 of its note, 2 of a note to
#'     that), `statement_line` (the line of the statement it is part of),
#'     `detail_1` (the line of its note), `detail_2` (of the note to that),
#'     and so on as deep as any goes, `NA` below the depth of a figure;
#'     then `label` (its own line),
#'     `element`, `value`, `verified`, `confirmed`, `note`, `page` and
#'     `file`. The details add up to the result where `adds_up` is `TRUE`.}
#' }
#'
#' @seealso [pdf_lines()] for every fact, [pdf_panel()] for named variables,
#'   [read_pdf_accounts()] for what is read.
#' @examples
#' \dontrun{
#' a <- read_pdf_accounts("internt")
#' d <- pdf_income_detail(a)
#' d$status
#'
#' # The details of the reports that add up, and the result
#' ok <- d$status[d$status$adds_up, c("cvr", "name", "period_end")]
#' x <- merge(d$lines, ok)
#' x[c("name", "period_end", "statement_line", "detail_1", "detail_2", "value")]
#'
#' # They come to the result
#' tapply(x$value[x$kind == "detail"], x$name[x$kind == "detail"], sum)
#' }
#' @export
pdf_income_detail <- function(x, scenario = "actual", comparative = FALSE) {
  if (!is.list(x) || !all(c("reports", "accounts", "checks") %in% names(x)))
    cli::cli_abort("{.arg x} must be what {.fn read_pdf_accounts} returned.")
  scenario <- match.arg(scenario, c("actual", "budget", "variance"))
  if (!isTRUE(comparative) && !isFALSE(comparative))
    cli::cli_abort("{.arg comparative} must be {.code TRUE} or {.code FALSE}.")

  l <- pdf_lines(x, scenario)
  l <- l[l$statement == "income" & !is.na(l$period_start) & is.na(l$member), , drop = FALSE]
  r <- x$reports
  ch <- x$checks
  # The same report read twice, as the copy for the board and the signed
  # one, is one report: the best of them, the others counted.
  r <- r[order(!r$verified %in% TRUE, !r$income %in% "adds up", -r$figures), , drop = FALSE]
  who_r <- paste(ifelse(is.na(r$cvr), paste0("name:", r$name), r$cvr), r$period_end)
  copies <- as.vector(table(who_r)[who_r])
  # Copies with other figures, as a draft and the final report: which is the
  # last cannot be told from the figures, so it is said.
  acc <- x$accounts
  own <- acc$statement %in% "income" & acc$part %in% "statement" &
    acc$year %in% as.integer(format(r$period_end[match(acc$id, r$id)], "%Y"))
  figs <- vapply(r$id, function(i) paste(sort(acc$value[own & acc$id %in% i]), collapse = " "), "")
  differ <- as.vector(tapply(figs, who_r, function(z) length(unique(z)) > 1)[who_r])
  keep <- !duplicated(who_r)
  if (any(differ[keep])) {
    d <- r[keep & differ, , drop = FALSE]
    cli::cli_warn(c(
      "{nrow(d)} compan{?y has/ies have} reports for the same year with other figures:",
      stats::setNames(sprintf("%s %s: set out from %s", d$name, format(d$period_end), basename(d$file)),
                      rep("*", nrow(d))),
      "i" = "A draft and the final report? Leave the draft out, or see {.field file} in {.field status}."))
  }
  differ <- differ[keep]
  r <- r[keep, , drop = FALSE]
  copies <- copies[keep]
  rows <- list()
  stat <- list()
  for (k in seq_len(nrow(r))) {
    who <- if (is.na(r$cvr[k])) is.na(l$cvr) & l$name %in% r$name[k] else l$cvr %in% r$cvr[k]
    mine <- l[who, , drop = FALSE]
    # A statement is set out as one report printed it: the next report may
    # have other lines for the same year. Earlier years only where no report
    # of their own was read.
    mine <- mine[mine$report_end %in% r$period_end[k], , drop = FALSE]
    ends <- r$period_end[k]
    # A report whose period was read wrong: its own year is the last it prints.
    printed <- mine$period_end[mine$part == "statement"]
    if (length(printed) && !ends %in% printed) ends <- max(printed)
    if (comparative) {
      read_ends <- x$reports$period_end[if (is.na(r$cvr[k])) x$reports$name %in% r$name[k] else x$reports$cvr %in% r$cvr[k]]
      ends <- c(ends, setdiff(unique(mine$period_end[mine$part == "statement"]), read_ends))
    }
    ends <- sort(ends[!is.na(ends)], decreasing = TRUE)
    nb <- ch$ok[ch$id == r$id[k] & ch$check == "notes add up"]
    notes <- if (!length(nb) || is.na(nb)) "none" else if (nb) "add up" else "do not add up"
    before <- length(stat)
    # Over the positions, as a loop over dates loses their class.
    for (j in seq_along(ends)) for (b in unique(mine$basis)) {
      e <- ends[j]
      d <- mine[mine$period_end == e & mine$basis == b, , drop = FALSE]
      s <- d[d$part == "statement", , drop = FALSE]
      if (!nrow(s)) next
      s <- s[order(s$line), , drop = FALSE]
      # The last line is the result, whether it was read as a sum or not.
      res <- s[nrow(s), , drop = FALSE]
      out <- .pdf_detail_one(s[-nrow(s), , drop = FALSE], d[d$part == "note", , drop = FALSE])
      det <- out$lines
      res_row <- .pdf_detail_row(res, "result", 0L, res$label, res$label)
      tol <- .pdf_detail_room(c(det$value, res$value))
      diff <- sum(det$value) - res$value
      rows[[length(rows) + 1L]] <- rbind(det, res_row)
      stat[[length(stat) + 1L]] <- data.frame(
        cvr = r$cvr[k], name = r$name[k], period_start = res$period_start, period_end = e,
        basis = b, copies = copies[k], differ = differ[k], verified = r$verified[k], failed = r$failed[k], income = r$income[k],
        notes = notes, details = nrow(det), expanded = out$expanded,
        kept = if (length(out$kept)) paste(out$kept, collapse = "; ") else NA_character_,
        result = res$value, adds_up = abs(diff) <= tol, difference = diff,
        unverified = sum(!det$verified), file = r$file[k], stringsAsFactors = FALSE)
    }
    # A report with no income statement read is told of too.
    if (length(stat) == before)
      stat[[length(stat) + 1L]] <- data.frame(
        cvr = r$cvr[k], name = r$name[k], period_start = r$period_start[k], period_end = r$period_end[k],
        basis = NA_character_, copies = copies[k], differ = differ[k], verified = r$verified[k], failed = r$failed[k], income = r$income[k],
        notes = notes, details = 0L, expanded = 0L, kept = NA_character_, result = NA_real_,
        adds_up = FALSE, difference = NA_real_, unverified = 0L, file = r$file[k], stringsAsFactors = FALSE)
  }
  lines <- if (length(rows)) do.call(rbind, rows) else .pdf_detail_row(l[0, , drop = FALSE], character(), integer(), character(), character())
  status <- if (length(stat)) do.call(rbind, stat) else data.frame(
    cvr = character(), name = character(), period_start = as.Date(character()),
    period_end = as.Date(character()), basis = character(), copies = integer(), differ = logical(), verified = logical(),
    failed = character(), income = character(), notes = character(), details = integer(),
    expanded = integer(), kept = character(), result = numeric(), adds_up = logical(),
    difference = numeric(), unverified = integer(), file = character(), stringsAsFactors = FALSE)
  lines <- .pdf_detail_columns(lines)
  rownames(lines) <- NULL
  rownames(status) <- NULL
  list(status = tibble::as_tibble(status), lines = tibble::as_tibble(lines))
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

# Lines of a note that tell of a part of the sum, or are no amount.
.PDF_ASIDE <- paste0("^\\W*(heraf|hvoraf|deraf|herunder|of which|including|af dette)\\b|\\bantal\\b|number of|",
                     "^\\W*gennemsnitlig|^\\W*average")

# The room for rounding where figures in thousands are added up.
.pdf_detail_room <- function(v) {
  v <- v[!is.na(v) & v != 0]
  if (length(v) && all(v %% 1000 == 0)) 500 * length(v) + 1 else max(1.01, 0.01 * length(v))
}

.pdf_detail_row <- function(f, kind, depth, top, path) {
  data.frame(cvr = f$cvr, name = f$name, period_start = f$period_start, period_end = f$period_end,
             basis = f$basis, scenario = f$scenario, kind = rep(kind, nrow(f)), depth = rep(depth, nrow(f)),
             statement_line = rep(top, length.out = nrow(f)), path = rep(path, length.out = nrow(f)),
             label = f$label, element = f$element, value = f$value, verified = f$verified,
             confirmed = f$confirmed, note = f$note, page = f$page, file = f$file,
             stringsAsFactors = FALSE)
}

# One statement, its lines replaced by their notes where these add up.
.pdf_detail_one <- function(s, n) {
  expanded <- 0L
  kept <- character()
  # The lines of a note to `label` at `level` that come to `value`, if any.
  note_for <- function(label, level, value) {
    m <- n[n$level == level & n$explains %in% label & n$role %in% "line", , drop = FALSE]
    if (!nrow(m)) return(list(rows = NULL, had = FALSE))
    # A line may have its note twice, from two documents: each by itself.
    for (g in split(seq_len(nrow(m)), paste(m$note, m$heading, m$file))) {
      z <- m[g, , drop = FALSE]
      z <- z[order(z$line), , drop = FALSE]
      # Added from the top until they come to the line: what stands after
      # it, as the number of employees or the fee to the board, is told
      # beside the sum and is no part of it, and so is a line of which.
      part <- which(!grepl(.PDF_ASIDE, tolower(z$label)))
      if (!length(part)) next
      run <- cumsum(z$value[part])
      room <- vapply(seq_along(part), function(i) .pdf_detail_room(c(z$value[part[seq_len(i)]], value)), 1)
      hit <- which(abs(run - value) <= room)
      if (length(hit)) return(list(rows = z[part[seq_len(hit[1])], , drop = FALSE], had = TRUE))
    }
    list(rows = NULL, had = TRUE)
  }
  down <- function(f, depth, top, path) {
    z <- note_for(f$label, depth + 1L, f$value)
    if (is.null(z$rows)) {
      if (z$had && depth == 0L) kept <<- c(kept, f$label)
      return(.pdf_detail_row(f, "detail", depth, top, path))
    }
    if (depth == 0L) expanded <<- expanded + 1L
    do.call(rbind, lapply(seq_len(nrow(z$rows)), function(i) {
      g <- z$rows[i, , drop = FALSE]
      down(g, depth + 1L, top, paste(path, g$label, sep = "\r"))
    }))
  }
  leaf <- s[s$role %in% "line", , drop = FALSE]
  lines <- do.call(rbind, lapply(seq_len(nrow(leaf)), function(i)
    down(leaf[i, , drop = FALSE], 0L, leaf$label[i], leaf$label[i])))
  if (is.null(lines)) lines <- .pdf_detail_row(s[0, , drop = FALSE], character(), integer(), character(), character())
  list(lines = lines, expanded = expanded, kept = unique(kept))
}
