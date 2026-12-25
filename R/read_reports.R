#' Read annual reports, checked and corrected
#'
#' From a folder of annual reports to data ready to use, in one call. It reads
#' every XBRL filing, puts right what is demonstrably tagged wrong, runs the
#' checks, and returns the figures as a panel and as the statements, beside
#' what the checks found.
#'
#' @section What it does:
#' The steps, each a function of its own:
#'
#' 1. [read_xbrl()] reads the filings and resolves them against the taxonomy.
#' 2. Of two filings for the same company and period, the one approved last is
#'    kept. See [xbrl_panel()].
#' 3. [xbrl_validate()] corrects figures in the wrong unit and cash flow signs
#'    the wrong way, and checks the statements.
#' 4. [xbrl_accounts()] gives the statements as tables, and [xbrl_screen()]
#'    what does not hold together.
#' 5. [xbrl_panel()] gives one row per company and year; [cvr_register_join()]
#'    adds the register, if given; [xbrl_ratios()] and [xbrl_robustness()] the
#'    ratios and the signs of vulnerability.
#'
#' Every table is cut from the same corrected facts, so a figure is the same
#' wherever it is read.
#'
#' @section Checked is not the same as correct:
#' A report that does not add up is marked and not removed. Leaving it out
#' would skew the data without saying so, and whether it matters depends on
#' the analysis.
#'
#' `all_passed` is in the panel and on every row of the statements, and keeps
#' the reports that passed every check: `filter(d$balance, all_passed)`. It is
#' `FALSE` where a check failed, and `failed_checks` in the panel and in
#' `checks` names which. It is `NA` where a statement is there but could not be
#' checked. A report with no cash flow statement passes on what it does have;
#' it has no rows in `cash_flow`, and `has_cash_flow` is `FALSE`.
#'
#' `reconciled`, on the statements, is about that one statement: use it where
#' the rest of the report does not matter. [xbrl_accounts()] explains each
#' check. The auditor's opinion is not one of them; it is in `findings`.
#'
#' Whether the statements agree with each other is a separate question, and
#' not part of `all_passed`: `equity_explained`, `depreciation_matches_note`,
#' `subtotals_add_up`, `notes_add_up` and `distribution_adds_up` in the panel,
#' each with the amount it is off by.
#'
#' To add up an income statement, sum `contribution` and not `value`: there
#' costs are negative and subtotals 0.
#'
#' What is not in the data is in `left_out`, with the reason: a file that
#' could not be read, a report replaced by a later one, a year missing between
#' two of a company's reports, and, where the folder was filled by
#' [fetch_reports()], a report that was found but exists only as PDF or XHTML,
#' or was not downloaded.
#'
#' @section Save the result:
#' A hundred filings take a couple of seconds, and 4,304 of them took a
#' minute. Keep the object with `saveRDS(d, "reports.rds")` and read it back
#' with [readRDS()] instead of checking the same folder again.
#'
#' @section Many reports:
#' `cores = 1` runs everything in your own session and needs nothing installed.
#' With more, the reports are shared out between that many R processes, which
#' needs the package mirai. The result is the same. It takes a second or two
#' to start them, so it pays from about 500 reports: 1,500 took 21 seconds with
#' one process and 10 with eight, and 4,304 took 62 and 24.
#'
#' Each process holds its own share of the figures, so leave a core or two for
#' everything else, and use fewer where memory is short. On a computer where
#' new processes are blocked, stay with `cores = 1`.
#'
#' @param path A folder, with its subfolders, or XBRL files.
#' @param register Optional register from [cvr_register()]. Its columns are
#'   added to the panel as it stood on the last day of each accounting period,
#'   and companies are compared within their industry.
#' @param basis `"parent"` (default) for the company's own figures, or
#'   `"consolidated"` for the group's. `findings` covers both.
#' @param group Columns of the panel that make companies comparable, for the
#'   medians and ranks of [xbrl_ratios()]. By default `"industry_group"` where
#'   the register gives it, and otherwise `"class"`, the accounting class.
#' @param taxonomy As in [read_xbrl()]: a taxonomy from [read_taxonomy()] for
#'   filings newer than those the package knows.
#' @param cores How many R processes to share the work between. `1`, the
#'   default, uses only this session. See the section on many reports.
#'
#' @return A list of tibbles of class `cvrr_reports`:
#'
#'   * `panel`: one row per company and year, with the figures, the ratios and
#'     the checks.
#'   * `company`, `location`, `audit`, `checks`, `income_statement`,
#'     `balance`, `cash_flow`, `movements`, `prose`: as in [xbrl_accounts()].
#'   * `subtotals`: the sums that are not what is below them, in the balance
#'     sheet, the notes and the distribution of the result, with the
#'     `residual`. In the balance sheet `"over-specified"` is more
#'     below than the subtotal holds, `"conflicting duplicates"` a line stated
#'     with two amounts, and `"unspecified remainder"` a detail the filing left
#'     out, which is no error.
#'   * `findings`: what does not hold together, the most serious first, as in
#'     [xbrl_screen()].
#'   * `corrections`: every figure changed, with `value_tagged` as filed and
#'     `value` as corrected.
#'   * `left_out`: the reports that are not in the data, with the `reason`.
#'   * `facts`: every fact, validated. The other functions of the package take
#'     it, such as `xbrl_lines(d$facts, "equity")`. The figure as filed is in
#'     `value_tagged`.
#'
#' @examples
#' \dontrun{
#' d <- read_reports("materiale")
#' d
#'
#' d$panel[c("cvr", "period_end", "gross_profit", "equity_ratio")]
#' d$findings[d$findings$severity == "high", ]
#' table(d$left_out$reason)
#'
#' # The income statements of some years, from reports that passed every check
#' year <- format(d$income_statement$period_end, "%Y")
#' d$income_statement[year %in% 2022:2024 & d$income_statement$all_passed %in% TRUE, ]
#'
#' # A large folder, shared between eight processes
#' d <- read_reports("materiale", cores = 8)
#'
#' # With the register, and compared within the industry
#' d <- read_reports("materiale", register = cvr_register("register.rds"))
#'
#' # One page on one company, ranked among the others
#' xbrl_report(d, "12345678.html", cvr = "12345678")
#' }
#'
#' @seealso [fetch_reports()] for the step before, and [xbrl_report()] for a
#'   page to read.
#' @family reports
#' @importFrom cli cli_abort cli_alert_info cli_alert_success
#' @export
read_reports <- function(path, register = NULL,
                         basis = c("parent", "consolidated"), group = NULL,
                         taxonomy = TRUE, cores = 1) {
  basis <- .one_of(basis, c("parent", "consolidated"), arg = "basis")
  cores <- .check_cores(cores)
  if (isFALSE(taxonomy))
    cli::cli_abort(c("{.fn read_reports} needs the taxonomy to check the filings.",
                     "i" = "{.fn read_xbrl} reads them without it."))
  if (!is.null(register)) {
    .check_register(register)
    .need_lifespans(register)
  }

  x <- read_xbrl(path, taxonomy = taxonomy, cores = cores)
  old <- .superseded_files(x)
  left_out <- .with_gaps(.left_out(x, path, old), x)
  if (length(old)) x <- x[!x$file %in% old, , drop = FALSE]

  n <- length(unique(x$file))
  checked <- .check_reports(x, basis, cores)
  v <- checked$facts
  a <- checked$accounts
  findings <- checked$findings
  if (n > 1) cli::cli_progress_message("Building the panel")
  p <- suppressMessages(xbrl_panel(v, basis = basis))
  if (!is.null(register)) p <- cvr_register_join(p, register)
  group <- group %||%
    if ("industry_group" %in% names(p)) "industry_group" else "class"
  if (nrow(p)) p <- xbrl_robustness(p, group = group)

  # The overall verdict on every table that holds figures, so that "only the
  # reports that passed" is one filter wherever it is asked.
  i <- match(p$file, a$checks$file)
  for (col in c("has_cash_flow", "all_passed", "failed_checks", .CROSS_CHECKS))
    p[[col]] <- a$checks[[col]][i]
  p <- .key_first(p)
  for (t in c("income_statement", "balance", "cash_flow", "movements")) {
    a[[t]]$all_passed <- a$checks$all_passed[match(a[[t]]$file, a$checks$file)]
    a[[t]] <- .key_first(a[[t]])
  }

  log <- attr(v, "standardisation")
  corrections <- .key_first(
    log[log$action %in% c("corrected comparative", "flipped sign"), ])

  out <- c(list(panel = p), unclass(a),
           list(subtotals = .open_subtotals(attr(v, "validated")$statement,
                                            attr(v, "validated")$notes, basis, a$checks),
                findings = findings, corrections = corrections,
                left_out = left_out, facts = v))
  attr(out, "filings") <- n
  attr(out, "years") <- attr(a, "years")
  class(out) <- c("cvrr_reports", "cvrr_accounts", "list")

  if (n > 1) cli::cli_progress_done()
  serious <- sum(findings$severity == "high")
  passed <- sum(a$checks$all_passed %in% TRUE)
  cli::cli_alert_success(
    "{n} filing{?s} ready: {passed} passed every check, {nrow(corrections)} figure{?s} corrected, {nrow(findings)} finding{?s} ({serious} serious).")
  if (nrow(left_out))
    cli::cli_alert_warning(
      "{nrow(left_out)} report{?s} or file{?s} not in the data; {.field left_out} says why.")
  out
}

# xbrl_validate(), xbrl_accounts() and xbrl_screen() over all the filings, a
# portion at a time, as if they had been run on the whole.
.check_reports <- function(x, basis, cores) {
  # On the whole first: it is quick, and every portion needs the result.
  x <- suppressMessages(xbrl_standardise(x))
  log <- attr(x, "standardisation")

  # A company's years stay together. Last year's closing balance is checked
  # against this year's opening one, and that needs both.
  f <- x[!duplicated(x$file), c("file", "cvr")]
  f <- f[order(f$cvr, f$file), ]
  # A hundred at a time: every table is cut once per portion, and with 25 that
  # cost as much as the checks themselves (over 415 filings, 11.6 ms each
  # against 6.5). Fewer only where there would be too few portions to share.
  about <- if (cores > 1) max(25, min(100, nrow(f) / (3 * cores))) else 100
  part <- .portions(ifelse(is.na(f$cvr), f$file, f$cvr), about = about)
  rows <- split(seq_len(nrow(x)), part[match(x$file, f$file)])
  facts <- x
  attr(facts, "standardisation") <- NULL
  got <- .run_portions(
    tabulate(part), function(i) {
      d <- facts[rows[[i]], , drop = FALSE]
      attr(d, "standardisation") <- log[log$file %in% d$file, , drop = FALSE]
      d
    },
    .check_portion, basis = basis, label = "Checking reports", cores = cores)

  order_by <- sort(f$file)
  bind <- function(tables) {
    d <- tibble::as_tibble(data.table::rbindlist(tables, fill = TRUE))
    if (nrow(d) && "file" %in% names(d)) d <- d[order(match(d$file, order_by)), ]
    d
  }
  take <- function(...) lapply(got, function(g) Reduce(`[[`, c(...), g))

  work <- list()
  for (t in c("company", "statement", "cascade", "cashflow", "notes"))
    work[[t]] <- bind(take("work", t))
  for (t in c("movements", "cross"))
    work[[t]] <- lapply(stats::setNames(nm = names(got[[1]]$work[[t]])),
                        function(b) bind(take("work", t, b)))
  attr(work$cascade, "signs") <- as.data.frame(
    data.table::rbindlist(lapply(take("work", "cascade"), attr, "signs"), fill = TRUE))
  lines <- got[[1]]$work$lines
  for (b in names(lines)) for (s in names(lines[[b]]))
    lines[[b]][[s]] <- bind(take("work", "lines", b, s))
  work$lines <- lines
  work$fingerprint <- .fingerprint(x)
  attr(x, "validated") <- work
  class(x) <- unique(c("cvrr_validated", class(x)))

  tables <- names(got[[1]]$accounts)
  accounts <- lapply(stats::setNames(tables, tables), function(t)
    .key_first(bind(take("accounts", t))))
  ends <- x$period_end[!is.na(x$period_end)]
  attr(accounts, "failed") <- attr(x, "failed")
  attr(accounts, "filings") <- nrow(f)
  attr(accounts, "years") <- if (length(ends)) range(ends)

  list(facts = x, accounts = accounts,
       findings = .bind_findings(take("findings"), nrow(f), log, work))
}

.check_portion <- function(x, basis) {
  v <- xbrl_validate(x)
  a <- xbrl_accounts(v, basis = basis)
  s <- xbrl_screen(v)
  attr(s, "checks") <- attr(s, "technical") <- NULL
  work <- attr(v, "validated")
  work$fingerprint <- NULL
  list(work = work, accounts = unclass(a), findings = s)
}

# The findings of every portion as xbrl_screen() would have ordered them.
.bind_findings <- function(tables, n, log, work) {
  some <- vapply(tables, nrow, integer(1)) > 0
  d <- if (any(some)) data.table::rbindlist(lapply(tables[some], as.data.frame), fill = TRUE)
    else as.data.frame(tables[[1]])
  d <- tibble::as_tibble(d)
  d <- d[.finding_order(d), ]
  attr(d, "screened") <- n
  attr(d, "technical") <- log
  attr(d, "checks") <- work[c("company", "statement", "cascade", "cashflow")]
  class(d) <- c("cvrr_screen", class(d))
  d
}

# And the periods nobody knows of: from the end of one report to the start of
# the company's next. In 4,304 filings 45 follow such a gap, most of them of a
# year. A gap the search explains is left to it.
.with_gaps <- function(out, x) {
  f <- .plain(x, c("file", "cvr", "period_start", "period_end"))[!duplicated(x$file), ]
  f <- f[!is.na(f$cvr) & !is.na(f$period_start) & !is.na(f$period_end), , drop = FALSE]
  f <- f[order(f$cvr, f$period_end, method = "radix"), , drop = FALSE]
  n <- nrow(f)
  if (n < 2) return(out)
  a <- seq_len(n - 1)
  gap <- as.numeric(f$period_start[a + 1] - f$period_end[a]) - 1
  a <- a[f$cvr[a] == f$cvr[a + 1] & gap > 0]
  from <- f$period_end[a] + 1
  to <- f$period_start[a + 1] - 1
  known <- vapply(seq_along(a), function(k)
    any(out$cvr %in% f$cvr[a[k]] & out$period_end >= from[k] & out$period_end <= to[k],
        na.rm = TRUE), logical(1))
  a <- a[!known]
  if (!length(a)) return(out)
  rbind(out, tibble::tibble(
    cvr = f$cvr[a], period_end = to[!known], reason = "a period between two reports",
    detail = paste("nothing from", from[!known], "to", to[!known]),
    file = NA_character_))
}

# What was there, or was found by the search, and is not in the data. `old` is
# the files that a later filing replaces.
.left_out <- function(x, path, old) {
  row <- function(file, reason, detail = NA_character_, cvr = NA_character_,
                  period_end = as.Date(NA)) {
    n <- length(file)
    tibble::tibble(cvr = rep_len(as.character(cvr), n),
                   period_end = rep_len(period_end, n),
                   reason = rep_len(reason, n),
                   detail = rep_len(as.character(detail), n), file = file)
  }
  read <- unique(x$file)
  failed <- attr(x, "failed")
  files <- .xbrl_files(path, TRUE)
  empty <- setdiff(files, c(read, unname(failed)))

  id <- .plain(x, c("cvr", "period_end"))[match(old, x$file), , drop = FALSE]
  kept <- character()
  if (length(old)) {
    now <- .current_files(x)
    kept <- now$file[match(paste(id$cvr, id$period_end),
                           paste(now$cvr, now$period_end))]
  }

  out <- rbind(
    row(unname(failed), "could not be read", names(failed)),
    row(empty, "no XBRL facts"),
    row(old, "replaced by a later filing", basename(kept), id$cvr, id$period_end))

  # The folder's record of the search knows the reports that never became an
  # XML file, and who the files are that could not be read.
  dirs <- path[dir.exists(path)]
  hits <- lapply(dirs, function(p) {
    h <- .read_hits(p, strict = FALSE)
    if (is.null(h)) return(NULL)
    h <- h[.is_annual_report(h), ]
    tibble::tibble(cvr = h$cvr, period_end = h$period_end, format = h$format,
                   path = file.path(p, h$file))
  })
  hits <- do.call(rbind, hits)
  if (is.null(hits) || !nrow(hits)) return(out)

  norm <- function(f) normalizePath(f, winslash = "/", mustWork = FALSE)
  at <- norm(hits$path)
  i <- match(norm(out$file), at)
  fill <- is.na(out$cvr) & !is.na(i)
  out$cvr[fill] <- hits$cvr[i[fill]]
  out$period_end[fill] <- hits$period_end[i[fill]]

  key <- paste(hits$cvr, hits$period_end)
  there <- key[at %in% norm(files)]
  miss <- hits[!key %in% there, ]
  if (!nrow(miss)) return(out)
  k <- paste(miss$cvr, miss$period_end)
  formats <- tapply(miss$format, k, function(f)
    paste(sort(unique(f[!is.na(f)])), collapse = ", "))
  one <- miss[!duplicated(k), ]
  f <- unname(formats[paste(one$cvr, one$period_end)])
  xml <- grepl("xbrl", f, fixed = TRUE)
  rbind(out, row(rep(NA_character_, nrow(one)),
                 ifelse(xml, "not downloaded", "not published as XBRL"),
                 ifelse(nzchar(f), paste("published as", f), NA),
                 one$cvr, one$period_end))
}
