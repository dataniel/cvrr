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
#' What is not in the data is in `left_out`, with the reason: a file that
#' could not be read, a report replaced by a later one, and, where the folder
#' was filled by [fetch_reports()], a report that was found but exists only as
#' PDF or XHTML, or was not downloaded.
#'
#' @section Save the result:
#' A handful of filings takes seconds; 4,304 of them took twelve minutes. Keep
#' the object with `saveRDS(d, "reports.rds")` and read it back with
#' [readRDS()] instead of checking the same folder again.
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
#'
#' @return A list of tibbles of class `cvrr_reports`:
#'
#'   * `panel`: one row per company and year, with the figures, the ratios and
#'     the checks.
#'   * `company`, `location`, `audit`, `checks`, `income_statement`,
#'     `balance`, `cash_flow`, `movements`, `prose`: as in [xbrl_accounts()].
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
                         taxonomy = TRUE) {
  basis <- match.arg(basis)
  if (isFALSE(taxonomy))
    cli::cli_abort(c("{.fn read_reports} needs the taxonomy to check the filings.",
                     "i" = "{.fn read_xbrl} reads them without it."))
  if (!is.null(register)) {
    .check_register(register)
    .need_lifespans(register)
  }

  x <- read_xbrl(path, taxonomy = taxonomy)
  left_out <- .left_out(x, path)
  x <- x[!x$file %in% .superseded_files(x), , drop = FALSE]

  n <- length(unique(x$file))
  cli::cli_alert_info("Checking {n} filing{?s}.")
  v <- suppressMessages(xbrl_validate(x))
  a <- suppressMessages(xbrl_accounts(v, basis = basis))
  findings <- suppressMessages(xbrl_screen(v))
  p <- suppressMessages(xbrl_panel(v, basis = basis))
  if (!is.null(register)) p <- cvr_register_join(p, register)
  group <- group %||%
    if ("industry_group" %in% names(p)) "industry_group" else "class"
  if (nrow(p)) p <- xbrl_robustness(p, group = group)

  # The overall verdict on every table that holds figures, so that "only the
  # reports that passed" is one filter wherever it is asked.
  i <- match(p$file, a$checks$file)
  for (col in c("has_cash_flow", "all_passed", "failed_checks"))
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
           list(findings = findings, corrections = corrections,
                left_out = left_out, facts = v))
  attr(out, "filings") <- n
  attr(out, "years") <- attr(a, "years")
  class(out) <- c("cvrr_reports", "cvrr_accounts", "list")

  serious <- sum(findings$severity == "high")
  passed <- sum(a$checks$all_passed %in% TRUE)
  cli::cli_alert_success(
    "{n} filing{?s} ready: {passed} passed every check, {nrow(corrections)} figure{?s} corrected, {nrow(findings)} finding{?s} ({serious} serious).")
  if (nrow(left_out))
    cli::cli_alert_warning(
      "{nrow(left_out)} report{?s} or file{?s} not in the data; {.field left_out} says why.")
  out
}

# What was there, or was found by the search, and is not in the data.
.left_out <- function(x, path) {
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

  old <- .superseded_files(x)
  id <- as.data.frame(x[match(old, x$file), c("cvr", "period_end")])
  now <- .current_files(x[!is.na(x$cvr) & !is.na(x$period_end), , drop = FALSE])
  kept <- now$file[match(paste(id$cvr, id$period_end),
                         paste(now$cvr, now$period_end))]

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
    tibble::tibble(cvr = as.character(h$cvrnummer),
                   period_end = as.Date(substr(h$slutdato, 1, 10)),
                   format = .document_format(h), path = file.path(p, h$file))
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
  xml <- grepl("\\bxml\\b", f)
  rbind(out, row(rep(NA_character_, nrow(one)),
                 ifelse(xml, "not downloaded", "not published as XBRL"),
                 ifelse(nzchar(f), paste("published as", f), NA),
                 one$cvr, one$period_end))
}
