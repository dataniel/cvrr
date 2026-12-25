# The printed accounts as a workbook to read
#
# What pdf_verify() returns is long tables, made for analysis. To look a
# report over, the statements are better set out as they were printed: one
# block per company, the lines down and the years across, with the sums in bold
# and what did not add up in colour. The first sheet says what can be trusted.

#' Printed accounts as a workbook to read
#'
#' Writes what [pdf_verify()] returned to an Excel workbook made for
#' looking it over: what was found and what was verified first, then each
#' statement as it was printed, then every figure for analysis.
#'
#' The sheets:
#' * **Overview**: one row per report. Each statement is green where it adds
#'   up, yellow where this year adds up and an earlier column does not, red
#'   where it was found and does not add up, and grey where it was not found or not read.
#' * **To review**: each check that said no, as [pdf_review()], with its
#'   cause, what it is off by and the pages to open; the reports nearest to
#'   verified first. A small difference is yellow, a material one red.
#' * **Checks**: every check of every report, with what was found where one
#'   says no.
#' * **Panel**: one row per company and year, as [pdf_panel()], the named
#'   figures beside each other.
#' * **Side by side**: the income statement, the balance sheet and the cash
#'   flow of all the reports beside each other, by the levels that are the same
#'   for every report (see [pdf_extract()]): a column for each, and the staff
#'   costs on the same line in all of them, however it was printed. The words
#'   at the top of a statement say whether the details of a report come to its
#'   total; where they do not, its lines say less than the report does.
#' * **Income statement**, **Balance sheet**, **Cash flow** and **Equity**: one
#'   block per report, with the lines down and the columns as printed. Sums are
#'   in bold, and a block that does not add up has a red heading. The heading
#'   of a column that does not add up is red, and a figure whose sign was
#'   turned because recognition lost it (`corrected`) is yellow.
#'   The XBRL element of each line, as far as its name tells, is to the right.
#' * **Notes**: the notes to all of them, with the line each explains.
#' * **Fixed assets**: the fixed asset notes set out as notes: a block for each
#'   report, for its intangible and its tangible assets, and for the group and
#'   the parent, with the classes across and the lines down, from the cost at
#'   the start to the carrying amount at the end. A class is green where every
#'   layer adds up and what is left is its line in the balance sheet, yellow
#'   where it adds up and is another amount there, and red where it does not add
#'   up. A figure in grey is not printed but follows from the others.
#' * **Fixed asset data**: the same, one row per figure, as [pdf_extract()] gives
#'   them.
#' * **Key figures**: the main amounts and ratios of several years
#'   ("Hoved- og nøgletal"), where a report has them: a row for each, with the
#'   year of the report first and the years before it after. Green is a figure
#'   that agrees with the statements or follows from the amounts beside it,
#'   yellow one that does not.
#' * **Tax**: the tax tables behind the accounts, `tax` of [pdf_verify()],
#'   where a report has any: the computation of taxable income, the
#'   depreciation for tax, the deferred tax, the losses carried forward and the
#'   owner's tax, each with its `kind`.
#' * **Details**: the figures behind the lines side by side, as far down as the
#'   notes go: one row for each, with its `level_1`, `level_2` and `level_3`, the
#'   line and the notes it was printed under, and `placed`, how its place among
#'   the levels was found. Yellow is one placed by where it stands and its sign
#'   alone, as nothing in its name said more: the ones to look at.
#' * **Data**: each fact once, as [pdf_lines()], with a filter on every
#'   column; a verified figure is green, one that the next year's report gives
#'   otherwise yellow.
#' * **All figures**: `accounts` as it is, with a filter on every column.
#'
#' @param x What [pdf_verify()] returned.
#' @param file The workbook to write, ending in `.xlsx`.
#' @param overwrite Replace `file` if it is there?
#'
#' @return `file`, invisibly.
#' @seealso [pdf_verify()]
#' @examples
#' \dontrun{
#' a <- pdf_verify(pdf_text("internt"), xbrl = read_reports("materiale/xbrl"))
#' pdf_write(a, "regnskaber.xlsx")
#' }
#' @export
pdf_write <- function(x, file, overwrite = TRUE) {
  # Many ranges in one style call, which the workbook is written with, are
  # wrong before 1.12.
  if (!requireNamespace("openxlsx2", quietly = TRUE) || utils::packageVersion("openxlsx2") < "1.12")
    cli::cli_abort(c("Writing the workbook needs the package {.pkg openxlsx2}, version 1.12 or later.",
                     "i" = "Install it with {.code install.packages(\"openxlsx2\")}."))
  if (!is.character(file) || length(file) != 1 || !grepl("\\.xlsx$", file, ignore.case = TRUE))
    cli::cli_abort("{.arg file} must be one path ending in {.file .xlsx}.")
  if (file.exists(file) && !overwrite)
    cli::cli_abort("{.file {file}} is there already. Use {.code overwrite = TRUE} to replace it.")
  x <- .checked_pdfs(x)

  wb <- openxlsx2::wb_workbook()
  wb <- .xl_overview(wb, x$reports)
  if (inherits(x, "cvrr_pdf_accounts")) {
    rv <- as.data.frame(pdf_review(x))
    rv$file <- basename(rv$file)
    wb <- .xl_table(wb, "To review", rv)
    rows <- 1 + seq_len(nrow(rv))
    at <- which(names(rv) %in% c("cause", "diff", "share"))
    wb <- .xl_fill(wb, "To review", rows[rv$cause == "small"], at, .XL_YELLOW)
    wb <- .xl_fill(wb, "To review", rows[rv$cause == "material"], at, .XL_RED)
  }
  wb <- .xl_checks(wb, x$checks)
  # The facts are found once for all the sheets made of them.
  facts <- .pdf_facts(x, c("actual", "budget", "variance"))
  lines <- .pdf_facts_once(facts)
  now <- .pdf_facts_once(facts, .places = TRUE)
  now <- now[now$scenario == "actual", , drop = FALSE]
  panel <- as.data.frame(pdf_panel(x, .facts = facts))
  panel$file <- NULL
  wb <- .xl_table(wb, "Panel", panel)
  details <- lapply(c(income = "income", balance = "balance", cash_flow = "cash_flow"),
                    function(s) .pdf_detail_of(x, now, s))
  wb <- .xl_side(wb, details)
  sheets <- list(`Income statement` = "income", `Balance sheet` = c("assets", "liabilities"),
                 `Cash flow` = "cash flow", Equity = "equity")
  for (k in names(sheets)) wb <- .xl_statement(wb, k, x$accounts, x$reports, sheets[[k]])
  notes <- x$accounts[x$accounts$part == "note", c("cvr", "name", "period_end", "statement", "explains",
                                                   "note", "heading", "level", "line", "label", "role",
                                                   "column", "header", "year", "value", "reconciled",
                                                   "page", "file")]
  notes$file <- basename(notes$file)
  wb <- .xl_table(wb, "Notes", notes)
  mv <- as.data.frame(pdf_movements(x, .lines = now)$lines)
  mv <- mv[mv$what == "fixed assets", setdiff(names(mv), "what"), drop = FALSE]
  wb <- .xl_fixed(wb, mv)
  mv$file <- basename(mv$file)
  wb <- .xl_table(wb, "Fixed asset data", mv)
  if (!is.null(x$key_figures) && nrow(x$key_figures)) wb <- .xl_key_figures(wb, x$key_figures)
  # Only where a report has one: few published accounts do.
  if (!is.null(x$tax) && nrow(x$tax)) {
    tx <- as.data.frame(x$tax[c("cvr", "name", "period_end", "kind", "heading", "section", "line", "label",
                                "role", "column", "header", "year", "value", "rate", "reconciled", "page", "file")])
    tx$file <- basename(tx$file)
    wb <- .xl_table(wb, "Tax", tx)
  }
  wb <- .xl_details(wb, details)
  d <- as.data.frame(lines)
  d$file <- basename(d$file)
  wb <- .xl_table(wb, "Data", d)
  rows <- 1 + seq_len(nrow(d))
  at <- which(names(d) == "value")
  wb <- .xl_fill(wb, "Data", rows[d$verified], at, .XL_GREEN)
  wb <- .xl_fill(wb, "Data", rows[d$conflict %in% TRUE], at, .XL_YELLOW)
  all <- as.data.frame(x$accounts)
  all$file <- basename(all$file)
  wb <- .xl_table(wb, "All figures", all)
  openxlsx2::wb_save(wb, file, overwrite = overwrite)
  invisible(file)
}

.XL_GREEN <- "FFC6EFCE"
.XL_RED <- "FFFFC7CE"
.XL_GREY <- "FFEDEDED"
.XL_YELLOW <- "FFFFEB9C"
.XL_HEAD <- "FF1F3864"

# A style is set once for all the cells that have it: 300 rows in one call take
# 0.02 seconds, and in a call each 2.1. A place is therefore a string of all
# its ranges, "A3:F3,A16:F18", with rows next to each other as one.
.xl_dims <- function(rows, cols) {
  rows <- sort(unique(rows))
  if (!length(rows) || !length(cols)) return(character())
  new <- c(TRUE, diff(rows) != 1)
  from <- rows[new]
  to <- rows[c(new[-1], TRUE)]
  cols <- sort(unique(cols))
  newc <- c(TRUE, diff(cols) != 1)
  left <- openxlsx2::int2col(cols[newc])
  right <- openxlsx2::int2col(cols[c(newc[-1], TRUE)])
  paste(outer(seq_along(from), seq_along(left), function(r, c) paste0(left[c], from[r], ":", right[c], to[r])),
        collapse = ",")
}

# Single cells, each by its row and its column.
.xl_cells <- function(rows, cols) {
  if (!length(rows)) return(character())
  of <- split(rows, cols)
  paste(unlist(Map(.xl_dims, of, as.integer(names(of)))), collapse = ",")
}

.xl_fill <- function(wb, sheet, rows, cols, color, dims = .xl_dims(rows, cols)) {
  if (!length(dims) || !nzchar(dims)) return(wb)
  openxlsx2::wb_add_fill(wb, sheet, dims, color = openxlsx2::wb_color(hex = color))
}

.xl_font <- function(wb, sheet, rows, cols, ...) {
  dims <- .xl_dims(rows, cols)
  if (length(dims)) openxlsx2::wb_add_font(wb, sheet, dims, ...) else wb
}

.xl_numbers <- function(wb, sheet, rows, cols, format = "#,##0") {
  dims <- .xl_dims(rows, cols)
  if (length(dims)) openxlsx2::wb_add_numfmt(wb, sheet, dims, format) else wb
}

.xl_header <- function(wb, sheet, ncol) {
  d <- openxlsx2::wb_dims(rows = 1, cols = seq_len(ncol))
  wb <- openxlsx2::wb_add_fill(wb, sheet, d, color = openxlsx2::wb_color(hex = .XL_HEAD))
  wb <- openxlsx2::wb_add_font(wb, sheet, d, bold = TRUE, color = openxlsx2::wb_color(hex = "FFFFFFFF"))
  openxlsx2::wb_freeze_pane(wb, sheet, first_row = TRUE)
}

.xl_table <- function(wb, sheet, d) {
  d <- as.data.frame(d)
  wb <- openxlsx2::wb_add_worksheet(wb, sheet)
  wb <- openxlsx2::wb_add_data(wb, sheet, d, na.strings = "")
  if (!ncol(d)) return(wb)
  wb <- .xl_header(wb, sheet, ncol(d))
  if (nrow(d)) wb <- openxlsx2::wb_add_filter(wb, sheet, rows = 1, cols = seq_len(ncol(d)))
  wb <- .xl_numbers(wb, sheet, 1 + seq_len(nrow(d)), which(names(d) == "value"))
  openxlsx2::wb_set_col_widths(wb, sheet, cols = seq_len(ncol(d)),
                               widths = pmin(50, pmax(9, nchar(names(d)) + 2,
                                                      vapply(d, function(z) {
                                                        z <- as.character(utils::head(z, 200))
                                                        max(0, nchar(z[!is.na(z)])) + 1
                                                      }, 1))))
}

# A row for each key figure, with this year first and the years before it after.
.xl_key_figures <- function(wb, k) {
  k <- as.data.frame(k)
  row <- paste(k$file, k$page, k$table, k$line)
  first <- !duplicated(row)
  ago <- as.integer(format(k$period_end, "%Y")) - k$year
  ago <- ago - pmin(0L, stats::ave(ago, k$file, k$page, k$table, FUN = min))
  keep <- !is.na(ago) & !is.na(k$value)
  years <- sort(unique(ago[keep]))
  d <- data.frame(Company = k$name, CVR = k$cvr, `Period end` = k$period_end, Part = k$section,
                  `Key figure` = k$label, Element = k$element, Measure = k$measure, check.names = FALSE)[first, ]
  at <- match(row, row[first])
  for (y in years) {
    v <- rep(NA_real_, nrow(d))
    i <- which(keep & ago == y)
    v[at[i]] <- k$value[i]
    d[[if (y == 0) "The year" else paste(y, if (y == 1) "year before" else "years before")]] <- v
  }
  d$Line <- k$statement_line[first]
  d$Page <- k$page[first]
  d$File <- basename(k$file[first])
  wb <- .xl_table(wb, "Key figures", d)
  col <- 7L + match(ago, years)
  num <- 7L + seq_along(years)
  wb <- .xl_numbers(wb, "Key figures", 1 + which(d$Measure != "ratio"), num)
  wb <- .xl_numbers(wb, "Key figures", 1 + which(d$Measure == "ratio"), num, "#,##0.0#")
  yes <- keep & k$agrees %in% TRUE
  no <- keep & k$agrees %in% FALSE
  wb <- .xl_fill(wb, "Key figures", color = .XL_GREEN, dims = .xl_cells(1 + at[yes], col[yes]))
  wb <- .xl_fill(wb, "Key figures", color = .XL_YELLOW, dims = .xl_cells(1 + at[no], col[no]))
  openxlsx2::wb_set_col_widths(wb, "Key figures", cols = num, widths = 16)
}

.xl_overview <- function(wb, r) {
  d <- data.frame(Company = r$name, CVR = r$cvr, `Period end` = r$period_end,
                  Verified = ifelse(r$verified, "yes", "no"),
                  Why = if ("why" %in% names(r)) r$why else NA_character_, Checks = r$passed,
                  `Income statement` = r$income, `Balance sheet` = r$balance,
                  `Cash flow` = r$cash_flow, Equity = r$equity, Notes = r$notes,
                  Figures = r$figures, `OCR pages` = r$ocr_pages,
                  Currency = if ("currency" %in% names(r)) r$currency else NA_character_,
                  Unit = if ("unit" %in% names(r)) r$unit else NA_real_,
                  Group = if ("group" %in% names(r)) ifelse(r$group, "yes", "no") else NA_character_,
                  `What said no` = r$failed,
                  Documents = r$documents, check.names = FALSE)
  wb <- .xl_table(wb, "Overview", d)
  n <- nrow(d)
  if (!n) return(wb)
  rows <- 1 + seq_len(n)
  col <- function(name) which(names(d) == name)
  wb <- .xl_fill(wb, "Overview", rows[r$verified %in% TRUE], col("Verified"), .XL_GREEN)
  wb <- .xl_fill(wb, "Overview", rows[!r$verified %in% TRUE], col("Verified"), .XL_RED)
  why <- d$Why
  wb <- .xl_fill(wb, "Overview", rows[why %in% "small"], col("Why"), .XL_YELLOW)
  wb <- .xl_fill(wb, "Overview", rows[why %in% c("material", "unknown size")], col("Why"), .XL_RED)
  wb <- .xl_fill(wb, "Overview", rows[why %in% c("not found", "scan")], col("Why"), .XL_GREY)
  for (k in c("Income statement", "Balance sheet", "Cash flow", "Equity")) {
    s <- d[[k]]
    wb <- .xl_fill(wb, "Overview", rows[s == "adds up"], col(k), .XL_GREEN)
    wb <- .xl_fill(wb, "Overview", rows[s == "adds up this year"], col(k), .XL_YELLOW)
    wb <- .xl_fill(wb, "Overview", rows[s == "does not add up"], col(k), .XL_RED)
    wb <- .xl_fill(wb, "Overview", rows[s %in% c("not found", "not read")], col(k), .XL_GREY)
  }
  wb
}

.xl_checks <- function(wb, ch) {
  d <- data.frame(Company = ch$name, CVR = ch$cvr, `Period end` = ch$period_end,
                  Check = ch$check,
                  Result = ifelse(is.na(ch$ok), "nothing to check", ifelse(ch$ok, "yes", "no")),
                  Counts = ifelse(ch$check %in% .PDF_ADVICE, "advice only", "yes"),
                  `Off by` = if ("diff" %in% names(ch)) ch$diff else NA_real_,
                  `Share of assets` = if ("share" %in% names(ch)) ch$share else NA_real_,
                  Detail = ch$detail, File = basename(ch$file), check.names = FALSE)
  wb <- .xl_table(wb, "Checks", d)
  rows <- 1 + seq_len(nrow(d))
  wb <- .xl_fill(wb, "Checks", rows[ch$ok %in% TRUE], 5, .XL_GREEN)
  wb <- .xl_fill(wb, "Checks", rows[ch$ok %in% FALSE & !ch$check %in% .PDF_ADVICE], 5, .XL_RED)
  wb <- .xl_fill(wb, "Checks", rows[ch$ok %in% FALSE & ch$check %in% .PDF_ADVICE], 5, .XL_YELLOW)
  .xl_fill(wb, "Checks", rows[is.na(ch$ok)], 5, .XL_GREY)
}

# The statements of all the reports beside each other, by the standard levels:
# the lines of the plan down, the reports across.
.XL_SIDES <- list(
  income = list(title = "Resultatopg\u00f8relse", results = c(
    "Driftsomkostninger" = "Resultat f\u00f8r finansielle poster", "Finansielle poster" = "Resultat f\u00f8r skat"),
    total = "\u00c5rets resultat"),
  assets = list(title = "Aktiver", total = "Aktiver i alt"),
  liabilities = list(title = "Passiver", total = "Passiver i alt"),
  cash_flow = list(title = "Pengestr\u00f8mme", total = "\u00c6ndring i likvider"))

# The rows of one statement: a title, each group with its lines, the results
# between the groups and the total. Lines the plan has not, as the balance sheet
# may have with their printed names, are one row at the end of their group.
.xl_side_rows <- function(what, lines) {
  plan <- .level_plan(if (what %in% c("assets", "liabilities")) "balance" else what)
  if (what == "income") plan <- rbind(plan, cbind(.LEVELS_FUNCTION, type = "line"))
  side <- .XL_SIDES[[what]]
  groups <- unique(c(plan$group, lines$level_1))
  groups <- groups[groups %in% lines$level_1 & !is.na(groups)]
  row <- function(kind, group, line, name) data.frame(kind = kind, group = group, line = line, name = name,
                                                      stringsAsFactors = FALSE)
  out <- list(row("title", NA, NA, side$title))
  for (g in groups) {
    known <- unique(plan$line[plan$group == g])
    there <- unique(lines$level_2[lines$level_1 %in% g])
    out <- c(out, list(row("group", g, NA, g)),
             lapply(known[known %in% there & known != g], function(v) row("line", g, v, v)),
             if (any(!there %in% known)) list(row("rest", g, NA, "\u00d8vrige linjer")))
    # A result only where a group after this one makes it another than the total.
    if (g %in% names(side$results) && g != groups[length(groups)])
      out <- c(out, list(row("result", g, NA, side$results[[g]])))
  }
  out <- do.call(rbind, c(out, list(row("total", NA, NA, side$total))))
  out$what <- what
  out
}

.xl_side <- function(wb, details) {
  sheet <- "Side by side"
  wb <- openxlsx2::wb_add_worksheet(wb, sheet)
  key <- c("cvr", "name", "period_end", "basis")
  l <- do.call(rbind, lapply(names(details), function(w) {
    d <- as.data.frame(details[[w]]$lines)[c(key, "statement", "kind", "level_1", "level_2", "value")]
    d$what <- if (w == "balance") d$statement else rep(w, nrow(d))
    d[d$kind == "detail", , drop = FALSE]
  }))
  if (!nrow(l)) return(openxlsx2::wb_add_data(wb, sheet, "Not found in any report."))
  s <- do.call(rbind, lapply(names(details), function(w)
    cbind(as.data.frame(details[[w]]$status)[c(key, "adds_up", "details")], what = w)))
  l$level_1[is.na(l$level_1)] <- "\u00d8vrige"
  l$level_2[is.na(l$level_2)] <- "\u00d8vrige"
  # The reports, a company's years next to each other.
  r <- unique(l[key])
  r <- r[order(tolower(r$name), r$cvr, r$basis != "consolidated", r$period_end, method = "radix"), , drop = FALSE]
  id <- function(d) paste(d$cvr, d$name, d$period_end, d$basis, sep = "\r")
  col <- match(id(l), id(r))
  sides <- names(.XL_SIDES)[names(.XL_SIDES) %in% l$what]
  rows <- do.call(rbind, lapply(sides, function(w) .xl_side_rows(w, l[l$what == w, , drop = FALSE])))
  n <- nrow(rows)
  cells <- matrix(NA_real_, n, nrow(r))
  # Each amount is in its line, in its group, in the results after it and in
  # the total.
  add <- function(at, i) {
    ok <- which(!is.na(at))
    if (!length(ok)) return()
    v <- rowsum(l$value[i[ok]], paste(at[ok], col[i[ok]]))
    w <- do.call(rbind, strsplit(rownames(v), " ", fixed = TRUE))
    cells[cbind(as.integer(w[, 1]), as.integer(w[, 2]))] <<- v[, 1]
  }
  for (w in sides) {
    i <- which(l$what == w)
    of <- function(kind) which(rows$what == w & rows$kind == kind)
    line <- of("line")[match(paste(l$level_1[i], l$level_2[i]), paste(rows$group, rows$line)[of("line")])]
    rest <- of("rest")[match(l$level_1[i], rows$group[of("rest")])]
    own <- l$level_2[i] == l$level_1[i]
    add(ifelse(is.na(line) & !own, rest, line), i)
    group <- of("group")[match(l$level_1[i], rows$group[of("group")])]
    add(group, i)
    for (k in of("result")) add(ifelse(group < k, k, NA), i)
    add(rep(of("total"), length(i)), i)
  }
  names <- ifelse(rows$kind %in% c("line", "rest"), paste0("   ", rows$name), rows$name)
  wb <- openxlsx2::wb_add_data(wb, sheet, data.frame(c(rep(NA, 4), names), rbind(matrix(NA_real_, 4, nrow(r)), cells)),
                               col_names = FALSE, na.strings = "")
  head <- rbind(r$name, r$cvr, format(r$period_end), c(consolidated = "group", parent = "parent")[r$basis])
  last <- openxlsx2::int2col(nrow(r) + 1L)
  wb <- openxlsx2::wb_add_data(wb, sheet, as.data.frame(head), dims = paste0("B1:", last, 4), col_names = FALSE, na.strings = "")
  wb <- openxlsx2::wb_add_data(wb, sheet, c("Company", "CVR", "Period end", "Accounts of the"), dims = "A1:A4", col_names = FALSE)
  # At each title, whether the details of the report come to the total.
  s <- s[s$details > 0, , drop = FALSE]
  title <- which(rows$kind == "title")
  says <- matrix(NA_character_, length(title), nrow(r))
  for (k in seq_along(title)) {
    w <- rows$what[title[k]]
    z <- s[s$what == if (w %in% c("assets", "liabilities")) "balance" else w, , drop = FALSE]
    says[k, ] <- ifelse(z$adds_up, "adds up", "does not add up")[match(id(r), id(z))]
  }
  wb <- openxlsx2::wb_add_data(wb, sheet, as.data.frame(says), dims = paste0("B", 4L + title, ":", last, 4L + title, collapse = ","),
                               enforce = TRUE, col_names = FALSE, na.strings = "")
  for (say in c("adds up", "does not add up")) {
    at <- which(says == say, arr.ind = TRUE)
    wb <- .xl_fill(wb, sheet, color = if (say == "adds up") .XL_GREEN else .XL_RED,
                   dims = .xl_cells(4L + title[at[, 1]], 1L + at[, 2]))
  }
  all <- seq_len(nrow(r) + 1L)
  wb <- .xl_fill(wb, sheet, 1:4, all, .XL_HEAD)
  wb <- .xl_font(wb, sheet, 1:4, all, bold = TRUE, color = openxlsx2::wb_color(hex = "FFFFFFFF"))
  wb <- .xl_font(wb, sheet, 4L + which(rows$kind != "line" & rows$kind != "rest"), all, bold = TRUE)
  wb <- .xl_fill(wb, sheet, 4L + which(rows$kind %in% c("result", "total")), all, .XL_GREY)
  wb <- .xl_numbers(wb, sheet, 4L + seq_len(n), all[-1])
  wb <- openxlsx2::wb_freeze_pane(wb, sheet, first_active_row = 5, first_active_col = 2)
  openxlsx2::wb_set_col_widths(wb, sheet, cols = all, widths = c(50, rep(18, nrow(r))))
}

# Every detail of the statements with its place among the levels.
.xl_details <- function(wb, details) {
  d <- as.data.frame(data.table::rbindlist(lapply(details, `[[`, "lines"), use.names = TRUE, fill = TRUE))
  d <- d[d$kind == "detail", , drop = FALSE]
  first <- c("cvr", "name", "period_start", "period_end", "basis", "statement")
  levels <- grep("^level_", names(d), value = TRUE)
  printed <- grep("^detail_", names(d), value = TRUE)
  d <- d[c(first, sort(levels), "placed", "statement_line", sort(printed), "label", "element", "value", "residual", "verified",
           "note", "page", "file")]
  d$file <- basename(d$file)
  wb <- .xl_table(wb, "Details", d)
  rows <- 1 + seq_len(nrow(d))
  wb <- .xl_fill(wb, "Details", rows[d$verified %in% TRUE], which(names(d) == "value"), .XL_GREEN)
  .xl_fill(wb, "Details", rows[d$placed %in% "place"], which(names(d) %in% c(levels, "placed")), .XL_YELLOW)
}

# One block per statement: a heading, the words over the columns, and the
# lines. All of a sheet is set out first and written in two calls, the figures
# and then the words over them, as a column is either numbers or words.
.xl_statement <- function(wb, sheet, a, reports, kinds) {
  wb <- openxlsx2::wb_add_worksheet(wb, sheet)
  s <- as.data.frame(a[a$part == "statement" & a$statement %in% kinds, , drop = FALSE])
  if (is.null(s$element)) s$element <- rep(NA_character_, nrow(s))
  if (!nrow(s)) return(openxlsx2::wb_add_data(wb, sheet, "Not found in any report."))
  s <- .xl_blocks(s, kinds)
  width <- max(s$column)
  row <- paste(s$block, s$page, s$line)
  first <- !duplicated(row)
  lines <- s[first, , drop = FALSE]
  n <- tabulate(lines$block)
  # Over the lines of a block its title and the words over its columns, and
  # under them an empty row.
  top <- cumsum(c(1L, n + 3L))[seq_along(n)]
  at <- top[lines$block] + 1L + sequence(n)
  size <- sum(n + 3L)

  one <- which(!duplicated(s$block))
  ok <- as.vector(tapply(s$reconciled, s$block, all))
  now <- .xl_this_year(s)
  some <- !ok & as.vector(tapply(s$reconciled | !now, s$block, all))
  r <- reports[match(s$id[one], reports$id), , drop = FALSE]
  title <- paste0(ifelse(is.na(r$name), "", r$name), " (", r$cvr, "), ", format(r$period_end),
                  if (length(kinds) > 1) paste0(": ", s$statement[one]),
                  ifelse(is.na(s$whose[one]), "", paste0(", ", s$whose[one])),
                  ifelse(ok, " \u2013 adds up", ifelse(some, " \u2013 adds up this year", " \u2013 does not add up")),
                  ", page ", s$page[one])

  cells <- matrix(NA_real_, size, width)
  i <- cbind(at[match(row, row[first])], s$column)
  twice <- duplicated(i)
  cells[i[!twice, , drop = FALSE]] <- s$value[!twice]
  words <- function(v) { z <- rep(NA_character_, size); z[at] <- as.character(v); z }
  d <- data.frame(words(lines$note), words(lines$label), cells, words(lines$element))
  d[[1]][top] <- title
  wb <- openxlsx2::wb_add_data(wb, sheet, d, col_names = FALSE, na.strings = "")

  over <- matrix(NA_character_, length(n), width)
  col <- !duplicated(paste(s$block, s$column))
  over[cbind(s$block[col], s$column[col])] <- paste("column", s$column[col])
  said <- which(!is.na(s$header))
  said <- said[!duplicated(paste(s$block, s$column)[said])]
  over[cbind(s$block[said], s$column[said])] <- s$header[said]
  over <- data.frame("Note", "Line", over, "Element")
  wb <- openxlsx2::wb_add_data(wb, sheet, over, dims = paste0("A", top + 1L, ":", openxlsx2::int2col(width + 3L), top + 1L, collapse = ","),
                               enforce = TRUE, col_names = FALSE, na.strings = "")

  all <- seq_len(width + 2L)
  wb <- .xl_fill(wb, sheet, top[ok], all, .XL_GREEN)
  wb <- .xl_fill(wb, sheet, top[some], all, .XL_YELLOW)
  wb <- .xl_fill(wb, sheet, top[!ok & !some], all, .XL_RED)
  off <- !s$reconciled & !duplicated(paste(s$block, s$column, s$reconciled))
  wb <- .xl_fill(wb, sheet, color = .XL_RED, dims = .xl_cells(top[s$block[off]] + 1L, 2L + s$column[off]))
  put <- s$corrected %in% TRUE & !twice
  wb <- .xl_fill(wb, sheet, color = .XL_YELLOW, dims = .xl_cells(i[put, 1], 2L + s$column[put]))
  wb <- .xl_font(wb, sheet, top, 1, bold = TRUE)
  wb <- .xl_font(wb, sheet, top + 1L, all, italic = TRUE, color = openxlsx2::wb_color(hex = "FF595959"))
  wb <- .xl_font(wb, sheet, at[lines$role == "sum"], all, bold = TRUE)
  wb <- .xl_numbers(wb, sheet, at, seq_len(width) + 2L)
  openxlsx2::wb_set_col_widths(wb, sheet, cols = seq_len(width + 3L), widths = c(6, 55, rep(16, width), 45))
}

.XL_LAYERS <- c(cost = "Cost", revaluation = "Revaluation", depreciation = "Depreciation", carrying = "Carrying amount")
.XL_ITEMS <- c(opening = "At the start", additions = "Additions", disposals = "Disposals", transfers = "Transfers",
               adjustments = "Adjustments", revaluations = "Revaluations", charge = "Charge for the year",
               reversals = "Reversals", closing = "At the end")

# The fixed asset notes as notes: the classes across and the lines down. The
# classes of a report may be in one table or in one each, and have the same lines
# either way; a line is called what the first of them prints.
.xl_fixed <- function(wb, m) {
  sheet <- "Fixed assets"
  wb <- openxlsx2::wb_add_worksheet(wb, sheet)
  if (!nrow(m)) return(openxlsx2::wb_add_data(wb, sheet, "Not found in any report."))
  m <- m[order(match(m$file, unique(m$file)), m$period_end, m$basis != "consolidated", m$category), , drop = FALSE]
  of <- paste(m$file, m$period_end, m$basis, m$category, sep = "\r")
  block <- match(of, unique(of))
  class <- paste(block, m$class, m$heading, sep = "\r")
  col <- stats::ave(match(class, unique(class)), block, FUN = function(v) match(v, unique(v)))
  # The second purchase of a class is on a line of its own.
  turn <- stats::ave(seq_along(block), class, m$layer, m$item, FUN = seq_along)
  line <- paste(block, m$layer, m$item, turn, sep = "\r")
  first <- which(!duplicated(line))
  first <- first[order(block[first], match(m$layer[first], .PDF_LAYERS), match(m$item[first], .PDF_ITEMS), turn[first])]
  n <- tabulate(block[first])
  # Over the lines the title, what the classes are called and their elements, and
  # under them an empty row.
  top <- cumsum(c(1L, n + 4L))[seq_along(n)]
  at <- top[block[first]] + 2L + sequence(n)
  row <- at[match(line, line[first])]
  classes <- tapply(col, block, max)
  wide <- max(classes)
  size <- sum(n + 4L)

  whole <- tapply(m$verified %in% TRUE, class, all)
  adds <- tapply(m$adds_up %in% FALSE, class, function(v) !any(v))
  one <- which(!duplicated(class))
  ok <- whole[class[one]]
  sums <- adds[class[one]]
  many <- as.vector(tapply(ok, block[one], sum))
  whose <- tapply(m$basis, m$file, function(b) length(unique(b)) > 1)
  b <- which(!duplicated(block))
  title <- paste0(ifelse(is.na(m$name[b]), "", m$name[b]), " (", m$cvr[b], "), ", format(m$period_end[b]), ": ",
                  m$category[b], " assets", ifelse(whose[m$file[b]], ifelse(m$basis[b] == "consolidated", ", group", ", parent"), ""),
                  ifelse(many == classes, " \u2013 verified", ifelse(many == 0, " \u2013 not verified",
                                                                   paste0(" \u2013 ", many, " of ", classes, " verified"))),
                  ", page ", vapply(split(m$page, block), function(p) paste(sort(unique(p[!is.na(p)])), collapse = ", "), ""))

  cells <- matrix(NA_real_, size, wide + 1L)
  cells[cbind(row, col)] <- m$value
  # The total of the classes, which no note was relied on for.
  several <- classes[block[first]] > 1L
  cells[cbind(at[several], classes[block[first]][several] + 1L)] <- rowSums(cells[at[several], seq_len(wide), drop = FALSE], na.rm = TRUE)
  words <- function(v) { z <- rep(NA_character_, size); z[at] <- v; z }
  layer <- .XL_LAYERS[m$layer[first]]
  layer[duplicated(paste(block, m$layer)[first])] <- NA
  printed <- tapply(seq_along(line), line, function(i) { l <- m$label[i]; l <- l[!is.na(l)]; if (length(l)) l[1] else NA_character_ })[line[first]]
  label <- ifelse(is.na(printed), paste0(.XL_ITEMS[m$item[first]], " (worked out)"), printed)
  d <- data.frame(words(layer), words(label), cells)
  d[[1]][top] <- title
  wb <- openxlsx2::wb_add_data(wb, sheet, d, col_names = FALSE, na.strings = "")
  over <- matrix(NA_character_, 2L * length(n), wide + 1L)
  over[cbind(2L * block[one] - 1L, col[one])] <- ifelse(is.na(m$heading[one]), m$class[one], m$heading[one])
  over[cbind(2L * block[one], col[one])] <- m$class[one]
  over[cbind(2L * which(classes > 1L) - 1L, classes[classes > 1L] + 1L)] <- "Total"
  last <- openxlsx2::int2col(wide + 3L)
  wb <- openxlsx2::wb_add_data(wb, sheet, as.data.frame(over), dims = paste0("C", top + 1L, ":", last, top + 2L, collapse = ","),
                               enforce = TRUE, col_names = FALSE, na.strings = "")

  color <- ifelse(ok, .XL_GREEN, ifelse(sums, .XL_YELLOW, .XL_RED))
  for (k in unique(color)) wb <- .xl_fill(wb, sheet, color = k, dims = .xl_cells(top[block[one]][color == k] + 1L, 2L + col[one][color == k]))
  wb <- .xl_font(wb, sheet, top, 1, bold = TRUE)
  wb <- .xl_font(wb, sheet, top + 1L, seq_len(wide + 3L), bold = TRUE)
  grey <- openxlsx2::wb_color(hex = "FF7F7F7F")
  wb <- .xl_font(wb, sheet, top + 2L, seq_len(wide + 3L), italic = TRUE, color = grey)
  ends <- at[m$item[first] == "closing"]
  wb <- .xl_font(wb, sheet, ends, seq_len(wide + 3L), bold = TRUE)
  for (end in c(TRUE, FALSE)) {
    k <- is.na(m$label) & (m$item == "closing") == end
    dims <- .xl_cells(row[k], 2L + col[k])
    if (length(dims)) wb <- openxlsx2::wb_add_font(wb, sheet, dims, italic = TRUE, bold = if (end) TRUE else "", color = grey)
  }
  wb <- .xl_numbers(wb, sheet, at, 2L + seq_len(wide + 1L))
  openxlsx2::wb_set_col_widths(wb, sheet, cols = seq_len(wide + 3L), widths = c(16, 48, rep(22, wide + 1L)))
}

# Which block each figure is in, and whose the block is. Group and parent have
# a statement each, and another document may have one more: a table ends where
# the lines are numbered from the top again, as in .pdf_first_table(). All of
# the group's sides of the balance sheet come before those of the parent.
.xl_blocks <- function(s, kinds) {
  if (is.null(s$basis)) s$basis <- .pdf_two_statements(s, .pdf_column_meaning(s$header, s$year, s$period_start, s$period_end)$basis)
  report <- match(s$id, unique(s$id))
  file <- match(s$file, unique(s$file))
  s <- s[order(report, file, match(s$statement, kinds), s$page, s$line, s$column), , drop = FALSE]
  of <- paste(s$id, s$file, s$statement)
  block <- cumsum(!duplicated(of) | .pdf_new_table(s$line))
  set <- stats::ave(block, of, FUN = function(b) b - b[1])
  o <- order(match(s$id, unique(s$id)), match(s$file, unique(s$file)), set, block)
  s <- s[o, , drop = FALSE]
  s$block <- match(block[o], unique(block[o]))
  # Said only where a report has both, and the block is one of them.
  one <- tapply(s$basis, s$block, function(b) if (all(b == b[1])) b[1] else NA_character_)
  both <- tapply(s$basis, s$id, function(b) length(unique(b)) > 1)
  s$whose <- ifelse(both[as.character(s$id)], c(consolidated = "group", parent = "parent")[one[s$block]], NA_character_)
  s
}

# Is a figure in this year's column of its block?
.xl_this_year <- function(s) {
  year <- stats::ave(ifelse(is.na(s$year), -Inf, s$year), s$block, FUN = max)
  ifelse(is.finite(year), s$year == year,
         s$column == stats::ave(s$column, s$block, FUN = min)) %in% TRUE
}
