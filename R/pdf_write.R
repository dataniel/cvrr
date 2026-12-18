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
#' * **Income statement**, **Balance sheet**, **Cash flow** and **Equity**: one
#'   block per report, with the lines down and the columns as printed. Sums are
#'   in bold, and a block that does not add up has a red heading. The heading
#'   of a column that does not add up is red, and a figure whose sign was
#'   turned because recognition lost it (`corrected`) is yellow.
#'   The XBRL element of each line, as far as its name tells, is to the right.
#' * **Notes**: the notes to all of them, with the line each explains.
#' * **Fixed assets**: the fixed asset note, as [read_pdf_movements()].
#' * **Tax**: the tax tables behind the accounts, `tax` of [pdf_verify()],
#'   where a report has any: the computation of taxable income, the
#'   depreciation for tax, the deferred tax, the losses carried forward and the
#'   owner's tax, each with its `kind`.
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
  if (!requireNamespace("openxlsx2", quietly = TRUE))
    cli::cli_abort(c("Writing the workbook needs the package {.pkg openxlsx2}.",
                     "i" = "Install it with {.code install.packages(\"openxlsx2\")}."))
  need <- c("reports", "accounts", "movements", "checks")
  if (!is.list(x) || !all(need %in% names(x)))
    cli::cli_abort("{.arg x} must be what {.fn pdf_verify} returned.")
  if (!is.character(file) || length(file) != 1 || !grepl("\\.xlsx$", file, ignore.case = TRUE))
    cli::cli_abort("{.arg file} must be one path ending in {.file .xlsx}.")
  if (file.exists(file) && !overwrite)
    cli::cli_abort("{.file {file}} is there already. Use {.code overwrite = TRUE} to replace it.")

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
  lines <- pdf_lines(x)
  panel <- as.data.frame(pdf_panel(x))
  panel$file <- NULL
  wb <- .xl_table(wb, "Panel", panel)
  sheets <- list(`Income statement` = "income", `Balance sheet` = c("assets", "liabilities"),
                 `Cash flow` = "cash flow", Equity = "equity")
  for (k in names(sheets)) wb <- .xl_statement(wb, k, x$accounts, x$reports, sheets[[k]])
  notes <- x$accounts[x$accounts$part == "note", c("cvr", "name", "period_end", "statement", "explains",
                                                   "note", "heading", "level", "line", "label", "role",
                                                   "column", "header", "year", "value", "reconciled",
                                                   "page", "file")]
  notes$file <- basename(notes$file)
  wb <- .xl_table(wb, "Notes", notes)
  mv <- as.data.frame(x$movements)
  if ("file" %in% names(mv)) mv$file <- basename(mv$file)
  wb <- .xl_table(wb, "Fixed assets", mv)
  # Only where a report has one: few published accounts do.
  if (!is.null(x$tax) && nrow(x$tax)) {
    tx <- as.data.frame(x$tax[c("cvr", "name", "period_end", "kind", "heading", "section", "line", "label",
                                "role", "column", "header", "year", "value", "rate", "reconciled", "page", "file")])
    tx$file <- basename(tx$file)
    wb <- .xl_table(wb, "Tax", tx)
  }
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

# Rows next to each other as one range each, so a style is set in few calls.
.xl_runs <- function(rows) {
  rows <- sort(unique(rows))
  if (!length(rows)) return(list())
  cut <- cumsum(c(1, diff(rows) != 1))
  lapply(split(rows, cut), range)
}

.xl_fill <- function(wb, sheet, rows, cols, color) {
  for (r in .xl_runs(rows))
    wb <- openxlsx2::wb_add_fill(wb, sheet, openxlsx2::wb_dims(rows = r[1]:r[2], cols = cols),
                                 color = openxlsx2::wb_color(hex = color))
  wb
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
  v <- which(names(d) == "value")
  if (length(v) && nrow(d))
    wb <- openxlsx2::wb_add_numfmt(wb, sheet, openxlsx2::wb_dims(rows = 1 + seq_len(nrow(d)), cols = v), "#,##0")
  openxlsx2::wb_set_col_widths(wb, sheet, cols = seq_len(ncol(d)),
                               widths = pmin(50, pmax(9, nchar(names(d)) + 2,
                                                      vapply(d, function(z) {
                                                        z <- as.character(utils::head(z, 200))
                                                        max(0, nchar(z[!is.na(z)])) + 1
                                                      }, 1))))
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

# One block per report: a heading, the words over the columns, and the lines.
.xl_statement <- function(wb, sheet, a, reports, kinds) {
  wb <- openxlsx2::wb_add_worksheet(wb, sheet)
  s <- a[a$part == "statement" & a$statement %in% kinds, ]
  if (!"element" %in% names(s)) s$element <- rep(NA_character_, nrow(s))
  if (!nrow(s)) {
    return(openxlsx2::wb_add_data(wb, sheet, "Not found in any report."))
  }
  width <- max(s$column)
  out <- list()
  heads <- integer(); bad <- integer(); half <- integer(); sums <- integer(); tops <- integer(); nums <- integer()
  fixed <- list(); off <- list()
  row <- 0L
  for (i in unique(s$id)) {
    r <- reports[reports$id == i, ]
    for (k in kinds) {
      x <- s[s$id == i & s$statement == k, ]
      if (!nrow(x)) next
      # Group and parent, or a second statement in another document: each a block.
      for (g in unique(paste(x$file, x$page[1]))) {
        y <- x[paste(x$file, x$page[1]) == g, ]
        y <- y[order(y$page, y$line, y$column), ]
        lines <- unique(y[c("page", "line", "label", "role", "note", "element")])
        lines <- lines[!duplicated(lines[c("page", "line")]), ]
        ok <- all(y$reconciled)
        some <- !ok && all(.pdf_this_year(y)$reconciled)
        title <- paste0(if (is.na(r$name[1])) "" else r$name[1], " (", r$cvr[1], "), ",
                        format(r$period_end[1]), if (length(kinds) > 1) paste0(": ", k),
                        if (ok) " \u2013 adds up" else if (some) " \u2013 adds up this year" else
                          " \u2013 does not add up", ", page ", y$page[1])
        hdr <- vapply(seq_len(width), function(c) {
          h <- y$header[y$column == c]
          h <- h[!is.na(h)]
          if (length(h)) h[1] else if (any(y$column == c)) paste("column", c) else ""
        }, "")
        blank <- function(n) as.list(rep(NA, n))
        block <- data.frame(matrix(NA, nrow(lines) + 3L, width + 3L))
        block[1, 1] <- title
        block[2, ] <- c("Note", "Line", hdr, "Element")
        for (j in seq_len(nrow(lines))) {
          block[2 + j, 1] <- lines$note[j]
          block[2 + j, 2] <- lines$label[j]
          block[2 + j, width + 3L] <- lines$element[j]
          for (c in seq_len(width)) {
            v <- y$value[y$page == lines$page[j] & y$line == lines$line[j] & y$column == c]
            if (length(v)) block[2 + j, 2 + c] <- v[1]
            if (any(y$corrected[y$page == lines$page[j] & y$line == lines$line[j] & y$column == c] %in% TRUE))
              fixed[[length(fixed) + 1L]] <- c(row + 2L + j, 2L + c)
          }
        }
        for (c in unique(y$column[!y$reconciled])) off[[length(off) + 1L]] <- c(row + 2L, 2L + c)
        heads <- c(heads, row + 1L)
        if (some) half <- c(half, row + 1L) else if (!ok) bad <- c(bad, row + 1L)
        tops <- c(tops, row + 2L)
        sums <- c(sums, row + 2L + which(lines$role == "sum"))
        nums <- c(nums, row + 2L + seq_len(nrow(lines)))
        out[[length(out) + 1L]] <- block
        row <- row + nrow(block)
      }
    }
  }
  d <- do.call(rbind, out)
  # Amounts as numbers, the words as words.
  for (c in seq_len(width) + 2L) {
    v <- suppressWarnings(as.numeric(d[[c]]))
    d[[c]] <- ifelse(seq_len(nrow(d)) %in% nums, v, NA)
  }
  wb <- openxlsx2::wb_add_data(wb, sheet, d, col_names = FALSE, na.strings = "")
  # The words over the columns are text, written over the numbers' places.
  for (t in tops) {
    h <- unlist(out[[which(tops == t)]][2, ])
    wb <- openxlsx2::wb_add_data(wb, sheet, t(h), start_row = t, col_names = FALSE, na.strings = "")
  }
  all <- seq_len(width + 2L)
  wb <- .xl_fill(wb, sheet, setdiff(heads, c(bad, half)), all, .XL_GREEN)
  wb <- .xl_fill(wb, sheet, half, all, .XL_YELLOW)
  wb <- .xl_fill(wb, sheet, bad, all, .XL_RED)
  for (z in off) wb <- .xl_fill(wb, sheet, z[1], z[2], .XL_RED)
  for (z in fixed) wb <- .xl_fill(wb, sheet, z[1], z[2], .XL_YELLOW)
  for (h in heads) wb <- openxlsx2::wb_add_font(wb, sheet, openxlsx2::wb_dims(rows = h, cols = 1), bold = TRUE)
  for (rr in .xl_runs(tops))
    wb <- openxlsx2::wb_add_font(wb, sheet, openxlsx2::wb_dims(rows = rr[1]:rr[2], cols = all), italic = TRUE,
                                 color = openxlsx2::wb_color(hex = "FF595959"))
  for (rr in .xl_runs(sums))
    wb <- openxlsx2::wb_add_font(wb, sheet, openxlsx2::wb_dims(rows = rr[1]:rr[2], cols = all), bold = TRUE)
  for (rr in .xl_runs(nums))
    wb <- openxlsx2::wb_add_numfmt(wb, sheet, openxlsx2::wb_dims(rows = rr[1]:rr[2], cols = seq_len(width) + 2L), "#,##0")
  openxlsx2::wb_set_col_widths(wb, sheet, cols = seq_len(width + 3L), widths = c(6, 55, rep(16, width), 45))
}
