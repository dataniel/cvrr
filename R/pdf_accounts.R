# From a folder of printed reports to data that has been checked
#
# The figures of a PDF have to prove themselves, and there are four ways they
# can: by adding up, by standing in two places, by following from one part of
# the report to another, and by being what was filed. This file puts the parts
# together and asks for all four.

#' Printed accounts, put together and checked
#'
#' The whole route in one call: whose reports they are, the income statement
#' with its notes, the movements in fixed assets, and a check of each figure
#' that has something to be checked against. Made for reports that are not in
#' the register, such as a company's internal accounts with specifications of
#' revenue and costs. Nothing leaves the machine.
#'
#' @section Accounts in several documents:
#' Put the documents in one folder. The income statement may be in one of them
#' and the notes in others: a document with no income statement of its own is
#' taken to be the notes to one that has, and they are read as one.
#'
#' They are matched by company, as CVR number or name, and by period. Where a
#' document does not say whose it is, it goes with the accounts in its folder,
#' if they are all one company's; where it does not say for which period, by the
#' year in its file name or over its columns. So with several companies, give
#' each a folder, and with several years put the year in the file name, such as
#' `noter 2023.pdf`. A document that could belong to more than one is left by
#' itself and named in a warning. `documents` in `reports` lists what was put
#' together, and `file` and `page` say where each figure is from.
#'
#' Two documents that each have an income statement, such as the filed report
#' and the internal one, stay two reports. Notes go with the longer of them. A
#' line may be explained in the accounts and again in another document; both are
#' returned, so take one `file` at a time when adding up notes.
#'
#' @section Many reports:
#' A report takes about a second. With `cores` the files are shared out between
#' that many R processes, which needs the package mirai; the result is the same.
#' It takes some seconds to start them, so it pays from some twenty files on.
#'
#' @section The checks:
#' * **statement adds up**: the lines come to the result for the year.
#' * **notes add up**: the notes the statement refers to come to the amounts of
#'   their lines. `detail` names those that do not, and those where no figures
#'   were found, which may be notes in words.
#' * **assets in the balance sheet**: the carrying amount of each class in the
#'   fixed asset note is on another page of the report as well.
#' * **result as filed**, **gross profit as filed** and **period as filed**: the
#'   same as in the XBRL filing for that company and year. Asked only where
#'   `xbrl` has it.
#'
#' Two more tell what to look into, and do not count against a report:
#' * **gross profit is specified**: is there anything to show what gross profit
#'   is made up of, in the statement or in a note? Published accounts may leave
#'   that out; it is what internal ones are for.
#' * **depreciation agrees**: the year's charge in the fixed asset note is the
#'   one in the statement or its notes. It is not where gains and losses on sales
#'   are in the same line.
#'
#' `ok` is `NA` where there was nothing to ask. A report is `verified` if its
#' statement adds up and none of the first six says no; look at the others by hand.
#'
#' @param path PDF files, or a folder of them.
#' @param xbrl The filings to hold the reports against: what [read_reports()]
#'   or [read_xbrl()] returned, or a folder of XBRL files. `NULL` for none.
#' @param cores How many R processes to share the files between. `1`, the
#'   default, uses only this session. See the section on many reports.
#'
#' @return A list of tibbles:
#' \describe{
#'   \item{`reports`}{one row per report, as [read_pdf_reports()], with the
#'     `documents` it was read from,
#'     `verified` and the checks that said no in `failed`}
#'   \item{`accounts`}{the statement and the notes, as [read_pdf_income()], with
#'     `as_filed`: is the amount in the filing for the same year?}
#'   \item{`movements`}{the fixed asset note, as [read_pdf_movements()]}
#'   \item{`checks`}{one row per report and check: `check`, `ok`, `detail`}
#' }
#' The list can be given to `writexl::write_xlsx()` as it is, for one sheet each.
#'
#' @seealso [read_reports()] for the same from XBRL; [read_pdf_tables()] for
#'   what is in neither part.
#' @examples
#' \dontrun{
#' filed <- read_reports("materiale/xbrl")
#' a <- read_pdf_accounts("internt", xbrl = filed)
#' a$reports[!a$reports$verified, c("cvr", "period_end", "failed")]
#'
#' # From revenue to gross profit, with the notes to each line
#' x <- a$accounts[a$accounts$role == "line" & a$accounts$column == 1, ]
#' x[c("cvr", "year", "explains", "label", "value", "as_filed")]
#'
#' writexl::write_xlsx(a, "regnskaber.xlsx")
#' }
#' @export
read_pdf_accounts <- function(path, xbrl = NULL, cores = 1) {
  facts <- .pdf_filed(xbrl)
  x <- .pdf_read(path, c("income", "movements"), cores)
  accounts <- .pdf_income_table(x)
  movements <- .pdf_movements_table(x)
  docs <- x$reports
  reports <- docs[docs$holds != "notes", ]
  reports <- tibble::as_tibble(reports[c("id", "cvr", "name", "period_start", "period_end",
                                         "report", "first_page", "last_page", "file")])
  reports$documents <- vapply(reports$id, function(i)
    paste(unique(basename(docs$file[docs$id == i])), collapse = "; "), "")
  amounts <- x$amounts
  if (is.null(amounts)) amounts <- data.frame(report = integer(), page = integer(),
                                              value = numeric(), file = character())
  amounts$id <- docs$id[match(paste(amounts$file, amounts$report), paste(docs$file, docs$report))]

  accounts$as_filed <- rep(NA, nrow(accounts))
  checks <- vector("list", nrow(reports))
  for (k in seq_len(nrow(reports))) {
    r <- reports[k, ]
    mine <- which(accounts$id == r$id)
    move <- movements[movements$id == r$id, ]
    f <- .pdf_filing(facts, r)
    if (!is.null(f$now)) {
      i <- mine[accounts$year[mine] %in% as.integer(format(r$period_end, "%Y"))]
      accounts$as_filed[i] <- .pdf_in(accounts$value[i], accounts$unit[i], f$now$value)
    }
    checks[[k]] <- cbind(r[rep(1, 8), c("id", "cvr", "name", "period_end", "report")],
                         .pdf_checks(accounts[mine, ], move,
                                     amounts[amounts$id %in% r$id, ], r, f),
                         file = r$file)
  }
  checks <- if (length(checks)) tibble::as_tibble(do.call(rbind, checks)) else
    tibble::tibble(id = integer(), cvr = character(), name = character(), period_end = as.Date(character()),
                   report = integer(), check = character(), ok = logical(),
                   detail = character(), file = character())
  of <- function(k) checks$id == reports$id[k] &
    !checks$check %in% c("gross profit is specified", "depreciation agrees")
  each <- seq_len(nrow(reports))
  reports$verified <- vapply(each, function(k) {
    ok <- checks$ok[of(k)]
    isTRUE(ok[1]) && !any(ok %in% FALSE)
  }, NA)
  reports$failed <- vapply(each, function(k) {
    no <- checks$check[of(k) & checks$ok %in% FALSE]
    if (length(no)) paste(no, collapse = ", ") else NA_character_
  }, "")
  list(reports = reports, accounts = accounts, movements = movements, checks = checks)
}

.pdf_checks <- function(a, move, amounts, r, f) {
  check <- c("statement adds up", "notes add up", "gross profit is specified",
             "assets in the balance sheet", "depreciation agrees",
             "result as filed", "gross profit as filed", "period as filed")
  ok <- rep(NA, length(check))
  detail <- rep(NA_character_, length(check))
  kr <- function(x) paste(format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE), collapse = " / ")
  s <- a[a$part == "statement", ]
  ok[1] <- nrow(s) > 0 && all(s$reconciled)
  if (!nrow(s)) detail[1] <- "no income statement was found"
  # Group and parent may each have a statement; the first is the group's.
  s1 <- s[s$file == s$file[1] & s$page == s$page[1] & s$column == min(s$column, Inf), ]
  n <- a[a$part == "note", ]

  ref <- unique(s[!is.na(s$note), c("label", "note")])
  if (nrow(ref)) {
    tied <- ref$label %in% n$explains[n$reconciled & n$level == 1L]
    read <- ref$label %in% n$explains
    if (any(read)) ok[2] <- all(tied[read])
    say <- function(i, what) if (any(i))
      paste0(what, paste0(ref$label[i], " (note ", ref$note[i], ")", collapse = "; "))
    d <- c(say(read & !tied, "another amount: "), say(!read, "no figures found: "))
    if (length(d)) detail[2] <- paste(d, collapse = ". ")
  }
  gross <- which(grepl("^\\W*(brutto(fortjeneste|resultat|avance)|gross (profit|result|margin|loss))", tolower(s1$label)))[1]
  if (!is.na(gross)) {
    g <- s1[gross, ]
    ok[3] <- g$role == "sum" || g$label %in% n$explains[n$reconciled]
    if (!ok[3]) detail[3] <- "the report begins with it and has no note to it"
  }
  if (nrow(move)) {
    carry <- move[move$layer == "carrying" & move$value != 0, ]
    if (nrow(carry)) {
      # On another page; in another document perhaps in other units.
      is_in <- function(v, i) {
        here <- amounts$file == carry$file[i]
        any(abs(amounts$value[!here | amounts$page != carry$page[i]] - abs(v)) <= 1.5) ||
          any(abs(amounts$value[!here] * 1000 - abs(v)) <= 501) ||
          any(abs(amounts$value[!here] - abs(v) * 1000) <= 501)
      }
      seen <- vapply(seq_len(nrow(carry)), function(i) is_in(carry$value[i] / carry$unit[i], i), NA)
      # Ships and equipment may be one line in the balance sheet.
      if (sum(!seen) > 1 && is_in(sum(carry$value[!seen] / carry$unit[!seen]), 1L)) seen[] <- TRUE
      ok[4] <- all(seen)
      if (!all(seen)) detail[4] <- paste(unique(carry$heading[!seen]), collapse = "; ")
    }
    charge <- sum(abs(move$value[move$layer == "depreciation" & move$item == "charge"]))
    d <- a[grepl("afskriv|nedskriv|depreciation|amorti", tolower(a$label)) & a$value != 0, ]
    if (nrow(d) && charge > 0) {
      near <- max(d$unit, move$unit) * 1.5 + 1
      ok[5] <- any(abs(abs(d$value) - charge) <= near)
      if (!ok[5]) detail[5] <- paste(kr(charge), "in the note,", kr(abs(d$value[1])), "in the statement")
    }
  }
  if (!is.null(f$now) && nrow(s1)) {
    same <- function(line, names) {
      v <- f$now$value[grepl(names, f$now$element)]
      if (!length(v) || !nrow(line)) return(list(NA, NA_character_))
      hit <- .pdf_in(line$value[1], line$unit[1], v, sign = TRUE)
      list(hit, if (!hit) paste(kr(line$value[1]), "here,", kr(unique(v)), "filed") else NA_character_)
    }
    x <- same(s1[nrow(s1), ], "^ProfitLoss$")
    ok[6] <- x[[1]]; detail[6] <- x[[2]]
    if (!is.na(gross)) {
      x <- same(s1[gross, ], "^Gross(ProfitLoss|Result)$")
      ok[7] <- x[[1]]; detail[7] <- x[[2]]
    }
  }
  if (length(f$start) && !is.na(r$period_start)) {
    ok[8] <- r$period_start %in% f$start
    if (!ok[8]) detail[8] <- paste(r$period_start, "here,", paste(f$start, collapse = " / "), "filed")
  }
  data.frame(check = check, ok = ok, detail = detail)
}

# Is each amount one of the filed ones? To the thousand where either is.
.pdf_in <- function(v, unit, filed, sign = FALSE) {
  if (!length(v)) return(logical())
  if (!sign) { v <- abs(v); filed <- abs(filed) }
  room <- ifelse(filed %% 1000 == 0 & filed != 0, 501, 1.01)
  out <- vapply(seq_along(v), function(i)
    any(abs(filed - v[i]) <= pmax(room, if (unit[i] == 1000) 501 else 0)), NA)
  ifelse(v == 0, NA, out)
}

# The facts of the filings, whatever form they were given in.
.pdf_filed <- function(xbrl, call = parent.frame()) {
  if (is.null(xbrl)) return(NULL)
  force(call)
  if (is.character(xbrl)) xbrl <- read_xbrl(xbrl)
  f <- if (is.data.frame(xbrl)) xbrl else if (is.list(xbrl)) xbrl$facts
  need <- c("cvr", "period_start", "period_end", "elementid", "enddate", "value")
  if (!is.data.frame(f) || !all(need %in% names(f)))
    cli::cli_abort(c("{.arg xbrl} must be what {.fn read_reports} or {.fn read_xbrl} returned, or a folder of XBRL files.",
                     "i" = "It needs the columns {.field {need}}."), call = call)
  f <- as.data.frame(f)[need]
  f$element <- sub("^.*[:_]", "", f$elementid)
  f
}

# Those of one company and year.
.pdf_filing <- function(facts, r) {
  if (is.null(facts) || is.na(r$cvr) || is.na(r$period_end)) return(NULL)
  i <- which(facts$cvr == r$cvr & as.Date(facts$period_end) == r$period_end)
  if (!length(i)) return(NULL)
  f <- facts[i, ]
  now <- f[!is.na(f$value) & (is.na(f$enddate) | as.Date(f$enddate) == r$period_end), ]
  list(now = if (nrow(now)) now, start = unique(stats::na.omit(as.Date(f$period_start))))
}
