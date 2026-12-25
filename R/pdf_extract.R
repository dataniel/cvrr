# Step 3 of 3: what is wanted, tidy and verified
#
# Each statement is taken out the same way: one row per figure, as far down as
# the notes go, and only what has proved itself - a statement whose details add
# up to its total, a class of fixed assets that moves from its start to its
# end and ends in the balance sheet.

#' The income statement, balance sheet, cash flow, fixed assets, equity, key
#' figures or a panel, tidy and verified
#'
#' @description
#' The last of three steps: [pdf_text()] reads the PDFs, [pdf_verify()] finds
#' the statements and checks them, and `pdf_extract()` takes one of them out,
#' one row per figure.
#'
#' * `"income"`, `"balance"` and `"cash_flow"`: each line of the statement,
#'   replaced by the lines of its note where they add up to it, and those by
#'   theirs, so that the details come to the result for the year, to the total
#'   of assets and of liabilities, or to the cash at the end of the year less
#'   that at its start.
#' * `"fixed_assets"`: the intangible and tangible fixed assets, class by
#'   class, from cost and depreciation at the start through additions,
#'   disposals and depreciation to the end and the carrying amount.
#' * `"equity"`: each reserve and the total from the start through the year
#'   to the end.
#' * `"key_figures"`: the main amounts and ratios of several years, as set out
#'   under "Hoved- og nøgletal": one row per figure and year, with the three
#'   years that are in no statement of the report.
#' * `"panel"`: one row per company and year with the figures as variables
#'   (`revenue`, `gross_profit`, `profit`, `assets`, `equity`, ...), the same
#'   as [xbrl_panel()] gives for the filings. [xbrl_ratios()] takes it.
#'
#' @section Verified:
#' With `verified = TRUE`, the default, only what has proved itself is given:
#' a statement whose details come to its total (and for the balance sheet,
#' assets equal to liabilities); a class of fixed assets whose every layer
#' comes from its start to its end and whose carrying amount is the line in the
#' balance sheet, alone or with others that share the line; equity whose
#' every reserve comes from its start to its end and whose total is that of
#' the balance sheet. A note that does not come to its line is not taken: the
#' line stands as printed. A note to a line of the income statement that ends
#' in the line without adding up to it is taken, with a residual for the rest
#' (see [pdf_detail()]); its lines are `verified = FALSE`. With
#' `verified = FALSE` all of it is given, with `verified` on each row.
#'
#' A key figure is verified where its row is a line of the statements in this
#' year and last, or where the amounts beside it give it: an equity ratio, a
#' margin, the change in cash. A number of employees, or a ratio by a
#' definition of the company's own, is held against nothing and needs
#' `verified = FALSE`.
#'
#' @section With the filings:
#' Given `xbrl`, the printed and the filed are put together. For a report
#' that has both, each line of the filing is set out with the lines of the PDF
#' that make it, where they come to it: the PDF's specifications under the
#' filing's lines, and lines the filing has no element for, as ships among
#' the fixed assets, where they come to the line the filing has for them. A
#' line of the filing that the PDF does not come to is taken from the filing.
#' A report that is only filed is taken from the filing, one that is only
#' printed from the PDF. `source` on each row says which: `"xbrl"`, `"pdf"`,
#' or `"both"` where the two have the same line and agree. Only what is
#' verified on either side is used. [pdf_compare()] shows where they differ.
#' In the panel, a figure is the filing's where it has one and the PDF's where
#' it does not, as the revenue often is.
#'
#' What passed and what failed for each report is in `attr(, "status")`, and
#' printing what [pdf_verify()] returned gives it for all the statements.
#'
#' @section Levels:
#' How deep a figure stands in a report tells how the report was printed, not
#' what the figure is: one has the staff costs in the statement and the wages
#' in a note, the next has the wages in the statement itself, and a third has
#' the staff costs in a note to the capacity costs. `depth`, `statement_line`,
#' `detail_1` and on are that print as it stands. `level_1`, `level_2`,
#' `level_3` and on are one plan for all reports, so that figures can be added
#' and compared across them:
#'
#' * `level_1` is the group. In the income statement `"Bruttofortjeneste"`
#'   (revenue, goods, external expenses), `"Driftsomkostninger"` (staff,
#'   depreciation), `"Finansielle poster"` and `"Skat"`; in the balance sheet
#'   `"Materielle anlægsaktiver"`, `"Tilgodehavender"`, `"Kortfristede
#'   gældsforpligtelser"` and so on; in the cash flow `"Driftsaktivitet"`,
#'   `"Investeringsaktivitet"` and `"Finansieringsaktivitet"`.
#' * `level_2` is the line of the Danish Financial Statements Act:
#'   `"Personaleomkostninger"`, `"Andre eksterne omkostninger"`; and in the
#'   balance sheet `"Gæld til kreditinstitutter"`, with no word of its term,
#'   which `level_1` has.
#' * `level_3` and on is what is told under it: `"Lønninger"`, `"Pensioner"`.
#'
#' The groups of the income statement end where the act's own lines do. The
#' gross profit is what section 32 lets a small company print as one amount:
#' the first five lines of the schedule by nature, or by function the revenue,
#' the production costs and the other operating income, wherever a report has
#' that last one. A report may print a gross profit without it; `level_1` has
#' it in for all of them.
#'
#' Staff costs are `level_2` and wages `level_3` wherever they were printed.
#' `placed` says how the line of the plan was found: `"name"` (it, or a line
#' it is told under, has a name the package knows), `"total"` (it is printed
#' under a total or a heading that has one), `"word"` (by a word in its name,
#' as "Gager, kontor"), `"place"` (by where it stands between the results of
#' the statement, and by its sign) or `"own"` (by your `place`). The last but
#' one is the least certain, and `attr(, "status")` counts those in
#' `by_place`: look at them, and where one is wrong, say where it belongs with
#' `place`.
#'
#' Over 330 public reports read in 2026, the groups came to the same amount as
#' in the filing for 99.8 of 100 in the income statement, 99.8 in the balance
#' sheet and 99.2 in the cash flow, and the lines both had for 99.9, 99.4 and
#' 98.4 of 100. That is not what to expect of internal accounts: a public
#' report has few lines of a company's own making, and an internal one many.
#' `placed` and `by_place` are there for those.
#'
#' @param x What [pdf_verify()] returned. PDF files, a folder of them, or what
#'   [pdf_text()] returned will do as well: the steps before are then run
#'   first. Reading is the slow one, so for more than one question, keep what
#'   [pdf_verify()] returns.
#' @param what `"income"`, `"balance"`, `"cash_flow"`, `"fixed_assets"`,
#'   `"equity"`, `"key_figures"` or `"panel"`.
#' @param verified Only what has proved itself? See the section.
#' @param scenario For the statements: `"actual"` (default), `"budget"` or
#'   `"variance"`, where the columns of internal accounts give them.
#' @param comparative For the statements: also the earlier years printed
#'   beside a report's own, where no report of their own was read?
#' @param xbrl The filings of the same companies, as [read_reports()] returned
#'   them, to put together with the PDFs. See the section.
#' @param place For the statements: where lines with names of your company's
#'   own belong, as `c("Fremmed arbejde" = "Vareforbrug")`: the name as
#'   printed, and the `level_2` it is part of. It goes before what the package
#'   finds. A name of a group (`level_1`) makes it a line of that group.
#'
#' @return A tibble, with the status of each report in `attr(, "status")`.
#'
#' For the statements: `cvr`, `name`, `period_start`, `period_end`, `basis`
#' (`"parent"` or `"consolidated"`), `scenario`, `statement` (`"income"`,
#' `"assets"`, `"liabilities"` or `"cash flow"`), `kind` (`"detail"`;
#' `"total"` for the result or the total of a side; `"opening"` and
#' `"closing"` for the cash at the start and the end), `level_1`, `level_2`,
#' `level_3` and on (the group, the line and what is told under it, the same
#' for every report) and `placed`: see the section on levels; `depth`,
#' `statement_line` (the line of the statement), `detail_1` (the line of its
#' note), `detail_2` (of the note to that), and so on as deep as any goes,
#' `label`, `element` (the XBRL element, where the name tells), `value`,
#' `residual` (the rest of a line its note in the income statement does not
#' come to, labelled `"Residual"`),
#' `verified`, `confirmed` (the same amount stands in two places), `note`,
#' `page`, `file` and `currency` (as the report says, see `reports` in
#' [pdf_verify()]). The details add up to the total; costs are negative.
#'
#' For fixed assets and equity: `cvr`, `name`, `period_start`, `period_end`,
#' `basis` (`"parent"` or `"consolidated"`; the equity is the parent's),
#' `what`, `category` (`"intangible"`, `"tangible"`, `"equity"`), `class`
#' (the element of the class, or the reserve; `NA` for the total of equity, and
#' for a class the taxonomy has no name for, as fishing quotas),
#' `heading` (the class as printed), `layer` (`"cost"`, `"depreciation"`,
#' `"revaluation"`, `"carrying"`, `"equity"`), `item` (`"opening"`,
#' `"additions"`, `"disposals"`, `"transfers"`, `"charge"`, `"reversals"`, ...,
#' `"closing"`; for equity `"movement"` between), `label` (`NA` where the
#' figure is not printed but follows from the others), `value` (signed, so
#' that the opening and what moved come to the closing), `adds_up`,
#' `in_balance`, `verified`, `page`, `file` and `currency`. Where a note only
#' follows the carrying amount from the start of the year to its end, all of it
#' is in the layer `"carrying"`.
#'
#' For the key figures: `cvr`, `name`, `period_start` and `period_end` of the
#' report, `basis` (`NA` from a PDF: where group and parent each have a table,
#' `table` tells them apart), `section` (the heading of a part of the table),
#' `label`, `element`, `measure` (`"amount"`, `"ratio"` or `"number"`, as of
#' employees), `year` (the year of the figure), `value` (amounts in units, a
#' ratio as printed), `statement_line` (the line of the statements it is),
#' `verified`, `table`, `page`, `file` and `currency`.
#'
#' For the panel: the columns of [xbrl_panel()], with `scenario`, `derived`
#' (the figures that follow from the rest of the balance sheet, as a long term
#' debt of nought that no line was printed for), `figures` and `verified` (how
#' many there are, and how many of them are verified) and `source`. With
#' `verified = TRUE` the figures of a statement that has not proved itself are
#' `NA`.
#'
#' @seealso [pdf_text()] and [pdf_verify()], the steps before; [pdf_write()]
#'   for all of it in a workbook.
#' @examples
#' \dontrun{
#' a <- pdf_verify(pdf_text("internt"))
#' income <- pdf_extract(a, "income")
#' attr(income, "status")                 # what passed, and why not
#'
#' # The same lines for every company, however each report was printed
#' aggregate(value ~ name + period_end + level_1 + level_2, data = income, sum)
#'
#' # And the wages, pensions and so on under the staff costs
#' staff <- income[income$level_2 %in% "Personaleomkostninger", ]
#' staff[c("name", "period_end", "level_3", "value")]
#'
#' # What was placed by where it stands: look at it, and say if it is wrong
#' income[income$placed %in% "place", c("name", "label", "level_2", "value")]
#' pdf_extract(a, "income", place = c("Fremmed arbejde" = "Vareforbrug"))
#'
#' pdf_extract(a, "balance")
#' pdf_extract(a, "cash_flow")
#' fixed <- pdf_extract(a, "fixed_assets")
#' fixed[fixed$item == "additions", c("name", "period_end", "class", "value")]
#' pdf_extract(a, "equity")
#'
#' # Five years of the main amounts from one report
#' k <- pdf_extract(a, "key_figures")
#' k[k$element %in% "Assets", c("name", "year", "value")]
#'
#' # One row per company and year, and the ratios on it
#' p <- pdf_extract(a, "panel")
#' p[c("name", "period_end", "revenue", "gross_profit", "profit", "equity")]
#' xbrl_ratios(p, group = "currency")
#' }
#' @export
pdf_extract <- function(x, what = c("income", "balance", "cash_flow", "fixed_assets", "equity", "key_figures", "panel"),
                        verified = TRUE, scenario = "actual", comparative = FALSE, xbrl = NULL, place = NULL) {
  what <- .one_of(what, c("income", "balance", "cash_flow", "fixed_assets", "equity", "key_figures", "panel"))
  if (!isTRUE(verified) && !isFALSE(verified))
    cli::cli_abort("{.arg verified} must be {.code TRUE} or {.code FALSE}.")
  if (length(place)) {
    if (!what %in% c("income", "balance", "cash_flow"))
      cli::cli_abort("{.arg place} is for {.val income}, {.val balance} and {.val cash_flow}, not for {.val {what}}.")
    .level_target(place, .level_plan(what))
  }
  # Last, because it may be a folder to read: a slip in the rest is said first.
  x <- .checked_pdfs(x)
  if (what == "panel") return(.pdf_extract_panel(x, verified, scenario, comparative, xbrl))
  if (what == "key_figures") return(.pdf_extract_key(x, verified, xbrl))

  if (what %in% c("income", "balance", "cash_flow")) {
    d <- pdf_detail(x, what, scenario, comparative, place)
    out <- d$lines
    status <- d$status
    if (verified) {
      ok <- status[status$adds_up %in% TRUE, c("cvr", "name", "period_end", "basis")]
      keep <- paste(out$cvr, out$name, out$period_end, out$basis) %in%
        paste(ok$cvr, ok$name, ok$period_end, ok$basis)
      out <- out[keep, , drop = FALSE]
    }
  } else {
    m <- pdf_movements(x)
    out <- m$lines[m$lines$what == if (what == "fixed_assets") "fixed assets" else "equity", , drop = FALSE]
    status <- m$status
    status <- if (what == "fixed_assets")
      status[c("cvr", "name", "period_start", "period_end", "fixed_classes", "fixed_adds_up",
               "fixed_in_balance", "file", "copies")] else
      status[c("cvr", "name", "period_start", "period_end", "reserves", "equity_adds_up",
               "equity_in_balance", "file", "copies")]
    if (verified && nrow(out)) {
      # A class, or the equity of a report, is taken whole or not at all.
      unit <- if (what == "fixed_assets") paste(out$file, out$period_end, out$basis, out$class, out$heading) else
        paste(out$file, out$period_end)
      whole <- tapply(out$verified %in% TRUE, unit, all)
      out <- out[whole[unit], , drop = FALSE]
    }
  }
  if (!is.null(xbrl)) {
    if (what %in% c("income", "balance", "cash_flow")) {
      q <- xbrl_extract(xbrl, what, verified = TRUE)
      out <- .pdf_combine(out, q, what)
      if (is.null(out)) out <- q[0, , drop = FALSE]
      status <- .pdf_combine_status(out, status, attr(q, "status"))
    } else if (what == "fixed_assets") {
      q <- xbrl_extract(xbrl, "fixed_assets", verified = FALSE)
      out <- .pdf_combine_fixed(out, q)
    }
    out <- out[order(out$cvr, out$period_end), , drop = FALSE]
  }
  # The currency each report says it is in; a figure from the filing alone
  # has none from the print.
  if ("currency" %in% names(x$reports)) {
    r <- x$reports
    out$currency <- r$currency[match(paste(out$cvr, out$period_end), paste(r$cvr, r$period_end))]
  }
  rownames(out) <- NULL
  out <- tibble::as_tibble(out)
  attr(out, "status") <- tibble::as_tibble(status)
  out
}

# Per report, where the combined figures came from.
.pdf_combine_status <- function(out, ps, qs) {
  if (is.null(out) || !nrow(out)) return(ps)
  k <- paste(out$cvr, out$period_end, out$basis)
  d <- out$kind == "detail"
  # The name as printed where there is one; a filing may spell it otherwise.
  st <- out[!duplicated(k), c("cvr", "name", "period_end", "basis")]
  kk <- paste(st$cvr, st$period_end, st$basis)
  st$from_pdf <- vapply(kk, function(z) sum(d & k == z & out$source == "pdf"), 1L)
  st$from_xbrl <- vapply(kk, function(z) sum(d & k == z & out$source == "xbrl"), 1L)
  st$from_both <- vapply(kk, function(z) sum(d & k == z & out$source == "both"), 1L)
  st$total <- vapply(kk, function(z) { t <- out$value[k == z & out$kind %in% c("total")]; if (length(t)) t[1] else NA_real_ }, 1)
  st$adds_up <- vapply(kk, function(z) {
    t <- out[k == z & out$kind == "total", , drop = FALSE]
    if (!nrow(t)) return(NA)
    all(vapply(unique(t$statement), function(sd) abs(sum(out$value[d & k == z & out$statement == sd]) - t$value[t$statement == sd][1]) <=
      max(1.01, 0.0005 * abs(t$value[t$statement == sd][1])), NA))
  }, NA)
  rownames(st) <- NULL
  st
}

# The key figures of several years, one row for each and year. A figure is
# verified where its row is a line of the statements in the two years they
# have, or where the amounts beside it give it.
.pdf_extract_key <- function(x, verified, xbrl) {
  k <- x$key_figures
  if (is.null(k))
    cli::cli_abort(c("{.arg x} was made by an earlier version of the package, which did not read the key figures.",
                     "i" = "Run {.fn pdf_verify} again, on the text {.fn pdf_text} gave: it need not be read again."))
  k <- as.data.frame(k)
  r <- x$reports
  out <- data.frame(k[c("cvr", "name", "period_start", "period_end")], basis = rep(NA_character_, nrow(k)),
                    k[c("section", "label", "element", "measure", "year", "value", "statement_line")],
                    verified = k$agrees %in% TRUE, k[c("table", "page", "file", "agrees", "step")],
                    row = paste(k$page, k$table, k$line))
  out <- out[!is.na(out$value), , drop = FALSE]
  at <- match(k$id[!is.na(k$value)], r$id)
  out$currency <- if ("currency" %in% names(r)) r$currency[at] else rep(NA_character_, nrow(out))
  out$currency[out$measure != "amount"] <- NA
  st <- r[c("id", "cvr", "name", "period_start", "period_end")]
  count <- function(i) as.integer(table(factor(k$id[i], levels = st$id)))
  st$key_figures <- count(!is.na(k$value))
  st$verified <- count(!is.na(k$value) & k$agrees %in% TRUE)
  st$disagree <- count(!is.na(k$value) & k$agrees %in% FALSE)
  ch <- x$checks[x$checks$check == "key figures as in the statements", ]
  st$detail <- ch$detail[match(st$id, ch$id)]
  st$file <- r$file
  st <- st[setdiff(names(st), "id")]
  # Put together before anything is left out: a figure that stands in both is
  # read right, though nothing else in either tells.
  if (!is.null(xbrl)) out <- .pdf_combine_key(out, .xbrl_extract_key(.facts(xbrl), c("parent", "consolidated"), whole = TRUE))
  if (verified) out <- out[out$verified, , drop = FALSE]
  out[c("agrees", "step", "row")] <- NULL
  rownames(out) <- NULL
  out <- tibble::as_tibble(out)
  attr(out, "status") <- tibble::as_tibble(st)
  out
}

# The panel: a figure goes by the statement it is in. With `verified`, those
# of a statement that has not proved itself are left out, and so is a row with
# nothing left.
.pdf_extract_panel <- function(x, verified, scenario, comparative, xbrl) {
  p <- pdf_panel(x, c("parent", "consolidated"), scenario)
  if (!isTRUE(comparative) && nrow(p)) p <- p[!p$comparative %in% TRUE, , drop = FALSE]
  if (!nrow(p) && is.null(xbrl)) {
    attr(p, "status") <- tibble::as_tibble(p[intersect(names(p), c(.KEYS, "basis"))])
    return(p)
  }
  status <- p[intersect(names(p), c(.KEYS, "basis", "scenario", .PANEL_TRUST, "verified",
                                    "figures", "derived", "file"))]
  if (verified) p <- .panel_verified(p)
  if (!is.null(xbrl)) p <- .pdf_combine_panel(p, xbrl, verified)
  if ("currency" %in% names(x$reports)) {
    r <- x$reports
    cur <- r$currency[match(paste(p$cvr, p$period_end), paste(r$cvr, r$period_end))]
    filed <- p[["currency"]]
    p$currency <- if (is.null(filed)) cur else ifelse(is.na(cur), filed, cur)
  }
  p <- .key_first(p)
  attr(p, "variables") <- .PANEL_VARS
  class(p) <- unique(c("cvrr_panel", class(p)))
  attr(p, "status") <- tibble::as_tibble(as.data.frame(status))
  p
}

# Which statement each variable of a panel is from, and the column that says
# whether that statement holds.
.PANEL_TRUST <- c(income = "income_reconciled", balance = "balance_reconciled",
                  cashflow = "cashflow_reconciled")

.panel_statement <- function(p) {
  of <- c(vapply(.PANEL_VARS, `[[`, "", "st"),
          tax = "income", net_financials = "income", ebitda = "income")
  of[names(of) %in% names(p)]
}

.panel_verified <- function(p) {
  of <- .panel_statement(p)
  for (v in names(of)) p[[v]][!p[[.PANEL_TRUST[[of[[v]]]]]] %in% TRUE] <- NA
  p[rowSums(!is.na(as.data.frame(p)[names(of)])) > 0, , drop = FALSE]
}

# The filing's figure where it has one, the print's where it has none: the
# filing is in whole kroner and says what each figure is, and the print has
# what the filing left out.
.pdf_combine_panel <- function(p, xbrl, verified) {
  q <- suppressMessages(xbrl_panel(xbrl, basis = c("parent", "consolidated")))
  if (verified) q <- .panel_verified(q)
  p <- as.data.frame(p)
  q <- as.data.frame(q)
  of <- .panel_statement(q)
  key <- function(d) paste(d$cvr, d$period_end, d$basis)
  own <- if (nrow(p)) p$scenario %in% "actual" else logical()
  i <- match(key(p), key(q))
  i[!own] <- NA
  there <- !is.na(i)
  filed <- printed <- rep(FALSE, nrow(p))
  for (v in names(of)) {
    if (is.null(p[[v]])) p[[v]] <- rep(NA_real_, nrow(p))
    take <- there & !is.na(q[[v]][i])
    printed <- printed | (!take & !is.na(p[[v]]))
    filed <- filed | take
    p[[v]][take] <- q[[v]][i][take]
    # The statement holds where the side its figures are from does.
    t <- .PANEL_TRUST[[of[[v]]]]
    p[[t]][take] <- q[[t]][i][take]
  }
  for (v in setdiff(names(q), c(names(p), "corrections"))) p[[v]] <- q[[v]][i]
  p$source <- ifelse(filed & printed, "both", ifelse(filed, "xbrl", "pdf"))[seq_len(nrow(p))]
  rest <- q[!key(q) %in% key(p[own, , drop = FALSE]), , drop = FALSE]
  if (nrow(rest)) {
    rest$source <- "xbrl"
    rest$scenario <- "actual"
    rest$comparative <- FALSE
    rest$corrections <- NULL
    p <- as.data.frame(data.table::rbindlist(list(p, rest), fill = TRUE))
  }
  p <- tibble::as_tibble(p)
  p[order(p$cvr, p$period_end, p$basis, p$scenario), , drop = FALSE]
}

# Fixed assets: a class from the PDF where it is verified there, else from the
# filing; a class in one of them only, from that one. The two may call the same
# class by different names (see .fixed_pairs), and one may have in one class
# what the other has in two. Then the classes that come to the line of the
# balance sheet are kept, or its assets would be counted twice. `q` has all the
# classes filed, for their sum is that line where the note covers it; those that
# do not add up are not used.
.pdf_combine_fixed <- function(p, q) {
  p$source <- rep("pdf", nrow(p))
  q$source <- rep("xbrl", nrow(q))
  q$element <- NULL
  end <- which(q$layer == "carrying" & q$item == "closing" & q$in_balance %in% TRUE)
  lines <- tapply(abs(q$value[end]), paste(q$cvr, q$period_end, q$basis, q$category)[end], sum)
  q <- q[q$verified %in% TRUE, , drop = FALSE]
  if (!nrow(q) || !nrow(p)) return(.pdf_bind(list(p, q)))
  g <- .fixed_pairs(p, q)
  P <- g$pdf
  Q <- g$xbrl
  # A class that only the filing has a name for, as the quotas of a fishing
  # company, has it from there.
  one <- which(!is.na(P$to) & is.na(P$class) & P$alone)
  k <- match(g$p, one)
  p$class[!is.na(k)] <- Q$class[P$to[one]][k[!is.na(k)]]
  cat <- match(g$p, which(!is.na(P$to)))
  p$category[!is.na(cat)] <- Q$category[P$to[!is.na(P$to)]][cat[!is.na(cat)]]
  # The same figure in both.
  at <- paste(P$to[g$p], p$layer, p$item)
  there <- match(at, paste(g$q, q$layer, q$item))
  same <- !is.na(there) & P$alone[g$p] &
    abs(abs(p$value) - abs(q$value[there])) <= ifelse(P$whole[g$p], 1.01, 501)
  p$source[same %in% TRUE] <- "both"

  keep_p <- rep(TRUE, nrow(P))
  keep_q <- !Q$paired
  P$category <- ifelse(is.na(P$to), P$category, Q$category[P$to])
  for (i in split(seq_len(nrow(Q)), paste(Q$where, Q$category))) {
    j <- which(P$where == Q$where[i[1]] & P$category == Q$category[i[1]])
    lone_q <- i[!Q$paired[i]]
    lone_p <- j[is.na(P$to[j])]
    line <- lines[paste(Q$where[i[1]], Q$category[i[1]])]
    if (!length(lone_q) || !length(lone_p) || is.na(line)) next
    room <- sum(ifelse(P$whole[j], 1.01, 501)) + length(i)
    held <- sum(P$carrying[setdiff(j, lone_p)], na.rm = TRUE)
    is_line <- function(v) abs(v - line) <= room
    if (is_line(held + sum(P$carrying[lone_p], na.rm = TRUE))) keep_q[lone_q] <- FALSE
    else if (is_line(held + sum(Q$carrying[lone_q], na.rm = TRUE))) keep_p[lone_p] <- FALSE
  }
  .pdf_bind(list(p[keep_p[g$p], , drop = FALSE], q[keep_q[g$q], , drop = FALSE]))
}

# Which classes of the print are which of the filing's
#
# They are called by the taxonomy's names in both, and not always by the same:
# the print's "Materielle anl\u00e6gsaktiver under udf\u00f8relse" is filed with or
# without the prepayments, a "Bygninger" as land and buildings, a licence as a
# licence or as an intangible asset, and what the print calls "Fiskekvoter"
# has no name there at all. But the cost, the depreciation and the carrying
# amount at the end of the year are the same three figures. So the classes are
# paired by those, then by adding up those of one side to one of the other, and
# only what is left by its name. In 360 public reports put together with
# their filings, 106 classes in 82 reports came out twice when the name was all.
#
# Given are rows as pdf_extract() and xbrl_extract() have them. Back come the
# classes of either (`pdf`, `xbrl`) with `to`, the class of the filing each
# printed one is or is a part of, `alone`, whether it is that alone, `paired`,
# and `of`, the first of the classes filed that are one of the print's; and for
# each row given the class it is of (`p`, `q`).
.fixed_pairs <- function(p, q) {
  layers <- c("cost", "depreciation", "carrying")
  classes <- function(d) {
    k <- paste(d$cvr, d$period_end, d$basis, d$class, d$heading, sep = "\r")
    id <- match(k, unique(k))
    first <- !duplicated(id)
    out <- data.frame(where = paste(d$cvr, d$period_end, d$basis)[first], class = d$class[first],
                      category = d$category[first])
    for (ly in layers) {
      i <- which(d$layer == ly & d$item == "closing" & !is.na(d$value))
      out[[ly]] <- rep(NA_real_, nrow(out))
      s <- tapply(abs(d$value[i]), id[i], sum)
      out[[ly]][as.integer(names(s))] <- as.vector(s)
    }
    out$whole <- as.vector(tapply(d$value %% 1000 != 0, id, any, na.rm = TRUE))
    list(of = out, id = id)
  }
  P <- classes(p)
  Q <- classes(q)
  of_p <- P$of
  of_q <- Q$of
  of_p$to <- rep(NA_integer_, nrow(of_p))
  of_p$alone <- rep(FALSE, nrow(of_p))
  of_q$paired <- rep(FALSE, nrow(of_q))
  of_q$of <- seq_len(nrow(of_q))
  top <- function(el) { t <- .fixed_classes()$top[match(el, .fixed_classes()$element)]; ifelse(is.na(t), el, t) }
  of_p$top <- top(of_p$class)
  of_q$top <- top(of_q$class)
  ends_p <- as.matrix(of_p[layers])
  ends_q <- as.matrix(of_q[layers])

  same <- function(a, b, room) {
    has <- !is.na(a) & !is.na(b)
    any(has & abs(b) >= 20) && all(abs(a - b)[has] <= room)
  }
  for (w in intersect(unique(of_p$where), unique(of_q$where))) {
    i <- which(of_p$where == w)
    j <- which(of_q$where == w)
    room <- ifelse(of_p$whole[i], 1.01, 501)
    pair <- function(a, b, alone = TRUE) {
      of_p$to[a] <<- b[1]
      of_p$alone[a] <<- alone
      of_q$paired[b] <<- TRUE
      of_q$of[b] <<- b[1]
    }
    free <- function(k) is.na(of_p$to[k])
    fits <- outer(seq_along(i), seq_along(j), Vectorize(function(a, b) same(ends_p[i[a], ], ends_q[j[b], ], room[a])))
    named <- outer(of_p$class[i], of_q$class[j], function(a, b) (a == b) %in% TRUE)
    kin <- outer(of_p$top[i], of_q$top[j], function(a, b) (a == b) %in% TRUE)
    by <- function(m) for (b in seq_along(j)) {
      if (of_q$paired[j[b]]) next
      a <- which(m[, b] & free(i))
      if (length(a)) pair(i[a[1]], j[b])
    }
    by(fits & named)
    by(fits & kin)
    by(fits)
    # Several of the one that are one of the other.
    sums <- function(from, to, ends_from, ends_to, r) {
      if (length(from) < 2 || length(from) > 8) return(NULL)
      for (n in 2:length(from)) for (s in utils::combn(length(from), n, simplify = FALSE)) {
        z <- ends_from[from[s], , drop = FALSE]
        if (!any(rowSums(abs(z), na.rm = TRUE) == 0) && same(colSums(z), ends_to, r * n)) return(from[s])
      }
      NULL
    }
    for (b in j[!of_q$paired[j]]) {
      s <- sums(i[free(i)], b, ends_p, ends_q[b, ], max(room))
      if (!is.null(s)) pair(s, b, alone = FALSE)
    }
    for (a in i[free(i)]) {
      s <- sums(j[!of_q$paired[j]], a, ends_q, ends_p[a, ], max(room))
      if (!is.null(s)) pair(a, s, alone = FALSE)
    }
    by(named)
    by(kin)
  }
  list(pdf = of_p, xbrl = of_q, p = P$id, q = Q$id)
}
