# The filed accounts in the shape of the printed ones
#
# pdf_extract() gives a statement as details that add up to its total. The
# same can be had from a filing: its lines are a tree in the taxonomy, and a
# line is replaced by the lines under it where they add up to it. What comes
# out has the columns of pdf_extract(), so the two can be laid side by side,
# held against each other, and put together.

#' The filed income statement, balance sheet, cash flow, fixed assets or key
#' figures, in the shape of [pdf_extract()]
#'
#' @description
#' The statements of XBRL filings, one row per figure, with the columns of
#' [pdf_extract()]: each line replaced by the lines under it in the taxonomy
#' where they add up to it, so that the details come to the result for the
#' year, to the total of assets and of liabilities, or to the change in cash.
#' Costs are negative, as in a printed income statement.
#'
#' A filing tags what the taxonomy has a name for, which is the lines of the
#' statements and some of the notes. The specifications that only the printed
#' report has, as the rent under other external costs, are in [pdf_extract()];
#' [pdf_extract()] with `xbrl` puts the two together.
#'
#' @section How the lines are found:
#' The lines under a line are taken in the taxonomy's order. A subtotal among
#' them, as the gross profit in the income statement, is either what the lines
#' before it come to, and then a check on them, or it is not, and then it is
#' taken as it stands in place of them: a filing that tags the gross profit
#' and only some of what makes it up is set out from the gross profit. Signs
#' are taken as tagged, or where that does not add up, from whether the line
#' is a debit or a credit. `kept` in the status counts the lines taken as they
#' stand because what is under them did not add up.
#'
#' A report may have a line on the other side of a result than the taxonomy
#' has it, as other operating income after the operating profit. Where the
#' lines before a result come to it but for one, or up to three together, those
#' are taken to stand after it.
#'
#' The taxonomy lists the debts by their kind, each in a long term and a short
#' term part, and a report by their term. Here they are under the total of
#' their term, as in the report, so that both can be divided into their lines.
#' Over every third of 4,304 filings, 1 of 1,438 has debts that could not be.
#'
#' @section Levels:
#' `level_1`, `level_2` and on are the plan [pdf_extract()] has for the printed
#' reports: the group, the line of the act, and what is told under it. So the
#' filed and the printed accounts can be added and compared line by line,
#' whichever of them a company is read from.
#'
#' @section Key figures:
#' A larger company files a table of its main amounts and ratios for five
#' years. The three oldest are nowhere else in the filing, so a filing for 2023
#' has figures back to 2019. `year` says which year a figure is for.
#'
#' Two things are put right on the way. Some filings date the older years to
#' 2002, 2001 and 2000 whatever the year of the report: they are put in their
#' order, with `redated = TRUE`. And some have 0 for the assets, the equity and
#' the result of an earlier year, as if there had been no company: that year is
#' left out. Over 4,304 filings, 187 had such a table; 32 of them were dated
#' wrong and 46 had a year of noughts. In the printed reports, where they were at
#' hand, the years and the amounts were right (10 of 10, and 13 of 13).
#'
#' A figure is `verified` where it is the amount in the statements of this
#' year or last, or the amount in the filing for its own year where that was
#' read too, or where it follows from the amounts beside it: the equity ratio
#' is the equity over the total assets in each of the five years. `restated`
#' says that the filing for its own year, or last year's, has another amount.
#'
#' @param x What [read_reports()] returned, or a tibble from [read_xbrl()] or
#'   [xbrl_validate()].
#' @param what `"income"`, `"balance"`, `"cash_flow"`, `"fixed_assets"` or
#'   `"key_figures"`.
#' @param verified Only what adds up? With `FALSE`, all of it, with
#'   `verified` on each row.
#' @param basis `"parent"`, `"consolidated"`, or both (default).
#'
#' @return A tibble with the columns of [pdf_extract()], and the status of
#'   each filing in `attr(, "status")`. `page` and `note` are `NA`.
#'
#' @seealso [pdf_extract()] for the same from PDFs; [pdf_compare()] to hold
#'   the two against each other; [pdf_extract()] with `xbrl` to put them together.
#' @examples
#' \dontrun{
#' filed <- read_reports("materiale/xbrl")
#' xbrl_extract(filed, "income")
#' b <- xbrl_extract(filed, "balance")
#' attr(b, "status")
#' xbrl_extract(filed, "fixed_assets")
#'
#' # Five years of revenue from one filing
#' k <- xbrl_extract(filed, "key_figures")
#' k[k$element %in% "Revenue", c("name", "year", "value", "redated")]
#' }
#' @export
xbrl_extract <- function(x, what = c("income", "balance", "cash_flow", "fixed_assets", "key_figures"),
                         verified = TRUE, basis = c("parent", "consolidated")) {
  what <- .one_of(what, c("income", "balance", "cash_flow", "fixed_assets", "key_figures"))
  basis <- .one_of(basis, c("parent", "consolidated"), several = TRUE, arg = "basis")
  if (!isTRUE(verified) && !isFALSE(verified))
    cli::cli_abort("{.arg verified} must be {.code TRUE} or {.code FALSE}.")
  if (is.list(x) && !is.data.frame(x) && "facts" %in% names(x)) x <- x$facts
  if (!is.data.frame(x) || !all(c("cvr", "elementid", "value", "period_end") %in% names(x)))
    cli::cli_abort("{.arg x} must be what {.fn read_reports} or {.fn read_xbrl} returned.")

  if (what == "key_figures") {
    out <- .xbrl_extract_key(x, basis)
    status <- attr(out, "status")
  } else if (what == "fixed_assets") {
    out <- .xbrl_extract_fixed(x, basis)
    status <- attr(out, "status")
  } else {
    st <- switch(what, income = "income", balance = "balance", cash_flow = "cashflow")
    got <- lapply(basis, function(b) {
      l <- tryCatch(suppressWarnings(xbrl_lines(x, st, basis = b)), error = function(e) NULL)
      if (is.null(l) || !nrow(l)) return(NULL)
      l$basis <- b
      .xbrl_extract_statements(l, what, x)
    })
    got <- got[!vapply(got, is.null, NA)]
    out <- do.call(rbind, lapply(got, `[[`, "lines"))
    status <- do.call(rbind, lapply(got, `[[`, "status"))
    if (is.null(out)) {
      out <- .xbrl_extract_skeleton()
      status <- .xbrl_extract_status_skeleton()
    }
    out <- .pdf_detail_columns(out, what)
  }
  if (verified && nrow(out)) out <- out[out$verified %in% TRUE, , drop = FALSE]
  rownames(out) <- NULL
  out <- tibble::as_tibble(out)
  attr(out, "status") <- tibble::as_tibble(status)
  out
}

# The totals each statement comes to, and its sides.
.XBRL_TOTALS <- list(
  income = c(income = "ProfitLoss"),
  balance = c(assets = "Assets", liabilities = "LiabilitiesAndEquity"),
  cash_flow = c(`cash flow` = "NetIncreaseDecreaseInCashAndCashEquivalents"))

.xbrl_extract_statements <- function(l, what, x) {
  # Debit or credit, as the taxonomy says: from the facts, which carry it,
  # else from the packaged tables, wherever it is said.
  src <- rbind(if (all(c("is_total", "balance") %in% names(x)))
                 as.data.frame(x[c("elementid", "is_total", "balance")]),
               as.data.frame(cvrr::cvrr_line[c("elementid", "is_total", "balance")]))
  src <- src[!is.na(src$elementid), ]
  bal <- src[!is.na(src$balance), ]
  l$debit <- bal$balance[match(l$elementid, bal$elementid)] %in% "debit"
  # A step of a cascade: the gross profit, a result, a cash flow. The
  # taxonomy's own mark of a total is for the tree, not the cascade.
  l$is_total <- grepl("^(Gross(ProfitLoss|Result)|ProfitLoss|CashFlow)", l$elementid)
  totals <- .XBRL_TOTALS[[what]]
  keys <- unique(l[c("cvr", "name", "period_start", "period_end", "file")])
  lines <- list()
  status <- list()
  for (k in seq_len(nrow(keys))) {
    f <- l[l$file == keys$file[k] & l$period_end == keys$period_end[k], , drop = FALSE]
    f <- f[!is.na(f$value) & !duplicated(f$code), , drop = FALSE]
    if (what == "balance") f <- .xbrl_by_term(f)
    f <- f[order(f$code), , drop = FALSE]
    sides <- lapply(names(totals), function(side) {
      root <- f[f$elementid == totals[[side]], , drop = FALSE][1, , drop = FALSE]
      if (!nrow(root) || is.na(root$value)) return(NULL)
      # The lines that make the total: under it in the tree, or, where the
      # total ends a cascade, those before it at the top.
      kids <- .xbrl_children(root$code, f)
      if (!nrow(kids)) kids <- .xbrl_tops(f[f$code < root$code, , drop = FALSE])
      signs <- list(tagged = function(n) rep(1, nrow(n)), balance = function(n) ifelse(n$debit, -1, 1))
      modes <- switch(what, income = "balance", balance = "tagged", c("tagged", "balance"))
      got <- NULL
      # Where moving a line across a result does not end in the last of them,
      # the results are taken as they stand.
      for (md in modes) for (across in if (what == "balance") FALSE else c(TRUE, FALSE)) {
        if (is.null(got)) {
          got <- .xbrl_walk(kids, signs[[md]](root) * root$value, f, signs[[md]], character(),
                            cascade = what != "balance", across = across)
          if (!is.null(got)) used <- md
        }
      }
      md <- if (is.null(got)) modes[1] else used
      root$value <- signs[[md]](root) * root$value
      if (is.null(got)) {
        # Nothing under it comes to it: the total alone, not verified.
        det <- .xbrl_leaf(root, character(), root$value)[0, , drop = FALSE]
        got <- list(rows = det, kept = 0L)
      }
      det <- got$rows
      det$value <- det$signed
      diff <- sum(det$value) - root$value
      ok <- nrow(det) > 0 && .xbrl_near(sum(det$value), root$value, nrow(det))
      tot <- root
      tot$path <- root$label
      tot$els <- root$elementid
      tot$depth <- 0L
      tot$top_element <- root$elementid
      tot$kind <- "total"
      list(det = det, tot = tot, ok = ok, diff = diff, kept = got$kept, side = side)
    })
    sides <- sides[!vapply(sides, is.null, NA)]
    if (!length(sides)) next
    ok <- all(vapply(sides, `[[`, NA, "ok"))
    if (what == "balance" && length(sides) == 2)
      ok <- ok && abs(sides[[1]]$tot$value - sides[[2]]$tot$value) <= 1.01
    for (s in sides) {
      rows <- rbind(.xbrl_row(s$det, s$side, ok), .xbrl_row(s$tot, s$side, ok))
      lines[[length(lines) + 1]] <- rows
    }
    status[[length(status) + 1]] <- data.frame(
      cvr = keys$cvr[k], name = keys$name[k], period_start = keys$period_start[k],
      period_end = keys$period_end[k], basis = f$basis[1],
      details = sum(vapply(sides, function(s) nrow(s$det), 1L)),
      kept = sum(vapply(sides, `[[`, 1L, "kept")),
      total = sides[[1]]$tot$value, adds_up = ok,
      difference = sides[[1]]$diff, file = keys$file[k], stringsAsFactors = FALSE)
  }
  list(lines = if (length(lines)) do.call(rbind, lines), status = if (length(status)) do.call(rbind, status))
}

# The lines at the top: those with no line above them among what was filed.
.xbrl_tops <- function(f) {
  if (!nrow(f)) return(f)
  f[.xbrl_children_top(f$code), , drop = FALSE]
}

.xbrl_children_top <- function(codes) {
  vapply(codes, function(cd) !any(startsWith(cd, paste0(codes[codes != cd], "."))), NA,
         USE.NAMES = FALSE)
}

# The lines right under a line.
.xbrl_children <- function(code, f) {
  under <- f[startsWith(f$code, paste0(code, ".")), , drop = FALSE]
  under[.xbrl_children_top(under$code), , drop = FALSE]
}

.xbrl_near <- function(a, b, n) abs(a - b) <= max(1.01, 0.5 * n)

# The debts of a balance sheet, set out by when they fall due
#
# The taxonomy lists the debts by their kind, each in a long term and a short
# term part, and after them the two totals by term. A report prints it the other
# way: the long term debts and their total, then the short term ones. A filing
# has the lines and the totals, so under the debts everything stood twice and
# nothing came to them: of 326 filings with a public report beside (2026) none
# had its debts divided. Here a line is put under the total of its term, which
# its name says, so that the tree is the report's own.
.xbrl_by_term <- function(f) {
  total <- c("LongtermLiabilitiesOtherThanProvisions", "ShorttermLiabilitiesOtherThanProvisions")
  # The account form alone lists them so.
  at <- match(total, ifelse(startsWith(f$code, "400."), f$elementid, NA))
  if (all(is.na(at))) return(f)
  debt <- sub("[.][^.]*$", "", f$code[at[!is.na(at)][1]])
  under <- startsWith(f$code, paste0(debt, ".")) & !f$elementid %in% total
  # The newest versions have the lines under their total already.
  for (t in f$code[at[!is.na(at)]]) under <- under & !startsWith(f$code, paste0(t, "."))
  # "ShorttermPartOfLongtermLiabilities...": the first of the two says it.
  term <- match(sub("^.*?(Longterm|Shortt?erm).*$", "\\1", f$elementid, perl = TRUE), c("Longterm", "Shortterm", "Shorterm"))
  term[term %in% 3L] <- 2L
  move <- which(under & !is.na(term) & !is.na(at[term]))
  code <- f$code
  f$code[move] <- paste0(code[at[term[move]]], substring(code[move], nchar(debt) + 1L))
  # What is left has no term: the kinds, whose parts are now told by term.
  whole <- f$value[match("LiabilitiesOtherThanProvisions", f$elementid)]
  if (is.na(whole) || .xbrl_near(sum(f$value[at[!is.na(at)]]), whole, 2))
    f <- f[!(under & is.na(term)), , drop = FALSE]
  f
}

# Which of some amounts come to `target`: the fewest, up to three, where there
# is one way only. NULL where there is none.
.xbrl_some <- function(v, target) {
  use <- which(v != 0)
  if (!length(use) || length(use) > 15L || abs(target) <= 1.01) return(NULL)
  for (n in seq_len(min(3L, length(use)))) {
    sets <- utils::combn(length(use), n)
    hit <- which(abs(colSums(matrix(v[use][sets], nrow = n)) - target) <= max(1.01, 0.5 * n))
    if (length(hit) == 1L) return(use[sets[, hit]])
    if (length(hit)) return(NULL)
  }
  NULL
}

# A line as a detail, with its way down.
.xbrl_leaf <- function(n, path, v, te = n$elementid) {
  n$signed <- v
  n$top_element <- te
  n$path <- paste(c(path, n$label), collapse = "\r")
  n$els <- paste(c(names(path), n$elementid), collapse = "\r")
  n$depth <- length(path) + 1L
  n$kind <- "detail"
  n
}

# Set out what is under a line, in the taxonomy's order, a step at a time. A
# subtotal the lines before it come to is a check on them; one they do not
# come to stands for them. Each line under is set out the same way where what
# is under it comes to it. Returns the details and how many lines were taken
# as they stand, or NULL where nothing under the line comes to it.
#
# A report may have a line on the other side of a result than the taxonomy
# has it: other operating income after the operating profit, or the external
# expenses after the gross profit. Where the lines before a result come to it
# but for one, or up to three together, those are after it. And where a
# result stood for the lines before it, and the next is short of just some of
# those, they were not in it and are put back.
#
# A line whose lines do not come to it is taken as it stands, with no
# residual for the rest as pdf_detail() gives a printed note. Over 1,755
# filings (2022-2023) a residual would have been wrong every time it was
# tried: the debt tagged both as long- and short-term and line by line, so
# that the lines were it twice (.xbrl_by_term() puts that right now); the
# paid-in capital beside the capital; a cash flow with the other sign; and in
# the staff costs, two lines of the same amount taken once (see below). None
# was a note that added wrong.
.xbrl_walk <- function(kids, target, f, sgn, path, cascade = TRUE, te = NULL, across = FALSE) {
  if (!nrow(kids)) return(NULL)
  rows <- list()
  kept <- 0L
  since <- 0L
  # Lines a result stood for.
  gone <- list()
  each <- function(rows) vapply(rows, function(r) sum(r$signed), 1)
  run <- function() if (length(rows)) sum(each(rows)) else 0
  for (i in seq_len(nrow(kids))) {
    kid <- kids[i, , drop = FALSE]
    v <- sgn(kid) * kid$value
    grand <- .xbrl_children(kid$code, f)
    # A subtotal in a cascade has nothing under it in the tree: it follows
    # what it sums. One with lines under it is a branch of the tree. Two
    # results may come one after the other, as the operating profit before and
    # after value adjustments there are none of.
    if (cascade && !nrow(grand) && length(rows) && (kid$is_total || length(rows) > since) &&
        .xbrl_near(run(), v, length(rows))) {
      since <- length(rows)
      next
    }
    # The same figure under two names, one after the other, as the tax on
    # ordinary activities and the tax for the year: once. With a result between
    # them they are two.
    last <- if (length(rows) && (length(rows) > since || grepl("Tax", kid$elementid, fixed = TRUE))) rows[[length(rows)]]
    if (cascade && !nrow(grand) && !is.null(last) && nrow(last) == 1 && last$signed == v && v != 0)
      next
    if (cascade && kid$is_total && !nrow(grand) && length(rows)) {
      late <- if (across) .xbrl_some(each(rows), run() - v)
      if (length(late) && length(late) < length(rows)) {
        rows <- c(rows[-late], rows[late])
        since <- length(rows) - length(late)
        next
      }
      back <- if (across && length(gone)) .xbrl_some(each(gone), v - run())
      if (length(back)) {
        rows <- c(rows, gone[back])
        gone <- gone[-back]
        since <- length(rows)
        next
      }
      # A step of a cascade is all that came before it, not only the last of it.
      gone <- c(gone, rows)
      rows <- list()
      rows[[length(rows) + 1]] <- .xbrl_leaf(kid, path, v, if (is.null(te)) kid$elementid else te)
      kept <- kept + 1L
      since <- length(rows)
      next
    }
    sub <- .xbrl_walk(grand, v, f, sgn, c(path, stats::setNames(kid$label, kid$elementid)), cascade,
                      if (is.null(te)) kid$elementid else te)
    if (!is.null(sub)) {
      rows[[length(rows) + 1]] <- sub$rows
      kept <- kept + sub$kept
    } else {
      rows[[length(rows) + 1]] <- .xbrl_leaf(kid, path, v, if (is.null(te)) kid$elementid else te)
      if (nrow(grand)) kept <- kept + 1L
    }
  }
  out <- do.call(rbind, rows)
  if (!.xbrl_near(sum(out$signed), target, nrow(out))) return(NULL)
  list(rows = out, kept = kept)
}

.xbrl_row <- function(f, side, ok) {
  if (!nrow(f)) return(NULL)
  data.frame(cvr = f$cvr, name = f$name, period_start = f$period_start, period_end = f$period_end,
             basis = f$basis, scenario = "actual", statement = side, kind = f$kind,
             depth = f$depth, statement_line = sub("\r.*", "", f$path), path = f$path, els = f$els,
             over = rep(NA_character_, nrow(f)), zone = rep(NA_character_, nrow(f)),
             label = f$label, element = f$elementid, line_element = f$top_element,
             value = f$value, residual = rep(FALSE, nrow(f)), verified = ok,
             confirmed = NA, note = NA_character_, page = NA_integer_, file = f$file,
             stringsAsFactors = FALSE)
}

.xbrl_extract_skeleton <- function() {
  data.frame(cvr = character(), name = character(), period_start = as.Date(character()),
             period_end = as.Date(character()), basis = character(), scenario = character(),
             statement = character(), kind = character(), depth = integer(),
             statement_line = character(), path = character(), els = character(), over = character(),
             zone = character(), label = character(),
             element = character(), line_element = character(), value = numeric(),
             residual = logical(),
             verified = logical(), confirmed = logical(),
             note = character(), page = integer(), file = character(), stringsAsFactors = FALSE)
}

.xbrl_extract_status_skeleton <- function() {
  data.frame(cvr = character(), name = character(), period_start = as.Date(character()),
             period_end = as.Date(character()), basis = character(), details = integer(),
             kept = integer(), total = numeric(), adds_up = logical(), difference = numeric(),
             file = character(), stringsAsFactors = FALSE)
}

# The fixed asset note, in the columns of pdf_extract(a, "fixed_assets").
.xbrl_extract_fixed <- function(x, basis = c("parent", "consolidated")) {
  m <- do.call(rbind, lapply(basis, function(b) {
    m <- tryCatch(suppressWarnings(xbrl_movements(x, basis = b)), error = function(e) NULL)
    if (is.null(m) || !nrow(m)) return(NULL)
    m <- as.data.frame(m)
    m$basis <- rep(b, nrow(m))
    m
  }))
  if (is.null(m) || !nrow(m)) {
    out <- data.frame(cvr = character(), name = character(), period_start = as.Date(character()),
                      period_end = as.Date(character()), basis = character(), what = character(), category = character(),
                      class = character(), heading = character(), layer = character(),
                      item = character(), label = character(), value = numeric(),
                      adds_up = logical(), in_balance = logical(), verified = logical(),
                      page = integer(), file = character(), element = character(),
                      stringsAsFactors = FALSE)
    attr(out, "status") <- data.frame(cvr = character(), name = character(),
                                      period_start = as.Date(character()),
                                      period_end = as.Date(character()), fixed_classes = integer(),
                                      fixed_adds_up = logical(), fixed_in_balance = logical(),
                                      file = character())
    return(out)
  }
  # The amount for all classes together stands beside them, and would count them
  # once more. Where a note has no classes it is all there is, and is of the
  # tangible or the intangible assets as a whole.
  whole <- is.na(m$class)
  note <- paste(m$file, m$period_end, m$basis, m$category)
  m <- m[!(whole & note %in% note[!whole]), , drop = FALSE]
  m$class[is.na(m$class)] <- c(intangible = "IntangibleAssets", tangible = "PropertyPlantAndEquipment")[
    m$category[is.na(m$class)]]
  unit <- paste(m$file, m$period_end, m$basis, m$class)
  adds <- tapply(m$reconciled %in% TRUE | is.na(m$reconciled), unit, all)
  inbal <- tapply(m$covers_balance %in% TRUE, unit, all)
  out <- data.frame(cvr = m$cvr, name = m$name, period_start = m$period_start,
                    period_end = m$period_end, basis = m$basis, what = "fixed assets", category = m$category,
                    class = m$class, heading = .fixed_classes()$label[match(m$class, .fixed_classes()$element)],
                    layer = m$layer, item = m$item,
                    label = m$label, value = m$value, adds_up = unname(adds[unit]),
                    in_balance = unname(inbal[unit]),
                    verified = unname(adds[unit] & inbal[unit]), page = NA_integer_,
                    file = m$file, element = m$elementid, stringsAsFactors = FALSE)
  keys <- unique(out[c("cvr", "name", "period_start", "period_end", "file")])
  per <- split(out, paste(out$file, out$period_end))
  st <- do.call(rbind, lapply(per, function(z)
    data.frame(cvr = z$cvr[1], name = z$name[1], period_start = z$period_start[1],
               period_end = z$period_end[1], fixed_classes = length(unique(z$class)),
               fixed_adds_up = all(z$adds_up), fixed_in_balance = all(z$in_balance),
               file = z$file[1], stringsAsFactors = FALSE)))
  rownames(st) <- NULL
  attr(out, "status") <- st
  out
}

# The classes of fixed assets the taxonomy has names for: `label`, what it calls
# them, and `top`, the class one is a part of, as acquired licences are of the
# acquired intangible assets. The codes of the balance sheet tell.
.fixed_classes <- function() {
  if (!is.null(.xbrl_code_cache$fixed_classes)) return(.xbrl_code_cache$fixed_classes)
  l <- cvrr::cvrr_line
  l <- l[l$version == max(l$version) & l$statement == "BalanceSheetAccountForm" & !is.na(l$elementid), ]
  whole <- l$code[match(c("IntangibleAssets", "PropertyPlantAndEquipment"), l$elementid)]
  under <- Reduce(`|`, lapply(whole, function(z) startsWith(l$code, z)))
  l <- as.data.frame(l[under & !duplicated(l$elementid), c("elementid", "label", "code")])
  up <- substr(l$code, 1, nchar(whole[1]) + 4L)
  out <- data.frame(element = l$elementid, label = l$label, top = l$elementid[match(up, l$code)])
  .xbrl_code_cache$fixed_classes <- out
  out
}
