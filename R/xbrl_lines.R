#' A statement, line by line
#'
#' Returns one statement of every filing in `x` as it is presented: one row per
#' line, in statement order, with the lines the filer left out derived where
#' they can be. This is what an analysis reads -- the fact table is what it is
#' read from.
#'
#' @section Which presentation the filer chose is not your problem:
#' The taxonomy carries the income statement twice, by nature and by function,
#' the balance sheet in three forms, and a dozen sector-specific variants
#' besides. A filing uses one of them and says nothing about the choice.
#' `statement = "income"` accepts whichever it was. Pass a taxonomy statement
#' name instead of an alias to be exact.
#'
#' @section What is derived, and what is not:
#' The balance sheet is a partition: a subtotal is the sum of its parts, so a
#' line the filer omitted can be recovered. Two things do the recovering --
#' five headline identities (`Assets = NoncurrentAssets + CurrentAssets` and
#' its like), then [xbrl_fill()] walking the hierarchy -- and `source` says
#' which, on every row.
#'
#' The income statement is **not** a partition. It is a cascade: each subtotal
#' is the one above it plus and minus the year's items, and the same figure
#' appears in several steps. Summing components into it would double-count, so
#' `fill` does nothing outside the balance sheet, and an income statement comes
#' back as reported. [check_cascade()] is what says whether it reconciles.
#'
#' @section A filing without a cash flow statement:
#' has no rows for `"cashflow"`. The taxonomy counts the result for the year and
#' the cash among that statement's lines, so every filing has facts placed in
#' it; only one that reports the total of an activity, or the change in cash,
#' has the statement.
#'
#' @section Conflicting figures are settled first:
#' A filing can tag the same line twice with different values -- the same
#' figure at two precisions, or a nil comparative column. [xbrl_resolve()]
#' decides between them before anything is derived, because a subtotal derived
#' from the losing reading is worse than a missing one.
#'
#' @param x A tibble from [read_xbrl()]. The taxonomy has to be on it: the
#'   hierarchy is what names a line the filing never mentioned. From
#'   [xbrl_validate()], the lines it solved are returned as they are, at the
#'   default `fill` and `taxonomy`.
#' @param statement Which statement. `"balance"`, `"income"`, `"cashflow"` or
#'   `"equity"`, or one or more taxonomy statement names for anything else --
#'   `unique(cvrr_line$statement)` lists them.
#' @param basis `"parent"` (default) or `"consolidated"`. An untagged figure is
#'   the parent's, because the taxonomy says so -- see [add_taxonomy()].
#' @param fill Derive the lines the filing left out. Balance sheet only, for
#'   the reason above. `FALSE` returns only what was reported.
#' @param taxonomy Passed to [xbrl_fill()]. `NULL` uses the packaged tables.
#'
#' @return A tibble in statement order, one row per line per filing: the key --
#'   `cvr`, `name`, `period_start`, `period_end` -- then `code`, `elementid`,
#'   `label`, `value`, `currency` and `source`, with `file` last. `source` is
#'   `"reported"`, `"derived: identity"`, or one of [xbrl_fill()]'s values.
#'
#'   `code` is the taxonomy's own numbering and sorts into statement order, but
#'   it is **not** an identifier: 861 of 11,809 codes name a different element
#'   in a different taxonomy version, and 95 do so within one version. Group a
#'   panel on `elementid`.
#'
#' @examples
#' \dontrun{
#' x <- read_xbrl("materiale/xbrl")
#'
#' xbrl_lines(x, "balance")
#' xbrl_lines(x, "income")
#'
#' # what the filings did not state, and what it must have been
#' b <- xbrl_lines(x, "balance")
#' b[b$source != "reported", ]
#' }
#'
#' @seealso [xbrl_accounts()], which calls this for both statements at once,
#'   [xbrl_fill()] for the derivation itself, [check_statement()] and
#'   [check_cascade()] to verify the result adds up.
#' @family taxonomy
#'
#' @importFrom cli cli_abort
#' @importFrom data.table rbindlist
#' @importFrom tibble as_tibble tibble
#' @export
xbrl_lines <- function(x, statement = "balance",
                       basis = c("parent", "consolidated"), fill = TRUE,
                       taxonomy = NULL) {
  x <- .facts(x)
  basis <- .one_of(basis, c("parent", "consolidated"), arg = "basis")
  want  <- .statement_names(statement, x[["statement"]])

  # Facts from xbrl_validate() carry the lines at the defaults already.
  if (isTRUE(fill) && is.null(taxonomy) && length(statement) == 1) {
    hit <- .validated(x)$lines[[basis]][[.statement_alias(statement, x[["statement"]])]]
    if (!is.null(hit)) return(hit)
  }

  need <- c("file", "statement", "code", "elementid", "value", "is_line",
            "basis", "period", "period_end")
  gone <- setdiff(need, names(x))
  if (length(gone) > 0)
    cli::cli_abort(c(
      "{cli::qty(length(gone))}Column{?s} not found in {.arg x}: {.val {gone}}.",
      "i" = "{.arg x} comes from {.fn read_xbrl}. With {.code taxonomy = FALSE} it needs {.fn add_taxonomy} first."))

  # The currency is read from the whole filing, not from the statement. Three
  # filings report in USD throughout with one stray DKK fact tagged elsewhere,
  # and a balance sheet that never sees it would call them pure USD.
  cur <- .filing_currencies(x[["unit"]], x$file)
  nm <- .filing_names(x)

  # The closing balance, not the comparative: the filing's own declared period
  # end is a column, so this needs no argument and no guessing. A fact with no
  # date of its own drops out rather than becoming a row of NAs.
  #
  # A dimensioned figure is a part of the line, not the line. Everything below
  # depends on this: derive a subtotal from breakdowns as well as lines and it
  # is counted twice.
  #
  # As a plain table of the columns the work below reads. The facts are fifty
  # columns wide, and each cut of them cost all fifty.
  d <- as.data.frame(x)[which(x$statement %in% want & x$basis %in% basis &
                                x$is_line %in% TRUE & x$period == x$period_end),
                        intersect(.LINE_READS, names(x)), drop = FALSE]
  # The taxonomy lists the result for the year and the cash among the cash
  # flow statement's lines, so every filing has facts placed in it. Most have
  # no such statement, and those few rows would pass for one.
  if (all(want %in% .statement_names("cashflow")))
    d <- d[d$file %in% .cash_flow_files(d), , drop = FALSE]
  if (!"source" %in% names(d)) d$source <- rep("reported", nrow(d))
  d <- .add_summed_parts(d, x, want, basis)
  if (nrow(d) == 0) return(.empty_lines())

  # A filing whose duplicates could not be settled, or whose lines could not
  # be derived, still comes back -- as reported. Which filings and why is
  # collected here and said once, not once per filing and not never.
  failed <- new.env(parent = emptyenv())
  d <- .settle_duplicates(d, failed)

  files <- levels(factor(d$file))
  d$at <- match(d$file, files)
  first <- match(seq_along(files), d$at)
  l <- as.list(d[c("at", "statement", "code", "elementid", "label", "value", "source")])
  # Filling is a balance-sheet operation. On a cascade it double-counts.
  if (isTRUE(fill) && all(want %in% .BALANCE_STATEMENTS))
    l <- .fill_lines(l, d$schemaref[first], files, taxonomy, failed)
  .warn_lines_failed(failed)

  keep <- !is.na(l$value) & !c(d$abstract %in% TRUE, rep(FALSE, length(l$at) - nrow(d)))
  l <- lapply(l, `[`, keep)
  keep <- !duplicated(data.table::as.data.table(
    c(l[c("at", "value", "source")], list(line = .line_id(l$elementid, l$code)))))
  l <- lapply(l, `[`, keep)
  # In the order of the codes, each different code looked at once.
  codes <- unique(l$code)
  o <- order(l$at, match(l$code, codes[order(codes)]))
  l <- lapply(l, `[`, o)
  if (!length(l$at)) return(.empty_lines())

  # No `depth`: it is the number of segments in `code` less two, every time, so
  # it is a second name for something already in the row.
  i <- first[l$at]
  .key_first(tibble::tibble(
    file = files[l$at], cvr = d$cvr[i], name = unname(nm[files[l$at]]),
    period_start = d$period_start[i], period_end = d$period_end[i],
    code = l$code, elementid = l$elementid, label = l$label, value = l$value,
    currency = unname(cur[files[l$at]]), source = l$source))
}

# A line the filing gives in parts only: other operating income as grant one
# and grant two, each under a number of its own, and the sum of them nowhere.
# The line is their sum. Taken as it stood, the first part passed for the whole
# line; of 4,304 filings 13 have one like that. Only parts the filer numbers
# itself: the members the taxonomy names can hold each other.
.add_summed_parts <- function(d, x, want, basis) {
  one <- unique(x[["dimensions"]])
  one <- one[grepl("IdentificationOf", one, fixed = TRUE) &
               !grepl("IdentificationOf(RelatedEntity|Component)", one)]
  own <- gsub("^;|;$", "", gsub("(^|;)[^;]*ConsolidatedSolo[^;]*", "", one))
  one <- one[!grepl(";", own, fixed = TRUE)]
  if (!length(one)) return(d)
  i <- which(x$dimensions %in% one & x$statement %in% want & x$basis %in% basis &
               !is.na(x$value) & x$period == x$period_end & x$file %in% d$file)
  line <- function(z) paste(z$file, z$statement, z$elementid, sep = "\r")
  p <- .plain(x, .LINE_READS)[i, , drop = FALSE]
  p$member <- x$explicit_member[i]
  p <- p[!line(p) %in% line(d), , drop = FALSE]
  p <- p[!duplicated(paste(line(p), p$member)), , drop = FALSE]
  if (!nrow(p)) return(d)
  g <- match(line(p), unique(line(p)))
  sums <- p[!duplicated(g), setdiff(names(p), "member"), drop = FALSE]
  sums$value <- .sum_by(p$value, g, max(g))
  sums$source <- "derived: sum of its parts"
  as.data.frame(data.table::rbindlist(list(d, sums), fill = TRUE))
}

# What the work on the lines reads of the facts.
.LINE_READS <- c("file", "cvr", "period_start", "period_end", "period", "basis",
                 "schemaref", "contextid", "statement", "code", "depth",
                 "elementid", "label", "value", "decimals", "balance",
                 "abstract", "is_line", "source")

.warn_lines_failed <- function(failed) {
  for (step in ls(failed)) {
    f <- get(step, envir = failed)
    files <- unique(names(f))
    why <- .cli_literal(unique(unname(f)))
    more <- length(why) - 3L
    cli::cli_warn(c(
      "{.fn {step}} failed for {length(files)} filing{?s}; {cli::qty(length(files))}{?its/their} lines are as reported.",
      stats::setNames(utils::head(why, 3), rep("x", min(3L, length(why)))),
      if (more > 0) c(" " = "... and {more} more"),
      "i" = "First: {.file {basename(files[1])}}"))
  }
  invisible(NULL)
}

.note_failed <- function(failed, step, file, e) {
  had <- if (exists(step, envir = failed, inherits = FALSE))
    get(step, envir = failed) else character()
  assign(step, c(had, stats::setNames(conditionMessage(e), file)), envir = failed)
}

# The lines a filing states twice with different amounts, settled where they
# can be. Only those filings are handed to xbrl_resolve(): of 4,304, 4,285
# state no line of their balance sheet twice with two amounts, and looking for
# it one filing at a time was most of what the looking cost.
.settle_duplicates <- function(d, failed, tol = 1) {
  live <- which(!is.na(d$value) & !d$abstract %in% TRUE)
  key <- .row_key(d[live, c("file", "statement", "code")])
  again <- which(duplicated(key))
  if (!length(again)) return(d)
  rival <- abs(d$value[live[again]] - d$value[live[match(key[again], key)]]) >= tol
  files <- unique(d$file[live[again]][rival])
  if (!length(files)) return(d)

  settled <- lapply(files, function(f) {
    g <- d[d$file == f, , drop = FALSE]
    r <- tryCatch(xbrl_resolve(g, by = c("basis", "period")),
                  error = function(e) { .note_failed(failed, "xbrl_resolve", f, e); g })
    as.data.frame(r)[names(d)]
  })
  as.data.frame(data.table::rbindlist(
    c(list(d[!d$file %in% files, , drop = FALSE]), settled)))
}

# The lines a balance sheet leaves out, added after those it has: `l` is the
# columns of the lines, `ref` the taxonomy each filing declares.
#
# The identities run first, on what the filing actually reported. Running them
# after the hierarchy walk lets a wrong subtotal stand: given a total and its
# short-term part, the walk derives the total again from the one child it can
# see -- 500 where the answer is 600 -- and an identity that trusts it inherits
# the error.
.fill_lines <- function(l, ref, files, taxonomy, failed) {
  add <- function(l, r) if (is.null(r)) l else Map(c, l, r[names(l)])
  l <- add(l, .solve_identities(l, ref, taxonomy))

  has <- which(!is.na(l$value) & !is.na(ref[l$at]))
  group <- paste(l$at[has], l$statement[has])
  new <- lapply(split(has, factor(group, levels = unique(group))), function(i) {
    a <- l$at[i[1]]
    tryCatch({
      shape <- .fill_shape(ref[a], l$statement[i[1]], taxonomy)
      if (is.null(shape)) return(NULL)
      r <- .fill_values(l$code[i], l$value[i], shape)
      if (!length(r$node)) return(NULL)
      list(at = rep(a, length(r$node)), statement = rep(l$statement[i[1]], length(r$node)),
           code = shape$code[r$node], elementid = shape$elementid[r$node],
           label = shape$label[r$node], value = r$value, source = r$source)
    }, error = function(e) { .note_failed(failed, "xbrl_fill", files[a], e); NULL })
  })
  new <- new[!vapply(new, is.null, NA)]
  if (!length(new)) return(l)
  add(l, as.list(data.table::rbindlist(new)))
}

.empty_lines <- function()
  .key_first(tibble::tibble(
                 file = character(), cvr = character(), name = character(),
                 period_start = as.Date(character()),
                 period_end = as.Date(character()),
                 code = character(), elementid = character(),
                 label = character(), value = numeric(),
                 currency = character(), source = character()))

# The Danish balance sheet's headline identities, and solving each for its one
# unknown.
#
# `xbrl_fill()` cannot do this. It sums the nearest reported lines beneath a
# subtotal, and beneath `LiabilitiesOtherThanProvisions` the taxonomy offers
# thirty-three children that present the same debts twice over: once by kind --
# mortgage, bank, trade -- and once by term, long and short. Summing the
# nearest reported of both counts every krone twice, so the remainder is never
# nought and nothing is ever derived. On one filing the sum came to 1,220,678
# against a subtotal of 610,339: exactly double.
#
# These five identities are partitions rather than presentations, so they can
# be solved. Measured on the corpus, each holds to within a krone for 99-100%
# of the filings that state every one of its terms, and between them they reach
# the lines a statistic actually asks for.
.BALANCE_IDENTITIES <- list(
  list(total = "Assets",
       parts = c("NoncurrentAssets", "CurrentAssets")),
  list(total = "LiabilitiesAndEquity",
       parts = c("Equity", "Provisions", "LiabilitiesOtherThanProvisions")),
  list(total = "LiabilitiesOtherThanProvisions",
       parts = c("LongtermLiabilitiesOtherThanProvisions",
                 "ShorttermLiabilitiesOtherThanProvisions")),
  list(total = "NoncurrentAssets",
       parts = c("IntangibleAssets", "PropertyPlantAndEquipment",
                 "LongtermInvestmentsAndReceivables")),
  list(total = "CurrentAssets",
       parts = c("Inventories", "ShorttermReceivables", "ShorttermInvestments",
                 "CashAndCashEquivalents"))
)

# Solve each identity for its single unknown, repeatedly: a term recovered from
# one identity is a known term in the next. Three passes settle the chain from
# the balance sheet total down to long-term debt.
#
# All the filings at once, a row each and a column for each line the
# identities name. A solved line is placed in the statement by its own code, so
# it sorts where it belongs, and an element the filing's taxonomy does not
# place is not invented.
.solve_identities <- function(l, ref, taxonomy) {
  els <- unique(unlist(.BALANCE_IDENTITIES))
  n <- length(ref)
  place <- lapply(stats::setNames(nm = unique(ref[!is.na(ref)])), function(r) {
    st <- .structure_for(r, taxonomy)
    if (is.null(st)) return(NULL)
    i <- match(els, st$elementid)
    list(code = st$code[i], label = st$label[i])
  })
  placed <- vapply(els, function(e) vapply(ref, function(r)
    !is.na(r) && !is.null(place[[r]]) && !is.na(place[[r]]$code[match(e, els)]), NA),
    logical(n))
  dim(placed) <- c(n, length(els))

  V <- matrix(NA_real_, n, length(els), dimnames = list(NULL, els))
  e <- match(l$elementid, els)
  i <- which(!is.na(e) & !is.na(l$value))
  i <- i[!duplicated((l$at[i] - 1L) * length(els) + e[i])]
  V[cbind(l$at[i], e[i])] <- l$value[i]

  got <- list()
  for (pass in 1:3) {
    known <- V
    found <- FALSE
    solved <- function(at, el, value) {
      k <- match(el, els)
      ok <- placed[cbind(at, k)]
      if (!any(ok)) return()
      at <- at[ok]; k <- k[ok]; value <- value[ok]
      found <<- TRUE
      got[[length(got) + 1L]] <<- list(at = at, el = k, value = value)
      # What a line already is, it stays.
      open <- is.na(V[cbind(at, k)])
      V[cbind(at, k)[open, , drop = FALSE]] <<- value[open]
    }
    for (z in .BALANCE_IDENTITIES) {
      total <- known[, z$total]
      parts <- known[, z$parts, drop = FALSE]
      gone <- is.na(parts)
      one <- which(!is.na(total) & rowSums(gone) == 1L)
      if (length(one))
        solved(one, z$parts[max.col(gone[one, , drop = FALSE], ties.method = "first")],
               total[one] - rowSums(parts[one, , drop = FALSE], na.rm = TRUE))
      all_there <- which(is.na(total) & rowSums(gone) == 0L)
      if (length(all_there))
        solved(all_there, rep(z$total, length(all_there)),
               rowSums(parts[all_there, , drop = FALSE]))
    }
    if (!found) break
  }
  if (!length(got)) return(NULL)
  at <- unlist(lapply(got, `[[`, "at"))
  el <- unlist(lapply(got, `[[`, "el"))
  from <- function(what) vapply(seq_along(at), function(j)
    place[[ref[at[j]]]][[what]][el[j]], "")
  list(at = at, statement = l$statement[match(at, l$at)], code = from("code"),
       elementid = els[el], label = from("label"),
       value = unname(unlist(lapply(got, `[[`, "value"))),
       source = rep("derived: identity", length(at)))
}
