#' Reconcile a statement against its own hierarchy
#'
#' Checks every subtotal in a tidied statement against the lines below it, and
#' says which of three things is true of each: the reported detail adds up, the
#' statement presents the same figures under two groupings, or there is
#' unspecified detail left over.
#'
#' @section Children are not one level down:
#' A filer may report a figure while leaving its intermediate parent empty, so
#' the lines that partition a subtotal are the *nearest reported* descendant on
#' each branch. A fixed depth+1 rule reports discrepancies that are not there.
#'
#' @section Debt is presented twice:
#' A Danish balance sheet lists debt both by counterparty and by maturity, so a
#' subtotal's children can hold the same money twice over. When both groupings
#' are complete the children sum to an exact multiple of the subtotal, but they
#' usually are not: one partition is itemised in full while the other is only
#' partly filled in, and the sum lands somewhere in between.
#'
#' So the test is not a ratio but a search: is there a *subset* of the children
#' that hits the subtotal exactly? If there is, that subset is a complete
#' grouping and the rest is another view of the same figures. The verdict is
#' `"two groupings"` and `n_partition` says how many lines the complete one
#' holds -- a presentation feature, named rather than reported as an error.
#'
#' @section Repeated lines:
#' The same statement line can arrive more than once -- one filing in a sample
#' of 100 reported its cash position six times and its receivables twice, all
#' with the same figure. Repeats that agree are collapsed silently, because
#' nothing turns on them. Repeats that *disagree* are a different matter: the
#' filing states two different amounts for one line, and the verdict says
#' `"conflicting duplicates"` rather than quietly keeping whichever came first.
#'
#' @section The closing identity:
#' Checking each subtotal against the lines below it never reaches the one
#' identity a statement exists to assert: that assets equal liabilities and
#' equity. Those two are not parent and child but siblings of opposite sign
#' under an abstract root, so they are not summed -- they are compared.
#'
#' The rule needs no list of element names. Where a node's reported children
#' split into a debit group and a credit group, the two must be equal, and the
#' verdict is `"sides agree"` or `"sides differ"`. In the Danish balance sheet
#' that is exactly Aktiver against Passiver.
#'
#' The income statement has no such identity: its cascade runs through signed
#' subtotals to Aarets resultat, which is [find_signs()]'s problem, not a sum.
#'
#' @section What an absent line means:
#' The taxonomy offers dozens of alternatives under a subtotal and a company
#' uses a handful. An unreported line means "not applicable", not "unknown", so
#' a residual of zero is the normal and expected result -- it says the reported
#' detail already exhausts the subtotal and can be used as it stands.
#'
#' @param x A tibble from [add_taxonomy()].
#' @param by Columns identifying one statement instance. `NULL`, the default,
#'   uses whichever of `file`, `basis` and `period` the table has -- `file`
#'   because read_xbrl() returns many filings at once, and without it two
#'   companies with the same balance sheet date are checked as one.
#' @param period `"closing"`, the default, checks the year the filing declares
#'   for itself and leaves its comparative out -- a comparative is usually
#'   partial, and its gaps are not the filing's. `NULL` checks every period the
#'   table carries.
#' @param tol How far a sum may be off. `"decimals"`, the default, takes it
#'   from the filing: half a unit of the stated precision for each figure that
#'   goes in, and never less than one. A balance sheet in whole kroner whose
#'   lines were rounded one by one is then not reported as wrong for being a
#'   krone or two off, and one in thousands may be off by thousands. A number
#'   is an absolute tolerance in the reporting currency.
#'
#' @return A tibble with one row per subtotal that has reported detail:
#'   the `by` columns, `statement`, `code`, `elementid`, `label`, `total`,
#'   `specified` (the sum of the nearest reported descendants), `residual`,
#'   `n_children`, `verdict`, and `conflicting`: whether the subtotal or a line
#'   below it is stated with two different amounts. Where one of them makes the
#'   statement add up, the verdict says so.
#'
#' @examples
#' \dontrun{
#' x <- read_xbrl("materiale/xbrl")
#' checks <- check_statement(x)
#' table(checks$verdict)
#'
#' # what is left unexplained
#' checks[checks$verdict == "unspecified remainder", ]
#' }
#'
#' @seealso [add_taxonomy()], and [find_signs()] for the income statement, whose
#'   lines carry signs and so are not a plain sum.
#' @family taxonomy
#'
#' @importFrom cli cli_abort
#' @importFrom data.table rbindlist
#' @importFrom tibble as_tibble
#' @export
check_statement <- function(x, by = NULL, period = "closing",
                            tol = "decimals") {
  .check_tol(tol)
  x  <- .facts(x)
  by <- .default_by(x, by)
  need <- c("statement", "code", "elementid", "label", "value", "is_line")
  missing_cols <- setdiff(c(need, by), names(x))
  if (length(missing_cols) > 0)
    cli::cli_abort(
      "{cli::qty(length(missing_cols))}Column{?s} not found in {.arg x}: {.val {missing_cols}}."
    )
  x <- .closing_only(.plain(x, c(by, need, "balance", "decimals", "abstract",
                                 "period", "period_end")), period)

  # A fact belonging to no statement has no subtotal to reconcile against.
  # add_taxonomy() keeps those rows -- they are what xbrl_company() reads -- so
  # a check over statements has to leave them out itself.
  keep <- !is.na(x$value) & !is.na(x$statement) & !is.na(x$code) & x$is_line %in% TRUE
  if (!is.null(x$abstract)) keep <- keep & !x$abstract %in% TRUE
  d <- x[keep, , drop = FALSE]
  if (nrow(d) == 0)
    return(tibble::as_tibble(data.frame()))

  # Statements in sorted order, which is the order of the result.
  group <- as.integer(factor(.row_key(d[c(by, "statement")], sep = "\r")))
  d <- d[order(group), , drop = FALSE]
  tibble::as_tibble(.check_lines(d, sort(group), by, tol))
}

# Every statement at once: `group` says which one each line belongs to, and its
# lines stand together. Statement by statement this took four times as long,
# because each needed its own table of a few rows cut and put together again.
.check_lines <- function(d, group, by, tol, judge_repeats = TRUE) {
  tree <- .code_tree(d$code)
  # A line of one statement as one number.
  n_codes <- length(tree$code)
  line <- (group - 1) * n_codes + match(d$code, tree$code)
  first <- !duplicated(line)

  # Repeats that do not agree: which of the amounts was meant is not ours to say.
  rival <- numeric()
  if (judge_repeats && !all(first)) {
    i <- which(line %in% line[!first])
    rival <- unlist(lapply(split(i, line[i]), function(k)
      if (diff(range(d$value[k])) > .room(tol, d$decimals[k], d$value[k])) line[k[1]]),
      use.names = FALSE)
  }
  d <- d[first, , drop = FALSE]
  group <- group[first]
  line <- line[first]
  n <- nrow(d)
  half <- if (identical(tol, "decimals")) .half_unit(d[["decimals"]], d$value)
  # What rounding explains of a sum of these lines, per sum.
  room <- function(lines, sums, k) {
    if (is.null(half)) return(rep(tol, k))
    pmax(.sum_by(half[lines], sums, k), 1)
  }

  # Walk up from every line at once until a reported one is met. That is the
  # subtotal it counts in: a filer may leave the heading between them empty.
  # The headings passed on the way are the ones it stands under without one.
  parent <- rep(NA_integer_, n)
  at <- seq_len(n)
  up <- tree$above[match(d$code, tree$code)]
  passed <- list()
  repeat {
    on <- !is.na(up)
    at <- at[on]
    up <- up[on]
    if (!length(at)) break
    here <- (group[at] - 1) * n_codes + up
    hit <- match(here, line)
    parent[at] <- hit
    on <- is.na(hit)
    at <- at[on]
    passed[[length(passed) + 1L]] <- list(line = at, heading = here[on])
    up <- tree$above[up[on]]
  }

  # One reported child is enough to check: subtotal minus that child is the
  # unspecified remainder, which is exactly what a statistic needs to see.
  kid <- which(!is.na(parent))
  n_kids <- tabulate(parent[kid], n)
  has <- which(n_kids > 0)
  k <- match(parent[kid], has)
  total <- d$value[has]
  specified <- .sum_by(d$value[kid], k, length(has))
  residual <- total - specified
  allowed <- room(c(kid, has), c(k, seq_along(has)), length(has))
  fits <- abs(residual) <= allowed
  n_part <- ifelse(fits, n_kids[has], NA_integer_)
  for (j in which(!fits))
    n_part[j] <- as.integer(.subset_hitting(d$value[kid[k == j]], total[j], allowed[j]))

  # A line stated twice with two different amounts makes the subtotal above
  # it unjudgeable: which of the two was meant is not ours to decide. Unless
  # the arithmetic decides: one of the two amounts fits the statement.
  disputed <- line %in% rival
  clash <- disputed[has] | seq_along(has) %in% k[disputed[kid]]
  verdict <- ifelse(fits, "complete",
             ifelse(!is.na(n_part), "two groupings",
             ifelse(clash, "conflicting duplicates",
             ifelse(residual > 0, "unspecified remainder", "over-specified"))))
  sides <- .check_sides(d, group, line, tree, passed, room)

  from <- c(has, sides$from)
  none <- rep(NA_integer_, length(sides$from))
  out <- cbind(
    d[from, by, drop = FALSE],
    data.frame(statement = d$statement[from],
               code = c(d$code[has], sides$code),
               elementid = c(d$elementid[has], rep(NA_character_, length(none))),
               label = c(d$label[has], rep("debit side vs credit side", length(none))),
               total = c(total, sides$debit), specified = c(specified, sides$credit),
               residual = c(residual, sides$debit - sides$credit),
               n_children = c(n_kids[has], sides$n), n_partition = c(n_part, none),
               verdict = c(verdict, sides$verdict),
               conflicting = c(clash, rep(FALSE, length(none))),
               stringsAsFactors = FALSE),
    row.names = NULL)
  # A statement's subtotals as they come, and its two sides last.
  out <- out[order(group[from], rep(1:2, c(length(has), length(none)))), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# The two sides of a statement: where the reported lines under one heading
# split into a debit group and a credit group, the groups are compared rather
# than added. Nothing is named; the balance attribute decides.
#
# The heading has no amount of its own, and stands right above a reported line:
# the abstract roots a statement hangs from.
.check_sides <- function(d, group, line, tree, passed, room) {
  none <- list(from = integer(), code = character(), debit = numeric(),
               credit = numeric(), n = integer(), verdict = character())
  if (!length(passed) || is.null(d[["balance"]])) return(none)
  heading <- unlist(lapply(passed, `[[`, "heading"))
  under <- unlist(lapply(passed, `[[`, "line"))
  roots <- passed[[1]]$heading[!duplicated(passed[[1]]$heading)]

  keep <- heading %in% roots & !is.na(d$balance[under])
  under <- under[keep]
  r <- match(heading[keep], roots)
  k <- length(roots)
  is_debit <- d$balance[under] == "debit"
  is_credit <- d$balance[under] == "credit"
  n <- tabulate(r, k)
  debit <- .sum_by(d$value[under] * is_debit, r, k)
  credit <- .sum_by(d$value[under] * is_credit, r, k)
  on <- which(n >= 2 & tabulate(r[is_debit], k) > 0 & tabulate(r[is_credit], k) > 0)
  # In the order the statement's lines come to them.
  from <- passed[[1]]$line[match(roots, passed[[1]]$heading)]
  on <- on[order(from[on])]
  if (!length(on)) return(none)
  fits <- abs(debit - credit) <= room(under, r, k)
  list(from = from[on], code = tree$code[(roots[on] - 1) %% length(tree$code) + 1],
       debit = debit[on], credit = credit[on], n = n[on],
       verdict = ifelse(fits[on], "sides agree", "sides differ"))
}

# The codes given and every heading above them, with the one right above each.
.code_tree <- function(codes) {
  all <- unique(codes)
  up <- .code_above(all)
  new <- setdiff(up[!is.na(up)], all)
  while (length(new)) {
    all <- c(all, new)
    more <- .code_above(new)
    up <- c(up, more)
    new <- setdiff(more[!is.na(more)], all)
  }
  list(code = all, above = match(up, all))
}

# The code one step up the hierarchy, NA at the top.
.code_above <- function(code)
  ifelse(grepl(".", code, fixed = TRUE), sub("[.][^.]+$", "", code), NA_character_)

# The sum of `v` for each of the groups 1 to `n`.
.sum_by <- function(v, group, n) {
  out <- numeric(n)
  if (length(v)) {
    s <- rowsum(v, group)
    out[as.integer(rownames(s))] <- s[, 1]
  }
  out
}

# Codes reported more than once with values that do not agree.
.conflicting_codes <- function(g, tol) {
  dup <- unique(g$code[duplicated(g$code)])
  dup[vapply(dup, function(cd) {
    i <- g$code == cd
    v <- g$value[i]
    diff(range(v)) > .room(tol, g$decimals[i], v)
  }, logical(1))]
}

# Is there a proper subset of `values` summing to `target`? Returns its size,
# or NA. This is the same meet-in-the-middle search find_signs() runs, with the
# multipliers restricted to {0, 1}: 2^(n/2) per half rather than 2^n.
#
# Prefer the largest such subset. A statement's real grouping is the one that
# itemises most; a small coincidental subset hitting the same figure is not the
# claim being made.
.subset_hitting <- function(values, target, tol) {
  n <- length(values)
  if (n < 2 || n > 40) return(NA_integer_)

  mid <- n %/% 2L
  i1  <- seq_len(mid)
  i2  <- seq.int(mid + 1L, n)

  sols <- .meet_in_middle(values[i1], values[i2], target,
                          max_zeros = n, c1 = rep(1L, length(i1)),
                          c2 = rep(1L, length(i2)), tol = tol)
  if (nrow(sols) == 0) return(NA_integer_)

  sizes <- rowSums(sols == 1L)
  sizes <- sizes[sizes > 0 & sizes < n]   # neither empty nor everything
  if (length(sizes) == 0) return(NA_integer_)
  max(sizes)
}

# The reported lines that partition a subtotal: everything below it that has no
# other reported line between it and the subtotal.
.nearest_children <- function(g, code) {
  below <- g[startsWith(g$code, paste0(code, ".")), , drop = FALSE]
  if (nrow(below) == 0) return(below)
  below[!vapply(below$code, function(cd)
    any(startsWith(cd, paste0(below$code, "."))), logical(1)), , drop = FALSE]
}
