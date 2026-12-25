#' Reconcile an income statement step by step
#'
#' An income statement is not a sum but a cascade: trading gives a gross
#' figure, operating costs take it to the result of ordinary activities,
#' financial items to the result before tax, and tax to the result for the
#' year. This reconciles each step against its own subtotal.
#'
#' @section Judging a statement by its own precision:
#' `tol = "decimals"` reads the tolerance off the filing. XBRL states the
#' precision of every fact: `decimals="-3"` means accurate to thousands, so such
#' a figure carries up to 500 kroner of rounding, and a step of several adds
#' theirs together.
#'
#' The failures are concentrated where you would expect: of the 63 filings
#' whose cascade leaves a step unsolved or unexplained at a one-krone
#' tolerance, half report at `-3` or coarser, against 6% of the 3,857 that
#' settle every step.
#'
#' As the default it does harm. Run on every statement in a 4,304-filing
#' corpus, a tolerance read off the filing settles 17 more steps and unsettles
#' 16: with more combinations fitting, the first step no longer pins the entry
#' concept, and steps that were verified become `"given"`. So the default
#' stays at one krone, and the filing's own precision is offered as a fallback
#' (see the next section).
#'
#' @section Looser readings, only where the strict one fails:
#' A statement the strict reading leaves unsettled is offered seven more, in
#' order. Each is kept only if it settles more steps and every step that was
#' unique stays unique, and `pass` names the reading that settled it:
#'
#' * `"retried"` -- a line a step did not need goes to the step below rather
#'   than being consumed.
#' * `"decimals"` -- the filing's own precision as the tolerance.
#' * `"entry lines set aside"` -- the lines above the gross figure the filing
#'   starts from are left out of the steps below it. They are there where the
#'   gross figure does not follow from them, and the rest of the statement may
#'   still add up.
#' * `"two left out"` -- the filing's precision, with one more line allowed to
#'   fall out of a step.
#' * `"the other amount"` -- a line is stated with two amounts, and the second
#'   is the one that makes the statement arrive.
#' * `"part stated apart"` -- an amount printed under a heading it is not part
#'   of, because it is larger, is a line of its own.
#' * `"costs from the notes"` -- a statement by function names no costs between
#'   the gross result and the operating profit, and the staff costs and the
#'   depreciation in the notes are exactly the difference.
#'
#' Over the corpus these settle every step in 4,291 of 4,304 filings, with no
#' unique step lost. 18 are settled by `"retried"`, 12 by `"decimals"`, 26 by
#' `"entry lines set aside"`, 3 by `"two left out"`, 1 by
#' `"the other amount"`, 2 by `"part stated apart"` and 5 by
#' `"costs from the notes"`. Leaving two lines out is the weakest of the claims,
#' and `pass` lets it be filtered out.
#'
#' @section Why step by step:
#' Reconciling the whole statement at once fails in both directions. It fails
#' to solve, because twenty items against a bottom line rarely have one
#' answer; and worse, it sometimes *appears* to solve by mixing leaf items,
#' their parents and the running subtotals into a combination that happens to
#' reach the total. Four or five items against one subtotal is decidable, and
#' when a step does not reconcile you know which one.
#'
#' @section The reporting boundary is not a gap:
#' Accounting class B may present a gross figure instead of turnover and its
#' components, and nearly all do -- 4,172 of 4,304 filings enter at
#' `Bruttofortjeneste/Bruttotab` or `Bruttoresultat`, and three at turnover.
#' The taxonomy says so itself: the trading group has two exits, `Bruttoresultat`
#' and `Bruttofortjeneste/Bruttotab`. What varies is therefore which income
#' concept a filing *enters* on, not whether it is complete.
#'
#' A filing entering at a gross figure has nothing to reconcile in the first
#' step -- the concept is given, not derived -- and its figure is carried into
#' the second. Reconciling the remaining steps is a complete result for that
#' filing, and `entry` records where it started.
#'
#' @section How the steps are found:
#' From the presentation hierarchy, not from a list of element names. The
#' groups are the statement's abstract top-level nodes; within each, the
#' itemised lines are the ones that are themselves broken down, and the
#' subtotal is what follows them. The final step is the statement's flat tail,
#' ending at the last line the filing reports -- which is the result for the
#' year, or the result after minority interests where a filing gives one.
#'
#' @param x A tibble from [add_taxonomy()], filtered to one income statement, or a
#'   panel of them.
#' @param taxonomy The `cvrr_taxonomy` the filings declare, or a list of them
#'   when they span versions -- as a single accounting year routinely does.
#'   Needed because the
#'   steps come from the *taxonomy's* hierarchy, not from what happens to be
#'   reported: a filing that omits its result of ordinary activities would
#'   otherwise have the line above it mistaken for a subtotal.
#' @param statement Which statement the cascade belongs to. `"income"`, the
#'   default, is the one that is a cascade; pass a taxonomy statement name for
#'   another, or `NULL` to walk every statement in `x`.
#' @param by Columns identifying one statement instance. `NULL`, the default,
#'   uses whichever of `file`, `basis` and `period` the table has -- `file`
#'   because read_xbrl() returns many filings at once, and without it two
#'   companies with the same balance sheet date are checked as one; add the company identifier for a panel.
#' @param retry Offer a statement the strict pass could not settle the looser
#'   readings described below. Only applied where the strict pass failed, so a
#'   statement that already reconciled is untouched. Default `TRUE`.
#' @param max_zeros Passed to [find_signs()]: how many items a step may leave
#'   out. Default `1L`, since a step holds few items.
#' @param period `"closing"`, the default, checks the year the filing declares
#'   for itself and leaves its comparative out -- a comparative is usually
#'   partial, and its gaps are not the filing's. `NULL` checks every period the
#'   table carries.
#' @param tol Absolute tolerance in the reporting currency, or `"decimals"` to
#'   take it from what the filing claims about its own precision. Default `1`.
#'   See the section below.
#'
#' @return A tibble with one row per step and statement instance: the `by`
#'   columns, `step`, `target` (the subtotal it reconciles to), `n_items`,
#'   `status` from [find_signs()], and `entry`, the income concept the filing
#'   started from. A step a filing does not have is `"not reported"`; a step
#'   whose subtotal is given without components is `"given"`, `"unchanged"`
#'   where the subtotal carried in equals this one so nothing happened between
#'   them, and `"unexplained"` where they differ with no line tagged to say
#'   why. `pass` is `NA` for a statement the strict reading settled, and
#'   otherwise names the looser reading that did.
#'
#' @examples
#' \dontrun{
#' x <- read_xbrl("materiale/xbrl")
#' check_cascade(x)
#'
#' # one presentation only, named as the taxonomy names it
#' check_cascade(x, statement = "IncomeStatementByFunction")
#' }
#'
#' @seealso [find_signs()], which does the reconciling, and [check_statement()]
#'   for the balance sheet, whose lines are a plain sum.
#' @family taxonomy
#'
#' @importFrom cli cli_abort
#' @importFrom data.table rbindlist
#' @importFrom tibble as_tibble
#' @export
check_cascade <- function(x, taxonomy = NULL, statement = "income", by = NULL,
                          period = "closing", max_zeros = 1L, tol = 1,
                          retry = TRUE) {
  .check_tol(tol)
  x  <- .facts(x)
  by <- .default_by(x, by)
  if (!is.null(statement)) statement <- .statement_names(statement, x[["statement"]])
  need <- c("statement", "code", "depth", "elementid", "value", "is_line", "abstract")
  missing_cols <- setdiff(c(need, by), names(x))
  if (length(missing_cols) > 0)
    cli::cli_abort(
      "{cli::qty(length(missing_cols))}Column{?s} not found in {.arg x}: {.val {missing_cols}}."
    )
  if (missing(taxonomy)) taxonomy <- NULL
  if (inherits(taxonomy, "cvrr_taxonomy")) taxonomy <- list(taxonomy)
  if (!is.null(taxonomy) &&
      (!length(taxonomy) || !all(vapply(taxonomy, inherits, logical(1), "cvrr_taxonomy"))))
    cli::cli_abort(c(
      "{.arg taxonomy} must be the {.cls cvrr_taxonomy} these filings declare, or a list of them.",
      "i" = "The steps come from its hierarchy; the reported lines alone do not show where a subtotal sits."
    ))

  # The columns the steps read and no others: a fact table has fifty.
  reads <- c(by, "statement", "code", "elementid", "value", "is_line", "periodtype",
             "period", "period_end", "schemaref", "decimals", "balance")
  x <- .closing_only(.plain(x, reads), period)

  # Facts belonging to no statement have no cascade to walk. add_taxonomy()
  # keeps them for xbrl_company(); a check over statements drops them.
  #
  # A cascade is what an income statement is. Run over every statement the
  # taxonomy defines, the walk finds an "entry" in places that have none --
  # the number of employees, the submitting agent's CVR number -- and returns
  # 869 rows for one filing where the income statement has four.
  keep <- x$is_line %in% TRUE & !is.na(x$value) & !is.na(x$code) &
    x$periodtype %in% "duration" &
    if (is.null(statement)) !is.na(x$statement) else x$statement %in% statement
  d <- x[keep, , drop = FALSE]

  # After the arguments are checked, not before: a filter that empties the
  # table must not let a bad argument through unremarked.
  if (nrow(d) == 0) return(tibble::as_tibble(data.frame()))

  key  <- .row_key(d[c(by, "statement")], sep = "|")
  keys <- unique(key)
  # Split once: compared with the key on every pass, a corpus is scanned as
  # many times as it has statements.
  at <- split(seq_along(key), factor(key, levels = keys))
  first <- match(keys, key)
  refs <- if (is.null(d[["schemaref"]])) rep(NA, length(keys)) else d$schemaref[first]
  shown <- sort(unique(d$statement))
  lines <- .cascade_lines(d)
  # Only the few statements nothing else settles look for these.
  costs <- NULL
  costs_of <- function(i) {
    if (is.null(costs)) costs <<- .staff_and_depreciation(x, by)
    costs[.row_key(d[first[i], by], sep = "|")][[1]]
  }

  got <- lapply(seq_along(keys), function(i) {
    # Steps are derived per declared taxonomy, not once: a single accounting
    # year of filings routinely spans several versions, and each states its
    # own hierarchy.
    steps <- if (!is.na(refs[i])) .steps_for(refs[i], shown, taxonomy)
    if (!length(steps)) return(NULL)
    .settle_cascade(.take_lines(lines, at[[i]]), steps, max_zeros, tol, retry,
                    function() costs_of(i))
  })

  i <- which(!vapply(got, is.null, NA))
  if (!length(i)) return(tibble::as_tibble(data.frame()))
  got <- got[i]
  of <- function(what) unlist(lapply(got, `[[`, what), use.names = FALSE)
  n <- vapply(got, function(g) length(g$step), 1L)
  from <- rep(first[i], n)
  out <- d[from, by, drop = FALSE]
  out$step <- of("step")
  out$target <- of("target")
  out$n_items <- of("n_items")
  out$status <- of("status")
  out$entry <- rep(of("entry"), n)
  out$pass <- rep(of("pass"), n)
  out <- tibble::as_tibble(out)

  # For .contributions(): the checks are all a caller asks for, so the signs
  # ride along rather than change the shape of the result.
  n <- vapply(got, function(g) length(g$sign), 1L)
  from <- rep(first[i], n)
  signs <- d[from, c(by, "statement"), drop = FALSE]
  rownames(signs) <- NULL
  signs$elementid <- of("signed")
  signs$sign <- of("sign")
  signs$total <- rep(of("total"), n)
  signs$room <- rep(of("room"), n)
  attr(out, "signs") <- signs
  out
}

# One statement, or a table of them, as the plain vectors the steps read. A
# step asks for its lines a dozen times, and cut from a table each time that
# was two thirds of what this check cost.
.cascade_lines <- function(d)
  list(elementid = d$elementid, code = d$code, value = d$value,
       decimals = d[["decimals"]], balance = d[["balance"]])

.take_lines <- function(g, i) lapply(g, function(v) if (is.null(v)) NULL else v[i])

# The steps of one entry point, kept where they come from the packaged tables:
# the same few are asked for by every portion of a corpus.
.steps_for <- function(ref, statements, taxonomy = NULL) {
  build <- function() {
    st <- .structure_for(ref, taxonomy)
    # Only the statements asked about: an entry point carries the balance
    # sheet and the notes too, and their codes would become steps of their own.
    if (is.null(st)) list() else
      .cascade_steps(st[st$statement %in% statements, c("code", "elementid")])
  }
  if (!is.null(taxonomy)) return(build())
  key <- paste(c(ref, statements), collapse = "\r")
  if (is.null(.STEPS[[key]])) assign(key, build(), envir = .STEPS)
  .STEPS[[key]]
}
.STEPS <- new.env(parent = emptyenv())

# Staff and depreciation wherever they are stated for the whole company, by
# filing. A statement by function has them in a note.
.staff_and_depreciation <- function(x, by) {
  el <- .PANEL_VARS$depreciation$el
  nc <- x[x$elementid %in% c(.PANEL_VARS$staff_costs$el, el,
                             sub("RecognisedInProfitOrLoss$", "", el)) &
            x$is_line %in% TRUE & !is.na(x$value) & x$value != 0, , drop = FALSE]
  lines <- .cascade_lines(nc)
  lapply(split(seq_len(nrow(nc)), .row_key(nc[by], sep = "|")),
         function(i) .take_lines(lines, i))
}

# One statement, read strictly, and where that leaves a step open by the looser
# readings in turn.
.settle_cascade <- function(g, steps, max_zeros, tol, retry, costs) {
  out <- .cascade_one(g, steps, max_zeros, tol, FALSE)
  if (!retry) return(out)

  # A second look, for the statements the first one could not settle. The
  # relaxed reading is only ever applied where the strict one failed, so a
  # statement that already reconciled keeps its strict result -- which is
  # what makes this safe. `unexplained` counts as a failure here: a subtotal
  # that does not arrive at the next one is usually a line consumed with a
  # zero coefficient a step too early, which is exactly what the retry hands
  # back. It is worth having: 4,221 filings settle every step without it and
  # 4,239 with it. Run on everything instead of only where it is needed it
  # reaches the same 4,239 and pays for a second pass on every statement.
  unsettled <- function(z)
    sum(z$status %in% c("unsolved", "ambiguous", "unexplained"))
  if (unsettled(out) == 0) return(out)

  # Each looser reading is offered only to a statement the stricter ones
  # left unsettled, and kept only if it settles more and costs nothing: a
  # step that was unique stays unique. Run on everything instead, a
  # tolerance read off the filing settles 17 more steps across the corpus
  # and turns 16 settled ones into "given" -- with more combinations
  # fitting, the first step no longer pins the entry concept. Offered only
  # here, it settles them and loses none.
  better <- function(again, now) {
    if (unsettled(again) >= unsettled(now)) return(FALSE)
    was <- now$step[now$status == "unique"]
    all(was %in% again$step[again$status == "unique"])
  }
  readings <- list(
    list(pass = "retried",  tol = tol, max_zeros = max_zeros, defer = TRUE),
    list(pass = "decimals", tol = "decimals", max_zeros = max_zeros, defer = TRUE),
    # The lines above the figure the filing starts from, left where they are.
    # They are handed down in case the next step needs them, and where it
    # does not there are three or four to leave out and no reading does.
    # Before "two left out", which given those lines can find a sum that
    # happens to fit, with the revenue subtracted.
    list(pass = "entry lines set aside", tol = "decimals",
         max_zeros = max_zeros, defer = TRUE, hand_down = FALSE),
    list(pass = "two left out", tol = "decimals", max_zeros = max_zeros + 1L,
         defer = TRUE))
  # Asked for the filing's own precision already, there is no looser
  # tolerance to offer, only the extra line left out.
  if (identical(tol, "decimals")) readings <- readings[-2]
  for (rd in readings) {
    if (unsettled(out) == 0) break
    again <- .cascade_one(g, steps, rd$max_zeros, rd$tol, rd$defer,
                          hand_down = !isFALSE(rd$hand_down))
    if (better(again, out)) {
      again$pass <- rd$pass
      out <- again
    }
  }
  if (unsettled(out) == 0) return(out)

  # A line stated with two amounts, of which the first was read. Where the
  # other makes the statement arrive, that is the one it is built on.
  for (alt in .other_amounts(g)) {
    again <- .cascade_one(alt, steps, max_zeros, "decimals", TRUE)
    if (better(again, out)) {
      again$pass <- "the other amount"
      out <- again
    }
    if (unsettled(out) == 0) break
  }

  # Lines that belong further down than the taxonomy has them, or are only in
  # the notes. They are handed to the steps as lines that may be needed.
  for (pass in c("part stated apart", "costs from the notes")) {
    if (unsettled(out) == 0) break
    more <- if (pass == "part stated apart") .stated_apart(g) else
      .note_costs(g, costs())
    if (is.null(more)) next
    for (down in c(TRUE, FALSE)) {
      again <- .cascade_one(more, steps, max_zeros, "decimals", TRUE,
                            hand_down = down,
                            extra = more$elementid[startsWith(more$code, "~")])
      if (better(again, out)) {
        again$pass <- pass
        out <- again
      }
    }
  }
  out
}

# A part printed under a heading it is not part of: 428,770 of other external
# expenses beneath external expenses of 36,987. The heading is then a line of
# its own and so is the part. The code "~" takes it out of the hierarchy.
.stated_apart <- function(g) {
  top <- .take_lines(g, which(!duplicated(g$elementid)))
  apart <- character()
  for (k in seq_along(top$code)) {
    i <- which(startsWith(top$code, paste0(top$code[k], ".")))
    if (length(i) && top$value[k] != 0 &&
        abs(sum(top$value[i]) - top$value[k]) > .room("decimals", top$decimals[c(k, i)], top$value[c(k, i)]))
      apart <- c(apart, top$elementid[i])
  }
  if (!length(apart)) return(NULL)
  j <- g$elementid %in% apart
  g$code[j] <- paste0("~", g$code[j])
  g
}

# The staff costs and the depreciation, for a statement that does not have them.
.note_costs <- function(g, costs) {
  if (is.null(costs)) return(NULL)
  costs <- .take_lines(costs, which(!costs$elementid %in% g$elementid & !duplicated(costs$elementid)))
  # Depreciation has three elements, and two with one amount are one cost.
  costs <- .take_lines(costs, which(!duplicated(costs$value)))
  if (!length(costs$value)) return(NULL)
  costs$code <- paste0("~", seq_along(costs$value))
  Map(c, g, costs[names(g)])
}

# The same statement with the second, or third, amount first where a line has
# more than one. Sixteen at most: past four such lines any total can be made.
.other_amounts <- function(g) {
  all <- seq_along(g$value)
  at <- split(all, g$elementid)
  at <- lapply(at, function(i) i[!duplicated(g$value[i])])
  at <- at[lengths(at) > 1]
  if (!length(at) || prod(lengths(at)) > 16) return(list())
  grid <- expand.grid(at)
  lapply(seq_len(nrow(grid))[-1], function(r)
    .take_lines(g, c(unlist(grid[r, ]), setdiff(all, unlist(grid[r, ])))))
}

# How far apart two figures may be and still be the same figure, given what the
# filer claims about them. XBRL states precision per fact: `decimals="-3"` means
# accurate to thousands, so such a figure carries up to 500 kroner of rounding.
# A step is the sum of its facts, so its tolerances add.
#
# Judging a statement reported in thousands to the nearest krone is stricter
# than the statement claims to be, and it shows: of the 63 filings whose
# cascade did not settle, half report at -3 or coarser, against 6% of the rest.
.decimals_tolerance <- function(dec, floor = 1) {
  n <- suppressWarnings(as.numeric(dec))
  n[dec %in% "INF"] <- Inf
  n[is.na(n)] <- 0                     # unstated: assume the unit itself
  max(sum(0.5 * 10^(-n)), floor)       # and nothing at all for an exact one
}

# The rounding in each figure: half a unit of the precision it is stated at.
#
# A figure counts as rounded only where it looks it. Many small filings state
# `decimals="-3"` beside amounts given to the krone, and those have to add up
# to the krone whatever the attribute says.
.half_unit <- function(dec, value) {
  if (length(dec) != length(value)) return(numeric(length(value)))
  n <- suppressWarnings(as.numeric(dec))
  n[dec %in% "INF"] <- Inf
  n[is.na(n)] <- 0
  exact <- n < 0 & !is.na(value) & abs(value) %% 10^(-n) > 1e-6
  n[exact] <- 0
  0.5 * 10^(-n)
}

# How far apart figures stated as `value` at `dec` may be. `tol` is a number,
# taken as it is, or "decimals" for what the filing's own precision allows.
.room <- function(tol, dec, value, floor = 1) {
  if (!identical(tol, "decimals")) return(tol)
  max(sum(.half_unit(dec, value)), floor)
}

.check_tol <- function(tol, call = parent.frame()) {
  if (identical(tol, "decimals") ||
      (is.numeric(tol) && length(tol) == 1 && !is.na(tol) && tol >= 0))
    return(invisible(tol))
  cli::cli_abort(
    "{.arg tol} must be {.val decimals} or a single number, not {.obj_type_friendly {tol}}.",
    call = call)
}

# The cascade, read off the presentation hierarchy.
#
# A group is an abstract node at the top of the statement. Inside it the
# itemised lines are the ones that are themselves broken down; the subtotal is
# whatever follows the last of them. That isolates the trading group's two
# exits -- a gross result or a gross profit -- without naming either.
.cascade_steps <- function(st) {
  st <- st[!duplicated(st$code), ]
  st <- st[order(st$code), ]
  seg <- lengths(strsplit(st$code, ".", fixed = TRUE))
  if (all(seg <= 3)) return(list())

  group_of <- function(cd) paste(strsplit(cd, ".", fixed = TRUE)[[1]][1:3],
                                 collapse = ".")
  groups <- sort(unique(vapply(st$code[seg >= 4], group_of, character(1))))

  steps <- lapply(groups, function(g) {
    inside <- st[startsWith(st$code, paste0(g, ".")), ]
    inside_seg <- lengths(strsplit(inside$code, ".", fixed = TRUE))
    kids <- inside[inside_seg == 4, ]
    if (nrow(kids) == 0) return(NULL)

    # A line that is itself broken down is an item; the subtotal follows them.
    itemised <- vapply(kids$code, function(cd)
      any(startsWith(inside$code, paste0(cd, "."))), logical(1))
    last_itemised <- if (any(itemised)) max(which(itemised)) else 0L
    if (last_itemised == nrow(kids)) return(NULL)

    subtotals <- kids$elementid[seq.int(last_itemised + 1L, nrow(kids))]
    # `flat` where no child was itemised, so every one of them is a candidate
    # subtotal and the group offers no clue which. A by-function statement
    # looks like this: revenue, cost of production, gross result, gross profit,
    # none broken down further. The exit is the last of them a filing reports,
    # not the first -- take the first and the revenue becomes its own subtotal
    # and the whole cascade reads the statement upside down.
    list(name = g, targets = subtotals, flat = last_itemised == 0L,
         inputs = setdiff(inside$elementid, subtotals))
  })
  steps <- steps[!vapply(steps, is.null, logical(1))]

  # The tail: lines at the statement's own level, ending where the filing does.
  tail <- st$elementid[seg == 3]
  if (length(tail) > 1)
    steps <- c(steps, list(list(name = "tail", inputs = tail, targets = tail)))
  steps
}

# One reading of one statement. `g` holds its lines as .cascade_lines() gives
# them. Returns the rows of the result as vectors, and the sign each line was
# given.
.cascade_one <- function(g, steps, max_zeros, tol, defer_spare = FALSE,
                         hand_down = TRUE, extra = character()) {
  # The subtotal the last step arrived at, and its element.
  carried <- NULL
  carried_el <- character()
  entry <- NA_character_
  # Lines belonging to a subtotal the filer never reported, waiting for one
  # that is.
  pending <- extra
  # The first step with a reported target: the filing's entry concept.
  first_step <- TRUE
  # The sign each line was given on the way, which is the statement read as a
  # sum: where it starts, and what is added and subtracted from there.
  signed <- character()
  sign <- integer()
  room <- 0

  n <- length(steps)
  target <- rep(NA_character_, n)
  n_items <- integer(n)
  status <- rep("not reported", n)
  # A line is under another where its code begins with the other's. Asked once
  # for the statement: every step wants the topmost of its lines.
  under <- vapply(paste0(g$code, "."), function(p) startsWith(g$code, p),
                  logical(length(g$code)), USE.NAMES = FALSE)
  dim(under) <- c(length(g$code), length(g$code))

  for (s in seq_len(n)) {
    st <- steps[[s]]
    is_tail <- identical(st$name, "tail")
    reported <- st$targets[st$targets %in% g$elementid]
    reported <- reported[!duplicated(reported)]
    exits <- reported
    # Nought at the foot of a group, after a figure that is not nought, is a
    # line reported as nil and not where the statement has got to: the tax on
    # extraordinary items, of a company that had none.
    if (!is.null(carried) && carried != 0 && !is_tail)
      exits <- exits[g$value[match(exits, g$elementid)] != 0]
    if (length(exits) == 0) {
      # The filer did not report this step's subtotal. Its lines are still
      # theirs to explain, so they wait for the next subtotal that is reported
      # rather than being dropped -- which is what "go from the gross profit to
      # the result for the year" means when a signpost along the way is
      # missing.
      pending <- c(pending, setdiff(st$inputs, carried_el))
      next
    }

    # For the tail the target is where the filing stops, not the first match.
    to <- if (is_tail || isTRUE(st$flat)) exits[length(exits)] else exits[1]
    total <- g$value[match(to, g$elementid)]
    target[s] <- to

    # A group can offer several exits, and a filer may report more than one of
    # them: the tax as `TaxExpenseOnOrdinaryActivities` inside the group as
    # well as, or instead of, `TaxExpense` at the statement's own level. Only
    # one can be this step's subtotal. The others are lines like any other, and
    # belong to the steps below -- without this the tax is claimed by a step
    # that does not use it and never reaches the one that needs it.
    handed_down <- pending
    want <- g$elementid %in% c(st$inputs, pending) &
      !g$elementid %in% c(to, carried_el)
    pending <- setdiff(reported, to)

    i <- which(want & !duplicated(g$elementid))
    if (length(i) > 1) i <- i[!rowSums(under[i, i, drop = FALSE])]

    # A figure handed down from an earlier group must not arrive beside the
    # same amount under another name. A filing tagging its tax both as
    # `TaxExpenseOnOrdinaryActivities` inside the group and as `TaxExpense` at
    # the statement's own level has one tax; give the step both and it is free
    # to discard either, which is two readings differing only in which
    # duplicate they drop -- an ambiguity of the check's own making.
    if (length(handed_down) > 0 && length(i) > 1) {
      v <- g$value[i]
      dup <- g$elementid[i] %in% handed_down &
        vapply(seq_along(v), function(k) any(abs(v[-k] - v[k]) < 1), NA)
      i <- i[!dup]
    }
    inputs <- g$elementid[i]
    if (is.na(entry)) entry <- to

    # A line reported as nil says nothing about its own sign -- plus nought and
    # minus nought reach the same total -- so leaving it in only multiplies the
    # readings. The target and whatever was carried in stay whatever they are.
    i <- i[g$value[i] != 0]
    has <- length(carried)
    items <- c(carried, g$value[i])

    step_tol <- if (identical(tol, "decimals"))
      .decimals_tolerance(g$decimals[c(match(carried_el, g$elementid), i, NA)]) else tol

    # No lines left once the nils are out. That is not the end of the matter:
    # the subtotal carried in still has to arrive at this one. Where they agree,
    # nothing happened between them and the identity holds -- a verification,
    # not an absence of one. Where they differ, a figure is missing and no line
    # was tagged to name it, which is a gap and was previously recorded as
    # having nothing to check.
    if (length(i) == 0) {
      status[s] <- if (!has) "given"
                   else if (abs(carried - total) <= step_tol) "unchanged"
                   else "unexplained"
      # A figure taken as given is where the sum begins, whatever came before.
      if (status[s] == "given") { signed <- to; sign <- 1L }
      if (status[s] == "unexplained") {
        signed <- c(signed, to)
        sign <- c(sign, NA_integer_)
      }
      room <- room + step_tol
      carried <- total
      carried_el <- to
      next
    }

    fixed <- c(rep(1L, has), integer(length(i)))
    res <- .solve_signs(items, total, fixed, max_zeros, step_tol)

    # The entry concept is where the filing starts, and a filing that starts at
    # the gross profit has not itemised what is inside it. The taxonomy places
    # the trading group's other lines at codes *before* both of its exits, so
    # they arrive here looking like inputs -- but a company reporting
    # "Bruttofortjeneste" first and "Administrationsomkostninger" beneath it
    # has put them below, and the printed statement is what it means.
    #
    # Only tried where the step actually fails, and the lines still have to add
    # up at the step below, so this cannot make a statement reconcile that does
    # not.
    if (first_step && res$status != "unique") {
      pending <- c(pending, if (hand_down) inputs else intersect(inputs, extra))
      status[s] <- "given"
      signed <- to
      sign <- 1L
      carried <- total
      carried_el <- to
      first_step <- FALSE
      next
    }
    first_step <- FALSE

    # Where the free search finds several readings, the taxonomy has already
    # said which one it means. `xbrli:balance` is credit on income and debit on
    # expense, so it fixes the sign of every line -- what the search looks for
    # is declared. Used only to break a tie: it can turn `ambiguous` into
    # `unique`, never overrule a single answer, and never rescue a step that
    # reached no answer at all.
    if (res$status == "ambiguous" && !is.null(g$balance)) {
      bal <- g$balance[i]
      # `balance` gives the direction of the contribution, not the sign of the
      # figure. Credit adds and debit subtracts -- but a filer who has already
      # written the tax as a negative means it to be added as it stands, and
      # pinning it negative would turn the expense into income. So the sign
      # wanted depends on the sign reported.
      # `max_zeros` stays as it is. Forbidding a line to fall out here sounds
      # right -- where the convention is declared there is nothing to choose --
      # and costs ten filings: some steps genuinely need an item dropped, and
      # a pinned search that cannot drop one returns no answer at all.
      #
      # Two readings of the convention, because filers differ. Most write their
      # costs as positive figures, so debit means subtract. Some write the tax
      # as a negative already, and then it is added as it stands. Both are
      # tried and a single answer from either is taken; where they disagree
      # each is still one answer, and the first that settles the step wins.
      credit <- bal %in% "credit"
      for (adds in list(credit, credit == (g$value[i] >= 0))) {
        way <- ifelse(is.na(bal), 0L, ifelse(adds, 1L, -1L))
        pinned <- .solve_signs(items, total, c(rep(1L, has), way), max_zeros, step_tol)
        if (pinned$status == "unique") {
          res <- pinned
          break
        }
      }
    }

    line_sign <- if (has) res$sign[-1] else res$sign
    # On the retry, a line the search gave a coefficient of zero is one this
    # step did not need, and it goes back to `pending` for the step below
    # rather than being consumed here. That is how the other operating income
    # -- tagged inside the trading group, printed beneath the operating result
    # -- reaches the step that needs it.
    if (defer_spare && res$status == "unique")
      pending <- c(pending, g$elementid[i][line_sign == 0L])
    # The step may reach its subtotal from the lines alone, past the figure
    # carried in: revenue and costs given beside a gross result that is
    # something else. Then the sum is those lines, and starts here.
    if (has && res$sign[1] %in% 0L) {
      signed <- character()
      sign <- integer()
    }
    signed <- c(signed, g$elementid[i])
    sign <- c(sign, line_sign)
    room <- room + step_tol
    carried <- total
    carried_el <- to
    n_items[s] <- length(items)
    status[s] <- res$status
  }

  # A line left out of one step and used in the next counts where it was used.
  used <- !sign %in% 0L
  list(step = vapply(steps, `[[`, "", "name"), target = target,
       n_items = n_items, status = status, entry = entry, pass = NA_character_,
       signed = signed[used], sign = sign[used],
       total = if (is.null(carried)) NA_real_ else carried, room = max(room, 1))
}
