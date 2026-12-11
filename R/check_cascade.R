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
  by <- .default_by(x, by)
  need <- c("statement", "code", "depth", "elementid", "value", "is_line", "abstract")
  missing_cols <- setdiff(c(need, by), names(x))
  if (length(missing_cols) > 0)
    cli::cli_abort(
      "{cli::qty(length(missing_cols))}Column{?s} not found in {.arg x}: {.val {missing_cols}}."
    )

  # Facts belonging to no statement have no cascade to walk. add_taxonomy()
  # keeps them for xbrl_company(); a check over statements drops them.
  d <- x[x$is_line %in% TRUE & !is.na(x$value) & !is.na(x$statement) &
           !is.na(x$code) & x$periodtype %in% "duration", , drop = FALSE]
  d <- .closing_only(d, period)

  # A cascade is what an income statement is. Run over every statement the
  # taxonomy defines, the walk finds an "entry" in places that have none --
  # the number of employees, the submitting agent's CVR number -- and returns
  # 869 rows for one filing where the income statement has four.
  if (!is.null(statement))
    d <- d[d$statement %in% .statement_names(statement), , drop = FALSE]

  if (missing(taxonomy)) taxonomy <- NULL
  if (inherits(taxonomy, "cvrr_taxonomy")) taxonomy <- list(taxonomy)
  if (!is.null(taxonomy) &&
      (!length(taxonomy) || !all(vapply(taxonomy, inherits, logical(1), "cvrr_taxonomy"))))
    cli::cli_abort(c(
      "{.arg taxonomy} must be the {.cls cvrr_taxonomy} these filings declare, or a list of them.",
      "i" = "The steps come from its hierarchy; the reported lines alone do not show where a subtotal sits."
    ))

  # After the arguments are checked, not before: a filter that empties the
  # table must not let a bad argument through unremarked.
  if (nrow(d) == 0) return(tibble::as_tibble(data.frame()))

  # Steps are derived per declared taxonomy, not once: a single accounting year
  # of filings routinely spans several versions, and each states its own
  # hierarchy.
  key  <- .row_key(d[c(by, "statement")], sep = "|")
  keys <- unique(key)
  refs <- d$schemaref[match(keys, key)]
  cache <- new.env(parent = emptyenv())

  # Staff and depreciation wherever they are stated for the whole company. A
  # statement by function has them in a note.
  nc <- x[x$elementid %in% c(.PANEL_VARS$staff_costs$el, .PANEL_VARS$depreciation$el,
                            sub("RecognisedInProfitOrLoss$", "", .PANEL_VARS$depreciation$el)) &
            x$is_line %in% TRUE & !is.na(x$value) & x$value != 0, , drop = FALSE]
  nc <- .closing_only(nc, period)
  nc_key <- .row_key(nc[by], sep = "|")
  by_key <- .row_key(d[by], sep = "|")
  nc <- split(nc[names(d)], nc_key)
  costs <- stats::setNames(nc[by_key[match(keys, key)]], keys)

  # Split once: compared with the key on every pass, a corpus is scanned as
  # many times as it has statements.
  at <- split(seq_along(key), factor(key, levels = keys))

  rows <- lapply(seq_along(keys), function(i) {
    ref <- refs[i]
    if (is.na(ref)) return(NULL)
    if (is.null(cache[[ref]])) {
      st <- .structure_for(ref, taxonomy)
      if (is.null(st)) return(NULL)
      # Only the statements actually in x: an entry point carries the balance
      # sheet and the notes too, and their codes would become steps of their
      # own.
      st <- st[st$statement %in% unique(d$statement), c("code", "elementid")]
      cache[[ref]] <- .cascade_steps(st)
    }
    if (length(cache[[ref]]) == 0) return(NULL)
    g <- d[at[[i]], , drop = FALSE]
    out <- .cascade_one(g, cache[[ref]], by, max_zeros, tol, FALSE)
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
      again <- .cascade_one(g, cache[[ref]], by, rd$max_zeros, rd$tol, rd$defer,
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
      again <- .cascade_one(alt, cache[[ref]], by, max_zeros, "decimals", TRUE)
      if (better(again, out)) {
        again$pass <- "the other amount"
        out <- again
      }
      if (unsettled(out) == 0) break
    }

    # Lines that belong further down than the taxonomy has them, or are only in
    # the notes. They are handed to the steps as lines that may be needed.
    for (more in list(list(pass = "part stated apart", g = .stated_apart(g)),
                      list(pass = "costs from the notes",
                           g = .note_costs(g, costs[[key[at[[i]][1]]]])))) {
      if (unsettled(out) == 0) break
      if (is.null(more$g)) next
      for (down in c(TRUE, FALSE)) {
        again <- .cascade_one(more$g, cache[[ref]], by, max_zeros, "decimals", TRUE,
                              hand_down = down,
                              extra = more$g$elementid[startsWith(more$g$code, "~")])
        if (better(again, out)) {
          again$pass <- more$pass
          out <- again
        }
      }
    }
    out
  })
  out <- tibble::as_tibble(data.table::rbindlist(rows, fill = TRUE))
  # For .contributions(): the checks are all a caller asks for, so the signs
  # ride along rather than change the shape of the result.
  attr(out, "signs") <- as.data.frame(
    data.table::rbindlist(lapply(rows, attr, "signs"), fill = TRUE))
  out
}

# A part printed under a heading it is not part of: 428,770 of other external
# expenses beneath external expenses of 36,987. The heading is then a line of
# its own and so is the part. The code "~" takes it out of the hierarchy.
.stated_apart <- function(g) {
  top <- g[!duplicated(g$elementid), , drop = FALSE]
  apart <- character()
  for (k in seq_len(nrow(top))) {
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
  costs <- costs[!costs$elementid %in% g$elementid & !duplicated(costs$elementid), , drop = FALSE]
  # Depreciation has three elements, and two with one amount are one cost.
  costs <- costs[!duplicated(costs$value), , drop = FALSE]
  if (!nrow(costs)) return(NULL)
  costs$code <- paste0("~", seq_len(nrow(costs)))
  rbind(g, costs)
}

# The same statement with the second, or third, amount first where a line has
# more than one. Sixteen at most: past four such lines any total can be made.
.other_amounts <- function(g) {
  at <- split(seq_len(nrow(g)), g$elementid)
  at <- lapply(at, function(i) i[!duplicated(g$value[i])])
  at <- at[lengths(at) > 1]
  if (!length(at) || prod(lengths(at)) > 16) return(list())
  grid <- expand.grid(at)
  lapply(seq_len(nrow(grid))[-1], function(r)
    g[c(unlist(grid[r, ]), setdiff(seq_len(nrow(g)), unlist(grid[r, ]))), , drop = FALSE])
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
  half <- ifelse(is.infinite(n), 0, 0.5 * 10^(-n))
  max(sum(half), floor)
}

# How far apart figures stated as `value` at `dec` may be. `tol` is a number,
# taken as it is, or "decimals" for what the filing's own precision allows.
#
# A figure counts as rounded only where it looks it. Many small filings state
# `decimals="-3"` beside amounts given to the krone, and those have to add up
# to the krone whatever the attribute says.
.room <- function(tol, dec, value, floor = 1) {
  if (!identical(tol, "decimals")) return(tol)
  if (length(dec) != length(value)) return(floor)
  n <- suppressWarnings(as.numeric(dec))
  exact <- !is.na(n) & n < 0 & !is.na(value) & abs(value) %% 10^(-n) > 1e-6
  dec[exact] <- "0"
  .decimals_tolerance(dec, floor = floor)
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

.cascade_one <- function(d, steps, by, max_zeros, tol, defer_spare = FALSE,
                         hand_down = TRUE, extra = character()) {
  carried <- numeric(0)
  entry <- NA_character_
  # Lines belonging to a subtotal the filer never reported, waiting for one
  # that is.
  pending <- extra
  # The first step with a reported target: the filing's entry concept.
  first_step <- TRUE
  # The sign each line was given on the way, which is the statement read as a
  # sum: where it starts, and what is added and subtracted from there.
  used <- list()
  room <- 0
  use <- function(elementid, sign) if (length(elementid))
    used[[length(used) + 1L]] <<- data.frame(elementid = elementid, sign = sign,
                                             stringsAsFactors = FALSE)

  # A figure taken as given is where the sum begins, whatever came before it.
  start_at <- function(elementid) {
    used <<- list()
    use(elementid, 1L)
  }

  rows <- lapply(steps, function(st) {
    reported_targets <- intersect(st$targets, d$elementid)
    # Nought at the foot of a group, after a figure that is not nought, is a
    # line reported as nil and not where the statement has got to: the tax on
    # extraordinary items, of a company that had none.
    nil <- d$value[match(reported_targets, d$elementid)] == 0
    if (length(carried) && unname(carried[1]) != 0 && !identical(st$name, "tail"))
      reported_targets <- reported_targets[!nil]
    if (length(reported_targets) == 0) {
      # The filer did not report this step's subtotal. Its lines are still
      # theirs to explain, so they wait for the next subtotal that is reported
      # rather than being dropped -- which is what "go from the gross profit to
      # the result for the year" means when a signpost along the way is
      # missing.
      pending <<- c(pending, setdiff(st$inputs, names(carried)))
      return(data.frame(step = st$name, target = NA_character_, n_items = 0L,
                        status = "not reported", stringsAsFactors = FALSE))
    }

    # For the tail the target is where the filing stops, not the first match.
    target <- if (identical(st$name, "tail") || isTRUE(st$flat))
      reported_targets[length(reported_targets)] else reported_targets[1]
    total <- d$value[d$elementid == target][1]

    # A group can offer several exits, and a filer may report more than one of
    # them: the tax as `TaxExpenseOnOrdinaryActivities` inside the group as
    # well as, or instead of, `TaxExpense` at the statement's own level. Only
    # one can be this step's subtotal. The others are lines like any other, and
    # belong to the steps below -- without this the tax is claimed by a step
    # that does not use it and never reaches the one that needs it.
    spare_targets <- setdiff(intersect(st$targets, d$elementid), target)
    handed_down <- pending
    want <- setdiff(c(st$inputs, pending), c(target, names(carried)))
    pending <<- spare_targets


    inputs <- d[d$elementid %in% want, , drop = FALSE]
    inputs <- .topmost_codes(inputs[!duplicated(inputs$elementid), , drop = FALSE])

    # A figure handed down from an earlier group must not arrive beside the
    # same amount under another name. A filing tagging its tax both as
    # `TaxExpenseOnOrdinaryActivities` inside the group and as `TaxExpense` at
    # the statement's own level has one tax; give the step both and it is free
    # to discard either, which is two readings differing only in which
    # duplicate they drop -- an ambiguity of the check's own making.
    if (length(handed_down) > 0 && nrow(inputs) > 1) {
      from_above <- inputs$elementid %in% handed_down
      dup <- from_above & vapply(seq_len(nrow(inputs)), function(k)
        any(abs(inputs$value[-k] - inputs$value[k]) < 1), logical(1))
      inputs <- inputs[!dup, , drop = FALSE]
    }

    if (is.na(entry)) entry <<- target

    items <- data.frame(
      label = c(names(carried), inputs$elementid, "__target__"),
      value = c(unname(carried), inputs$value, total), stringsAsFactors = FALSE)
    items <- items[!duplicated(items$label) & !is.na(items$value), ]
    # A line reported as nil says nothing about its own sign -- plus nought and
    # minus nought reach the same total -- so leaving it in only multiplies the
    # readings. The target and whatever was carried in stay whatever they are.
    fixed <- items$label %in% c("__target__", names(carried))
    items <- items[fixed | items$value != 0, , drop = FALSE]

    step_tol <- if (identical(tol, "decimals"))
      .decimals_tolerance(d$decimals[match(items$label, d$elementid)]) else tol

    # No lines left once the nils are out. That is not the end of the matter:
    # the subtotal carried in still has to arrive at this one. Where they agree,
    # nothing happened between them and the identity holds -- a verification,
    # not an absence of one. Where they differ, a figure is missing and no line
    # was tagged to name it, which is a gap and was previously recorded as
    # having nothing to check.
    if (nrow(items) <= 1L + length(carried)) {
      status <- if (length(carried) == 0) "given"
                else if (abs(unname(carried[1]) - total) <= step_tol) "unchanged"
                else "unexplained"
      if (status == "given") start_at(target)
      if (status == "unexplained") use(target, NA_integer_)
      room <<- room + step_tol
      carried <<- stats::setNames(total, target)
      return(data.frame(step = st$name, target = target, n_items = 0L,
                        status = status, stringsAsFactors = FALSE))
    }

    # Strings rather than bare symbols: find_signs() takes either, and the
    # symbols would read as undefined globals from inside a function.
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
    if (first_step && nrow(items) > 1L + length(carried)) {
      trial <- suppressMessages(find_signs(items, "label", "value",
                                           total_label = "__target__",
                                           positive = names(carried),
                                           max_zeros = max_zeros, tol = step_tol))
      if (!identical(trial$status[1], "unique")) {
        pending <<- c(pending, if (hand_down) inputs$elementid else
          intersect(inputs$elementid, extra))
        start_at(target)
        carried <<- stats::setNames(total, target)
        first_step <<- FALSE
        return(data.frame(step = st$name, target = target, n_items = 0L,
                          status = "given", stringsAsFactors = FALSE))
      }
    }
    first_step <<- FALSE

    res <- suppressMessages(find_signs(items, "label", "value",
                                       total_label = "__target__",
                                       positive = names(carried),
                                       max_zeros = max_zeros, tol = step_tol))

    # Where the free search finds several readings, the taxonomy has already
    # said which one it means. `xbrli:balance` is credit on income and debit on
    # expense, so it fixes the sign of every line -- what find_signs() searches
    # for is declared. Used only to break a tie: it can turn `ambiguous` into
    # `unique`, never overrule a single answer, and never rescue a step that
    # reached no answer at all.
    if (identical(res$status[1], "ambiguous") && "balance" %in% names(d)) {
      i <- match(inputs$elementid, d$elementid)
      bal <- d$balance[i]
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
      try_pin <- function(adds) {
        p <- suppressMessages(find_signs(
          items, "label", "value", total_label = "__target__",
          positive = c(names(carried), inputs$elementid[!is.na(bal) & adds]),
          negative = inputs$elementid[!is.na(bal) & !adds],
          max_zeros = max_zeros, tol = step_tol))
        if (identical(p$status[1], "unique")) p else NULL
      }
      pinned <- try_pin(bal %in% "credit")
      if (is.null(pinned))
        pinned <- try_pin((bal %in% "credit") == (inputs$value >= 0))
      if (!is.null(pinned)) res <- pinned
    }
    # On the retry, a line the search gave a coefficient of zero is one this
    # step did not need, and it goes back to `pending` for the step below
    # rather than being consumed here. That is how the other operating income
    # -- tagged inside the trading group, printed beneath the operating result
    # -- reaches the step that needs it.
    if (defer_spare && identical(res$status[1], "unique")) {
      spare <- res$label[!is.na(res$sign) & res$sign == 0L]
      pending <<- c(pending, intersect(spare, inputs$elementid))
    }
    i <- res$label %in% inputs$elementid
    # The step may reach its subtotal from the lines alone, past the figure
    # carried in: revenue and costs given beside a gross result that is
    # something else. Then the sum is those lines, and starts here.
    if (length(carried) && res$sign[match(names(carried), res$label)] %in% 0L)
      used <<- list()
    use(res$label[i], res$sign[i])
    room <<- room + step_tol
    carried <<- stats::setNames(total, target)
    data.frame(step = st$name, target = target, n_items = nrow(items) - 1L,
               status = res$status[1], stringsAsFactors = FALSE)
  })

  out <- do.call(rbind, rows)
  out <- cbind(d[1, by, drop = FALSE], out, entry = entry, row.names = NULL)
  if (length(used)) {
    s <- do.call(rbind, used)
    # A line left out of one step and used in the next counts where it was used.
    s <- s[!(s$sign %in% 0L), , drop = FALSE]
    if (nrow(s))
      attr(out, "signs") <- cbind(d[1, by, drop = FALSE], statement = d$statement[1],
                                  s, total = unname(carried[1]), room = max(room, 1),
                                  row.names = NULL)
  }
  out
}

# Within a set of reported lines, the ones with no reported line above them:
# a filer may give staff costs whole or split into wages and pensions, and
# counting both double-counts.
.topmost_codes <- function(d) {
  if (nrow(d) == 0) return(d)
  d[!vapply(d$code, function(cd)
    any(startsWith(cd, paste0(d$code, "."))), logical(1)), , drop = FALSE]
}
