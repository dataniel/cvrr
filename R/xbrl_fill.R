#' Derive the figures a filing left out
#'
#' A filer may report the components of a subtotal without the subtotal, or the
#' subtotal without one of its components. Both are ordinary, and both leave a
#' statistic short of a variable it needs. The presentation hierarchy names
#' every line that belongs, so both can be recovered.
#'
#' @section What is derived, and what is not:
#' Two cases, and only these two.
#'
#' A **subtotal** is derived where the taxonomy places one over lines the filing
#' reports and the subtotal itself is untagged. Its value is the sum of the
#' nearest reported lines beneath it.
#'
#' A **component** is derived where the subtotal is reported, its reported
#' components fall short, and the taxonomy leaves exactly *one* line unaccounted
#' for. The residual is that line. This is how `Anden gæld` comes back: filers
#' routinely give the specified debts and the total and leave the remainder
#' unnamed.
#'
#' Where two or more lines are missing, arithmetic cannot say which of them the
#' remainder belongs to. But a statement has a line whose *purpose* is to hold
#' what is left over -- `Anden gæld`, `Andre tilgodehavender` -- and where that
#' line is among the missing ones, the remainder belongs there by definition
#' rather than by guess. `residual` names those lines; see below.
#'
#' @section Why the residual line has to be named:
#' There is no structural way to find it. `LongtermLiabilitiesOtherThanProvisions`
#' has 37 children in the 2023 taxonomy, three of whose Danish labels begin
#' "Anden" or "Andre": provisions, bond debt, and the catch-all. Only the third
#' is a remainder line; the other two are named categories that happen to start
#' with the same word. Element names carry the same trap -- 67 elements begin
#' `Other`, and most are ordinary categories.
#'
#' Nor does presentation order help: the catch-all sits 28th of the 37, not
#' last. So the map is written out by hand from the labels, it covers the
#' Danish balance sheet, and a caller with a different statement supplies their
#' own. A rule that guessed would put bond debt where trade creditors belong.
#'
#' @section Signs, and why only the balance sheet:
#' This works on lines that add up without a sign convention -- assets,
#' liabilities, equity. The income statement is not filled: its lines carry
#' signs the filer chose, so a residual there is not a value but a value and a
#' direction, and [check_cascade()] is the tool that resolves those.
#'
#' @section A derived figure is not a reported one:
#' Every row comes back with `source`, and the derived ones say how they were
#' arrived at. A statistic that cannot distinguish the two will eventually
#' publish an inference as an observation, so the column is not optional and
#' the derived rows are not silently merged.
#'
#' @param x A tibble from [add_taxonomy()].
#' @param taxonomy A `cvrr_taxonomy` from [read_taxonomy()], or a list of them.
#'   The hierarchy is what names the missing line; the reported facts alone
#'   cannot say which line is absent.
#' @param statement Restrict to these statements, named as in [xbrl_lines()].
#'   Defaults to the balance sheet, for the reason above.
#' @param residual Which line receives a remainder that cannot be attributed to
#'   one absent component: a named character vector, subtotal to line.
#'   `"default"` (the default) uses the map for the Danish balance sheet
#'   described below; `NULL` derives only where exactly one component is
#'   missing.
#' @param by Columns identifying one statement. Default
#'   `c("basis", "period")`.
#' @param tol Absolute tolerance in the reporting currency. Default `1`.
#'
#' @return `x` with derived rows appended and a `source` column added:
#'   `"reported"`, `"derived: sum of components"`, `"derived: residual"` (one
#'   component was missing, so the remainder is that component) or
#'   `"derived: remainder to residual line"` (several were missing, and the
#'   remainder went to the line whose purpose is to hold it).
#'
#' @examples
#' \dontrun{
#' # one filing, so the default grouping is the whole of it
#' x <- read_xbrl("13645183_2024-12-31.xml")
#' filled <- xbrl_fill(x)
#'
#' filled[filled$source != "reported", c("elementid", "label", "value", "source")]
#'
#' # a directory: the grouping has to say which filing a line belongs to
#' xbrl_fill(read_xbrl("materiale/xbrl"), by = c("file", "basis", "period"))
#' }
#'
#' @seealso [check_statement()], which reports the same two situations without
#'   resolving them, and [check_movement()], whose `assume_nil` is the same idea
#'   applied to a schedule's endpoints.
#' @family taxonomy
#'
#' @importFrom cli cli_abort
#' @importFrom data.table rbindlist
#' @importFrom tibble as_tibble
#' @export
xbrl_fill <- function(x, taxonomy = NULL, statement = "balance",
                      residual = "default", by = c("basis", "period"),
                      tol = 1) {
  x <- .facts(x)
  if (!is.null(statement)) statement <- .statement_names(statement, x[["statement"]])
  need <- c("statement", "code", "elementid", "value", "schemaref", "is_line")
  missing_cols <- setdiff(c(need, by), names(x))
  if (length(missing_cols) > 0)
    cli::cli_abort(
      "{cli::qty(length(missing_cols))}Column{?s} not found in {.arg x}: {.val {missing_cols}}."
    )

  if (identical(residual, "default")) residual <- .dk_residual_lines
  if (!is.null(residual) && (is.null(names(residual)) || !is.character(residual)))
    cli::cli_abort(c(
      "{.arg residual} must be a named character vector, {.val default}, or {.code NULL}.",
      "i" = "Names are the subtotal; values are the line that receives its remainder."
    ))

  if (inherits(taxonomy, "cvrr_taxonomy")) taxonomy <- list(taxonomy)
  if (!is.null(taxonomy) &&
      !all(vapply(taxonomy, inherits, logical(1), "cvrr_taxonomy")))
    cli::cli_abort("{.arg taxonomy} must be a {.cls cvrr_taxonomy} or a list of them.")

  x$source <- "reported"
  d <- x[x$is_line & !is.na(x$value), , drop = FALSE]
  if (!is.null(statement)) d <- d[d$statement %in% statement, , drop = FALSE]
  if (nrow(d) == 0) return(tibble::as_tibble(x))

  key   <- .row_key(d[c(by, "statement")], sep = "\r")
  keys  <- unique(key)
  refs  <- d$schemaref[match(keys, key)]
  # Split once: compared with the key on every pass, a corpus is scanned as
  # many times as it has statements.
  at    <- split(seq_along(key), factor(key, levels = keys))

  rows <- lapply(seq_along(keys), function(i) {
    if (is.na(refs[i])) return(NULL)
    g <- d[at[[i]], , drop = FALSE]
    shape <- .fill_shape(refs[i], g$statement[1], taxonomy)
    if (is.null(shape)) return(NULL)
    r <- .fill_values(g$code, g$value, shape, tol, residual)
    if (!length(r$node)) return(NULL)
    out <- g[rep(1L, length(r$node)), , drop = FALSE]
    out$code <- shape$code[r$node]
    out$elementid <- shape$elementid[r$node]
    out$label <- shape$label[r$node]
    out$value <- r$value
    out$source <- r$source
    out
  })

  out <- data.table::rbindlist(
    c(list(x), rows[!vapply(rows, is.null, logical(1))]), fill = TRUE)
  tibble::as_tibble(out)
}

# Where a Danish balance sheet puts what is left over. Chosen by hand from the
# labels, because no structural rule finds them: `LongtermLiabilities...` has
# three children whose label begins "Anden" or "Andre", and only one is the
# catch-all -- the others are provisions and bond debt, named categories that
# happen to start with the same word. A rule that guessed would misattribute
# them, so the map is explicit and the caller can replace it.
.dk_residual_lines <- c(
  LongtermLiabilitiesOtherThanProvisions =
    "OtherPayablesIncludingTaxPayablesLiabilitiesOtherThanProvisionsLongterm",
  ShorttermLiabilitiesOtherThanProvisions =
    "OtherPayablesIncludingTaxPayablesLiabilitiesOtherThanProvisionsShortterm",
  LongtermReceivables  = "OtherLongtermReceivables",
  ShorttermReceivables = "OtherShorttermReceivables",
  Provisions           = "OtherProvisions"
)
# Equity is deliberately absent. Mapping its remainder to `OtherReserves`
# placed 631 figures there across the corpus, and a Danish equity remainder is
# conventionally retained earnings -- "Overfoert resultat" -- not other
# reserves. Which of the two is right was not established, and a default that
# systematically files retained earnings under reserves would be the exact
# misattribution this argument exists to avoid. A caller who has checked their
# own population can add it.

# A statement as the filling walks it: each line's parent and its children, by
# number. The same for every filing that declares the entry point, so it is
# worked out once in a session; one from a taxonomy the caller has read is
# worked out when asked for, since two of them can have one name.
.fill_shape <- function(ref, statement, taxonomy = NULL) {
  key <- paste(ref, statement)
  if (is.null(taxonomy)) {
    hit <- .SHAPE_CACHE[[key]]
    if (!is.null(hit)) return(if (identical(hit, FALSE)) NULL else hit)
  }
  st <- .structure_for(ref, taxonomy)
  if (!is.null(st))
    st <- st[st$statement == statement & !st$abstract & !duplicated(paste(st$statement, st$code)), ,
             drop = FALSE]
  shape <- if (!is.null(st) && nrow(st)) {
    up <- match(sub("[.][^.]+$", "", st$code), st$code)
    # A code with nothing above it is its own prefix.
    up[up %in% seq_along(up) & up == seq_along(up)] <- NA
    kids <- split(seq_along(up), factor(up, levels = seq_along(up)))
    list(code = st$code, elementid = st$elementid,
         label = if (is.null(st$label)) rep(NA_character_, nrow(st)) else st$label,
         up = up, kids = unname(kids), parents = which(lengths(kids) > 0))
  }
  if (is.null(taxonomy))
    assign(key, if (is.null(shape)) FALSE else shape, envir = .SHAPE_CACHE)
  shape
}

.SHAPE_CACHE <- new.env(parent = emptyenv())

# One statement, one period, one basis: the lines that follow from those there
# are, as numbers in the shape, with the value and how it was arrived at.
.fill_values <- function(code, value, shape, tol = 1, residual = .dk_residual_lines) {
  node <- match(code, shape$code)
  # The first where a line is stated twice, and none the taxonomy has not.
  use <- which(!is.na(node) & !duplicated(node))
  node <- node[use]
  value <- value[use]
  n <- length(shape$code)
  there <- logical(n)
  there[node] <- TRUE

  # What is below each line: the nearest reported ones, however far down. A
  # filer may report a figure and leave its own parent empty, so descending
  # only one level would miss it. So each reported line counts in every line
  # above it, up to the first that is itself reported.
  total <- numeric(n)
  below <- integer(n)
  up <- shape$up
  for (j in seq_along(node)) {
    p <- up[node[j]]
    while (!is.na(p)) {
      total[p] <- total[p] + value[j]
      below[p] <- below[p] + 1L
      if (there[p]) break
      p <- up[p]
    }
  }
  gap <- numeric(n)
  gap[node] <- value
  gap <- gap - total

  out <- list(node = integer(), value = numeric(), source = character())
  add <- function(at, value, source) {
    out$node <<- c(out$node, at)
    out$value <<- c(out$value, value)
    out$source <<- c(out$source, source)
  }
  # Nothing reported above and nothing below is not a gap but an empty branch,
  # and a subtotal that is the sum of what is below it needs nothing.
  p <- shape$parents
  for (cd in p[ifelse(there[p], abs(gap[p]) > tol, below[p] > 0L)]) {
    if (!there[cd]) {
      # No subtotal over lines that are there: it is their sum.
      add(cd, total[cd], "derived: sum of components")
      next
    }
    # A subtotal that exceeds what is specified below it, with exactly one line
    # of the hierarchy unaccounted for: the remainder is that line.
    kids <- shape$kids[[cd]]
    absent <- kids[!there[kids] & below[kids] == 0L]
    if (length(absent) == 1L) {
      add(absent, gap[cd], "derived: residual")
      next
    }
    # Several lines unaccounted for. The remainder cannot be attributed to any
    # one of them by arithmetic -- but a statement has a line whose purpose is
    # to hold what is left over, and where the caller has named it and it is
    # among the absent, that is where the remainder belongs.
    # `[` not `[[`: a name absent from a character vector is an error under
    # `[[`, and most subtotals are not in the map.
    target <- unname(residual[shape$elementid[cd]])
    if (length(target) != 1 || is.na(target)) next
    line <- absent[match(target, shape$elementid[absent])]
    if (is.na(line)) next
    add(line, gap[cd], "derived: remainder to residual line")
  }
  out
}
