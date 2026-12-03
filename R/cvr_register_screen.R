#' Screen the register for what does not hold together
#'
#' @description
#' Runs a set of checks over a register from [cvr_register()] and returns
#' what they found, one row per finding, ranked so that the ones that change
#' a count come first. It is the question to ask of a pull before building a
#' statistic on it: where does the register leave a hole, contradict itself,
#' or hold something the other functions quietly pass over?
#'
#' The other functions read the register as it is. A registered company with
#' no legal form on a day gets `NA`, a spell that ends before it begins is
#' left out, and of two spells that cover the same day the one that began
#' last is read. Each is the right reading of a single day, and each changes
#' a count without saying so: a company without a form on 31 December is
#' never `expected` to file in [cvr_register_filings()], so it can never be
#' missing either. This function says how often it happens, and where.
#'
#' @section What it looks for:
#' `check` names the kind of finding:
#'
#' * `"gap"` -- days the company was registered with no spell in force in a
#'   table: no legal form, no address, no industry, no status, no name. On
#'   those days the table's columns are `NA` in every other function. A gap
#'   still open on the day the register was fetched has `to` `NA`.
#' * `"spell"` -- a spell that ends before it begins, and is therefore never
#'   read; or two spells of a table with different values that cover the same
#'   days, of which only the one that began last is read.
#' * `"status"` -- the status says the company is dissolved (`OPLØST`,
#'   `TVANGSOPLØST`, `OPHØRT`, `SLETTET`) for more than a day of a life span;
#'   or a life span has ended for good while the status after it is still
#'   `NORMAL`.
#' * `"address"` -- an address in Denmark or Greenland with no postcode,
#'   which the `postcode` of [cvr_register_years()] cannot place; or a
#'   postcode and a country that disagree (3900 to 3999 is Greenland).
#' * `"employment"` -- employment reported for a year in which the company
#'   was not registered on any day.
#' * `"lifespans"` -- a company registered three times or more. Every return
#'   is an `entry` in [cvr_register_years()] and every closing an `exit`, so
#'   a company that comes and goes inflates both.
#'
#' A check whose tables the register lacks is skipped, and the skipped ones
#' are named in a message.
#'
#' @section How it ranks:
#' By whether a finding changes something the package computes:
#'
#' * `"high"` -- it changes who is counted or expected: a registered company
#'   without a legal form, a life span that ends before it begins.
#' * `"medium"` -- it changes a column the counts are cut by, or a status the
#'   frame relies on: gaps in the address, industry or status, a spell of
#'   them that is never read, two legal forms at once, a status that
#'   disagrees with the life span, an address without a postcode.
#' * `"low"` -- a lead: overlapping addresses or industries, gaps in the
#'   name, a postcode that disagrees with the country, employment outside the
#'   life span, a company that keeps coming back.
#'
#' A gap of a month or less moves down one level: the register often dates a
#' new spell a few days after the old one ended, and such a gap moves no
#' count of a year.
#'
#' @section What it does not do:
#' A finding is a reason to look, not a verdict. A gap can be a company that
#' truly had no address for a while, and a status that disagrees with the
#' life span can be the register catching up. A life span with no start date
#' is dropped when the register is built and cannot be seen here. The
#' annual reports are not looked at: [cvr_register_filings()] puts the
#' register beside them.
#'
#' @param register A register from [cvr_register()]. It needs `lifespans`;
#'   each check uses the tables it names above.
#' @param what Which checks to run: any of `"gap"`, `"spell"`, `"status"`,
#'   `"address"`, `"employment"` and `"lifespans"`. All of them by default.
#'
#' @return A tibble with one row per finding, most severe and longest first:
#'   `cvr`, `name` (the latest), `check`, `table` (the register table the
#'   finding is in), `finding`, `from` and `to` (the days it covers; `to` is
#'   `NA` for one still open), `days` (counted up to the day the register was
#'   fetched for an open one) and `severity`. Count it with
#'   `table(s$check, s$severity)`, or by year with `format(s$from, "%Y")`.
#'
#' @examples
#' \dontrun{
#' register <- cvr_register(cvr_register_fetch(postcode = 3900:3999))
#' s <- cvr_register_screen(register)
#' table(s$finding, s$severity)
#'
#' # Registered without a legal form: never expected to file
#' s[s$check == "gap" & s$table == "forms", ]
#'
#' # Only the gaps, by the year they begin
#' g <- cvr_register_screen(register, what = "gap")
#' table(g$table, format(g$from, "%Y"))
#' }
#'
#' @seealso [xbrl_screen()] for the annual reports, and
#'   [cvr_register_filings()] for the register beside them.
#' @family cvr_register
#' @export
cvr_register_screen <- function(register,
                                what = c("gap", "spell", "status", "address",
                                         "employment", "lifespans")) {
  .check_register(register)
  .need_lifespans(register)
  checks <- .SCREEN_CHECKS
  if (!is.character(what) || !length(what) || anyNA(what) ||
      !all(what %in% checks))
    cli::cli_abort(c(
      "{.arg what} must be checks to run: any of {.val {checks}}.",
      "x" = if (is.character(what)) "Unknown: {.val {setdiff(what, checks)}}."
    ))
  what <- unique(what)

  today <- attr(register, "fetched")
  today <- if (length(today) == 1 && !is.na(today)) as.numeric(today)
           else as.numeric(Sys.Date())
  L <- register$lifespans
  has <- function(t) t %in% names(register)
  need <- list(status = "statuses", address = "addresses",
               employment = "employment")
  skipped <- names(need)[names(need) %in% what & !vapply(need, has, TRUE)]
  if (length(skipped))
    cli::cli_inform(c(
      "i" = "Skipped {.val {skipped}}: the register has no {.field {unlist(need[skipped])}} table{?s}."
    ))

  found <- list()
  if ("gap" %in% what)
    for (t in intersect(names(.GAP_LEVEL), names(register)))
      found[[length(found) + 1]] <- .screen_gaps(L, register[[t]], t)
  if ("spell" %in% what)
    for (t in intersect(c("lifespans", names(.GAP_LEVEL)), names(register)))
      found[[length(found) + 1]] <- .screen_spells(register[[t]], t)
  if ("status" %in% what && has("statuses"))
    found[[length(found) + 1]] <- .screen_status(L, register$statuses)
  if ("address" %in% what && has("addresses"))
    found[[length(found) + 1]] <- .screen_addresses(register$addresses)
  if ("employment" %in% what && has("employment"))
    found[[length(found) + 1]] <- .screen_employment(L, register$employment)
  if ("lifespans" %in% what)
    found[[length(found) + 1]] <- .screen_lifespans(L)

  out <- data.table::rbindlist(c(list(.reg_finding()), found), use.names = TRUE)
  to <- out$to
  to[is.na(to)] <- today
  days <- as.integer(pmax(to - out$from + 1, 0))
  days[out$from <= -.OPEN] <- NA_integer_    # a spell with no start
  sev <- factor(out$severity, c("high", "medium", "low"))
  o <- order(sev, -ifelse(is.na(days), 0, days), out$check, out$cvr)
  tibble::tibble(
    cvr = out$cvr[o],
    name = .screen_name(register, out$cvr[o]),
    check = out$check[o],
    table = out$table[o],
    finding = out$finding[o],
    from = .as_date_or_na(out$from[o]),
    to = .as_date_or_na(out$to[o]),
    days = days[o],
    severity = out$severity[o]
  )
}

.SCREEN_CHECKS <- c("gap", "spell", "status", "address", "employment",
                    "lifespans")

# How much a gap in each table matters: a company without a legal form is
# never expected to file; an address, an industry or a status is what the
# counts are cut by; a name is only read.
.GAP_LEVEL <- c(forms = "high", addresses = "medium", industries = "medium",
                statuses = "medium", names = "low")

.LEVELS <- c("high", "medium", "low")

# One level less serious, `low` staying `low`.
.down <- function(level) .LEVELS[pmin(match(level, .LEVELS) + 1L, 3L)]

# Findings as a data table; from and to are days as numbers, to NA when open.
.reg_finding <- function(cvr = character(), check = character(),
                     table = character(), finding = character(),
                     from = numeric(), to = numeric(),
                     severity = character()) {
  n <- length(cvr)
  data.table::data.table(cvr = as.character(cvr), check = rep(check, length.out = n),
                         table = rep(table, length.out = n),
                         finding = rep(finding, length.out = n),
                         from = as.numeric(from), to = as.numeric(to),
                         severity = rep(severity, length.out = n))
}

.as_date_or_na <- function(x) {
  x[!is.na(x) & (x <= -.OPEN | x >= .OPEN)] <- NA
  as.Date(x)
}

# A spell table as numbers: a missing start is from the beginning, a missing
# end still running. `keep` marks the spells that are read at all.
.spell_days <- function(tab) {
  s <- as.numeric(tab$valid_from)
  e <- as.numeric(tab$valid_to)
  s[is.na(s)] <- -.OPEN
  e[is.na(e)] <- .OPEN
  list(cvr = as.character(tab$cvr), s = s, e = e,
       keep = !is.na(tab$cvr) & s <= e)
}

# The days in which a company in `x` is also in `y`, both given as cvr,
# start and end; one row per overlapping pair.
.intersect_days <- function(xc, xs, xe, yc, ys, ye) {
  none <- list(cvr = character(), s = numeric(), e = numeric())
  if (!length(xc) || !length(yc)) return(none)
  y <- data.table::data.table(cvr = yc, s = ys, e = ye)
  data.table::setkeyv(y, c("cvr", "s", "e"))
  x <- data.table::data.table(cvr = xc, s = xs, e = xe)
  m <- data.table::foverlaps(x, y, by.x = c("cvr", "s", "e"), type = "any",
                             nomatch = NULL)
  if (!nrow(m)) return(none)
  list(cvr = m$cvr, s = pmax(m$s, m$i.s), e = pmin(m$e, m$i.e))
}

# The life spans' days that no spell of `tab` covers.
.screen_gaps <- function(L, tab, table) {
  d <- .spell_days(tab)
  k <- which(d$keep)
  # The days the table covers, merged per company, then their complement.
  c_cvr <- d$cvr[k]; c_s <- d$s[k]; c_e <- d$e[k]
  o <- order(c_cvr, c_s)
  c_cvr <- c_cvr[o]; c_s <- c_s[o]; c_e <- c_e[o]
  n <- length(c_cvr)
  hole_cvr <- character(); hole_s <- hole_e <- numeric()
  if (n) {
    first <- c(TRUE, c_cvr[-1] != c_cvr[-n])
    lift <- cumsum(first) * 1e8
    reach <- cummax(c_e + lift) - lift
    lastrow <- c(first[-1], TRUE)
    # between: after a run's reach, before the next start of the same company
    between <- which(!lastrow)
    between <- between[c_s[between + 1] > reach[between] + 1]
    hole_cvr <- c(c_cvr[first], c_cvr[between], c_cvr[lastrow])
    hole_s <- c(rep(-.OPEN, sum(first)), reach[between] + 1, reach[lastrow] + 1)
    hole_e <- c(c_s[first] - 1, c_s[between + 1] - 1, rep(.OPEN, sum(lastrow)))
  }
  # Companies with no spell of the table at all: every day is a hole.
  lc <- as.character(L$cvr)
  bare <- setdiff(unique(lc[!is.na(lc)]), c_cvr)
  hole_cvr <- c(hole_cvr, bare)
  hole_s <- c(hole_s, rep(-.OPEN, length(bare)))
  hole_e <- c(hole_e, rep(.OPEN, length(bare)))
  ok <- hole_s <= hole_e
  ld <- .spell_days(L)
  lk <- which(ld$keep)
  g <- .intersect_days(hole_cvr[ok], hole_s[ok], hole_e[ok],
                       ld$cvr[lk], ld$s[lk], ld$e[lk])
  if (!length(g$cvr)) return(.reg_finding())
  level <- rep(.GAP_LEVEL[[table]], length(g$cvr))
  short <- g$e < .OPEN & g$e - g$s + 1 <= 31
  level[short] <- .down(level[short])
  to <- g$e
  to[to >= .OPEN] <- NA
  .reg_finding(g$cvr, "gap", table, .GAP_TEXT[[table]], g$s, to, level)
}

.GAP_TEXT <- c(forms = "registered without a legal form",
               addresses = "registered without an address",
               industries = "registered without an industry",
               statuses = "registered without a status",
               names = "registered without a name")

# Spells that are never read: backwards, or covered by a later one with a
# different value.
.screen_spells <- function(tab, table) {
  d <- .spell_days(tab)
  back <- which(!is.na(d$cvr) & !d$keep)
  lvl <- if (table == "lifespans") "high" else if (table == "names") "low" else "medium"
  out <- list(.reg_finding(d$cvr[back], "spell", table,
                       "a spell ends before it begins, and is never read",
                       d$s[back], d$e[back], lvl))
  if (table == "lifespans") return(data.table::rbindlist(out))

  # Overlaps: sorted by start, a spell that begins before the spells before it
  # have ended, with a value of its own.
  k <- which(d$keep)
  vals <- setdiff(names(tab), c("cvr", "valid_from", "valid_to"))
  if (length(k) > 1 && length(vals)) {
    o <- k[order(d$cvr[k], d$s[k])]
    cv <- d$cvr[o]; s <- d$s[o]; e <- d$e[o]
    n <- length(o)
    first <- c(TRUE, cv[-1] != cv[-n])
    lift <- cumsum(first) * 1e8
    reach <- cummax(e + lift) - lift
    i <- which(!first & s <= c(NA, reach[-n]))
    if (length(i)) {
      key <- do.call(paste, c(lapply(vals, function(v) tab[[v]][o]), sep = "\r"))
      i <- i[key[i] != key[i - 1]]
      to <- pmin(e[i], reach[i - 1])
      to[to >= .OPEN] <- NA
      what <- switch(table, forms = "two legal forms at once",
                     addresses = "two addresses at once",
                     industries = "two industries at once",
                     statuses = "two statuses at once",
                     names = "two names at once")
      lv <- if (table == "forms") "medium" else "low"
      out[[2]] <- .reg_finding(cv[i], "spell", table,
                           paste0(what, "; the later one is read"),
                           s[i], to, lv)
    }
  }
  data.table::rbindlist(out)
}

.DISSOLVED <- "OPL(\u00d8|OE)ST|OPH(\u00d8|OE)RT|SLETTET"

# The status against the life spans: dissolved while registered, or a life
# span ended for good with the status still normal.
.screen_status <- function(L, st) {
  d <- .spell_days(st)
  gone <- which(d$keep & grepl(.DISSOLVED, toupper(st$status)))
  ld <- .spell_days(L)
  lk <- which(ld$keep)
  g <- .intersect_days(d$cvr[gone], d$s[gone], d$e[gone],
                       ld$cvr[lk], ld$s[lk], ld$e[lk])
  long <- which(g$e - g$s >= 1)               # more than a day
  to <- g$e[long]
  to[to >= .OPEN] <- NA
  a <- .reg_finding(g$cvr[long], "status", "statuses",
                "dissolved by its status while registered",
                g$s[long], to, "medium")

  # The last life span of each company that has ended, and the status the
  # day after (or on the day, when the status record stops with it).
  if (!length(lk)) return(a)
  last_of <- tapply(ld$s[lk], ld$cvr[lk], max)
  ended <- lk[ld$e[lk] < .OPEN & ld$s[lk] == last_of[ld$cvr[lk]]]
  if (!length(ended)) return(a)
  cv <- ld$cvr[ended]
  day <- ld$e[ended]
  i <- .spell_at(st, cv, day + 1)
  j <- .spell_at(st, cv, day)
  i[is.na(i)] <- j[is.na(i)]
  normal <- which(toupper(trimws(st$status[i])) %in% "NORMAL")
  b <- .reg_finding(cv[normal], "status", "statuses",
                "ceased, and its status is still normal",
                day[normal], day[normal], "medium")
  data.table::rbindlist(list(a, b))
}

# Addresses that `postcode` cannot place, or whose postcode and country
# disagree.
.screen_addresses <- function(ad) {
  d <- .spell_days(ad)
  pc <- ad$postcode
  cc <- toupper(trimws(ad$country))
  home <- is.na(cc) | cc %in% c("DK", "GL")
  to <- d$e
  to[to >= .OPEN] <- NA
  none <- which(!is.na(d$cvr) & home & is.na(pc))
  gl_pc <- !is.na(pc) & pc >= 3900 & pc <= 3999
  clash <- which(!is.na(d$cvr) & !is.na(pc) & !is.na(cc) &
                   ((gl_pc & cc == "DK") | (!gl_pc & cc == "GL")))
  data.table::rbindlist(list(
    .reg_finding(d$cvr[none], "address", "addresses",
             "an address without a postcode", d$s[none], to[none], "medium"),
    .reg_finding(d$cvr[clash], "address", "addresses",
             "the postcode and the country disagree", d$s[clash], to[clash],
             "low")))
}

# Employment in a year without a day of registration.
.screen_employment <- function(L, em) {
  y <- suppressWarnings(as.integer(em$year))
  k <- which(!is.na(em$cvr) & !is.na(y))
  if (!length(k)) return(.reg_finding())
  cv <- as.character(em$cvr[k])
  S <- as.numeric(as.Date(sprintf("%d-01-01", y[k])))
  E <- as.numeric(as.Date(sprintf("%d-12-31", y[k])))
  a <- .activity(L, cv, S, E)
  out <- which(a$days == 0)
  .reg_finding(cv[out], "employment", "employment",
           "employment in a year the company was not registered",
           S[out], E[out], "low")
}

# Companies registered three times or more.
.screen_lifespans <- function(L) {
  d <- .spell_days(L)
  k <- which(d$keep)
  if (!length(k)) return(.reg_finding())
  n <- table(d$cvr[k])
  many <- names(n)[n >= 3]
  if (!length(many)) return(.reg_finding())
  s <- tapply(d$s[k], d$cvr[k], min)[many]
  e <- tapply(d$e[k], d$cvr[k], max)[many]
  e[e >= .OPEN] <- NA
  .reg_finding(many, "lifespans", "lifespans",
           paste("registered", as.integer(n[many]), "times"),
           as.numeric(s), as.numeric(e), "low")
}

# The latest name of each company, NA without the names table.
.screen_name <- function(register, cvr) {
  if (!"names" %in% names(register) || !length(cvr))
    return(rep(NA_character_, length(cvr)))
  nm <- register$names
  o <- order(as.character(nm$cvr), as.numeric(nm$valid_from), na.last = FALSE)
  nm <- nm[o, ]
  last <- !duplicated(as.character(nm$cvr), fromLast = TRUE)
  nm$name[last][match(cvr, as.character(nm$cvr[last]))]
}
