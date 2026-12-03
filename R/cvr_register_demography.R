#' Business demography: the companies of each year, and how they came and went
#'
#' @description
#' The standard table of business demography, one row per year and group:
#' how many companies there were at the start and the end of the year and
#' during it, how many were founded, moved in, came back, ceased and moved
#' out, and the birth and death rates. It is [cvr_register_years()] counted
#' up, and the count adds up row by row: `end` is `start` plus the ones that
#' came less the ones that left.
#'
#' @section Who is counted, and where:
#' The population of a year is every company registered on at least one day
#' of it -- with `postcode`, registered with an address at one of the
#' postcodes, as in [cvr_register_years()]. A company is counted in one group
#' a year: the one it was in on its last day of the year in the population,
#' the day [cvr_register_years()] reads the register on. A company that
#' changed industry during the year is therefore counted once, where it
#' ended up, and the count adds up within every group.
#'
#' @section The columns:
#' * `active`: every company in the population during the year.
#' * `start`: those there on 1 January, other than the ones founded that
#'   day.
#' * `founded`: founded in the year, in the area: its first life span began
#'   in the year, while its address was there. One founded on 1 January
#'   counts here and not in `start`.
#' * `moved_in`, `reregistered`: came from elsewhere, or came back with a
#'   new life span.
#' * `ceased`, `moved_out`: left before 31 December by ceasing, or by moving
#'   elsewhere while staying registered.
#' * `end`: those there on 31 December. `end = start + founded + moved_in +
#'   reregistered - ceased - moved_out`.
#' * `birth_rate`, `death_rate`: `founded` and `ceased` per `active`, the
#'   rates of Eurostat's business demography.
#'
#' A company whose last day is 31 December is in `end` and ceases in no
#' year: the life span ran to the end of the year. A company that came and
#' left in the same year counts once in each column. Note that `end` of one
#' year is not exactly `start` of the next: it holds the companies whose last
#' day was 31 December, and not the ones founded on 1 January.
#'
#' @section The groups:
#' `by` names columns of [cvr_register_years()]. Those made for it:
#'
#' * `industry_group`: Statistics Denmark's ten-group industry grouping
#'   (*10-grupperingen*), from the industry code.
#' * `industry_section`: the section of the industry code, A to U, as DB07
#'   letters them, and X for the register's "not stated" (999999). DB25
#'   (NACE rev. 2.1) letters its sections differently but keeps DB07's
#'   divisions, and the section is read from the division, so a register in
#'   which some companies have been recoded to DB25 and some not is grouped
#'   alike throughout: DB25's J and K are DB07's J, its L is DB07's K, and so
#'   on.
#' * `size_class`: employees `0`, `1-4`, `5-9`, `10-49` and `50+`, from the
#'   register's employment that year; from its interval code where the exact
#'   number is withheld, since no interval straddles a class. `NA` where the
#'   register has no employment for the year.
#' * `age_class`: `0`, `1-2`, `3-5`, `6-10` or `11+` years since the company
#'   was founded. Age, not size, is what goes with growth: young companies
#'   either grow fast or close, and once age is accounted for, size says
#'   little (Haltiwanger, Jarmin and Miranda, 2013, *Who creates jobs? Small
#'   versus large versus young*). `by = c("age_class", "size_class")` is the
#'   table that shows it.
#'
#' Any other column works too: `form`, `municipality`, `postcode`, `status`.
#' A company whose value is missing is counted in an `NA` group, not left out.
#'
#' @param register A register from [cvr_register()]. It needs `lifespans`,
#'   and the tables the groups in `by` come from: `industries` for the
#'   industry, `employment` for the size class, `addresses` for `postcode`.
#' @param year The years, such as `2025` or `2015:2024`.
#' @param by Optional columns to group by, such as `"industry_group"` or
#'   `c("industry_group", "size_class")`. `NULL` counts all companies of each
#'   year together.
#' @param postcode Optional postcodes, such as `3900:3999` for Greenland: a
#'   company counts only while its address is at one of them. See
#'   [cvr_register_years()].
#'
#' @return A tibble with one row per year and group: `year`, the columns of
#'   `by`, then `active`, `start`, `founded`, `moved_in`, `reregistered`,
#'   `ceased`, `moved_out`, `end`, `birth_rate` and `death_rate`. Groups with
#'   no company in a year have no row.
#'
#' @examples
#' \dontrun{
#' register <- cvr_register(cvr_register_fetch(postcode = 3900:3999))
#'
#' # Greenland, year by year
#' cvr_register_demography(register, 2015:2025, postcode = 3900:3999)
#'
#' # By industry and by size, for one year
#' cvr_register_demography(register, 2024, by = "industry_group",
#'                         postcode = 3900:3999)
#' cvr_register_demography(register, 2024, by = "size_class",
#'                         postcode = 3900:3999)
#' }
#'
#' @seealso [cvr_register_years()] for the companies behind each count.
#' @family cvr_register
#' @export
cvr_register_demography <- function(register, year, by = NULL,
                                    postcode = NULL) {
  y <- cvr_register_years(register, year, when = "during",
                          postcode = postcode)
  if (!is.null(by)) {
    if (!is.character(by) || anyNA(by) || !length(by))
      cli::cli_abort("{.arg by} must be names of columns, such as {.val industry_group}.")
    clash <- intersect(by, c("year", .DEMOGRAPHY_COUNTS))
    if (length(clash))
      cli::cli_abort("{.arg by} cannot be {.val year} or one of the counts: {.val {clash}}.")
    lacking <- setdiff(by, names(y))
    if (length(lacking))
      cli::cli_abort(c(
        "{.arg by} names {cli::qty(length(lacking))}{?a column/columns} the register's years do not have: {.val {lacking}}.",
        "i" = "{.val industry_group} and {.val industry_section} need the {.field industries} table, {.val size_class} the {.field employment} table."
      ))
  }

  S <- as.Date(sprintf("%d-01-01", y$year))
  born <- y$entry %in% "founded" |
    (is.na(y$entry) & y$new %in% TRUE & y$first_day == S)
  flags <- list(
    active = rep(TRUE, nrow(y)),
    start = is.na(y$entry) & !born,
    founded = born,
    moved_in = y$entry %in% "moved_in",
    reregistered = y$entry %in% "reregistered",
    ceased = y$exit %in% "ceased",
    moved_out = y$exit %in% "moved_out",
    end = is.na(y$exit)
  )

  keys <- c(list(year = y$year), lapply(stats::setNames(by, by), function(b) y[[b]]))
  if (!nrow(y)) {
    out <- c(lapply(keys, function(k) k[0]),
             lapply(flags, function(f) integer()),
             list(birth_rate = numeric(), death_rate = numeric()))
    return(tibble::as_tibble(out))
  }
  g <- interaction(lapply(keys, function(k) addNA(as.factor(k), ifany = TRUE)),
                   drop = TRUE, lex.order = TRUE)
  first <- !duplicated(g)
  out <- lapply(keys, function(k) k[first])
  ord <- order(as.integer(g[first]))
  out <- lapply(out, `[`, ord)
  lev <- g[first][ord]
  for (f in names(flags))
    out[[f]] <- as.integer(rowsum(as.integer(flags[[f]]), g, reorder = TRUE)[as.character(lev), 1])
  out$birth_rate <- out$founded / out$active
  out$death_rate <- out$ceased / out$active
  tibble::as_tibble(out)
}

.DEMOGRAPHY_COUNTS <- c("active", "start", "founded", "moved_in",
                        "reregistered", "ceased", "moved_out", "end",
                        "birth_rate", "death_rate")
