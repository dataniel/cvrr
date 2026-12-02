#' The people around a company, year by year
#'
#' The `roles` and `owners` tables of [cvr_register_tables()] for given
#' years: the board, the management, the auditors and the owners each
#' company had, one row per company, year and person. Pass several years,
#' such as `2020:2024`, and every year comes in one table, with `year`
#' saying which one a row belongs to.
#'
#' @section Why these are tables of their own:
#' [cvr_register_years()] and [cvr_register_filings()] give one row per
#' company and year, and add the register as columns: the name, the
#' address, the legal form. A company has many people at once, so its board
#' and its owners cannot be a column. These functions give them as rows
#' instead, keyed by `cvr` and `year`, so they can be counted per company
#' and year and joined to those tables on the same two columns.
#'
#' @section Which day:
#' A year is 1 January to 31 December, as in [cvr_register_years()]. `at`
#' decides which spells count:
#'
#' * `"end"` (default): the ones in force on 31 December -- the board and
#'   the owners at the end of the year, the day [cvr_register_filings()]
#'   reads the register on.
#' * `"start"`: the ones in force on 1 January.
#' * `"during"`: every spell in force on at least one day of the year. A
#'   member who left in March and one who joined in May both count, and a
#'   person whose role or share changed during the year has a row for each.
#'
#' A spell without a start date is taken to have begun before the year, and
#' one without an end date to be still running.
#'
#' @section Roles:
#' `body_name` is the body a role sits in, as the register names it, such
#' as *Bestyrelse*, *Direktion* or *Revision*, and `role` the function in
#' it, such as `FORMAND` or `BESTYRELSESMEDLEM`. `body` keeps only the
#' bodies named, matched on `body_name` without regard to case.
#' `table(register$roles$body_name)` shows what the register holds.
#'
#' @section Owners:
#' `share` and `voting_share` are the lower bound of the band the owner
#' reported in, as in [cvr_register_tables()]: `0.3333` is at least a third
#' and less than a half. An owner that is itself a company has its CVR
#' number in `owner_cvr`. Beneficial owners (*reelle ejere*) have not been
#' public since 1 September 2025, so a register fetched after that date has
#' only the legal owners.
#'
#' Both tables name private persons. Fetch and keep them where there is a
#' reason to, and do not pass the names on casually.
#'
#' @param register A list of tables from [cvr_register_tables()], built with
#'   `tables = "all"` or with `"roles"` or `"owners"` among the tables.
#' @param year The years, such as `2024` or `2020:2024`.
#' @param at Which spells count: those in force at the `"end"` of the year
#'   (default), at its `"start"`, or on any day `"during"` it.
#' @param body Optional names of bodies, such as `"Bestyrelse"`, matched
#'   on `body_name` without regard to case. `NULL` keeps every body.
#'
#' @return A tibble with one row per company, year and spell: `cvr`, `year`,
#'   then the columns of the `roles` or `owners` table, sorted by `cvr` and
#'   `year`.
#'
#' @examples
#' \dontrun{
#' register <- cvr_register_query(postcode = 3900:3999, tables = "all") |>
#'   cvr_register_search() |>
#'   cvr_register_tables("all")
#'
#' # The boards at the end of each year
#' board <- cvr_register_roles(register, 2020:2024, body = "Bestyrelse")
#'
#' # Board members per company and year, beside the register
#' n <- aggregate(unit_number ~ cvr + year, board,
#'                function(x) length(unique(x)))
#' y <- merge(cvr_register_years(register, 2020:2024), n,
#'            by = c("cvr", "year"), all.x = TRUE)
#'
#' # People on more than one board in a year
#' seats <- aggregate(cvr ~ unit_number + year, board,
#'                    function(x) length(unique(x)))
#' seats[seats$cvr > 1, ]
#'
#' # Parent companies at the end of each year
#' o <- cvr_register_owners(register, 2020:2024)
#' o[!is.na(o$owner_cvr), c("cvr", "year", "owner_cvr", "share")]
#' }
#'
#' @seealso [cvr_register_tables()] for the tables themselves, and
#'   [cvr_register_years()] for the companies of a year.
#' @family cvr_register
#' @export
cvr_register_roles <- function(register, year,
                               at = c("end", "start", "during"),
                               body = NULL) {
  r <- .people_table(register, "roles")
  if (!is.null(body)) {
    if (!is.character(body) || !length(body) || anyNA(body))
      cli::cli_abort(c(
        "{.arg body} must be names of bodies, such as {.val Bestyrelse}.",
        "i" = "{.code table(register$roles$body_name)} shows the ones in the register."
      ))
    r <- r[tolower(r$body_name) %in% tolower(body), ]
  }
  .spells_in_years(r, .years_arg(year), match.arg(at))
}

#' @rdname cvr_register_roles
#' @export
cvr_register_owners <- function(register, year,
                                at = c("end", "start", "during")) {
  o <- .people_table(register, "owners")
  .spells_in_years(o, .years_arg(year), match.arg(at))
}

# The roles or owners table of a register, or a message saying how to get it.
.people_table <- function(register, table) {
  if (!is.list(register) || is.data.frame(register) ||
      !all(names(register) %in% .REGISTER_ALL))
    cli::cli_abort("{.arg register} must be a list of tables from {.fn cvr_register_tables}.")
  if (!table %in% names(register))
    cli::cli_abort(c(
      "{.arg register} has no {.field {table}} table.",
      "i" = "It is not built by default: use {.code cvr_register_tables(x, \"all\")}, and fetch the records with {.code tables = \"all\"} in {.fn cvr_register_query}."
    ))
  register[[table]]
}

# The rows of a table of spells (valid_from, valid_to) in force in each year:
# on 31 December, on 1 January, or on any day of it. One row per spell and
# year, with `year` after `cvr`.
.spells_in_years <- function(d, years, at) {
  from <- as.numeric(d$valid_from)
  to <- as.numeric(d$valid_to)
  from[is.na(from)] <- -.OPEN
  to[is.na(to)] <- .OPEN
  jan <- as.numeric(as.Date(sprintf("%d-01-01", years)))
  dec <- as.numeric(as.Date(sprintf("%d-12-31", years)))
  lo <- switch(at, end = dec, start = jan, during = jan)
  hi <- switch(at, end = dec, start = jan, during = dec)

  hit <- lapply(seq_along(years), function(k) which(from <= hi[k] & to >= lo[k]))
  i <- unlist(hit, use.names = FALSE)
  y <- rep(years, lengths(hit))
  o <- order(d$cvr[i], y)
  i <- i[o]
  y <- y[o]

  out <- as.data.frame(d)[i, , drop = FALSE]
  out <- c(list(cvr = as.character(out$cvr), year = y),
           as.list(out[setdiff(names(out), "cvr")]))
  tibble::as_tibble(out)
}
