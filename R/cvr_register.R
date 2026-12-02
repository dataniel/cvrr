#' Fetch company records from the CVR register
#'
#' Fetches every company in the CVR register (`cvr-permanent`, in
#' Erhvervsstyrelsens distribution service) that matches the filters given:
#' its names, addresses, legal form, industry, status, employment and, if
#' asked for, its people, every one of them with the dates it held. Where
#' [cvr_query()] finds the annual reports a company has published, this
#' finds the company itself. [cvr_register()] turns the records into tables.
#'
#' The register, unlike the published reports, requires a username and
#' password, which Erhvervsstyrelsen issues on request. Keep them out of
#' scripts: put `CVR_USERNAME` and `CVR_PASSWORD` in `.Renviron`
#' (`usethis::edit_r_environ()`), and the defaults pick them up.
#'
#' @section Ask only for what is used:
#' A company record is large, and most of it is the people attached to the
#' company -- every board member, director and owner, each with their own
#' names and addresses over time. By default the server is asked for the
#' fields the tables of [cvr_register()] read and nothing else
#' (Elasticsearch `_source` filtering), about an eighth of the whole record.
#' `people = TRUE` fetches the whole record instead: the `roles` and
#' `owners` tables need it, and a saved pull of whole records can be read
#' again for any table later.
#'
#' Every matching record is fetched, in batches through the Elasticsearch
#' scroll API, whatever their number. Each batch is reduced to the company
#' records as it arrives, so the response envelopes are never held in
#' memory together.
#'
#' @param cvr Optional vector of CVR numbers (8 digits each), any number of
#'   them. Use [clean_cvr()] first for numbers with a `DK` prefix, spaces or
#'   dashes.
#' @param postcode Optional vector of postcodes, e.g. `3900:3999` for
#'   Greenland.
#' @param history How `postcode` is matched. `TRUE` (default) matches a
#'   company that has had an address at one of the postcodes at any time,
#'   which is what a panel over several years needs; a company that moved
#'   away is still found. `FALSE` matches only the latest address.
#' @param form Optional vector of legal-form codes
#'   (`virksomhedsformkode`), e.g. `c(60, 80)` for A/S and ApS. Matched
#'   against the company's latest legal form.
#' @param year Optional vector of years. Matches a company that was
#'   registered on at least one day of one of them, by its life spans. A
#'   year is 1 January to 31 December, the same window [cvr_query()] uses
#'   for the accounting periods ending in it, so register year 2025 and the
#'   annual reports of 2025 cover the same companies.
#' @param people `FALSE` (default) fetches the fields of the company itself;
#'   `TRUE` fetches whole records, the people attached to the company
#'   included. See the section above.
#' @param username,password Credentials for the register.
#' @param contact Sent as the `User-Agent` header.
#' @param sleep Seconds to wait between scroll requests.
#' @param retries,timeout As in [cvr_search()].
#' @param size Records per scroll request, at most 3000.
#' @param url The register's search endpoint.
#'
#' @return A list with one company record (`Vrvirksomhed`) per company, named
#'   by CVR number, of class `cvr_records`. It remembers the day it was
#'   fetched, the filters and whether the people were fetched, and
#'   [cvr_register()] reads them from it. Save it with [saveRDS()] to build
#'   the tables again without a new pull. The filters given are combined with
#'   AND; with none, the whole register is fetched.
#'
#' @examples
#' \dontrun{
#' # Every company that has had a Greenlandic address
#' records <- cvr_register_fetch(postcode = 3900:3999)
#' register <- cvr_register(records)
#'
#' # Named companies, with the people attached to them
#' cvr_register_fetch(c("12345678", "87654321"), people = TRUE)
#'
#' # Every Greenlandic company registered at some point in 2025
#' cvr_register_fetch(postcode = 3900:3999, year = 2025)
#' }
#'
#' @seealso [cvr_register()] for the tables.
#' @family cvr_register
#' @export
cvr_register_fetch <- function(cvr = NULL, postcode = NULL, history = TRUE,
                               form = NULL, year = NULL, people = FALSE,
                               username = Sys.getenv("CVR_USERNAME"),
                               password = Sys.getenv("CVR_PASSWORD"),
                               contact = "cvrr", sleep = 1, retries = 3,
                               timeout = 300, size = 2000,
                               url = "http://distribution.virk.dk/cvr-permanent/virksomhed/_search") {
  query <- .register_query(cvr = cvr, postcode = postcode, history = history,
                           form = form, year = year, people = people,
                           size = size)
  for (a in c("username", "password", "contact")) {
    v <- get(a)
    if (!is.character(v) || length(v) != 1 || is.na(v) || !nzchar(v))
      cli::cli_abort(c(
        "{.arg {a}} must be a single non-empty string.",
        "i" = if (a != "contact")
          "Set {.envvar CVR_USERNAME} and {.envvar CVR_PASSWORD} in {.file .Renviron}, or pass them here."
      ))
  }

  userpwd <- paste0(username, ":", password)
  post <- function(u, body)
    .cvr_post(u, body, contact, retries, timeout, userpwd = userpwd)

  t0 <- Sys.time()
  s <- .cvr_scroll(
    url, query, post,
    clear = function(id)
      .cvr_clear_scroll(url, id, contact, timeout, userpwd = userpwd),
    sleep = sleep, keep = .register_records, label = "companies"
  )
  out <- s$hits
  if (length(out))
    names(out) <- vapply(out, function(r) .chr1(r[["cvrNummer"]]), "")

  elapsed <- .format_elapsed(Sys.time() - t0)
  cli::cli_alert_success(
    "Fetched {length(out)} compan{?y/ies} from the CVR register in {s$requests} request{?s} ({elapsed})."
  )
  structure(out, class = "cvr_records", fetched = Sys.Date(),
            filter = .register_filter(cvr, postcode, history, form, year),
            people = people)
}

#' The CVR register as tables
#'
#' Builds the register from company records: one table per kind of
#' information, one row per spell -- a name, an address or a legal form, from
#' the date it took effect to the date it ended. The records can come
#' straight from [cvr_register_fetch()], or from a pull saved earlier, as an
#' `.rds` file or already read.
#'
#' Every table opens with `cvr`, and `valid_from` and `valid_to` close it.
#' `valid_to` is `NA` while the spell is still running.
#'
#' * `names`: `name`.
#' * `lifespans`: the periods the company existed. The register can hold
#'   overlapping or back-to-back periods for one company; they are merged,
#'   so two spells are separated by at least one day without the company.
#'   `spell` numbers them.
#' * `addresses`: `country`, `postcode`, `city` and `municipality`.
#' * `forms`: legal form, `form_code` and `form`.
#' * `industries`: main industry, `industry_code` (DB07) and `industry`.
#' * `statuses`: `status`, e.g. `NORMAL` or `OPHOERT`.
#' * `employment`: annual employment, one row per `year`, with `employees`
#'   and `fte` (full-time equivalents) and the interval codes the register
#'   gives where the exact numbers are confidential.
#' * `roles`: the people and companies attached to the company -- board,
#'   management, founders, auditors, owners -- one row per role and spell,
#'   with the participant's `unit_number` (enhedsnummer, the register's
#'   own key for a person), `participant_type`, latest `participant_name`,
#'   the `body` it sits in and its `role`. Only when the people were
#'   fetched; see [cvr_register_roles()].
#' * `owners`: who owns the company, and how much, one row per owner and
#'   spell in which neither share changed. `owner_register` is the name of
#'   the register the owner is in, as the register writes it:
#'   `EJERREGISTER` for the legal owners. `share` is the ownership share
#'   and `voting_share` the share of the votes, as fractions between 0 and
#'   1. An owner that is itself a company has its CVR number in
#'   `owner_cvr`, which is how a chain of ownership is followed. Only when
#'   the people were fetched; see [cvr_register_owners()].
#'
#' @section Shares and beneficial owners:
#' Shares are reported to the register in bands, not exactly, and the
#' register holds the lower bound of the band: `0.3333` is a share of at
#' least a third and less than a half. The bands are 5, 10, 15, 20, 25,
#' 33.33, 50, 66.67, 90 and 100 percent. A sum of shares across owners is
#' therefore a lower bound too. An owner below 5 percent need not be
#' registered, and only some companies register them.
#'
#' Beneficial owners (*reelle ejere*) have not been public since 1
#' September 2025 (lov nr. 988 af 30. juni 2025); the register gives them
#' only to authorities and to users with a contract for that access. With
#' an ordinary access, expect the legal owners and no beneficial ones, and
#' expect older pulls to differ from newer ones in this.
#'
#' @section Saved pulls:
#' Any list of company records the register has sent can be read: the
#' records from [cvr_register_fetch()], records saved by an earlier version
#' of the package, records fetched whole without `_source` filtering, and
#' hits still in their Elasticsearch envelope. `roles` and `owners` are built
#' when the records hold the people: when they were fetched with
#' `people = TRUE`, or, for records saved without that note, when any record
#' has its `deltagerRelation`.
#'
#' A list of tables saved by an earlier version of the package is taken as
#' it is.
#'
#' The day the records were fetched is kept with the register. Records from
#' [cvr_register_fetch()] carry it; for a file without it, the day the file
#' was last modified is used. Give `fetched` where neither is right.
#'
#' @param x Company records from [cvr_register_fetch()], the path of an
#'   `.rds` file holding saved records, or a list of tables saved earlier.
#' @param fetched The day the records were fetched, if not the one they
#'   carry; see the section above.
#'
#' @return A named list of tibbles of class `cvr_register`. It prints as a
#'   summary, and every table is at hand as `register$names` and so on.
#'   [cvr_register_at()], [cvr_register_years()], [cvr_register_join()],
#'   [cvr_register_filings()], [cvr_register_roles()] and
#'   [cvr_register_owners()] read it.
#'
#' @examples
#' \dontrun{
#' register <- cvr_register_fetch(postcode = 3900:3999) |>
#'   cvr_register()
#' register
#' register$industries
#'
#' # A pull saved earlier
#' register <- cvr_register("data/all_vks_02.rds")
#' }
#'
#' @seealso [cvr_register_fetch()] for the records.
#' @family cvr_register
#' @export
cvr_register <- function(x, fetched = NULL) {
  file <- NULL
  if (is.character(x) && length(x) == 1 && !is.na(x)) {
    if (!file.exists(x))
      cli::cli_abort("There is no file {.file {x}}.")
    file <- x
    x <- readRDS(file)
  }
  if (!is.list(x) || is.data.frame(x))
    cli::cli_abort(
      "{.arg x} must be company records from {.fn cvr_register_fetch}, or the path of an {.file .rds} file holding them.")

  if (is.null(fetched)) {
    fetched <- attr(x, "fetched")
    if (is.null(fetched) && !is.null(file))
      fetched <- as.Date(file.mtime(file))
  }
  fetched <- if (is.null(fetched)) as.Date(NA) else .parse_date(fetched, "fetched")
  filter <- attr(x, "filter")

  if (.is_tables(x)) {
    tables <- lapply(unclass(x), tibble::as_tibble)
  } else {
    people <- attr(x, "people")
    x <- unclass(x)
    # Records straight from a hit still wear the envelope; accept them too.
    if (length(x) && !is.null(x[[1]][["_source"]])) x <- .register_records(x)
    if (is.null(people))
      people <- any(vapply(x, function(r) !is.null(r[["deltagerRelation"]]), NA))
    tables <- .register_tables(
      x, if (isTRUE(people)) .REGISTER_ALL else .REGISTER_DEFAULT)
  }
  .new_register(tables, fetched, filter)
}

#' @export
print.cvr_register <- function(x, ...) {
  n <- length(unique(unlist(lapply(unclass(x), `[[`, "cvr"), use.names = FALSE)))
  fetched <- attr(x, "fetched")
  cat("<cvr_register> ", format(n, big.mark = ","), " compan",
      if (n == 1) "y" else "ies",
      if (length(fetched) && !is.na(fetched))
        paste0(", fetched ", format(fetched)),
      "\n", sep = "")
  f <- .describe_filter(attr(x, "filter"))
  if (length(f)) cat("Selected by ", paste(f, collapse = "; "), "\n", sep = "")
  if (length(x)) {
    rows <- vapply(unclass(x), nrow, 1L)
    cat(sprintf("  %-11s %s rows\n", names(x),
                format(rows, big.mark = ",")), sep = "")
  }
  invisible(x)
}

#' @export
print.cvr_records <- function(x, ...) {
  fetched <- attr(x, "fetched")
  cat("<cvr_records> ", format(length(x), big.mark = ","), " company record",
      if (length(x) != 1) "s",
      if (length(fetched) && !is.na(fetched))
        paste0(", fetched ", format(fetched)),
      if (isTRUE(attr(x, "people"))) ", whole records with the people"
      else if (isFALSE(attr(x, "people"))) ", without the people",
      "\n", sep = "")
  f <- .describe_filter(attr(x, "filter"))
  if (length(f)) cat("Selected by ", paste(f, collapse = "; "), "\n", sep = "")
  cat("Build the tables with cvr_register().\n")
  invisible(x)
}

#' @export
`[.cvr_register` <- function(x, i) {
  .new_register(unclass(x)[i], attr(x, "fetched"), attr(x, "filter"))
}

.new_register <- function(tables, fetched = as.Date(NA), filter = NULL) {
  structure(tables, class = "cvr_register", fetched = fetched, filter = filter)
}

# A list of tables rather than of records: every element a data frame, named
# after a table. Records are named by CVR number, so the two never meet.
.is_tables <- function(x) {
  length(x) > 0 && !is.null(names(x)) && all(names(x) %in% .REGISTER_ALL) &&
    all(vapply(x, is.data.frame, NA))
}

# A register as the reading functions take it: the object from
# cvr_register(), or a plain list of its tables, such as one saved by an
# earlier version.
.check_register <- function(register) {
  if (!is.list(register) || is.data.frame(register) || !length(register) ||
      is.null(names(register)) || !all(names(register) %in% .REGISTER_ALL))
    cli::cli_abort(c(
      "{.arg register} must be a register from {.fn cvr_register}.",
      "i" = "Pass the whole register, not one table from it."
    ))
  invisible(register)
}

# The filters of a fetch, kept with the records so the register can say what
# it holds.
.register_filter <- function(cvr, postcode, history, form, year) {
  f <- list(cvr = if (!is.null(cvr)) unique(as.character(cvr)),
            postcode = if (!is.null(postcode)) .whole_numbers(postcode, "postcode"),
            history = history,
            form = if (!is.null(form)) .whole_numbers(form, "form"),
            year = if (!is.null(year)) .years_arg(year))
  f[!vapply(f, is.null, NA)]
}

.describe_filter <- function(f) {
  if (!length(f)) return(character())
  c(if (length(f$cvr))
      paste(format(length(f$cvr), big.mark = ","),
            if (length(f$cvr) == 1) "CVR number" else "CVR numbers"),
    if (length(f$postcode))
      paste0("postcode ", .ranges(f$postcode),
             if (isFALSE(f$history)) " (latest address)" else " (at any time)"),
    if (length(f$form))
      paste0("legal form ", .ranges(f$form), " (latest)"),
    if (length(f$year))
      paste0("registered in ", .ranges(f$year)))
}

# Whole numbers as runs: 3900:3999 is "3900-3999", c(60, 80) is "60, 80".
.ranges <- function(x) {
  x <- sort(unique(x))
  run <- cumsum(c(TRUE, diff(x) != 1))
  paste(vapply(split(x, run), function(r)
    if (length(r) == 1) as.character(r) else paste0(r[1], "-", r[length(r)]),
    ""), collapse = ", ")
}

# The query body for the register: the filters combined with AND, and the
# fields the tables read unless the whole record is asked for. Pure; no
# network.
.register_query <- function(cvr = NULL, postcode = NULL, history = TRUE,
                            form = NULL, year = NULL, people = FALSE,
                            size = 2000) {
  filters <- list()

  if (!is.null(cvr)) {
    cvr <- as.character(cvr)
    bad <- cvr[is.na(cvr) | !grepl("^\\d{8}$", cvr)]
    if (length(bad) > 0)
      cli::cli_abort(c(
        "All CVR numbers must be exactly 8 digits.",
        "x" = "{cli::qty(length(bad))}Invalid value{?s}: {.val {utils::head(bad, 5)}}.",
        "i" = "{.fn clean_cvr} removes a DK prefix, spaces and dashes."
      ))
    filters <- c(filters, list(list(terms = list(
      "Vrvirksomhed.cvrNummer" = I(as.numeric(unique(cvr)))))))
  }

  if (!is.null(postcode)) {
    postcode <- .whole_numbers(postcode, "postcode")
    if (!isTRUE(history) && !isFALSE(history))
      cli::cli_abort("{.arg history} must be `TRUE` or `FALSE`.")
    filters <- c(filters, list(if (history) {
      # Addresses are a nested field: each is matched as one object, so the
      # postcode is tested address by address.
      list(nested = list(
        path = "Vrvirksomhed.beliggenhedsadresse",
        query = list(terms = list(
          "Vrvirksomhed.beliggenhedsadresse.postnummer" = I(postcode)))
      ))
    } else {
      list(terms = list(
        "Vrvirksomhed.virksomhedMetadata.nyesteBeliggenhedsadresse.postnummer" =
          I(postcode)))
    }))
  }

  if (!is.null(form)) {
    form <- .whole_numbers(form, "form")
    filters <- c(filters, list(list(terms = list(
      "Vrvirksomhed.virksomhedMetadata.nyesteVirksomhedsform.virksomhedsformkode" =
        I(form)))))
  }

  if (!is.null(year))
    filters <- c(filters, list(.year_filter(.years_arg(year))))

  if (!isTRUE(people) && !isFALSE(people))
    cli::cli_abort("{.arg people} must be `TRUE` or `FALSE`.")

  if (!is.numeric(size) || length(size) != 1 || is.na(size) ||
      size < 1 || size > 3000)
    cli::cli_abort("{.arg size} must be a single number between 1 and 3000, the most the service returns at once.")

  # The distribution service runs an old Elasticsearch (1.7, by the unofficial
  # documentation of the service), and the query is written for it: a bool
  # query with `must`, not the `filter` clause that came with 2.0, and no sort
  # on `_doc`, which came with 2.1. Scoring a handful of exact matches costs
  # nothing worth saving.
  q <- list(
    query = if (length(filters)) list(bool = list(must = filters))
            else list(match_all = structure(list(), names = character())),
    size = as.integer(size)
  )
  if (!people) q[["_source"]] <- I(.register_source(.REGISTER_DEFAULT))
  q
}

# The tables named, built from records without their envelope.
.register_tables <- function(x, tables = .REGISTER_DEFAULT) {
  tables <- .register_tables_arg(tables)
  cvr <- vapply(x, function(r) .chr1(r[["cvrNummer"]]), "")
  if (anyNA(cvr) && !is.null(names(x)))
    cvr[is.na(cvr)] <- names(x)[is.na(cvr)]

  out <- lapply(tables, function(t) tibble::as_tibble(.REGISTER_BUILD[[t]](x, cvr)))
  names(out) <- tables
  out
}

# ---- what each table reads -------------------------------------------------

.REGISTER_ALL <- c("names", "lifespans", "addresses", "forms", "industries",
                   "statuses", "employment", "roles", "owners")
# The people around a company are most of its record; they are asked for.
.REGISTER_PEOPLE <- c("roles", "owners")
.REGISTER_DEFAULT <- setdiff(.REGISTER_ALL, .REGISTER_PEOPLE)

.PERIOD <- c("periode.gyldigFra", "periode.gyldigTil")

# The fields each table needs, below Vrvirksomhed.
.REGISTER_FIELDS <- list(
  names      = paste0("navne.", c("navn", .PERIOD)),
  lifespans  = paste0("livsforloeb.", .PERIOD),
  addresses  = paste0("beliggenhedsadresse.",
                      c("landekode", "postnummer", "postdistrikt",
                        "kommune.kommuneKode", .PERIOD)),
  forms      = paste0("virksomhedsform.",
                      c("virksomhedsformkode", "langBeskrivelse", .PERIOD)),
  industries = paste0("hovedbranche.",
                      c("branchekode", "branchetekst", .PERIOD)),
  statuses   = paste0("virksomhedsstatus.", c("status", .PERIOD)),
  employment = paste0("aarsbeskaeftigelse.",
                      c("aar", "antalAnsatte", "antalAarsvaerk",
                        "intervalKodeAntalAnsatte",
                        "intervalKodeAntalAarsvaerk")),
  roles      = paste0("deltagerRelation.",
                      c("deltager.enhedsNummer", "deltager.enhedstype",
                        "deltager.navne",
                        "organisationer.hovedtype",
                        "organisationer.organisationsNavn",
                        "organisationer.medlemsData")),
  owners     = paste0("deltagerRelation.",
                      c("deltager.enhedsNummer", "deltager.enhedstype",
                        "deltager.forretningsnoegle", "deltager.navne",
                        "organisationer.organisationsNavn",
                        "organisationer.medlemsData"))
)

.register_tables_arg <- function(tables) {
  if (identical(tables, "all")) return(.REGISTER_ALL)
  bad <- setdiff(tables, .REGISTER_ALL)
  if (!is.character(tables) || length(tables) == 0 || length(bad))
    cli::cli_abort(c(
      "{.arg tables} must name one or more of {.val {(.REGISTER_ALL)}}, or be {.val all}.",
      "x" = if (length(bad)) "Unknown: {.val {bad}}."
    ))
  unique(tables)
}

.register_source <- function(tables) {
  if (identical(tables, "all")) return(NULL)
  tables <- .register_tables_arg(tables)
  c("Vrvirksomhed.cvrNummer",
    paste0("Vrvirksomhed.", unlist(.REGISTER_FIELDS[tables], use.names = FALSE)))
}

# Hits -> the company record inside each.
.register_records <- function(hits) {
  lapply(hits, function(h) h[["_source"]][["Vrvirksomhed"]])
}


# ---- building the tables ---------------------------------------------------
#
# The records are nested lists, and the slow way to flatten them is the
# obvious one: a one-row data frame per entry, bound together. Building a
# data frame costs far more than reading the few values in it, and a register
# of a hundred thousand companies holds a million entries. Here each table
# collects all its entries in one list first, then reads one column at a
# time across the list with vapply(): a few passes over plain vectors.

# Every entry of `field` across all records, and the CVR each belongs to.
.entries <- function(x, cvr, field) {
  e <- lapply(x, `[[`, field)
  n <- lengths(e)
  list(cvr = rep.int(cvr, n), e = unlist(e, recursive = FALSE, use.names = FALSE))
}

# One value per entry, following `path` into it; NA where it is missing.
.pick <- function(e, path, type = "character") {
  na <- switch(type, character = NA_character_, double = NA_real_,
               integer = NA_integer_)
  conv <- switch(type, character = .as_chr, double = as.double,
                 integer = as.integer)
  f <- switch(length(path),
    function(o) { v <- o[[path]]; if (length(v)) conv(v[[1]]) else na },
    function(o) { v <- o[[path[1]]][[path[2]]]; if (length(v)) conv(v[[1]]) else na },
    function(o) { v <- o[[path[1]]][[path[2]]][[path[3]]]; if (length(v)) conv(v[[1]]) else na }
  )
  vapply(e, f, na, USE.NAMES = FALSE)
}

# The first value as a string, NA when there is none. Called for every field
# of every entry, so a string -- the common case -- returns at once.
.chr1 <- function(v) {
  if (is.character(v)) return(v[1L])
  if (!length(v)) return(NA_character_)
  .as_chr(v[[1]])
}

# JSON numbers arrive as doubles, and as.character(1e7) is "1e+07": a CVR
# number of 10000000 or an enhedsnummer of 4000000000 would come out wrong.
.as_chr <- function(v) {
  if (is.numeric(v) && !is.na(v) && v == trunc(v)) sprintf("%.0f", v)
  else as.character(v)
}

# Register dates are "YYYY-MM-DD", sometimes with a time part. Parsing a date
# string is slow -- 200,000 of them take a second and a half through
# as.IDate() -- but a register repeats its dates, so each distinct one is
# parsed once and the rest found by match(): twenty times faster.
.reg_date <- function(x) {
  x <- substr(x, 1, 10)
  u <- unique(x)
  as.Date(u, "%Y-%m-%d")[match(x, u)]
}

.spells <- function(x, cvr, field, cols) {
  en <- .entries(x, cvr, field)
  d <- c(list(cvr = en$cvr),
         lapply(cols, function(cl) .pick(en$e, cl$path, cl$type)),
         list(valid_from = .reg_date(.pick(en$e, c("periode", "gyldigFra"))),
              valid_to   = .reg_date(.pick(en$e, c("periode", "gyldigTil")))))
  d <- data.table::setDT(d)
  data.table::setorderv(d, c("cvr", "valid_from"), na.last = TRUE)
  d
}

.REGISTER_BUILD <- list(
  names = function(x, cvr) .spells(x, cvr, "navne", list(
    name = list(path = "navn", type = "character"))),

  lifespans = function(x, cvr) .merge_spells(.spells(x, cvr, "livsforloeb", list())),

  addresses = function(x, cvr) .spells(x, cvr, "beliggenhedsadresse", list(
    country      = list(path = "landekode", type = "character"),
    postcode     = list(path = "postnummer", type = "integer"),
    city         = list(path = "postdistrikt", type = "character"),
    municipality = list(path = c("kommune", "kommuneKode"), type = "integer"))),

  forms = function(x, cvr) .spells(x, cvr, "virksomhedsform", list(
    form_code = list(path = "virksomhedsformkode", type = "integer"),
    form      = list(path = "langBeskrivelse", type = "character"))),

  industries = function(x, cvr) .spells(x, cvr, "hovedbranche", list(
    industry_code = list(path = "branchekode", type = "character"),
    industry      = list(path = "branchetekst", type = "character"))),

  statuses = function(x, cvr) .spells(x, cvr, "virksomhedsstatus", list(
    status = list(path = "status", type = "character"))),

  employment = function(x, cvr) {
    en <- .entries(x, cvr, "aarsbeskaeftigelse")
    d <- data.table::data.table(
      cvr = en$cvr,
      year = .pick(en$e, "aar", "integer"),
      employees = .pick(en$e, "antalAnsatte", "double"),
      fte = .pick(en$e, "antalAarsvaerk", "double"),
      employees_interval = .pick(en$e, "intervalKodeAntalAnsatte"),
      fte_interval = .pick(en$e, "intervalKodeAntalAarsvaerk")
    )
    data.table::setorderv(d, c("cvr", "year"))
    d
  },

  roles = function(x, cvr) .roles(x, cvr),

  owners = function(x, cvr) .owners(x, cvr)
)

# Merge spells of one company that overlap or touch. `valid_to` NA is an open
# end and reaches past every date. A spell starts a new run when it begins
# more than a day after everything before it has ended -- the running
# maximum, not the previous row, since one long spell can cover several
# short ones after it.
#
# The rows arrive sorted by cvr and valid_from, so it is all done on whole
# vectors: the running maximum restarts per company by lifting each company's
# values above the last one's, and a run is the rows from one start to the
# next.
.merge_spells <- function(d) {
  open <- 2932896                       # as.numeric(as.Date("9999-12-31"))
  keep <- !is.na(d$valid_from)
  cvr  <- d$cvr[keep]
  from <- as.numeric(d$valid_from[keep])
  end  <- as.numeric(d$valid_to[keep])
  end[is.na(end)] <- open
  n <- length(cvr)
  if (n == 0)
    return(data.table::data.table(cvr = character(), spell = integer(),
                                  valid_from = as.Date(character()),
                                  valid_to = as.Date(character())))

  first <- c(TRUE, cvr[-1] != cvr[-n])
  lift  <- cumsum(first) * 1e7          # more days than any date holds
  reach <- cummax(end + lift) - lift
  start <- first | c(TRUE, from[-1] > reach[-n] + 1)

  s <- which(start)
  e <- c(s[-1] - 1L, n)
  run <- cumsum(start)
  to <- reach[e]
  to[to == open] <- NA
  data.table::data.table(
    cvr = cvr[s],
    spell = run[s] - run[s][which(first[s])][cumsum(first[s])] + 1L,
    valid_from = as.Date(from[s]),
    valid_to = as.Date(to)
  )
}

# deltagerRelation: participant -> organisations (bodies) -> member data ->
# attributes; a role is an attribute of type FUNKTION, and each of its values
# carries the period it held. Four levels, so it is walked rather than picked.
#
# Each row is gathered as one character vector in one list, and the table is
# made once at the end from a single unlist(). Building a small table per
# company and binding them was most of the time: eleven seconds for the
# people of 20,000 companies.
.roles <- function(x, cvr) {
  acc <- vector("list", 1024L)
  k <- 0L
  for (i in seq_along(x)) {
    for (r in x[[i]][["deltagerRelation"]]) {
      who <- NULL
      for (o in r[["organisationer"]]) {
        body <- NULL
        for (m in o[["medlemsData"]]) for (a in m[["attributter"]]) {
          if (!identical(a[["type"]], "FUNKTION")) next
          if (is.null(who)) {
            p <- r[["deltager"]]
            who <- c(cvr[[i]], .chr1(p[["enhedsNummer"]]),
                     .chr1(p[["enhedstype"]]), .latest_name(p[["navne"]]))
          }
          if (is.null(body))
            body <- c(.chr1(o[["hovedtype"]]),
                      .latest_name(o[["organisationsNavn"]]))
          for (v in a[["vaerdier"]]) {
            k <- k + 1L
            if (k > length(acc)) length(acc) <- 2L * length(acc)
            acc[[k]] <- c(who, body, .chr1(v[["vaerdi"]]),
                          .chr1(v[["periode"]][["gyldigFra"]]),
                          .chr1(v[["periode"]][["gyldigTil"]]))
          }
        }
      }
    }
  }
  d <- .rows_table(acc, k, c("cvr", "unit_number", "participant_type",
                             "participant_name", "body", "body_name", "role",
                             "valid_from", "valid_to"))
  d$valid_from <- .reg_date(d$valid_from)
  d$valid_to <- .reg_date(d$valid_to)
  data.table::setorderv(d, c("cvr", "valid_from"), na.last = TRUE)
  d
}

# The first k gathered rows, each a character vector of the same length, as
# a table of character columns.
.rows_table <- function(acc, k, names) {
  m <- matrix(as.character(unlist(acc[seq_len(k)], use.names = FALSE)),
              ncol = length(names), byrow = TRUE)
  d <- data.table::as.data.table(m)
  data.table::setnames(d, names)
  d
}

# The name in force: the one without an end date, else the last one.
.latest_name <- function(navne) {
  if (!length(navne)) return(NA_character_)
  if (length(navne) == 1L) return(.chr1(navne[[1]][["navn"]]))
  open <- vapply(navne, function(n) is.null(n[["periode"]][["gyldigTil"]]), NA)
  .chr1(navne[[if (any(open)) which(open)[length(which(open))] else length(navne)]][["navn"]])
}

.whole_numbers <- function(x, arg) {
  y <- suppressWarnings(as.numeric(x))
  if (!length(y) || anyNA(y) || any(y != round(y)))
    cli::cli_abort("{.arg {arg}} must be whole numbers.")
  unique(as.integer(y))
}

# deltagerRelation again, now for the owners: an organisation whose members
# carry EJERANDEL_PROCENT (the ownership share) or
# EJERANDEL_STEMMERET_PROCENT (the voting share). Each value holds for a
# period of its own, and the two change on different days, so an owner's
# history is cut wherever either changes: one row per spell in which neither
# did.
#
# One pass over the records gathers every value; the cutting is the only part
# done owner by owner, and only for owners whose shares changed. Most owners
# hold one share and one voting share over the same period, and those become
# a row each on whole vectors.
.owners <- function(x, cvr) {
  own <- vector("list", 256L)                   # one row per owner
  val <- vector("list", 1024L)                  # one row per share value
  id <- 0L
  k <- 0L
  for (i in seq_along(x)) {
    for (r in x[[i]][["deltagerRelation"]]) {
      for (o in r[["organisationer"]]) {
        found <- FALSE
        for (m in o[["medlemsData"]]) for (a in m[["attributter"]]) {
          ty <- a[["type"]]
          what <- if (identical(ty, "EJERANDEL_PROCENT")) "share"
                  else if (identical(ty, "EJERANDEL_STEMMERET_PROCENT")) "vote"
                  else next
          if (!found) {
            found <- TRUE
            id <- id + 1L
          }
          for (v in a[["vaerdier"]]) {
            k <- k + 1L
            if (k > length(val)) length(val) <- 2L * length(val)
            val[[k]] <- c(id, what, .chr1(v[["vaerdi"]]),
                          .chr1(v[["periode"]][["gyldigFra"]]),
                          .chr1(v[["periode"]][["gyldigTil"]]))
          }
        }
        if (!found) next
        p <- r[["deltager"]]
        type <- .chr1(p[["enhedstype"]])
        if (id > length(own)) length(own) <- 2L * length(own)
        own[[id]] <- c(cvr[[i]], .chr1(p[["enhedsNummer"]]),
                       .latest_name(p[["navne"]]), type,
                       if (identical(type, "VIRKSOMHED"))
                         .chr1(p[["forretningsnoegle"]]) else NA_character_,
                       .latest_name(o[["organisationsNavn"]]))
      }
    }
  }

  if (!id)
    return(data.table::data.table(
      cvr = character(), unit_number = character(), owner_name = character(),
      owner_type = character(), owner_cvr = character(),
      owner_register = character(), share = numeric(),
      voting_share = numeric(), valid_from = as.Date(character()),
      valid_to = as.Date(character())))

  O <- .rows_table(own, id, c("cvr", "unit_number", "owner_name",
                              "owner_type", "owner_cvr", "owner_register"))
  O$owner <- seq_len(id)
  V <- .rows_table(val, k, c("owner", "what", "value", "from", "to"))

  owner <- as.integer(V$owner)
  is_share <- V$what == "share"
  value <- suppressWarnings(as.numeric(V$value))
  from <- as.numeric(.reg_date(V$from))
  to <- as.numeric(.reg_date(V$to))
  from[is.na(from)] <- -.OPEN
  to[is.na(to)] <- .OPEN

  # The simple owners: at most one value of each kind, and where there are
  # two, over the same period.
  ns <- tabulate(owner[is_share], id)
  nv <- tabulate(owner[!is_share], id)
  si <- match(seq_len(id), owner[is_share]); si <- which(is_share)[si]
  vi <- match(seq_len(id), owner[!is_share]); vi <- which(!is_share)[vi]
  simple <- ns <= 1L & nv <= 1L
  both <- ns == 1L & nv == 1L
  simple[both] <- from[si[both]] == from[vi[both]] & to[si[both]] == to[vi[both]]
  one <- ifelse(is.na(si), vi, si)               # the row giving the period

  s <- which(simple)
  seg <- list(data.table::data.table(
    owner = s, share = value[si[s]], voting_share = value[vi[s]],
    from = from[one[s]], to = to[one[s]]))

  hard <- which(!simple)
  if (length(hard)) {
    rows <- split(seq_along(owner), owner)[as.character(hard)]
    seg <- c(seg, lapply(seq_along(hard), function(k) {
      j <- rows[[k]]
      sh <- is_share[j]
      d <- .cut_shares(value[j][sh], from[j][sh], to[j][sh],
                       value[j][!sh], from[j][!sh], to[j][!sh])
      if (!length(d$from)) return(NULL)
      list(owner = rep.int(hard[k], length(d$from)), share = d$a,
           voting_share = d$b, from = d$from, to = d$to)
    }))
  }
  S <- data.table::rbindlist(seg)
  S$from[S$from <= -.OPEN] <- NA
  S$to[S$to >= .OPEN] <- NA

  o <- match(S$owner, O$owner)
  d <- data.table::data.table(
    cvr = O$cvr[o], unit_number = O$unit_number[o],
    owner_name = O$owner_name[o], owner_type = O$owner_type[o],
    owner_cvr = O$owner_cvr[o], owner_register = O$owner_register[o],
    share = S$share, voting_share = S$voting_share,
    valid_from = as.Date(S$from), valid_to = as.Date(S$to))
  data.table::setorderv(d, c("cvr", "owner_register", "unit_number",
                             "valid_from"), na.last = TRUE)
  d
}

# Days beyond any date: an open end, or a missing start.
.OPEN <- 1e7

# Two series of values in force over periods -> one series of spells in
# which neither changed. The cuts are every start and every day after an
# end; between two cuts, each series has one value (the one that began last,
# where two overlap) or none. Spells with neither are dropped, and
# neighbours with the same pair of values are joined again.
.cut_shares <- function(a, a_from, a_to, b, b_from, b_to) {
  cuts <- sort(unique(c(a_from, b_from, a_to + 1, b_to + 1)))
  cuts <- cuts[cuts < .OPEN]
  at <- function(v, f, t, day) {
    ok <- which(f <= day & t >= day)
    if (length(ok)) v[ok[which.max(f[ok])]] else NA_real_
  }
  va <- vapply(cuts, function(d) at(a, a_from, a_to, d), 0)
  vb <- vapply(cuts, function(d) at(b, b_from, b_to, d), 0)
  end <- c(cuts[-1] - 1, .OPEN)
  keep <- !(is.na(va) & is.na(vb))
  va <- va[keep]; vb <- vb[keep]; start <- cuts[keep]; end <- end[keep]
  n <- length(start)
  if (n > 1) {
    eq <- function(u) {
      e <- u[-1] == u[-n]
      both_na <- is.na(u[-1]) & is.na(u[-n])
      e[is.na(e)] <- both_na[is.na(e)]
      e
    }
    same <- eq(va) & eq(vb) & start[-1] == end[-n] + 1
    run <- cumsum(c(TRUE, !same))
    first <- !duplicated(run)
    last <- !duplicated(run, fromLast = TRUE)
    va <- va[first]; vb <- vb[first]
    start <- start[first]; end <- end[last]
  }
  list(a = va, b = vb, from = start, to = end)
}

# The query part for "registered on at least one day of one of `years`": a
# life span that began by the end of the year and had not ended before it
# began. Consecutive years become one range. An open life span has no end
# date at all, and the service has no `missing` query, so an open end is a
# must_not on `exists`.
.year_filter <- function(years) {
  p <- "Vrvirksomhed.livsforloeb.periode."
  run <- cumsum(c(TRUE, diff(years) != 1L))
  one <- lapply(split(years, run), function(y) {
    from <- sprintf("%d-01-01", min(y))
    to <- sprintf("%d-12-31", max(y))
    list(nested = list(
      path = "Vrvirksomhed.livsforloeb",
      query = list(bool = list(
        must = list(list(range = stats::setNames(list(list(lte = to)),
                                                 paste0(p, "gyldigFra")))),
        should = list(
          list(range = stats::setNames(list(list(gte = from)),
                                       paste0(p, "gyldigTil"))),
          list(bool = list(must_not = list(list(
            exists = list(field = paste0(p, "gyldigTil"))))))),
        minimum_should_match = 1L))
    ))
  })
  if (length(one) == 1L) return(one[[1]])
  list(bool = list(should = unname(one), minimum_should_match = 1L))
}
