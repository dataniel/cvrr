#' Build a query for companies in the CVR register
#'
#' Constructs the query body used by [cvr_register_search()] to fetch
#' company records from the CVR register (`cvr-permanent`) in
#' Erhvervsstyrelsens distribution service. Where [cvr_query()] finds the
#' annual reports a company has published, this finds the company itself:
#' its names, addresses, legal form, industry, status and people over time.
#'
#' The function is pure: it builds a nested list and makes no network call.
#'
#' A company record in the register is large. Most of it is the people
#' attached to the company and their own names and addresses over time, and
#' a query that asks for the whole record moves tens of times more data than
#' the tables in [cvr_register_tables()] use. The query therefore names the
#' fields it needs (Elasticsearch `_source` filtering), chosen by `tables`,
#' and the server sends nothing else.
#'
#' @param cvr Optional vector of CVR numbers (8 digits each). Use
#'   [clean_cvr()] first for numbers with a `DK` prefix, spaces or dashes.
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
#' @param tables The tables the records are fetched for; see
#'   [cvr_register_tables()]. Decides which fields the server sends. `"all"`
#'   fetches the whole record.
#' @param size Records per scroll request, at most 3000.
#'
#' @return A nested list ready to be serialised as the JSON request body.
#'   The filters given are combined with AND; with none, the query matches
#'   the whole register.
#'
#' @examples
#' # Every company that has had a Greenlandic address, for the default tables
#' q <- cvr_register_query(postcode = 3900:3999)
#' str(q, max.level = 2)
#'
#' # Named companies, with the people attached to them
#' cvr_register_query(c("12345678", "87654321"), tables = "roles")
#'
#' # Every Greenlandic company registered at some point in 2025
#' cvr_register_query(postcode = 3900:3999, year = 2025)
#'
#' @seealso [cvr_register_search()], [cvr_register_tables()]
#' @family cvr_register
#' @export
cvr_register_query <- function(cvr = NULL, postcode = NULL, history = TRUE,
                               form = NULL, year = NULL,
                               tables = .REGISTER_DEFAULT, size = 2000) {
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
  src <- .register_source(tables)
  if (!is.null(src)) q[["_source"]] <- I(src)
  q
}

#' Fetch company records from the CVR register
#'
#' Sends a query from [cvr_register_query()] to the CVR register in
#' Erhvervsstyrelsens distribution service and returns every matching
#' company record. The register, unlike the published reports, requires a
#' username and password, which Erhvervsstyrelsen issues on request.
#'
#' Every matching record is fetched, in batches through the Elasticsearch
#' scroll API, whatever their number. Each batch is reduced to the company
#' records as it arrives, so the response envelopes are never held in
#' memory together.
#'
#' Credentials are best kept out of scripts: put `CVR_USERNAME` and
#' `CVR_PASSWORD` in `.Renviron` (`usethis::edit_r_environ()`), and the
#' defaults pick them up.
#'
#' @param query A query list, typically from [cvr_register_query()].
#' @param username,password Credentials for the register.
#' @param contact Sent as the `User-Agent` header.
#' @param sleep Seconds to wait between scroll requests.
#' @param retries,timeout As in [cvr_search()].
#' @param url The register's search endpoint.
#'
#' @return A list with one element per company, named by CVR number. Each
#'   element is the company record (`Vrvirksomhed`) as the register holds
#'   it, cut to the fields the query asked for. Saved with [saveRDS()] it
#'   can be read again and passed to [cvr_register_tables()] without a new
#'   pull.
#'
#' @examples
#' \dontrun{
#' greenland <- cvr_register_query(postcode = 3900:3999) |>
#'   cvr_register_search()
#'
#' register <- cvr_register_tables(greenland)
#' }
#'
#' @seealso [cvr_register_query()], [cvr_register_tables()]
#' @family cvr_register
#' @export
cvr_register_search <- function(query,
                                username = Sys.getenv("CVR_USERNAME"),
                                password = Sys.getenv("CVR_PASSWORD"),
                                contact = "cvrr", sleep = 1, retries = 3,
                                timeout = 300,
                                url = "http://distribution.virk.dk/cvr-permanent/virksomhed/_search") {
  for (a in c("username", "password", "contact")) {
    v <- get(a)
    if (!is.character(v) || length(v) != 1 || is.na(v) || !nzchar(v))
      cli::cli_abort(c(
        "{.arg {a}} must be a single non-empty string.",
        "i" = if (a != "contact")
          "Set {.envvar CVR_USERNAME} and {.envvar CVR_PASSWORD} in {.file .Renviron}, or pass them here."
      ))
  }
  if (!is.list(query) || is.null(query$query))
    cli::cli_abort("{.arg query} must be a query list, e.g. from {.fn cvr_register_query}.")
  if (is.null(query$size)) query$size <- 2000L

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
  out
}

#' Tables from CVR register records
#'
#' Turns company records from [cvr_register_search()] into tables, one row
#' per spell: a name, an address or a legal form, from the date it took
#' effect to the date it ended. Each table opens with `cvr`, and
#' `valid_from` and `valid_to` close it. `valid_to` is `NA` while the spell
#' is still running.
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
#'   the `body` it sits in and its `role`. Not fetched by default: it is by
#'   far the largest part of a record.
#' * `owners`: who owns the company, and how much, one row per owner and
#'   spell in which neither share changed. `owner_register` is the name of
#'   the register the owner is in, as the register writes it:
#'   `EJERREGISTER` for the legal owners. `share` is the ownership share
#'   and `voting_share` the share of the votes, as fractions between 0 and
#'   1. An owner that is itself a company has its CVR number in
#'   `owner_cvr`, which is how a chain of ownership is followed. Not
#'   fetched by default, for the same reason as `roles`.
#'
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
#' The records can be ones saved from an earlier pull, including records
#' fetched in full without `_source` filtering.
#'
#' @param x A list of company records from [cvr_register_search()].
#' @param tables Which tables to build. Defaults to every table but
#'   `roles` and `owners`.
#'
#' @return A named list of tibbles.
#'
#' @examples
#' \dontrun{
#' register <- cvr_register_query(postcode = 3900:3999) |>
#'   cvr_register_search() |>
#'   cvr_register_tables()
#'
#' register$industries
#' }
#'
#' @seealso [cvr_register_query()], [cvr_register_search()]
#' @family cvr_register
#' @export
cvr_register_tables <- function(x, tables = .REGISTER_DEFAULT) {
  if (!is.list(x))
    cli::cli_abort("{.arg x} must be a list of company records from {.fn cvr_register_search}.")
  tables <- .register_tables_arg(tables)

  # Records straight from a hit still wear the envelope; accept them too.
  if (length(x) && !is.null(x[[1]][["_source"]])) x <- .register_records(x)

  cvr <- vapply(x, function(r) .chr1(r[["cvrNummer"]]), "")
  if (anyNA(cvr) && !is.null(names(x)))
    cvr[is.na(cvr)] <- names(x)[is.na(cvr)]

  out <- lapply(tables, function(t) {
    d <- .REGISTER_BUILD[[t]](x, cvr)
    tibble::as_tibble(d)
  })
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

#' The register as it stood on a date
#'
#' Reads the tables from [cvr_register_tables()] at given dates: the name,
#' address, legal form, industry and status in force, whether the company
#' existed, and its employment that year. It is how the register meets the
#' accounts -- a panel from [xbrl_panel()] has a `cvr` and a `period_end` on
#' every row, and the register is read as it stood on that day.
#'
#' A spell is in force on a date when it began on or before it and has not
#' ended before it. Where the register holds two spells of the same kind
#' that both cover the date, the one that began last wins. Employment is
#' matched by calendar year: the year of the date.
#'
#' Roles and owners are not read: a company has many people at once, and
#' they belong in tables of their own, not in a column.
#'
#' @param register A list of tables from [cvr_register_tables()]. Only the
#'   tables in it are read, so a register built with `tables = "industries"`
#'   adds only the industry.
#' @param at Either a single date, for a snapshot of every company in the
#'   register, or a data frame with a `cvr` column and a date column, such as
#'   a panel.
#' @param date The name of the date column in `at`, when `at` is a data
#'   frame.
#'
#' @return With a data frame, `at` with the register's columns added, row for
#'   row and in the same order. A column whose name `at` already uses -- a
#'   panel has its own `name` and `form` -- is added with a `register_`
#'   prefix. With a single date, a tibble with one row per company: `cvr`,
#'   `date`, and the same columns. Where no spell covers a date, the columns
#'   are `NA`; `alive` is `FALSE`.
#'
#' @examples
#' \dontrun{
#' register <- cvr_register_query(postcode = 3900:3999) |>
#'   cvr_register_search() |>
#'   cvr_register_tables()
#'
#' # Every company as it stood at the end of 2023
#' cvr_register_at(register, "2023-12-31")
#'
#' # The register on the day each accounting year ended
#' p <- xbrl_panel(read_xbrl("materiale/xbrl"))
#' p <- cvr_register_at(register, p)
#' table(p$industry_code, p$alive)
#' }
#'
#' @seealso [cvr_register_tables()], [xbrl_panel()]
#' @family cvr_register
#' @export
cvr_register_at <- function(register, at, date = "period_end") {
  if (!is.list(register) || is.data.frame(register) ||
      !length(register) || !all(names(register) %in% .REGISTER_ALL))
    cli::cli_abort(c(
      "{.arg register} must be a list of tables from {.fn cvr_register_tables}.",
      "i" = "Pass the whole list, not one table from it."
    ))

  snapshot <- !is.data.frame(at)
  if (snapshot) {
    if (length(at) != 1)
      cli::cli_abort(c(
        "{.arg at} must be a single date or a data frame.",
        "i" = "For one date per company, pass a data frame with {.field cvr} and a date column."
      ))
    d <- .parse_date(at, "at")
    cvr <- sort(unique(unlist(lapply(register, `[[`, "cvr"), use.names = FALSE)))
    when <- rep(d, length(cvr))
  } else {
    if (!is.character(date) || length(date) != 1)
      cli::cli_abort("{.arg date} must be a single column name.")
    missing_cols <- setdiff(c("cvr", date), names(at))
    if (length(missing_cols))
      cli::cli_abort(c(
        "{.arg at} has no {cli::qty(length(missing_cols))}column{?s} {.field {missing_cols}}.",
        "i" = if (date %in% missing_cols)
          "Name the date column with {.arg date}."
      ))
    cvr <- clean_cvr(at$cvr)
    when <- tryCatch(as.Date(at[[date]]), error = function(e)
      cli::cli_abort("Column {.field {date}} of {.arg at} must hold dates."))
  }
  cols <- .register_state(register, cvr, as.numeric(when))

  if (snapshot)
    return(tibble::as_tibble(c(list(cvr = cvr, date = when), cols)))
  .add_columns(at, cols)
}

# The register's columns for each (cvr, day): the spell in force from each
# table, `alive` from the life spans, employment by the day's year.
.register_state <- function(register, cvr, day) {
  cols <- list()
  for (t in intersect(names(register), setdiff(.REGISTER_ALL, .REGISTER_PEOPLE))) {
    tab <- register[[t]]
    if (t == "employment") {
      i <- .match_year(tab, cvr, day)
      for (v in c("employees", "fte", "employees_interval", "fte_interval"))
        cols[[v]] <- tab[[v]][i]
      next
    }
    i <- .spell_at(tab, cvr, day)
    if (t == "lifespans") {
      cols$alive <- !is.na(i)
      cols$alive[is.na(day)] <- NA
      next
    }
    for (v in setdiff(names(tab), c("cvr", "valid_from", "valid_to")))
      cols[[v]] <- tab[[v]][i]
  }
  cols
}

# Add columns to a data frame of the user's, row for row. A name it already
# uses gets a register_ prefix rather than replacing its column.
.add_columns <- function(at, cols) {
  for (v in names(cols)) {
    nm <- if (v %in% names(at)) paste0("register_", v) else v
    at[[nm]] <- cols[[v]]
  }
  at
}

# For each (cvr, day), the row of `tab` whose spell covers the day; NA where
# none does. An interval join: every spell is an interval, every query a
# point, and foverlaps() finds them all in one sorted pass. Keyed by start,
# the last match is the spell that began last.
.spell_at <- function(tab, cvr, day) {
  out <- rep(NA_integer_, length(cvr))
  s <- as.numeric(tab$valid_from)
  e <- as.numeric(tab$valid_to)
  s[is.na(s)] <- -1e7                   # no start: in force from the start
  e[is.na(e)] <- 1e7                    # no end: still in force
  keep <- which(s <= e)                 # an end before its start is no spell
  q <- which(!is.na(cvr) & !is.na(day))
  if (!length(keep) || !length(q)) return(out)

  y <- data.table::data.table(cvr = as.character(tab$cvr[keep]),
                              s = s[keep], e = e[keep], row = keep)
  data.table::setkeyv(y, c("cvr", "s", "e"))
  x <- data.table::data.table(cvr = cvr[q], s = day[q], e = day[q])
  hit <- data.table::foverlaps(x, y, by.x = c("cvr", "s", "e"),
                               type = "within", mult = "last",
                               which = TRUE, nomatch = NA)
  out[q] <- y$row[hit]
  out
}

# For each (cvr, day), the employment row of that calendar year. The key is a
# number, cvr * 10000 + year: building 200,000 year strings with format() and
# paste() took three seconds, the arithmetic takes none.
.match_year <- function(tab, cvr, day) {
  year <- as.POSIXlt(as.Date(day))$year + 1900
  key <- suppressWarnings(as.numeric(tab$cvr)) * 1e4 + tab$year
  # a year reported twice: the later row
  last <- length(key) + 1L - match(key, rev(key))
  i <- last[match(suppressWarnings(as.numeric(cvr)) * 1e4 + year, key,
                  incomparables = NA)]
  i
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

#' Companies registered in a year
#'
#' The register for a year: every company that was registered at some
#' point in it, or the ones registered on its first or its last day, one row
#' per company and year. Each row says when in the year the company existed,
#' whether it was there all year, whether it was founded or ceased in it, and
#' how the register stood for it.
#'
#' @section The year:
#' A year is 1 January to 31 December. That is the window [cvr_query()]
#' uses for the annual reports of a year -- the accounting periods that end
#' in it -- and the year every function after it reads from `period_end`.
#' So `year = 2025` here and the reports of 2025 belong to the same year.
#'
#' @section Which companies:
#' `at` decides who is counted and on which day the register is read:
#'
#' * `"during"` (default): every company registered on at least one day of
#'   the year -- the population for business demography, where a company
#'   founded in May and one closed in March both count. The register is
#'   read on the last day of the year the company existed.
#' * `"start"`: the companies registered on 1 January (*primo*), read on
#'   that day.
#' * `"end"`: the companies registered on 31 December (*ultimo*), read on
#'   that day.
#'
#' @section Beside the accounts:
#' For a statistic built on the annual reports, the population is the
#' companies that filed, not the register. Pass the filings instead of
#' years -- a panel from [xbrl_panel()], or the hits from [cvr_hits()] -- and
#' each row is measured over its own accounting period, which need not be a
#' calendar year: one from 1 July 2024 to 30 June 2025 is a report of 2025,
#' and "all year" means all of that period. `at` then decides the day the
#' register is read: the last day of the period the company existed, the
#' period's first, or its last. No row is dropped; `registered` says
#' whether the company was registered on the days `at` asks for.
#'
#' A company is registered while one of its life spans runs (the
#' `lifespans` table of [cvr_register_tables()]). The register is read as in
#' [cvr_register_at()].
#'
#' @param register A list of tables from [cvr_register_tables()], with
#'   `lifespans` among them.
#' @param year Either years, such as `2025` or `2015:2024`, or a data frame
#'   of filings with a CVR number and an accounting period on each row.
#' @param at Which companies, and the day the register is read: `"during"`,
#'   `"start"` or `"end"` of the year. See the sections above.
#' @param cvr,start,end The columns of `year` holding the CVR number and
#'   the period, when it is a data frame. By default the first of `cvr` and
#'   `cvrnummer`, of `period_start` and `startdato`, and of `period_end`
#'   and `slutdato` that it has -- the names in a panel and in the hits.
#'
#' @return With years, a tibble with one row per company and year: `cvr`,
#'   `year`, then
#'   * `first_day`, `last_day`: the first and the last day of the year the
#'     company was registered,
#'   * `days`: the number of days it was registered,
#'   * `active_all_year`: registered every day of the year,
#'   * `new`: founded in the year -- its first life span began in it,
#'   * `ceased`: registered in the year, and not on its last day,
#'
#'   and the register's columns, as in [cvr_register_at()]. With a data
#'   frame, the data frame with `registered` and the same columns added, row
#'   for row, each measured over the row's own period. A row whose company
#'   was not registered on the days `at` asks for has `registered` `FALSE`
#'   and the register's columns `NA`; `days` 0 says it was not registered in
#'   the period at all.
#'
#' @examples
#' \dontrun{
#' register <- cvr_register_query(postcode = 3900:3999, year = 2025) |>
#'   cvr_register_search() |>
#'   cvr_register_tables()
#'
#' y <- cvr_register_years(register, year = 2025)
#' table(new = y$new, ceased = y$ceased)
#'
#' # The register at the start and at the end of the year
#' nrow(cvr_register_years(register, 2025, at = "start"))
#' nrow(cvr_register_years(register, 2025, at = "end"))
#'
#' # The companies that filed for 2025, over their own accounting years
#' hits <- cvr_query(greenland_cvrs, "2025-01-01", "2025-12-31") |>
#'   cvr_search(contact = "you@example.com") |>
#'   cvr_hits()
#' f <- cvr_register_years(register, hits[!duplicated(hits[c("cvrnummer", "slutdato")]), ])
#' table(f$registered, f$industry_code)
#' }
#'
#' @seealso [cvr_register_at()] for one date, and the `year` of
#'   [cvr_register_query()] to fetch only the companies of a year.
#' @family cvr_register
#' @export
cvr_register_years <- function(register, year, at = c("during", "start", "end"),
                               cvr = NULL, start = NULL, end = NULL) {
  if (!is.list(register) || is.data.frame(register) ||
      !all(names(register) %in% .REGISTER_ALL))
    cli::cli_abort("{.arg register} must be a list of tables from {.fn cvr_register_tables}.")
  if (!"lifespans" %in% names(register))
    cli::cli_abort(c(
      "{.arg register} has no {.field lifespans} table.",
      "i" = "Whether a company was registered is read from its life spans; build the tables with {.arg tables} including {.val lifespans}."
    ))
  at <- match.arg(at)
  L <- register$lifespans
  state <- register[setdiff(names(register), "lifespans")]

  if (is.data.frame(year)) {
    cvr   <- .pick_col(year, cvr, c("cvr", "cvrnummer"), "cvr")
    start <- .pick_col(year, start, c("period_start", "startdato"), "start")
    end   <- .pick_col(year, end, c("period_end", "slutdato"), "end")
    id <- clean_cvr(year[[cvr]])
    S <- as.numeric(.as_day(year[[start]], start))
    E <- as.numeric(.as_day(year[[end]], end))
    a <- .activity(L, id, S, E)
    registered <- switch(at,
      during = a$days > 0,
      start  = a$days > 0 & as.numeric(a$first_day) == S,
      end    = a$days > 0 & as.numeric(a$last_day) == E)
    day <- switch(at,
      during = as.numeric(a$last_day),
      start = S, end = E)
    # The register describes the company on a day it was registered; a name
    # or an address that outlived the company is not read.
    day[!registered %in% TRUE] <- NA
    cols <- c(list(registered = registered), a, .register_state(state, id, day))
    return(.add_columns(year, cols))
  }

  years <- .years_arg(year)
  ids <- sort(unique(as.character(L$cvr)))
  jan <- as.numeric(as.Date(sprintf("%d-01-01", years)))
  dec <- as.numeric(as.Date(sprintf("%d-12-31", years)))
  n <- length(ids)
  id <- rep(ids, each = length(years))
  y <- rep(years, n)
  S <- rep(jan, n)
  E <- rep(dec, n)
  a <- .activity(L, id, S, E)

  k <- switch(at,
    during = which(a$days > 0),
    start  = which(a$days > 0 & as.numeric(a$first_day) == S),
    end    = which(a$days > 0 & as.numeric(a$last_day) == E))
  a <- lapply(a, `[`, k)
  day <- switch(at,
    during = as.numeric(a$last_day),
    start = S[k], end = E[k])
  tibble::as_tibble(c(list(cvr = id[k], year = y[k]), a,
                      .register_state(state, id[k], day)))
}

# The column of `d` to use: the one named, or the first of `candidates` it
# has. `of` is the argument `d` was passed as, for the messages.
.pick_col <- function(d, given, candidates, arg, of = "year") {
  if (!is.null(given)) {
    if (!is.character(given) || length(given) != 1 || !given %in% names(d))
      cli::cli_abort("{.arg {arg}} must name a column of {.arg {of}}.")
    return(given)
  }
  hit <- intersect(candidates, names(d))
  if (!length(hit))
    cli::cli_abort(c(
      "{.arg {of}} has none of the columns {.field {candidates}}.",
      "i" = "Name the column with {.arg {arg}}."
    ))
  hit[[1]]
}

# Dates from a column: Date, or text that starts "YYYY-MM-DD", as the hits'
# dates do ("2024-12-31T00:00:00.000Z").
.as_day <- function(x, col) {
  if (inherits(x, "Date")) return(x)
  d <- .reg_date(as.character(x))
  if (all(is.na(d)) && any(!is.na(x)))
    cli::cli_abort("Column {.field {col}} must hold dates.")
  d
}

# For each (cvr, period), how the company's life spans fall in it: one
# interval join of the periods against the spans, then one pass over the
# overlaps sorted by period. A period no span reaches has `days` 0; a row
# without a valid period is NA throughout.
.activity <- function(L, cvr, S, E) {
  n <- length(cvr)
  first <- last <- rep(NA_real_, n)
  days <- rep(NA_integer_, n)
  new <- rep(NA, n)
  ok <- which(!is.na(cvr) & !is.na(S) & !is.na(E) & S <= E)
  days[ok] <- 0L
  new[ok] <- FALSE

  from <- as.numeric(L$valid_from)
  to <- as.numeric(L$valid_to)
  to[is.na(to)] <- .OPEN
  keep <- which(!is.na(from) & from <= to)
  if (length(ok) && length(keep)) {
    y <- data.table::data.table(cvr = as.character(L$cvr[keep]),
                                s = from[keep], e = to[keep], row = keep)
    data.table::setkeyv(y, c("cvr", "s", "e"))
    x <- data.table::data.table(cvr = cvr[ok], s = S[ok], e = E[ok], id = ok)
    m <- data.table::foverlaps(x, y, by.x = c("cvr", "s", "e"), type = "any",
                               which = TRUE, nomatch = NULL)
    if (nrow(m)) {
      xi <- x$id[m$xid]
      yi <- y$row[m$yid]
      lo <- pmax(from[yi], S[xi])
      hi <- pmin(to[yi], E[xi])
      o <- order(xi, lo)
      xi <- xi[o]; yi <- yi[o]; lo <- lo[o]; hi <- hi[o]
      g <- c(TRUE, xi[-1] != xi[-length(xi)])
      u <- xi[g]
      first[u] <- lo[g]
      days[u] <- as.integer(rowsum(hi - lo + 1, xi, reorder = FALSE)[, 1])
      # Founded in the period: the company's first life span began in it.
      born <- L$spell[yi] == 1L & from[yi] >= S[xi]
      new[u] <- rowsum(as.integer(born), xi, reorder = FALSE)[, 1] > 0
      o <- order(xi, hi)
      endrow <- c(g[-1], TRUE)              # g is the same after either sort
      last[xi[o][endrow]] <- hi[o][endrow]
    }
  }
  list(
    first_day = as.Date(first),
    last_day = as.Date(last),
    days = days,
    active_all_year = days == E - S + 1,
    new = new,
    ceased = days > 0 & last < E
  )
}

# Years as whole numbers, sorted, each once.
.years_arg <- function(year) {
  y <- suppressWarnings(as.numeric(year))
  if (!length(y) || anyNA(y) || any(y != round(y)) || any(y < 1000 | y > 9999))
    cli::cli_abort("{.arg year} must be years, such as {.code 2025} or {.code 2015:2024}.")
  sort(unique(as.integer(y)))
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
