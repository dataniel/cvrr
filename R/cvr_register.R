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
#' @param tables The tables the records are fetched for; see
#'   [cvr_register_tables()]. Decides which fields the server sends. `"all"`
#'   fetches the whole record.
#' @param size Records per scroll request.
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
#' @seealso [cvr_register_search()], [cvr_register_tables()]
#' @family cvr_register
#' @export
cvr_register_query <- function(cvr = NULL, postcode = NULL, history = TRUE,
                               form = NULL, tables = .REGISTER_DEFAULT,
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

  if (!is.numeric(size) || length(size) != 1 || is.na(size) ||
      size < 1 || size > 10000)
    cli::cli_abort("{.arg size} must be a single number between 1 and 10000.")

  q <- list(
    query = if (length(filters)) list(bool = list(filter = filters))
            else list(match_all = structure(list(), names = character())),
    size = as.integer(size),
    # Scroll order does not matter, and _doc is the order Elasticsearch can
    # serve without sorting anything.
    sort = I("_doc")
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
#'
#' The records can be ones saved from an earlier pull, including records
#' fetched in full without `_source` filtering.
#'
#' @param x A list of company records from [cvr_register_search()].
#' @param tables Which tables to build. Defaults to every table but
#'   `roles`.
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
                   "statuses", "employment", "roles")
.REGISTER_DEFAULT <- setdiff(.REGISTER_ALL, "roles")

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

.chr1 <- function(v) if (length(v)) .as_chr(v[[1]]) else NA_character_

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

  roles = function(x, cvr) .roles(x, cvr)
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
.roles <- function(x, cvr) {
  rows <- vector("list", length(x))
  for (i in seq_along(x)) {
    rel <- x[[i]][["deltagerRelation"]]
    if (!length(rel)) next
    out <- vector("list", length(rel))
    for (j in seq_along(rel)) {
      p <- rel[[j]][["deltager"]]
      pid <- .chr1(p[["enhedsNummer"]])
      ptype <- .chr1(p[["enhedstype"]])
      pname <- .latest_name(p[["navne"]])
      orgs <- rel[[j]][["organisationer"]]
      acc <- list()
      for (o in orgs) {
        body <- .chr1(o[["hovedtype"]])
        body_name <- .latest_name(o[["organisationsNavn"]])
        for (m in o[["medlemsData"]]) for (a in m[["attributter"]]) {
          if (!identical(.chr1(a[["type"]]), "FUNKTION")) next
          for (v in a[["vaerdier"]]) {
            acc[[length(acc) + 1L]] <- list(
              .chr1(v[["vaerdi"]]),
              .chr1(v[["periode"]][["gyldigFra"]]),
              .chr1(v[["periode"]][["gyldigTil"]]),
              body, body_name)
          }
        }
      }
      if (!length(acc)) next
      k <- length(acc)
      out[[j]] <- list(
        cvr = rep.int(cvr[[i]], k), unit_number = rep.int(pid, k),
        participant_type = rep.int(ptype, k),
        participant_name = rep.int(pname, k),
        body = vapply(acc, `[[`, "", 4L),
        body_name = vapply(acc, `[[`, "", 5L),
        role = vapply(acc, `[[`, "", 1L),
        valid_from = vapply(acc, `[[`, "", 2L),
        valid_to = vapply(acc, `[[`, "", 3L))
    }
    rows[[i]] <- data.table::rbindlist(out)
  }
  d <- data.table::rbindlist(rows)
  if (!nrow(d))
    d <- data.table::data.table(
      cvr = character(), unit_number = character(),
      participant_type = character(), participant_name = character(),
      body = character(), body_name = character(), role = character(),
      valid_from = character(), valid_to = character())
  d$valid_from <- .reg_date(d$valid_from)
  d$valid_to <- .reg_date(d$valid_to)
  data.table::setorderv(d, c("cvr", "valid_from"), na.last = TRUE)
  d
}

# The name in force: the one without an end date, else the last one.
.latest_name <- function(navne) {
  if (!length(navne)) return(NA_character_)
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
#' Roles are not read: a company has many people at once, and they belong in
#' a table of their own, not in a column.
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
  day <- as.numeric(when)

  cols <- list()
  for (t in intersect(names(register), setdiff(.REGISTER_ALL, "roles"))) {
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

  if (snapshot)
    return(tibble::as_tibble(c(list(cvr = cvr, date = when), cols)))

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
