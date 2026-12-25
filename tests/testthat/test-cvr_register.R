# Offline: the register needs credentials and must never be called from tests.
# The scroll loop is tested through a fake `post`, the tables on records built
# here in the shape cvr-permanent returns.

per <- function(from, to = NULL) list(gyldigFra = from, gyldigTil = to)

rec <- function(cvr, ...) c(list(cvrNummer = cvr), list(...))

# ---- the query --------------------------------------------------------------

test_that(".register_query() combines the filters it is given", {
  q <- .register_query(cvr = "12345678", postcode = 3900:3901, form = 80)
  f <- q$query$bool$must
  expect_length(f, 3)
  expect_equal(f[[1]]$terms[["Vrvirksomhed.cvrNummer"]], I(12345678))
  expect_equal(f[[2]]$nested$path, "Vrvirksomhed.beliggenhedsadresse")
  expect_equal(
    f[[2]]$nested$query$terms[["Vrvirksomhed.beliggenhedsadresse.postnummer"]],
    I(3900:3901))
  expect_named(f[[3]]$terms,
    "Vrvirksomhed.virksomhedMetadata.nyesteVirksomhedsform.virksomhedsformkode")
})

test_that(".register_query(history = FALSE) matches the latest address only", {
  q <- .register_query(postcode = 3900, history = FALSE)
  expect_named(q$query$bool$must[[1]]$terms,
    "Vrvirksomhed.virksomhedMetadata.nyesteBeliggenhedsadresse.postnummer")
})

test_that(".register_query() asks only for the fields the tables use", {
  src <- unclass(.register_query(cvr = "12345678")[["_source"]])
  expect_true(all(c("Vrvirksomhed.cvrNummer", "Vrvirksomhed.navne.navn",
                    "Vrvirksomhed.livsforloeb.periode.gyldigFra",
                    "Vrvirksomhed.aarsbeskaeftigelse.aar") %in% src))
  expect_false(any(grepl("deltagerRelation", src)))
  # the people: the whole record
  expect_null(.register_query(cvr = "12345678", people = TRUE)[["_source"]])
})

test_that(".register_query() serialises to the JSON Elasticsearch expects", {
  json <- .cvr_json(.register_query(postcode = 3900))
  expect_match(json, 'postnummer":[3900]', fixed = TRUE)
  expect_match(.cvr_json(.register_query()), '"match_all":{}', fixed = TRUE)
})

test_that(".register_query() validates its input", {
  expect_error(.register_query(cvr = "1234567"), "8 digits")
  expect_error(.register_query(cvr = NA), "8 digits")
  expect_error(.register_query(postcode = "Nuuk"), "whole numbers")
  expect_error(.register_query(postcode = 3900, history = NA), "history")
  expect_error(.register_query(people = "yes"), "people")
  expect_error(.register_query(size = 5000), "size")
})

# ---- the scroll loop --------------------------------------------------------

fake_server <- function(pages, total = sum(lengths(pages)), id = "abc") {
  calls <- character()
  i <- 0L
  list(
    post = function(url, body) {
      calls <<- c(calls, url)
      i <<- i + 1L
      list(`_scroll_id` = id,
           hits = list(total = total,
                       hits = if (i <= length(pages)) pages[[i]] else list()))
    },
    calls = function() calls
  )
}

test_that(".cvr_scroll() collects every batch and releases the context", {
  srv <- fake_server(list(list(1, 2), list(3, 4), list(5)))
  cleared <- NULL
  s <- .cvr_scroll("http://h/idx/_search", list(query = list(), size = 2L),
                   srv$post, clear = function(id) cleared <<- id, sleep = 0)
  expect_equal(unlist(s$hits), 1:5)
  expect_equal(s$requests, 3L)
  expect_equal(cleared, "abc")
  expect_match(srv$calls()[1], "idx/_search?scroll=5m", fixed = TRUE)
  expect_match(srv$calls()[2], "^http://h/_search/scroll\\?scroll=5m&scroll_id=abc")
})

test_that(".cvr_scroll() stops at the announced total, and without one at an empty batch", {
  srv <- fake_server(list(list(1, 2), list(3)))
  s <- .cvr_scroll("http://h/_search", list(size = 2L), srv$post,
                   clear = function(id) NULL, sleep = 0)
  expect_length(srv$calls(), 2)

  srv <- fake_server(list(list(1, 2), list(3)), total = NULL)
  s <- .cvr_scroll("http://h/_search", list(size = 2L), srv$post,
                   clear = function(id) NULL, sleep = 0)
  expect_length(srv$calls(), 3)
  expect_equal(unlist(s$hits), 1:3)
})

test_that(".cvr_scroll() reads the Elasticsearch 7 total and applies keep()", {
  srv <- fake_server(list(list(1, 2)), total = list(value = 2, relation = "eq"))
  s <- .cvr_scroll("http://h/_search", list(size = 2L), srv$post,
                   clear = function(id) NULL, sleep = 0,
                   keep = function(b) lapply(b, `*`, 10))
  expect_equal(unlist(s$hits), c(10, 20))
  expect_length(srv$calls(), 1)
})

test_that(".cvr_scroll() aborts without a scroll id", {
  post <- function(url, body) list(hits = list(hits = list(1)))
  expect_error(
    .cvr_scroll("http://h/_search", list(), post, clear = function(id) NULL),
    "no scroll id")
})

test_that(".cvr_scroll() releases the context when the loop aborts", {
  n <- 0L
  cleared <- FALSE
  post <- function(url, body) {
    n <<- n + 1L
    if (n > 1) stop("connection reset")
    list(`_scroll_id` = "x", hits = list(total = 10, hits = list(1)))
  }
  expect_error(.cvr_scroll("http://h/_search", list(size = 1L), post,
                           clear = function(id) cleared <<- TRUE, sleep = 0),
               "connection reset")
  expect_true(cleared)
})

test_that("cvr_register_fetch() validates its input before any request", {
  expect_error(cvr_register_fetch("12345678", username = "", password = "p"),
               "username")
  expect_error(cvr_register_fetch("12345678", username = "u",
                                  password = NA_character_), "password")
  expect_error(cvr_register_fetch("1234567", username = "u", password = "p"),
               "8 digits")
})

# ---- the tables -------------------------------------------------------------

recs <- list(
  rec(12345678,
      navne = list(list(navn = "Gamle Navn", periode = per("2001-01-01", "2009-12-31")),
                   list(navn = "Nyt Navn", periode = per("2010-01-01"))),
      beliggenhedsadresse = list(list(landekode = "GL", postnummer = 3900,
                                      postdistrikt = "Nuuk",
                                      kommune = list(kommuneKode = 956),
                                      periode = per("2001-01-01"))),
      virksomhedsform = list(list(virksomhedsformkode = 80,
                                  langBeskrivelse = "Anpartsselskab",
                                  periode = per("2001-01-01"))),
      aarsbeskaeftigelse = list(list(aar = 2020, antalAnsatte = 4,
                                     intervalKodeAntalAnsatte = "ANTAL_2_4"),
                                list(aar = 2019, antalAnsatte = NULL,
                                     intervalKodeAntalAnsatte = "ANTAL_1_1"))),
  # a CVR number that as.character() would print as "1e+07"
  rec(10000000,
      navne = list(list(navn = "Ti Millioner", periode = per("2015-05-05"))),
      # no postcode, no municipality
      beliggenhedsadresse = list(list(landekode = "DK", periode = per("2015-05-05"))))
)

test_that("cvr_register() builds one row per spell, keyed by cvr", {
  r <- cvr_register(recs)
  expect_s3_class(r, "cvr_register")
  expect_named(r, c("names", "lifespans", "addresses", "forms", "industries",
                    "statuses", "employment"))
  expect_s3_class(r$names, "tbl_df")
  expect_equal(r$names$cvr, c("10000000", "12345678", "12345678"))
  expect_equal(r$names$name, c("Ti Millioner", "Gamle Navn", "Nyt Navn"))
  expect_equal(r$names$valid_to, as.Date(c(NA, "2009-12-31", NA)))
  expect_named(r$names, c("cvr", "name", "valid_from", "valid_to"))
})

test_that(".register_tables() keeps a missing field as NA", {
  a <- .register_tables(recs, "addresses")$addresses
  expect_equal(a$postcode, c(NA, 3900L))
  expect_equal(a$municipality, c(NA, 956L))
  expect_equal(a$city, c(NA, "Nuuk"))
  # tables with no entries at all are empty, with their columns
  i <- .register_tables(recs, "industries")$industries
  expect_equal(nrow(i), 0)
  expect_named(i, c("cvr", "industry_code", "industry", "valid_from", "valid_to"))
})

test_that(".register_tables() reads employment by year", {
  e <- .register_tables(recs, "employment")$employment
  expect_equal(e$year, c(2019L, 2020L))
  expect_equal(e$employees, c(NA, 4))
  expect_equal(e$employees_interval, c("ANTAL_1_1", "ANTAL_2_4"))
})

test_that("lifespans merge overlapping, nested and touching spells", {
  x <- list(
    rec(11111111, livsforloeb = list(              # given out of order
      list(periode = per("2010-01-01", "2012-12-31")),
      list(periode = per("2000-01-01", "2005-12-31")),
      list(periode = per("2001-01-01", "2002-01-01")),  # inside the first
      list(periode = per("2006-01-01", "2006-06-30")),  # touches: merged
      list(periode = per("2013-01-02")))),              # after a gap, open
    rec(22222222, livsforloeb = list(
      list(periode = per("2000-01-01")),                 # open, covers all
      list(periode = per("2003-01-01", "2004-01-01")))))
  l <- .register_tables(x, "lifespans")$lifespans
  expect_equal(l$cvr, c("11111111", "11111111", "11111111", "22222222"))
  expect_equal(l$spell, c(1L, 2L, 3L, 1L))
  expect_equal(l$valid_from,
               as.Date(c("2000-01-01", "2010-01-01", "2013-01-02", "2000-01-01")))
  expect_equal(l$valid_to, as.Date(c("2006-06-30", "2012-12-31", NA, NA)))
})

test_that("roles are read from the participants' member data", {
  x <- list(rec(12345678, deltagerRelation = list(list(
    deltager = list(enhedsNummer = 4000000001, enhedstype = "PERSON",
                    navne = list(list(navn = "Old", periode = per("2000-01-01", "2001-01-01")),
                                 list(navn = "Anna", periode = per("2001-01-02")))),
    organisationer = list(list(
      hovedtype = "LEDELSESORGAN",
      organisationsNavn = list(list(navn = "Bestyrelse", periode = per("2000-01-01"))),
      medlemsData = list(list(attributter = list(
        list(type = "VALGFORM", vaerdier = list(list(vaerdi = "Generalforsamling"))),
        list(type = "FUNKTION", vaerdier = list(
          list(vaerdi = "BESTYRELSESMEDLEM", periode = per("2000-01-01", "2004-12-31")),
          list(vaerdi = "FORMAND", periode = per("2005-01-01")))))))))))))
  r <- .register_tables(x, "roles")$roles
  expect_equal(r$unit_number, c("4000000001", "4000000001"))
  expect_equal(r$participant_name, c("Anna", "Anna"))
  expect_equal(r$body_name, c("Bestyrelse", "Bestyrelse"))
  expect_equal(r$role, c("BESTYRELSESMEDLEM", "FORMAND"))
  expect_equal(r$valid_to, as.Date(c("2004-12-31", NA)))

  empty <- .register_tables(recs, "roles")$roles
  expect_equal(nrow(empty), 0)
  expect_s3_class(empty$valid_from, "Date")
})

test_that("cvr_register() accepts hits still in their envelope", {
  hits <- lapply(recs, function(r) list(`_source` = list(Vrvirksomhed = r)))
  expect_equal(cvr_register(hits), cvr_register(recs))
})

test_that(".register_tables() rejects unknown tables", {
  expect_error(.register_tables(recs, c("names", "boards")), "boards")
})

test_that("cvr_register() reads a saved pull, and the day it was fetched", {
  # as cvr_register_fetch() returns it
  x <- structure(recs, class = "cvr_records", fetched = as.Date("2026-01-02"),
                 filter = list(postcode = 3900:3999, history = TRUE),
                 people = FALSE)
  r <- cvr_register(x)
  expect_equal(attr(r, "fetched"), as.Date("2026-01-02"))
  expect_equal(attr(r, "filter")$postcode, 3900:3999)
  expect_equal(attr(cvr_register(x, fetched = "2025-05-05"), "fetched"),
               as.Date("2025-05-05"))

  # a plain list saved by an earlier version: the file's day
  f <- tempfile(fileext = ".rds")
  on.exit(unlink(f))
  saveRDS(recs, f)
  r <- cvr_register(f)
  expect_equal(r, cvr_register(recs, fetched = as.Date(file.mtime(f))))
  expect_equal(attr(cvr_register(recs), "fetched"), as.Date(NA))
})

test_that("cvr_register() builds the people when the records hold them", {
  people <- list(rec(12345678, deltagerRelation = list()))
  expect_true(all(c("roles", "owners") %in% names(cvr_register(people))))
  expect_false("roles" %in% names(cvr_register(recs)))
  # asked without the people: not built, even if a record has the field
  x <- structure(people, people = FALSE)
  expect_false("roles" %in% names(cvr_register(x)))
})

test_that("cvr_register() takes tables saved by an earlier version as they are", {
  old <- unclass(cvr_register(recs))
  attributes(old) <- list(names = names(old))
  r <- cvr_register(old)
  expect_s3_class(r, "cvr_register")
  expect_equal(unclass(r$names), unclass(old$names))
})

test_that("cvr_register() explains what it needs", {
  expect_error(cvr_register("no/such/file.rds"), "no file")
  expect_error(cvr_register(1), "company records")
  expect_error(cvr_register(recs, fetched = "soon"), "valid date")
})

test_that("a register prints as a summary and keeps its class when cut", {
  x <- structure(recs, class = "cvr_records", fetched = as.Date("2026-01-02"),
                 filter = list(postcode = c(3900:3999, 3800), history = TRUE,
                               year = c(2020:2022, 2024)),
                 people = FALSE)
  expect_output(print(x), "2 company records, fetched 2026-01-02, without the people")
  r <- cvr_register(x)
  expect_output(print(r), "<cvr_register> 2 companies, fetched 2026-01-02")
  expect_output(print(r), "postcode 3800, 3900-3999 (at any time); registered in 2020-2022, 2024", fixed = TRUE)
  expect_output(print(r), "names +3 rows")
  s <- r[c("names", "lifespans")]
  expect_s3_class(s, "cvr_register")
  expect_equal(attr(s, "fetched"), as.Date("2026-01-02"))
})

# ---- cvr_register_at() ------------------------------------------------------

reg_recs <- list(
  rec(12345678,
      navne = list(list(navn = "Gamle Navn", periode = per("2001-01-01", "2009-12-31")),
                   list(navn = "Nyt Navn", periode = per("2010-01-01"))),
      livsforloeb = list(list(periode = per("2001-01-01", "2015-06-30"))),
      hovedbranche = list(list(branchekode = "620100", branchetekst = "IT",
                               periode = per("2001-01-01")),
                          # overlaps the first: the later start wins
                          list(branchekode = "561010", branchetekst = "Cafe",
                               periode = per("2012-01-01", "2013-12-31"))),
      aarsbeskaeftigelse = list(list(aar = 2012, antalAnsatte = 7))),
  rec(87654321,
      navne = list(list(navn = "Anden", periode = per("2011-01-01"))),
      livsforloeb = list(list(periode = per("2011-01-01")))))

reg <- cvr_register(reg_recs)

test_that("cvr_register_at() reads every company at a single date", {
  s <- cvr_register_at(reg, "2012-06-30")
  expect_s3_class(s, "tbl_df")
  expect_equal(s$cvr, c("12345678", "87654321"))
  expect_equal(s$date, as.Date(c("2012-06-30", "2012-06-30")))
  expect_equal(s$name, c("Nyt Navn", "Anden"))
  expect_equal(s$registered, c(TRUE, TRUE))
  expect_equal(s$industry_code, c("561010", NA))
  expect_equal(s$employees, c(7, NA))

  s <- cvr_register_at(reg, as.Date("2016-01-01"))
  expect_equal(s$registered, c(FALSE, TRUE))
  expect_equal(s$industry_code, c("620100", NA))   # the cafe spell has ended
})

test_that("cvr_register_at() reads only the tables it is given", {
  out <- cvr_register_at(reg["industries"], "2012-06-30")
  expect_named(out, c("cvr", "date", "industry_code", "industry",
                     "industry_section", "industry_group"))
  # a plain list of tables, as saved by an earlier version, is read too
  out <- cvr_register_at(unclass(reg)["industries"], "2012-06-30")
  expect_named(out, c("cvr", "date", "industry_code", "industry",
                     "industry_section", "industry_group"))
})

test_that("cvr_register_at() explains what it needs", {
  expect_error(cvr_register_at(reg$names, "2012-01-01"), "register from")
  expect_error(cvr_register_at(reg, c("2012-01-01", "2013-01-01")), "single date")
  expect_error(cvr_register_at(reg, data.frame(cvr = "12345678")), "cvr_register_join")
  expect_error(cvr_register_at(reg, "not a date"), "valid date")
})

# ---- cvr_register_join() ----------------------------------------------------

test_that("cvr_register_join() adds the register to a panel, row for row", {
  p <- tibble::tibble(
    cvr = c("87654321", "12345678", "12345678", "99999999", "12345678"),
    name = "from the filing",
    period_end = as.Date(c("2012-12-31", "2005-12-31", "2012-12-31",
                           "2012-12-31", NA)))
  out <- cvr_register_join(p, reg)
  expect_equal(out[names(p)], p)
  expect_equal(out$register_name, c("Anden", "Gamle Navn", "Nyt Navn", NA, NA))
  expect_equal(out$registered, c(TRUE, TRUE, TRUE, FALSE, NA))
  expect_equal(out$industry, c(NA, "IT", "Cafe", NA, NA))
  expect_equal(out$employees, c(NA, NA, 7, NA, NA))
  # without a start there is no period to describe
  expect_false("days" %in% names(out))
})

test_that("cvr_register_join() takes the columns by name, and numeric cvr", {
  p <- data.frame(id = 12345678, when = "2005-01-01")
  out <- cvr_register_join(p, reg, cvr = "id", end = "when")
  expect_equal(out$name, "Gamle Navn")
  # a name or an address that outlived the company is not read
  out <- cvr_register_join(data.frame(cvr = 12345678, period_end = "2020-01-01"), reg)
  expect_false(out$registered)
  expect_equal(out$name, NA_character_)
})

test_that("cvr_register_join() explains what it needs", {
  p <- data.frame(cvr = "12345678", period_end = "2012-12-31")
  expect_error(cvr_register_join(reg, p), "register comes second")
  expect_error(cvr_register_join("x", reg), "cvr_register_at")
  expect_error(cvr_register_join(data.frame(cvr = "12345678"), reg), "period_end")
  expect_error(cvr_register_join(p, reg, when = "during"), "first day")
  expect_error(cvr_register_join(p, reg["names"]), "lifespans")
  expect_error(cvr_register_join(p, reg, when = "midway"), "`when` must be one of")
})

# ---- owners -----------------------------------------------------------------

val <- function(v, from, to = NULL) list(vaerdi = v, periode = per(from, to))
attr_ <- function(type, ...) list(type = type, vaerdier = list(...))
owner <- function(id, name, register, attrs, type = "PERSON", key = NULL)
  list(deltager = list(enhedsNummer = id, enhedstype = type,
                       forretningsnoegle = key,
                       navne = list(list(navn = name, periode = per("2000-01-01")))),
       organisationer = list(list(
         hovedtype = "REGISTER",
         organisationsNavn = list(list(navn = register, periode = per("2000-01-01"))),
         medlemsData = list(list(attributter = attrs)))))

own_recs <- list(rec(12345678, deltagerRelation = list(
  # one share and one voting share over the same period
  owner(4000000001, "Anna", "EJERREGISTER", list(
    attr_("EJERANDEL_PROCENT", val("0.5", "2010-01-01")),
    attr_("EJERANDEL_STEMMERET_PROCENT", val("0.5", "2010-01-01")),
    attr_("EJERANDEL_MEDDELELSE_DATO", val("2010-01-05", "2010-01-01")))),
  # a company, share only
  owner(3000000002, "Holding ApS", "EJERREGISTER", list(
    attr_("EJERANDEL_PROCENT", val("0.3333", "2010-01-01", "2012-06-30"))),
    type = "VIRKSOMHED", key = 10000000),
  # the share rises while the vote stays: cut where the share changes
  owner(4000000003, "Bo", "EJERREGISTER", list(
    attr_("EJERANDEL_PROCENT", val("0.25", "2010-01-01", "2014-12-31"),
                               val("0.5", "2015-01-01")),
    attr_("EJERANDEL_STEMMERET_PROCENT", val("0.25", "2010-01-01")))),
  # the same share twice, back to back: one spell. Then a gap: two.
  owner(4000000004, "Cai", "Reelle ejere", list(
    attr_("EJERANDEL_PROCENT", val("0.9", "2010-01-01", "2011-12-31"),
                               val("0.9", "2012-01-01", "2012-12-31"),
                               val("0.9", "2014-01-01")))),
  # a board member is no owner
  list(deltager = list(enhedsNummer = 4000000005, enhedstype = "PERSON"),
       organisationer = list(list(hovedtype = "LEDELSESORGAN",
         medlemsData = list(list(attributter = list(
           attr_("FUNKTION", val("FORMAND", "2010-01-01")))))))))))

test_that("owners: one row per owner and spell in which neither share changed", {
  o <- .register_tables(own_recs, "owners")$owners
  expect_named(o, c("cvr", "unit_number", "owner_name", "owner_type",
                    "owner_cvr", "owner_register", "share", "voting_share",
                    "valid_from", "valid_to"))
  expect_false("4000000005" %in% o$unit_number)

  anna <- o[o$owner_name == "Anna", ]
  expect_equal(nrow(anna), 1)
  expect_equal(c(anna$share, anna$voting_share), c(0.5, 0.5))
  expect_equal(anna$valid_to, as.Date(NA))

  h <- o[o$owner_name == "Holding ApS", ]
  expect_equal(h$owner_cvr, "10000000")
  expect_equal(h$voting_share, NA_real_)
  expect_equal(h$valid_to, as.Date("2012-06-30"))
  expect_true(all(is.na(o$owner_cvr[o$owner_type == "PERSON"])))

  bo <- o[o$owner_name == "Bo", ]
  expect_equal(bo$share, c(0.25, 0.5))
  expect_equal(bo$voting_share, c(0.25, 0.25))
  expect_equal(bo$valid_from, as.Date(c("2010-01-01", "2015-01-01")))
  expect_equal(bo$valid_to, as.Date(c("2014-12-31", NA)))

  cai <- o[o$owner_name == "Cai", ]
  expect_equal(cai$owner_register, c("Reelle ejere", "Reelle ejere"))
  expect_equal(cai$valid_from, as.Date(c("2010-01-01", "2014-01-01")))
  expect_equal(cai$valid_to, as.Date(c("2012-12-31", NA)))
})

test_that("owners are asked for, not fetched by default", {
  expect_false("owners" %in% names(cvr_register(structure(own_recs, people = FALSE))))
  expect_null(.register_query(people = TRUE)[["_source"]])
  expect_false(any(grepl("deltagerRelation", .register_query()[["_source"]])))
})

test_that("owners: a company with none gives an empty table with its columns", {
  o <- .register_tables(recs, "owners")$owners
  expect_equal(nrow(o), 0)
  expect_s3_class(o$valid_to, "Date")
  expect_type(o$share, "double")
})

test_that("cvr_register_at() leaves owners to their own table", {
  r <- cvr_register(c(reg_recs, own_recs[1]))
  s <- cvr_register_at(r, "2012-06-30")
  expect_false(any(c("share", "owner_name", "role") %in% names(s)))
})

# ---- cvr_register_years() ---------------------------------------------------

life <- function(cvr, name, ...) rec(cvr,
  navne = list(list(navn = name, periode = per("2000-01-01"))),
  livsforloeb = list(...))
yr_recs <- list(
  life(11111111, "Hele aaret", list(periode = per("2011-01-01"))),
  life(22222222, "Ny i maj", list(periode = per("2025-05-01"))),
  life(33333333, "Lukket i marts", list(periode = per("2020-01-01", "2025-03-15"))),
  life(44444444, "Genopstaaet",                       # a gap over New Year
       list(periode = per("2010-01-01", "2024-12-31")),
       list(periode = per("2025-07-01"))),
  life(55555555, "Lukket for laengst", list(periode = per("2001-01-01", "2015-06-30"))))
yr_reg <- .register_tables(yr_recs, c("names", "lifespans"))

test_that("cvr_register_years() counts every company registered during the year", {
  y <- cvr_register_years(yr_reg, 2025)
  expect_equal(y$cvr, c("11111111", "22222222", "33333333", "44444444"))
  expect_equal(y$year, rep(2025L, 4))
  expect_equal(y$days, c(365L, 245L, 74L, 184L))
  expect_equal(y$active_all_year, c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(y$new, c(FALSE, TRUE, FALSE, FALSE))      # a return is not new
  expect_equal(y$ceased, c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(y$first_day, as.Date(c("2025-01-01", "2025-05-01", "2025-01-01", "2025-07-01")))
  expect_equal(y$last_day, as.Date(c("2025-12-31", "2025-12-31", "2025-03-15", "2025-12-31")))
  expect_equal(y$name[3], "Lukket i marts")
  expect_false("registered" %in% names(y))
})

test_that("cvr_register_years() gives the register primo and ultimo", {
  expect_equal(cvr_register_years(yr_reg, 2025, when = "start")$cvr,
               c("11111111", "33333333"))
  expect_equal(cvr_register_years(yr_reg, 2025, when = "end")$cvr,
               c("11111111", "22222222", "44444444"))
})

test_that("cvr_register_years() takes several years, a row per company and year", {
  y <- cvr_register_years(yr_reg, c(2024, 2025))
  expect_equal(sum(y$year == 2024), 3)          # 11111111, 33333333, 44444444
  # registered on 31 December 2024 itself, so in the stock ultimo: not ceased
  expect_equal(y$ceased[y$cvr == "44444444" & y$year == 2024], FALSE)
  expect_equal(y$last_day[y$cvr == "44444444" & y$year == 2024], as.Date("2024-12-31"))
  expect_equal(y$new[y$cvr == "44444444" & y$year == 2025], FALSE)
})

test_that("cvr_register_join() measures filings over their own accounting year", {
  hits <- data.frame(
    cvrnummer = c("33333333", "22222222", "99999999"),
    startdato = c("2024-07-01T00:00:00.000Z", "2025-01-01T00:00:00.000Z", "2025-01-01"),
    slutdato  = c("2025-06-30T00:00:00.000Z", "2025-12-31T00:00:00.000Z", "2025-12-31"),
    dokumentmimetype = "application/xml")
  f <- cvr_register_join(hits, yr_reg, when = "during")
  expect_equal(f[names(hits)], hits)
  expect_equal(f$days, c(258L, 245L, 0L))
  expect_equal(f$registered, c(TRUE, TRUE, FALSE))
  expect_equal(f$ceased, c(TRUE, FALSE, FALSE))
  expect_equal(f$name, c("Lukket i marts", "Ny i maj", NA))

  e <- cvr_register_join(hits, yr_reg)
  expect_equal(e$registered, c(FALSE, TRUE, FALSE))
  expect_equal(e$name, c(NA, "Ny i maj", NA))
  expect_equal(e$days, f$days)

  s <- cvr_register_join(hits, yr_reg, when = "start")
  expect_equal(s$registered, c(TRUE, FALSE, FALSE))
  expect_equal(s$name, c("Lukket i marts", NA, NA))
})

test_that("cvr_register_years() explains what it needs", {
  expect_error(cvr_register_years(yr_reg["names"], 2025), "lifespans")
  expect_error(cvr_register_years(yr_reg, "i aar"), "years")
  expect_error(cvr_register_years(yr_reg, data.frame(cvr = "11111111")), "cvr_register_join")
  expect_error(cvr_register_years(yr_reg, 2025, when = "primo"), "`when` must be one of")
})

# ---- an area: moving in and out ---------------------------------------------

addr <- function(pn, from, to = NULL)
  list(postnummer = pn, landekode = if (pn >= 3900) "GL" else "DK",
       periode = per(from, to))
moved <- function(cvr, lives, addresses) rec(cvr,
  navne = list(list(navn = paste("Virksomhed", cvr), periode = per("2000-01-01"))),
  livsforloeb = lapply(lives, function(l) list(periode = do.call(per, as.list(l)))),
  beliggenhedsadresse = addresses)
mv_reg <- .register_tables(list(
  # in Nuuk all along
  moved(11111111, list("2010-01-01"), list(addr(3900, "2010-01-01"))),
  # from Aarhus to Nuuk on 1 June 2025
  moved(22222222, list("2015-01-01"), list(addr(8000, "2015-01-01", "2025-05-31"),
                                           addr(3900, "2025-06-01"))),
  # from Nuuk to Aarhus on 1 April 2025
  moved(33333333, list("2010-01-01"), list(addr(3900, "2010-01-01", "2025-03-31"),
                                           addr(8000, "2025-04-01"))),
  # left for Aarhus in 2019: not Greenlandic since
  moved(44444444, list("2010-01-01"), list(addr(3900, "2010-01-01", "2019-06-30"),
                                           addr(8000, "2019-07-01"))),
  # founded in Nuuk on 10 March 2025, its address dated ten days later
  moved(55555555, list("2025-03-10"), list(addr(3900, "2025-03-20"))),
  # ceased in Nuuk on 31 August 2025
  moved(66666666, list(c("2010-01-01", "2025-08-31")), list(addr(3900, "2010-01-01"))),
  # moved within Greenland, Nuuk to Sisimiut
  moved(77777777, list("2010-01-01"), list(addr(3900, "2010-01-01", "2025-04-30"),
                                           addr(3911, "2025-05-01"))),
  # in Nuuk, closed at the end of 2023, back in February 2025
  moved(88888888, list(c("2010-01-01", "2023-12-31"), "2025-02-01"),
        list(addr(3900, "2010-01-01"))),
  # left Nuuk in March 2025, ceased in Aarhus in October
  moved(99999999, list(c("2010-01-01", "2025-10-31")),
        list(addr(3900, "2010-01-01", "2025-02-28"), addr(8000, "2025-03-01")))
), c("names", "lifespans", "addresses"))
gl <- 3900:3999

test_that("cvr_register_years(postcode) counts a company only while it is there", {
  y <- cvr_register_years(mv_reg, 2025, postcode = gl)
  expect_equal(y$cvr, c("11111111", "22222222", "33333333", "55555555",
                        "66666666", "77777777", "88888888", "99999999"))
  i <- function(id) which(y$cvr == id)
  expect_equal(y$first_day[i("22222222")], as.Date("2025-06-01"))
  expect_equal(y$last_day[i("33333333")], as.Date("2025-03-31"))
  expect_equal(y$days[i("33333333")], 90L)
  # the first address holds from the founding
  expect_equal(y$first_day[i("55555555")], as.Date("2025-03-10"))
  # a move within the area is no move
  expect_true(y$active_all_year[i("77777777")])
  expect_equal(y$postcode[i("77777777")], 3911L)
  # read on its last day in the area, not on its last day
  expect_equal(y$postcode[i("99999999")], 3900L)

  # Without postcode, the company that left in 2019 is still counted
  expect_true("44444444" %in% cvr_register_years(mv_reg, 2025)$cvr)
  expect_true("44444444" %in% cvr_register_years(mv_reg, 2019, postcode = gl)$cvr)
})

test_that("entry and exit say how a company came and left, and the count adds up", {
  y <- cvr_register_years(mv_reg, 2025, postcode = gl)
  expect_equal(y$entry, c(NA, "moved_in", NA, "founded", NA, NA,
                          "reregistered", NA))
  expect_equal(y$exit, c(NA, NA, "moved_out", NA, "ceased", NA, NA,
                         "moved_out"))
  # new and ceased are about the company: the one that moved away and then
  # closed has ceased, though it left the area by moving
  expect_equal(y$new, c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(y$ceased, c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, TRUE))

  start <- nrow(cvr_register_years(mv_reg, 2025, "start", postcode = gl))
  end <- nrow(cvr_register_years(mv_reg, 2025, "end", postcode = gl))
  expect_equal(end, start + sum(!is.na(y$entry)) - sum(!is.na(y$exit)))

  for (yr in 2018:2026) {
    d <- cvr_register_years(mv_reg, yr, postcode = gl)
    s <- cvr_register_years(mv_reg, yr, "start", postcode = gl)
    e <- cvr_register_years(mv_reg, yr, "end", postcode = gl)
    expect_equal(nrow(e), nrow(s) + sum(!is.na(d$entry)) - sum(!is.na(d$exit)))
  }
})

test_that("without postcode, entry and exit are founding, return and ceasing", {
  y <- cvr_register_years(yr_reg, 2025)
  expect_equal(y$entry, c(NA, "founded", NA, "reregistered"))
  expect_equal(y$exit, c(NA, NA, "ceased", NA))
  expect_equal(y$exit %in% "ceased", y$ceased)
})

test_that("cvr_register_years(postcode) explains what it needs", {
  expect_error(cvr_register_years(mv_reg[c("names", "lifespans")], 2025,
                                  postcode = gl), "addresses")
  expect_error(cvr_register_years(mv_reg, 2025, postcode = "Nuuk"), "postcode")
  expect_equal(nrow(cvr_register_years(mv_reg, 2025, postcode = 1000)), 0)
})

test_that(".register_query(year) asks for life spans that reach into the years", {
  f <- .register_query(postcode = 3900, year = 2025)$query$bool$must[[2]]
  expect_equal(f$nested$path, "Vrvirksomhed.livsforloeb")
  b <- f$nested$query$bool
  expect_equal(b$must[[1]]$range[["Vrvirksomhed.livsforloeb.periode.gyldigFra"]],
               list(lte = "2025-12-31"))
  expect_equal(b$should[[1]]$range[["Vrvirksomhed.livsforloeb.periode.gyldigTil"]],
               list(gte = "2025-01-01"))
  expect_equal(b$should[[2]]$bool$must_not[[1]]$exists$field,
               "Vrvirksomhed.livsforloeb.periode.gyldigTil")

  # consecutive years are one range, a gap makes two
  one <- .register_query(year = 2015:2017)$query$bool$must[[1]]
  expect_equal(one$nested$query$bool$must[[1]]$range[[1]], list(lte = "2017-12-31"))
  two <- .register_query(year = c(2015, 2020))$query$bool$must[[1]]
  expect_length(two$bool$should, 2)
  expect_match(.cvr_json(.register_query(year = 2025)), '"must_not":[{"exists"', fixed = TRUE)
})
