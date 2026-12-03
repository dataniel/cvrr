# Offline: a register built from records in the shape cvr-permanent returns,
# one company per kind of finding.

per <- function(from, to = NULL) list(gyldigFra = from, gyldigTil = to)
form <- function(code, from, to = NULL)
  list(virksomhedsformkode = code, langBeskrivelse = paste("form", code),
       periode = per(from, to))
addr <- function(pn, cc, from, to = NULL)
  list(postnummer = pn, landekode = cc, periode = per(from, to))
stat <- function(s, from, to = NULL) list(status = s, periode = per(from, to))
co <- function(cvr, lives = list("2010-01-01"),
               forms = list(form(80, "2010-01-01")),
               addresses = list(addr(3900, "GL", "2010-01-01")),
               status = list(stat("NORMAL", "2010-01-01")),
               employment = list())
  list(cvrNummer = cvr,
       navne = list(list(navn = paste("Virksomhed", cvr), periode = per("2010-01-01"))),
       livsforloeb = lapply(lives, function(l) list(periode = do.call(per, as.list(l)))),
       beliggenhedsadresse = addresses,
       virksomhedsform = forms,
       hovedbranche = list(list(branchekode = "561010", branchetekst = "Restauranter",
                                periode = per("2010-01-01"))),
       virksomhedsstatus = status,
       aarsbeskaeftigelse = employment)

sc_reg <- .register_tables(list(
  # nothing wrong
  co(11111111, employment = list(list(aar = 2015, antalAnsatte = 3))),
  # no legal form for its first two years, and ten days without one in 2015
  co(22222222, forms = list(form(80, "2012-01-01", "2015-03-31"),
                            form(60, "2015-04-11"))),
  # two forms at once; an address that ends before it begins
  co(33333333, forms = list(form(80, "2010-01-01"), form(60, "2014-01-01")),
     addresses = list(addr(3900, "GL", "2010-01-01", "2013-12-31"),
                      addr(3911, "GL", "2014-06-01", "2014-01-31"),
                      addr(3900, "GL", "2014-01-01"))),
  # dissolved by its status two years before its life span ends
  co(44444444, lives = list(c("2010-01-01", "2020-12-31")),
     status = list(stat("NORMAL", "2010-01-01", "2018-12-31"),
                   stat("OPLØST EFTER KONKURS", "2019-01-01"))),
  # ceased in 2020, status still normal
  co(55555555, lives = list(c("2010-01-01", "2020-06-30"))),
  # in Denmark without a postcode
  co(66666666, addresses = list(addr(NULL, "DK", "2010-01-01"))),
  # Greenland by country, Copenhagen by postcode
  co(77777777, addresses = list(addr(2100, "GL", "2010-01-01"))),
  # registered three times, employment in a year between
  co(88888888, lives = list(c("2010-01-01", "2012-12-31"),
                            c("2014-01-01", "2016-12-31"), "2018-01-01"),
     status = list(stat("NORMAL", "2010-01-01")),
     employment = list(list(aar = 2013, antalAnsatte = 2)))
), c("names", "lifespans", "addresses", "forms", "industries", "statuses",
     "employment"))

test_that("cvr_register_screen() finds one kind of trouble per company", {
  s <- cvr_register_screen(sc_reg)
  expect_s3_class(s, "tbl_df")
  expect_named(s, c("cvr", "name", "check", "table", "finding", "from", "to",
                    "days", "severity"))
  expect_false("11111111" %in% s$cvr)
  by <- function(id) s[s$cvr == id, ]

  b <- by("22222222")
  expect_equal(b$check, c("gap", "gap"))
  expect_equal(b$table, c("forms", "forms"))
  expect_equal(b$from, as.Date(c("2010-01-01", "2015-04-01")))
  expect_equal(b$to, as.Date(c("2011-12-31", "2015-04-10")))
  expect_equal(b$days, c(730L, 10L))
  expect_equal(b$severity, c("high", "medium"))     # a short gap moves down
  expect_equal(b$name[1], "Virksomhed 22222222")

  c3 <- by("33333333")
  expect_setequal(c3$finding, c("two legal forms at once; the later one is read",
                                "a spell ends before it begins, and is never read"))
  expect_equal(c3$from[c3$table == "forms"], as.Date("2014-01-01"))
  expect_true(is.na(c3$to[c3$table == "forms"]))

  d <- by("44444444")
  expect_equal(d$finding, "dissolved by its status while registered")
  expect_equal(d$from, as.Date("2019-01-01"))
  expect_equal(d$to, as.Date("2020-12-31"))

  expect_equal(by("55555555")$finding, "ceased, and its status is still normal")
  expect_equal(by("55555555")$from, as.Date("2020-06-30"))
  expect_equal(by("66666666")$finding, "an address without a postcode")
  expect_equal(by("77777777")$finding, "the postcode and the country disagree")
  expect_setequal(by("88888888")$finding,
                  c("registered 3 times",
                    "employment in a year the company was not registered"))
  # the gap in its status between life spans is no gap: it was not registered
  expect_false(any(by("88888888")$check == "gap"))
})

test_that("cvr_register_screen() ranks the findings that change a count first", {
  s <- cvr_register_screen(sc_reg)
  expect_equal(s$severity, sort(factor(s$severity, c("high", "medium", "low"))) |>
                 as.character())
  expect_equal(s$cvr[1], "22222222")
})

test_that("cvr_register_screen() counts an open finding up to the day fetched", {
  r <- sc_reg
  attr(r, "fetched") <- as.Date("2024-12-31")
  s <- cvr_register_screen(r, what = "spell")
  f <- s[s$cvr == "33333333" & s$table == "forms", ]
  expect_equal(f$days, as.integer(as.Date("2024-12-31") - as.Date("2014-01-01") + 1))
})

test_that("cvr_register_screen(what) runs only the checks asked for", {
  s <- cvr_register_screen(sc_reg, what = c("gap", "lifespans"))
  expect_setequal(unique(s$check), c("gap", "lifespans"))
  expect_equal(nrow(cvr_register_screen(sc_reg["lifespans"], what = "gap")), 0)
})

test_that("cvr_register_screen() on a clean register finds nothing, with its columns", {
  s <- suppressMessages(cvr_register_screen(sc_reg[c("names", "lifespans", "forms")] |>
                             (\(r) { r$forms <- r$forms[r$forms$cvr == "11111111", ]
                                     r$lifespans <- r$lifespans[r$lifespans$cvr == "11111111", ]
                                     r })()))
  expect_equal(nrow(s), 0)
  expect_named(s, c("cvr", "name", "check", "table", "finding", "from", "to",
                    "days", "severity"))
  expect_s3_class(s$from, "Date")
})

test_that("cvr_register_screen() says which checks it skipped, and what it needs", {
  expect_message(cvr_register_screen(sc_reg[c("names", "lifespans", "forms")]),
                 "statuses")
  expect_error(cvr_register_screen(sc_reg["names"]), "lifespans")
  expect_error(cvr_register_screen(sc_reg, what = "gaps"), "Unknown")
  expect_error(cvr_register_screen(data.frame(cvr = 1)), "register")
})
