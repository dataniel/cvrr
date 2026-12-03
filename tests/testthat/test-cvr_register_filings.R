per <- function(from, to = NULL) list(gyldigFra = from, gyldigTil = to)
rf_co <- function(cvr, code, from, to = NULL, pn = 3900, cc = "GL",
                  status = list(list(status = "NORMAL", periode = per(from))))
  list(cvrNummer = cvr,
       navne = list(list(navn = paste("Virksomhed", cvr), periode = per(from))),
       livsforloeb = list(list(periode = per(from, to))),
       beliggenhedsadresse = list(list(landekode = cc, postnummer = pn,
                                       postdistrikt = "By",
                                       kommune = list(kommuneKode = 956),
                                       periode = per(from))),
       virksomhedsform = list(list(virksomhedsformkode = code,
                                   langBeskrivelse = paste("form", code),
                                   periode = per(from))),
       hovedbranche = list(list(branchekode = "561010",
                                branchetekst = "Restauranter",
                                periode = per(from))),
       virksomhedsstatus = status)

rf_reg <- .register_tables(list(
  rf_co(11111111, 80, "2010-01-01"),
  # bankrupt from June 2021, wound up March 2024
  rf_co(22222222, 80, "2010-01-01", "2024-03-01", status = list(
    list(status = "NORMAL", periode = per("2010-01-01", "2021-05-31")),
    list(status = "UNDER KONKURS", periode = per("2021-06-01", "2024-03-01")))),
  # Danish, founded in May 2021, and files anyway
  rf_co(33333333, 80, "2021-05-01", pn = 2100, cc = "DK"),
  # a foundation: registered all year, not a form that must file
  rf_co(44444444, 100, "2010-01-01")
), c("names", "lifespans", "addresses", "forms", "industries", "statuses"))

rf_hits <- data.frame(
  cvrnummer = c(11111111, 11111111, 11111111, 11111111, 33333333, 55555555),
  startdato = c("2016-01-01", "2021-01-01", "2021-01-01", "2022-01-01",
                "2021-05-01", "2021-01-01"),
  slutdato  = c("2016-12-31", "2021-06-30", "2021-06-30", "2022-06-30",
                "2021-12-31", "2021-12-31"),
  dokumentmimetype = "application/xml")

test_that("cvr_register_filings() gives every company of the year, filed or not", {
  f <- cvr_register_filings(rf_reg, rf_hits, 2021, as_of = "2023-01-01")
  expect_equal(f$cvr, c("11111111", "22222222", "33333333", "44444444"))
  expect_equal(f$filed, c(TRUE, FALSE, TRUE, FALSE))
  expect_equal(f$reports, c(1L, 0L, 1L, 0L))
  expect_equal(f$period_end, as.Date(c("2021-06-30", NA, "2021-12-31", NA)))
  expect_equal(f$period_months, c(6, NA, 8, NA))
  # the register's columns, on the last day of the year it was registered
  expect_equal(f$form_code, c(80L, 80L, 80L, 100L))
  expect_equal(f$city, rep("By", 4))
  expect_equal(f$municipality, rep(956L, 4))
  expect_equal(f$industry_code, rep("561010", 4))
  expect_equal(f$status, c("NORMAL", "UNDER KONKURS", "NORMAL", "NORMAL"))
  # expected: all year, a form that files, not bankrupt
  expect_equal(f$expected, c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(f$exempt, c(FALSE, TRUE, FALSE, FALSE))
  expect_equal(f$missing, c(FALSE, FALSE, FALSE, FALSE))
  expect_equal(f$founded, as.Date(c("2010-01-01", "2010-01-01", "2021-05-01", "2010-01-01")))

  cov <- attr(f, "coverage")
  expect_equal(unlist(cov[c("registered", "expected", "filed", "missing",
                            "filed_all", "outside")]),
               c(registered = 4, expected = 1, filed = 1, missing = 0,
                 filed_all = 2, outside = 1))
})

test_that("cvr_register_filings() counts two periods ending in one year", {
  h <- rbind(rf_hits, data.frame(cvrnummer = 11111111, startdato = "2021-07-01",
                                 slutdato = "2021-12-31",
                                 dokumentmimetype = "application/xml"))
  f <- cvr_register_filings(rf_reg, h, 2021)
  expect_equal(f$reports[1], 2L)
  expect_equal(f$period_start[1], as.Date("2021-07-01"))
  expect_equal(f$period_end[1], as.Date("2021-12-31"))
})

test_that("bankruptcy exempts only while it lasts, and only if asked", {
  f <- suppressWarnings(cvr_register_filings(rf_reg, rf_hits, 2020:2022, as_of = "2024-01-01"))
  b <- f[f$cvr == "22222222", ]
  expect_equal(b$year, 2020:2022)
  expect_equal(b$exempt, c(FALSE, TRUE, TRUE))
  expect_equal(b$missing, c(TRUE, FALSE, FALSE))

  f <- cvr_register_filings(rf_reg, rf_hits, 2021, exempt_status = NULL)
  expect_true(f$missing[f$cvr == "22222222"])
  # matched without regard to case
  f <- cvr_register_filings(rf_reg, rf_hits, 2021, exempt_status = "under konkurs")
  expect_true(f$exempt[f$cvr == "22222222"])
})

test_that("Greenlandic years before 2018 are not expected", {
  f <- suppressWarnings(cvr_register_filings(rf_reg, rf_hits, 2016:2018,
                                             as_of = "2024-01-01"))
  g <- f[f$cvr == "11111111", ]
  expect_equal(g$before_cvr, c(TRUE, TRUE, FALSE))
  expect_equal(g$expected, c(FALSE, FALSE, TRUE))
  expect_equal(g$filed, c(TRUE, FALSE, FALSE))      # 2016 filed all the same
  expect_equal(g$missing, c(FALSE, FALSE, TRUE))

  # without addresses, nothing is excluded on it
  f <- suppressWarnings(cvr_register_filings(rf_reg[c("lifespans", "forms", "statuses")],
                                             rf_hits, 2017))
  expect_true(all(is.na(f$before_cvr)))
  expect_equal(f$expected[f$cvr == "11111111"], TRUE)
})

test_that("a long period over New Year is marked, and the deadline", {
  h <- data.frame(cvrnummer = "11111111", startdato = "2022-07-01",
                  slutdato = "2023-12-31")
  f <- suppressWarnings(cvr_register_filings(rf_reg, h, 2022:2023, as_of = "2024-03-01"))
  g <- f[f$cvr == "11111111", ]
  expect_equal(g$long_period, c(TRUE, FALSE))
  expect_equal(g$missing, c(TRUE, FALSE))
  expect_equal(g$due, as.Date(c("2023-05-31", "2024-05-31")))
  expect_equal(g$overdue, c(TRUE, FALSE))
  # and 33333333, all of 2022 and 2023 an ApS without a report
  expect_equal(attr(f, "coverage")$missing_overdue, c(2L, 0L))
})

test_that("a panel joins on cvr and period_end, one filing per row", {
  h <- rbind(rf_hits, data.frame(cvrnummer = 11111111, startdato = "2021-07-01",
                                 slutdato = "2021-12-31",
                                 dokumentmimetype = "application/xml"))
  f <- cvr_register_filings(rf_reg, h, 2021)
  p <- data.frame(cvr = c("11111111", "11111111", "33333333"),
                  period_end = as.Date(c("2021-06-30", "2021-12-31", "2021-12-31")),
                  equity = c(1, 2, 3))
  j <- merge(f, p, by = c("cvr", "period_end"), all.x = TRUE)
  expect_equal(nrow(j), nrow(f))
  expect_equal(j$equity[match(c("11111111", "33333333", "22222222"), j$cvr)],
               c(2, 3, NA))
})

test_that("cvr_register_filings(postcode) frames only the companies in the area", {
  all <- cvr_register_filings(rf_reg, rf_hits, 2021, as_of = "2023-01-01")
  gl <- cvr_register_filings(rf_reg, rf_hits, 2021, as_of = "2023-01-01",
                             postcode = 3900:3999)
  expect_true("33333333" %in% all$cvr)
  expect_false("33333333" %in% gl$cvr)
  # its report is now from a company outside the frame
  expect_equal(attr(gl, "coverage")$outside, attr(all, "coverage")$outside + 1L)
  expect_equal(gl[names(all)], all[all$cvr != "33333333", ], ignore_attr = TRUE)
})
