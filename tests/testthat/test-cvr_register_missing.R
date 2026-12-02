per <- function(from, to = NULL) list(gyldigFra = from, gyldigTil = to)
co <- function(cvr, name, code, from, to = NULL, status = "NORMAL")
  list(cvrNummer = cvr,
       navne = list(list(navn = name, periode = per(from))),
       livsforloeb = list(list(periode = per(from, to))),
       virksomhedsform = list(list(virksomhedsformkode = code,
                                   langBeskrivelse = "form", periode = per(from))),
       virksomhedsstatus = list(list(status = status, periode = per(from))))

mf_reg <- .register_tables(list(
  co(11111111, "Indsendt", 80, "2010-01-01"),
  co(22222222, "Mangler", 80, "2010-01-01", status = "UNDER TVANGSOPLOESNING"),
  co(33333333, "Ny sidste efteraar", 60, "2023-09-01"),
  co(44444444, "Enkeltmand", 10, "2010-01-01"),
  co(55555555, "Lukket i juni", 80, "2010-01-01", "2024-06-30"),
  co(66666666, "Omlagt regnskabsaar", 80, "2010-01-01"),
  co(77777777, "Ny i marts", 80, "2024-03-01")
), c("names", "lifespans", "forms", "statuses"))

# The missing rows of cvr_register_filings(), with its coverage.
missing_rows <- function(...) {
  x <- cvr_register_filings(...)
  out <- x[x$missing, ]
  attr(out, "coverage") <- attr(x, "coverage")
  out
}

# Hits: one row per document, so a report is often two rows.
mf_hits <- data.frame(
  cvrnummer = c("11111111", "11111111", "66666666", "22222222"),
  startdato = c("2024-01-01T00:00:00.000Z", "2024-01-01T00:00:00.000Z",
                "2023-07-01T00:00:00.000Z", "2022-01-01T00:00:00.000Z"),
  slutdato  = c("2024-12-31T00:00:00.000Z", "2024-12-31T00:00:00.000Z",
                "2025-06-30T00:00:00.000Z", "2022-12-31T00:00:00.000Z"),
  dokumentmimetype = c("application/pdf", "application/xml",
                       "application/xml", "application/xml"))

test_that("missing reports: finds the companies expected to file that did not", {
  m <- missing_rows(mf_reg, mf_hits, 2024, as_of = "2025-12-01")
  expect_s3_class(m, "tbl_df")
  expect_equal(m$cvr, c("22222222", "33333333", "66666666"))
  expect_equal(m$year, rep(2024L, 3))
  expect_equal(m$name, c("Mangler", "Ny sidste efteraar", "Omlagt regnskabsaar"))
  expect_equal(m$status[1], "UNDER TVANGSOPLOESNING")
  expect_equal(m$founded, as.Date(c("2010-01-01", "2023-09-01", "2010-01-01")))
  expect_equal(m$long_first_year, c(FALSE, TRUE, FALSE))
  expect_equal(m$long_period, c(FALSE, FALSE, TRUE))
  expect_equal(m$due, as.Date(rep("2025-05-31", 3)))
  expect_equal(m$overdue, rep(TRUE, 3))
  expect_true(all(m$missing & m$expected & !m$filed))

  cov <- attr(m, "coverage")
  expect_equal(cov$year, 2024L)
  expect_equal(cov$expected, 4L)
  expect_equal(cov$filed, 1L)
  expect_equal(cov$missing, 3L)
  expect_equal(cov$missing_overdue, 3L)
})

test_that("missing reports: says when a report is not yet due", {
  m <- missing_rows(mf_reg, mf_hits, 2024, as_of = as.Date("2025-05-31"))
  expect_equal(m$overdue, rep(FALSE, 3))
  expect_equal(attr(m, "coverage")$missing_overdue, 0L)
})

test_that("missing reports: takes the forms that file, or every form", {
  m <- missing_rows(mf_reg, mf_hits, 2024, form = 80, as_of = "2025-12-01")
  expect_equal(m$cvr, c("22222222", "66666666"))
  m <- missing_rows(mf_reg, mf_hits, 2024, form = NULL, as_of = "2025-12-01")
  expect_equal(m$cvr, c("22222222", "33333333", "44444444", "66666666"))
})

test_that("missing reports: reads a panel, and without a start no long_period", {
  p <- data.frame(cvr = c("11111111", "22222222"),
                  period_end = as.Date(c("2024-12-31", "2023-12-31")))
  m <- missing_rows(mf_reg, p, 2023:2024, as_of = "2025-12-01")
  expect_equal(m$cvr[m$year == 2024], c("22222222", "33333333", "66666666"))
  # closed in June 2024, so expected for 2023 and not for 2024
  expect_equal(m$cvr[m$year == 2023], c("11111111", "55555555", "66666666"))
  expect_true(all(is.na(m$long_period)))
  expect_equal(attr(m, "coverage")$expected, c(4L, 4L))
  expect_equal(attr(m, "coverage")$filed, c(1L, 1L))
})

test_that("missing reports: warns of a year the filings do not reach", {
  expect_warning(m <- missing_rows(mf_reg, mf_hits, 2023:2024),
                 "no report ending in the year 2023")
  expect_equal(attr(m, "coverage")$filed, c(0L, 1L))
})

test_that("missing reports: explains what it needs", {
  expect_error(missing_rows(mf_reg["lifespans"], mf_hits, 2024), "forms")
  expect_error(missing_rows(mf_reg[c("lifespans", "forms")], mf_hits, 2024),
               "statuses")
  expect_silent(missing_rows(mf_reg["lifespans"], mf_hits, 2024,
                                    form = NULL, exempt_status = NULL))
  expect_error(missing_rows(mf_reg, mf_hits, 2024, exempt_status = 1),
               "statuses as text")
  expect_error(missing_rows(mf_reg$lifespans, mf_hits, 2024), "register from")
  expect_error(missing_rows(mf_reg, "hits", 2024), "data frame")
  expect_error(missing_rows(mf_reg, mf_hits["dokumentmimetype"], 2024),
               "filings.*cvrnummer")
  expect_error(missing_rows(mf_reg, mf_hits, 2024, start = "begin"),
               "must name a column of .*filings")
  expect_error(missing_rows(mf_reg, mf_hits, "sidste aar"), "years")
  expect_error(missing_rows(mf_reg, mf_hits, 2024, form = "ApS"), "whole numbers")
})
