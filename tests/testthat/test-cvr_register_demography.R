# Offline: registers built from records in the shape cvr-permanent returns.

per <- function(from, to = NULL) list(gyldigFra = from, gyldigTil = to)
addr <- function(pn, from, to = NULL)
  list(postnummer = pn, landekode = if (pn >= 3900) "GL" else "DK",
       periode = per(from, to))
dm_co <- function(cvr, lives, addresses, industry = "561010", employment = list())
  list(cvrNummer = cvr,
       navne = list(list(navn = paste("Virksomhed", cvr), periode = per("2000-01-01"))),
       livsforloeb = lapply(lives, function(l) list(periode = do.call(per, as.list(l)))),
       beliggenhedsadresse = addresses,
       hovedbranche = list(list(branchekode = industry, branchetekst = "x",
                                periode = per("2000-01-01"))),
       aarsbeskaeftigelse = employment)
emp <- function(year, n = NULL, interval = NULL)
  list(aar = year, antalAnsatte = n, intervalKodeAntalAnsatte = interval)

dm_reg <- .register_tables(list(
  # restaurants in Nuuk all along, three employees
  dm_co(11111111, list("2010-01-01"), list(addr(3900, "2010-01-01")),
        employment = list(emp(2025, 3))),
  # founded in Nuuk on 1 January 2025: new, though there on 1 January
  dm_co(22222222, list("2025-01-01"), list(addr(3900, "2025-01-01")),
        industry = "620100", employment = list(emp(2025, interval = "ANTAL_20_49"))),
  # moved in from Aarhus in June
  dm_co(33333333, list("2015-01-01"), list(addr(8000, "2015-01-01", "2025-05-31"),
                                           addr(3900, "2025-06-01")),
        industry = "620100"),
  # ceased in Nuuk in August
  dm_co(44444444, list(c("2010-01-01", "2025-08-31")), list(addr(3900, "2010-01-01"))),
  # moved out to Aarhus in April
  dm_co(55555555, list("2010-01-01"), list(addr(3900, "2010-01-01", "2025-03-31"),
                                           addr(8000, "2025-04-01"))),
  # founded in May, an industry not stated
  dm_co(66666666, list("2025-05-01"), list(addr(3900, "2025-05-01")),
        industry = "999999")
), c("names", "lifespans", "addresses", "industries", "employment"))
gl <- 3900:3999

test_that("the industry section is read from the division, alike for DB07 and DB25", {
  expect_equal(.industry_section(c("011100", "01.11.00", "620100", "641100",
                                   "999999", "990000", "451100", NA, "62", "000000")),
               c("A", "A", "J", "K", "X", "U", "G", NA, NA, NA))
  # every division of both nomenclatures has a section, and no division two
  expect_equal(anyDuplicated(unlist(.SECTION_DIVISIONS)), 0L)
  g <- .industry_group(c("A", "C", "J", "K", "N", "X", NA))
  expect_s3_class(g, "factor")
  expect_equal(as.integer(g), c(1L, 2L, 5L, 6L, 8L, 11L, NA))
})

test_that("the size class comes from the exact number, or from the interval", {
  s <- .size_class(c(0, 3, 7, 49, 50, NA, NA, NA, NA),
                   c(NA, NA, NA, NA, NA, "ANTAL_2_4", "ANTAL_20_49",
                     "ANTAL_1000_999999", NA))
  expect_equal(as.character(s), c("0", "1-4", "5-9", "10-49", "50+", "1-4",
                                  "10-49", "50+", NA))
  expect_equal(levels(s), c("0", "1-4", "5-9", "10-49", "50+"))
  # an interval that straddles a class says nothing
  expect_true(is.na(.size_class(NA, "ANTAL_1_9")))
})

test_that("the register's years carry the groups", {
  y <- cvr_register_years(dm_reg, 2025, postcode = gl)
  expect_true(all(c("industry_section", "industry_group", "size_class") %in% names(y)))
  expect_equal(as.character(y$size_class[y$cvr == "22222222"]), "10-49")
  expect_equal(y$industry_section[y$cvr == "66666666"], "X")
})

test_that("cvr_register_demography() counts a year, and the count adds up", {
  d <- cvr_register_demography(dm_reg, 2025, postcode = gl)
  expect_equal(nrow(d), 1)
  expect_equal(d$active, 6L)
  expect_equal(d$start, 3L)          # 11111111, 44444444, 55555555
  expect_equal(d$founded, 2L)        # 22222222 on 1 January, 66666666
  expect_equal(d$moved_in, 1L)
  expect_equal(d$reregistered, 0L)
  expect_equal(d$ceased, 1L)
  expect_equal(d$moved_out, 1L)
  expect_equal(d$end, 4L)
  expect_equal(d$end, d$start + d$founded + d$moved_in + d$reregistered -
                 d$ceased - d$moved_out)
  expect_equal(d$birth_rate, 2 / 6)
  expect_equal(d$death_rate, 1 / 6)
})

test_that("cvr_register_demography(by) counts each group, and every group adds up", {
  d <- cvr_register_demography(dm_reg, 2024:2025, by = "industry_group",
                               postcode = gl)
  expect_named(d, c("year", "industry_group", .DEMOGRAPHY_COUNTS))
  expect_s3_class(d$industry_group, "factor")
  expect_equal(d$end, d$start + d$founded + d$moved_in + d$reregistered -
                 d$ceased - d$moved_out)
  d25 <- d[d$year == 2025, ]
  expect_equal(as.integer(d25$industry_group), c(4L, 5L, 11L))
  expect_equal(d25$active, c(3L, 2L, 1L))
  expect_equal(sum(d25$active), cvr_register_demography(dm_reg, 2025, postcode = gl)$active)

  # a missing value is a group of its own
  s <- cvr_register_demography(dm_reg, 2025, by = "size_class", postcode = gl)
  expect_equal(as.character(s$size_class), c("1-4", "10-49", NA))
  expect_equal(sum(s$active), 6L)
})

test_that("cvr_register_demography() with nothing to count gives its columns", {
  d <- cvr_register_demography(dm_reg, 2025, by = "industry_group", postcode = 1000)
  expect_equal(nrow(d), 0)
  expect_named(d, c("year", "industry_group", .DEMOGRAPHY_COUNTS))
})

test_that("cvr_register_demography() explains what it needs", {
  expect_error(cvr_register_demography(dm_reg[c("names", "lifespans")], 2025,
                                       by = "industry_group"), "industries")
  expect_error(cvr_register_demography(dm_reg, 2025, by = 1), "names of columns")
  expect_error(cvr_register_demography(dm_reg, 2025, by = "active"), "counts")
  expect_error(cvr_register_demography(dm_reg, "i aar"), "years")
})

test_that("age is years since founding, in the OECD's classes", {
  expect_equal(as.character(.age_class(c(0, 1, 2, 3, 5, 6, 10, 11, 40, NA))),
               c("0", "1-2", "1-2", "3-5", "3-5", "6-10", "6-10", "11+", "11+", NA))
  y <- cvr_register_years(dm_reg, 2025, postcode = gl)
  expect_equal(y$age[y$cvr == "11111111"], 15L)
  expect_equal(y$age[y$cvr == "22222222"], 0L)
  expect_equal(as.character(y$age_class[y$cvr == "33333333"]), "6-10")
  d <- cvr_register_demography(dm_reg, 2025, by = "age_class", postcode = gl)
  expect_equal(as.character(d$age_class), c("0", "6-10", "11+"))
  expect_equal(d$founded, c(2L, 0L, 0L))

  j <- cvr_register_join(data.frame(cvr = "11111111", period_end = as.Date("2020-12-31")),
                         dm_reg)
  expect_equal(j$age, 10L)
})
