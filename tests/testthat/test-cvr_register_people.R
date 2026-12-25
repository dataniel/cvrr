per <- function(from, to = NULL) list(gyldigFra = from, gyldigTil = to)
val <- function(v, from, to = NULL) list(vaerdi = v, periode = per(from, to))

role <- function(id, name, body, ...)
  list(deltager = list(enhedsNummer = id, enhedstype = "PERSON",
                       navne = list(list(navn = name, periode = per("2000-01-01")))),
       organisationer = list(list(
         hovedtype = "LEDELSESORGAN",
         organisationsNavn = list(list(navn = body, periode = per("2000-01-01"))),
         medlemsData = list(list(attributter = list(
           list(type = "FUNKTION", vaerdier = list(...))))))))

share <- function(id, name, ..., type = "PERSON", key = NULL)
  list(deltager = list(enhedsNummer = id, enhedstype = type,
                       forretningsnoegle = key,
                       navne = list(list(navn = name, periode = per("2000-01-01")))),
       organisationer = list(list(
         hovedtype = "REGISTER",
         organisationsNavn = list(list(navn = "EJERREGISTER", periode = per("2000-01-01"))),
         medlemsData = list(list(attributter = list(
           list(type = "EJERANDEL_PROCENT", vaerdier = list(...))))))))

pp_reg <- .register_tables(list(
  list(cvrNummer = 22222222, deltagerRelation = list(
    role(1, "Anna", "Bestyrelse", val("FORMAND", "2015-01-01")),
    role(2, "Bo", "Direktion", val("DIREKTOER", "2015-01-01")))),
  list(cvrNummer = 11111111, deltagerRelation = list(
    # member until March 2021, chair from then on
    role(1, "Anna", "Bestyrelse",
         val("BESTYRELSESMEDLEM", "2018-01-01", "2021-03-31"),
         val("FORMAND", "2021-04-01")),
    # joined in May 2021
    role(3, "Cai", "Bestyrelse", val("BESTYRELSESMEDLEM", "2021-05-01")),
    # left on 31 December 2021: there at the end of that year, not the next
    role(4, "Dan", "Bestyrelse", val("BESTYRELSESMEDLEM", NULL, "2021-12-31")),
    share(5, "Holding ApS", val("1", "2020-01-01", "2021-06-30"),
          type = "VIRKSOMHED", key = 33333333),
    share(6, "Eva", val("0.5", "2021-07-01"))))
), "all")

test_that("cvr_register_roles() gives the roles at the end of each year", {
  r <- cvr_register_roles(pp_reg, 2021:2022)
  expect_equal(names(r)[1:2], c("cvr", "year"))
  expect_equal(r$cvr, c(rep("11111111", 5), rep("22222222", 4)))
  expect_equal(r$year, c(2021, 2021, 2021, 2022, 2022, 2021, 2021, 2022, 2022))
  a <- r[r$cvr == "11111111", ]
  expect_equal(a$participant_name[a$year == 2021], c("Anna", "Cai", "Dan"))
  expect_equal(a$participant_name[a$year == 2022], c("Anna", "Cai"))
  expect_equal(a$role[a$participant_name == "Anna"], c("FORMAND", "FORMAND"))
  expect_s3_class(r, "tbl_df")
})

test_that("cvr_register_roles() reads the start of the year, or all of it", {
  s <- cvr_register_roles(pp_reg, 2021, when = "start", body = "Bestyrelse")
  expect_equal(s$participant_name[s$cvr == "11111111"], c("Anna", "Dan"))
  expect_equal(s$role[s$participant_name == "Anna" & s$cvr == "11111111"],
               "BESTYRELSESMEDLEM")

  d <- cvr_register_roles(pp_reg, 2021, when = "during", body = "Bestyrelse")
  d <- d[d$cvr == "11111111", ]
  expect_equal(nrow(d), 4)                   # Anna twice: member, then chair
  expect_equal(sort(unique(d$participant_name)), c("Anna", "Cai", "Dan"))
})

test_that("cvr_register_roles(body) keeps the bodies named, whatever the case", {
  b <- cvr_register_roles(pp_reg, 2022, body = "bestyrelse")
  expect_true(all(b$body_name == "Bestyrelse"))
  expect_equal(nrow(cvr_register_roles(pp_reg, 2022, body = "Direktion")), 1)
  expect_equal(nrow(cvr_register_roles(pp_reg, 2022, body = "Ingen")), 0)
})

test_that("cvr_register_owners() gives the owners of each year", {
  o <- cvr_register_owners(pp_reg, 2020:2022)
  expect_equal(o$year, c(2020, 2021, 2022))
  expect_equal(o$owner_name, c("Holding ApS", "Eva", "Eva"))
  expect_equal(o$owner_cvr, c("33333333", NA, NA))

  d <- cvr_register_owners(pp_reg, 2021, when = "during")
  expect_equal(d$share, c(1, 0.5))
})

test_that("a spell without a start has always run; a year before the rest is empty", {
  r <- cvr_register_roles(pp_reg, 1990)
  expect_equal(r$participant_name, "Dan")
  o <- cvr_register_owners(pp_reg, 1990)
  expect_equal(nrow(o), 0)
  expect_true(all(c("cvr", "year", "share", "valid_from") %in% names(o)))
})

test_that("cvr_register_roles() and _owners() explain what they need", {
  no_people <- pp_reg[c("names", "lifespans")]
  expect_error(cvr_register_roles(no_people, 2021), "no .*roles.* table")
  expect_error(cvr_register_owners(no_people, 2021), "no .*owners.* table")
  expect_error(cvr_register_roles(pp_reg$roles, 2021), "register from")
  expect_error(cvr_register_roles(pp_reg, "last year"), "must be years")
  expect_error(cvr_register_roles(pp_reg, 2021, when = "midway"), "`when` must be one of")
  expect_error(cvr_register_roles(pp_reg, 2021, body = 1), "names of bodies")
})
