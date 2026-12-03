# The groupings the standard tables are cut by: the industry's section and
# Statistics Denmark's ten-group grouping, and the size class by employees.
# They are added as columns wherever the register is read, beside the code
# and the employment they come from.

# The DB07 section of each two-digit division. DB07 (NACE rev. 2) and DB25
# (NACE rev. 2.1) number their divisions alike and letter their sections
# differently: DB25 split DB07's J into J and K and moved every letter after
# it on by one, and dropped division 45 into 46 and 47. Read by the division,
# a DB25 code therefore falls in the DB07 section it belongs to, and a
# register that holds both nomenclatures at once -- as one does while
# companies are recoded from 2025 -- is grouped the same way throughout.
# Checked against the section of every division in both of Statistics
# Denmark's code lists (the brch package's copy of the DB07-DB25 key).
.SECTION_DIVISIONS <- list(
  A = 1:3, B = 5:9, C = 10:33, D = 35, E = 36:39, F = 41:43, G = 45:47,
  H = 49:53, I = 55:56, J = 58:63, K = 64:66, L = 68, M = 69:75, N = 77:82,
  O = 84, P = 85, Q = 86:88, R = 90:93, S = 94:96, T = 97:98, U = 99)

# Statistics Denmark's ten-group industry grouping (10-grupperingen), from
# the DB07 sections; 11 is an industry not stated. Non-ASCII as escapes.
.INDUSTRY_GROUPS <- c(
  "1 Landbrug, skovbrug og fiskeri",
  "2 Industri, r\u00e5stofindvinding og forsyningsvirksomhed",
  "3 Bygge og anl\u00e6g",
  "4 Handel og transport mv.",
  "5 Information og kommunikation",
  "6 Finansiering og forsikring",
  "7 Ejendomshandel og udlejning",
  "8 Erhvervsservice",
  "9 Offentlig administration, undervisning og sundhed",
  "10 Kultur, fritid og anden service",
  "11 Uoplyst aktivitet")
.SECTION_GROUP <- c(A = 1, B = 2, C = 2, D = 2, E = 2, F = 3, G = 4, H = 4,
                    I = 4, J = 5, K = 6, L = 7, M = 8, N = 8, O = 9, P = 9,
                    Q = 9, R = 10, S = 10, T = 10, U = 10, X = 11)

# The section of each industry code, by its first two digits: dots and
# spaces are ignored, 999999 is the register's "not stated" (X), and a code
# that is not six digits, or whose division is no division, is NA.
.industry_section <- function(code) {
  key <- gsub("[^0-9]", "", as.character(code))
  div <- suppressWarnings(as.integer(substr(key, 1, 2)))
  lookup <- rep(names(.SECTION_DIVISIONS), lengths(.SECTION_DIVISIONS))
  s <- lookup[match(div, unlist(.SECTION_DIVISIONS, use.names = FALSE))]
  s[key == "999999"] <- "X"
  s[nchar(key) != 6] <- NA
  s
}

.industry_group <- function(section) {
  factor(.INDUSTRY_GROUPS[.SECTION_GROUP[section]], levels = .INDUSTRY_GROUPS)
}

# The size classes by employees: the ones Eurostat's business demography
# uses, with 10 and over split at 50. CVR's interval codes (ANTAL_2_4,
# ANTAL_20_49, ...) never straddle a boundary, so a company whose exact
# number is withheld still has a class.
.SIZE_CLASSES <- c("0", "1-4", "5-9", "10-49", "50+")
.SIZE_FROM <- c(0, 1, 5, 10, 50)

.size_class <- function(employees, interval = NULL) {
  cls <- findInterval(employees, .SIZE_FROM)
  if (!is.null(interval)) {
    n <- regmatches(interval, gregexpr("[0-9]+", interval))
    lo <- suppressWarnings(as.numeric(vapply(n, function(v) v[1], "")))
    hi <- suppressWarnings(as.numeric(vapply(n, function(v) v[2], "")))
    from_interval <- ifelse(findInterval(lo, .SIZE_FROM) == findInterval(hi, .SIZE_FROM),
                            findInterval(lo, .SIZE_FROM), NA)
    cls[is.na(cls)] <- from_interval[is.na(cls)]
  }
  cls[!is.na(cls) & cls < 1] <- NA
  factor(.SIZE_CLASSES[cls], levels = .SIZE_CLASSES)
}

# Age in whole years, as business demography counts it: the year less the
# year the company was founded, its first life span began. A company is 0 in
# the year it is founded. The classes are those of the OECD's DynEmp
# project, which is where age, rather than size, was shown to be what goes
# with growth.
.AGE_CLASSES <- c("0", "1-2", "3-5", "6-10", "11+")
.AGE_FROM <- c(0, 1, 3, 6, 11)

.age <- function(L, cvr, year) {
  born <- .founded(L)[as.character(cvr)]
  a <- as.integer(year) - as.integer(format(as.Date(unname(born)), "%Y"))
  a[!is.na(a) & a < 0] <- NA
  a
}

.age_class <- function(age) {
  factor(.AGE_CLASSES[findInterval(age, .AGE_FROM)], levels = .AGE_CLASSES)
}
