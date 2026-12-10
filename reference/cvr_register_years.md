# Companies registered in a year

The register for a year: every company that was registered at some point
in it, or the ones registered on its first or its last day, one row per
company and year. Each row says when in the year the company existed,
whether it was there all year, whether it was founded or ceased in it,
and how the register stood for it.

## Usage

``` r
cvr_register_years(
  register,
  year,
  when = c("during", "start", "end"),
  postcode = NULL
)
```

## Arguments

- register:

  A register from
  [`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md).

- year:

  The years, such as `2025` or `2015:2024`.

- when:

  Which companies, and the day the register is read: `"during"`,
  `"start"` or `"end"` of the year. See the section above.

- postcode:

  Optional postcodes, such as `3900:3999` for Greenland: a company
  counts only while its address is at one of them. `NULL` counts every
  company in the register. See the section *An area*.

## Value

A tibble with one row per company and year: `cvr`, `year`, then

- `first_day`, `last_day`: the first and the last day of the year the
  company was registered,

- `days`: the number of days it was registered,

- `active_all_year`: registered every day of the year,

- `new`: founded in the year – its first life span began in it,

- `ceased`: registered in the year, and nowhere on its last day,

- `entry`: how it came after 1 January – `"founded"`, `"moved_in"` or
  `"reregistered"` – or `NA`,

- `exit`: how it left before 31 December – `"ceased"` or `"moved_out"` –
  or `NA`,

- `age`: the year less the year the company was founded, 0 in its first
  year, and `age_class`: `0`, `1-2`, `3-5`, `6-10` or `11+`, the classes
  of the OECD's DynEmp project,

and the register's columns, as in
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md).

## The year

A year is 1 January to 31 December. That is the window
[`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md)
uses for the annual reports of a year – the accounting periods that end
in it – and the year every function after it reads from `period_end`. So
`year = 2025` here and the reports of 2025 belong to the same year.

## Which companies

`when` decides who is counted and on which day the register is read:

- `"during"` (default): every company registered on at least one day of
  the year – the population for business demography, where a company
  founded in May and one closed in March both count. The register is
  read on the last day of the year the company existed.

- `"start"`: the companies registered on 1 January (*primo*), read on
  that day.

- `"end"`: the companies registered on 31 December (*ultimo*), read on
  that day.

A company is registered while one of its life spans runs (the
`lifespans` table of
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md)).
The register is read as in
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md).
For the companies that filed, each over its own accounting period, use
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
on the filings instead.

## An area

A fetch by postcode finds every company that has *ever* had an address
there, so that one that moved away is not lost. Counted by its life
spans alone, such a company is in the area every year it exists: one
that moved from Nuuk to Aarhus in 2019 is still Greenlandic in 2024.
With `postcode`, a company counts only while it is registered with an
address at one of the postcodes, and everything above – who is counted,
`days`, `active_all_year`, the day the register is read – is about its
time there. A company's first known address is taken to hold from its
founding, since the register can date it some days later.

## Coming and going

The companies on 31 December are those on 1 January, plus the ones that
came after it, less the ones that left before the end. `entry` and
`exit` say how, and the count adds up exactly, year by year:

    y <- cvr_register_years(register, 2020:2024, postcode = 3900:3999)
    table(y$year, y$entry)   # founded, moved_in, reregistered
    table(y$year, y$exit)    # ceased, moved_out

`entry` is `NA` for a company that was there on 1 January, and is read
on the day it came: registered elsewhere the day before, it `moved_in`;
otherwise it was `founded`, or `reregistered` when a life span after its
first began. `exit` is `NA` for a company there on 31 December, and is
read on the day after it left: still registered, it `moved_out`;
otherwise it `ceased`. A company that came and left in the same year has
both.

`new` and `ceased` are about the company, not the population: founded in
the year, and registered in it but nowhere on 31 December. They differ
from `entry` and `exit` for a company that moved, and for one founded on
1 January, which is new but was there on 1 January, and so has no
`entry`.

## See also

[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md)
for one date,
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
for periods of your own, and the `year` of
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md)
to fetch only the companies of a year.

Other cvr_register:
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md),
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_demography()`](https://dataniel.github.io/cvrr/reference/cvr_register_demography.md),
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md),
[`cvr_register_screen()`](https://dataniel.github.io/cvrr/reference/cvr_register_screen.md)

## Examples

``` r
if (FALSE) { # \dontrun{
register <- cvr_register(cvr_register_fetch(postcode = 3900:3999, year = 2025))

y <- cvr_register_years(register, 2025)
table(new = y$new, ceased = y$ceased)

# The register at the start and at the end of the year
nrow(cvr_register_years(register, 2025, when = "start"))
nrow(cvr_register_years(register, 2025, when = "end"))

# Only the years each company was in Greenland, and how they came and went
g <- cvr_register_years(register, 2025, postcode = 3900:3999)
table(g$entry, useNA = "ifany")
table(g$exit, useNA = "ifany")
} # }
```
