# Companies registered in a year

The register for a year: every company that was registered at some point
in it, or the ones registered on its first or its last day, one row per
company and year. Each row says when in the year the company existed,
whether it was there all year, whether it was founded or ceased in it,
and how the register stood for it.

## Usage

``` r
cvr_register_years(register, year, when = c("during", "start", "end"))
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

## Value

A tibble with one row per company and year: `cvr`, `year`, then

- `first_day`, `last_day`: the first and the last day of the year the
  company was registered,

- `days`: the number of days it was registered,

- `active_all_year`: registered every day of the year,

- `new`: founded in the year – its first life span began in it,

- `ceased`: registered in the year, and not on its last day,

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
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md)

## Examples

``` r
if (FALSE) { # \dontrun{
register <- cvr_register(cvr_register_fetch(postcode = 3900:3999, year = 2025))

y <- cvr_register_years(register, 2025)
table(new = y$new, ceased = y$ceased)

# The register at the start and at the end of the year
nrow(cvr_register_years(register, 2025, when = "start"))
nrow(cvr_register_years(register, 2025, when = "end"))
} # }
```
