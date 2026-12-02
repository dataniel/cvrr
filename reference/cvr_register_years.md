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
  at = c("during", "start", "end"),
  cvr = NULL,
  start = NULL,
  end = NULL
)
```

## Arguments

- register:

  A list of tables from
  [`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md),
  with `lifespans` among them.

- year:

  Either years, such as `2025` or `2015:2024`, or a data frame of
  filings with a CVR number and an accounting period on each row.

- at:

  Which companies, and the day the register is read: `"during"`,
  `"start"` or `"end"` of the year. See the sections above.

- cvr, start, end:

  The columns of `year` holding the CVR number and the period, when it
  is a data frame. By default the first of `cvr` and `cvrnummer`, of
  `period_start` and `startdato`, and of `period_end` and `slutdato`
  that it has – the names in a panel and in the hits.

## Value

With years, a tibble with one row per company and year: `cvr`, `year`,
then

- `first_day`, `last_day`: the first and the last day of the year the
  company was registered,

- `days`: the number of days it was registered,

- `active_all_year`: registered every day of the year,

- `new`: founded in the year – its first life span began in it,

- `ceased`: registered in the year, and not on its last day,

and the register's columns, as in
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md).
With a data frame, the data frame with `registered` and the same columns
added, row for row, each measured over the row's own period. A row whose
company was not registered on the days `at` asks for has `registered`
`FALSE` and the register's columns `NA`; `days` 0 says it was not
registered in the period at all.

## The year

A year is 1 January to 31 December. That is the window
[`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md)
uses for the annual reports of a year – the accounting periods that end
in it – and the year every function after it reads from `period_end`. So
`year = 2025` here and the reports of 2025 belong to the same year.

## Which companies

`at` decides who is counted and on which day the register is read:

- `"during"` (default): every company registered on at least one day of
  the year – the population for business demography, where a company
  founded in May and one closed in March both count. The register is
  read on the last day of the year the company existed.

- `"start"`: the companies registered on 1 January (*primo*), read on
  that day.

- `"end"`: the companies registered on 31 December (*ultimo*), read on
  that day.

## Beside the accounts

For a statistic built on the annual reports, the population is the
companies that filed, not the register. Pass the filings instead of
years – a panel from
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md),
or the hits from
[`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md) –
and each row is measured over its own accounting period, which need not
be a calendar year: one from 1 July 2024 to 30 June 2025 is a report of
2025, and "all year" means all of that period. `at` then decides the day
the register is read: the last day of the period the company existed,
the period's first, or its last. No row is dropped; `registered` says
whether the company was registered on the days `at` asks for.

A company is registered while one of its life spans runs (the
`lifespans` table of
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md)).
The register is read as in
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md).

## See also

[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md)
for one date, and the `year` of
[`cvr_register_query()`](https://dataniel.github.io/cvrr/reference/cvr_register_query.md)
to fetch only the companies of a year.

Other cvr_register:
[`cvr_missing_filings()`](https://dataniel.github.io/cvrr/reference/cvr_missing_filings.md),
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_query()`](https://dataniel.github.io/cvrr/reference/cvr_register_query.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md),
[`cvr_register_search()`](https://dataniel.github.io/cvrr/reference/cvr_register_search.md),
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md)

## Examples

``` r
if (FALSE) { # \dontrun{
register <- cvr_register_query(postcode = 3900:3999, year = 2025) |>
  cvr_register_search() |>
  cvr_register_tables()

y <- cvr_register_years(register, year = 2025)
table(new = y$new, ceased = y$ceased)

# The register at the start and at the end of the year
nrow(cvr_register_years(register, 2025, at = "start"))
nrow(cvr_register_years(register, 2025, at = "end"))

# The companies that filed for 2025, over their own accounting years
hits <- cvr_query(greenland_cvrs, "2025-01-01", "2025-12-31") |>
  cvr_search(contact = "you@example.com") |>
  cvr_hits()
f <- cvr_register_years(register, hits[!duplicated(hits[c("cvrnummer", "slutdato")]), ])
table(f$registered, f$industry_code)
} # }
```
