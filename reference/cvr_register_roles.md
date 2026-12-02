# The people around a company, year by year

The `roles` and `owners` tables of
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md)
for given years: the board, the management, the auditors and the owners
each company had, one row per company, year and person. Pass several
years, such as `2020:2024`, and every year comes in one table, with
`year` saying which one a row belongs to.

## Usage

``` r
cvr_register_roles(
  register,
  year,
  at = c("end", "start", "during"),
  body = NULL
)

cvr_register_owners(register, year, at = c("end", "start", "during"))
```

## Arguments

- register:

  A list of tables from
  [`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md),
  built with `tables = "all"` or with `"roles"` or `"owners"` among the
  tables.

- year:

  The years, such as `2024` or `2020:2024`.

- at:

  Which spells count: those in force at the `"end"` of the year
  (default), at its `"start"`, or on any day `"during"` it.

- body:

  Optional names of bodies, such as `"Bestyrelse"`, matched on
  `body_name` without regard to case. `NULL` keeps every body.

## Value

A tibble with one row per company, year and spell: `cvr`, `year`, then
the columns of the `roles` or `owners` table, sorted by `cvr` and
`year`.

## Why these are tables of their own

[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)
and
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md)
give one row per company and year, and add the register as columns: the
name, the address, the legal form. A company has many people at once, so
its board and its owners cannot be a column. These functions give them
as rows instead, keyed by `cvr` and `year`, so they can be counted per
company and year and joined to those tables on the same two columns.

## Which day

A year is 1 January to 31 December, as in
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md).
`at` decides which spells count:

- `"end"` (default): the ones in force on 31 December – the board and
  the owners at the end of the year, the day
  [`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md)
  reads the register on.

- `"start"`: the ones in force on 1 January.

- `"during"`: every spell in force on at least one day of the year. A
  member who left in March and one who joined in May both count, and a
  person whose role or share changed during the year has a row for each.

A spell without a start date is taken to have begun before the year, and
one without an end date to be still running.

## Roles

`body_name` is the body a role sits in, as the register names it, such
as *Bestyrelse*, *Direktion* or *Revision*, and `role` the function in
it, such as `FORMAND` or `BESTYRELSESMEDLEM`. `body` keeps only the
bodies named, matched on `body_name` without regard to case.
`table(register$roles$body_name)` shows what the register holds.

## Owners

`share` and `voting_share` are the lower bound of the band the owner
reported in, as in
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md):
`0.3333` is at least a third and less than a half. An owner that is
itself a company has its CVR number in `owner_cvr`. Beneficial owners
(*reelle ejere*) have not been public since 1 September 2025, so a
register fetched after that date has only the legal owners.

Both tables name private persons. Fetch and keep them where there is a
reason to, and do not pass the names on casually.

## See also

[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md)
for the tables themselves, and
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)
for the companies of a year.

Other cvr_register:
[`cvr_missing_filings()`](https://dataniel.github.io/cvrr/reference/cvr_missing_filings.md),
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_query()`](https://dataniel.github.io/cvrr/reference/cvr_register_query.md),
[`cvr_register_search()`](https://dataniel.github.io/cvrr/reference/cvr_register_search.md),
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md),
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)

## Examples

``` r
if (FALSE) { # \dontrun{
register <- cvr_register_query(postcode = 3900:3999, tables = "all") |>
  cvr_register_search() |>
  cvr_register_tables("all")

# The boards at the end of each year
board <- cvr_register_roles(register, 2020:2024, body = "Bestyrelse")

# Board members per company and year, beside the register
n <- aggregate(unit_number ~ cvr + year, board,
               function(x) length(unique(x)))
y <- merge(cvr_register_years(register, 2020:2024), n,
           by = c("cvr", "year"), all.x = TRUE)

# People on more than one board in a year
seats <- aggregate(cvr ~ unit_number + year, board,
                   function(x) length(unique(x)))
seats[seats$cvr > 1, ]

# Parent companies at the end of each year
o <- cvr_register_owners(register, 2020:2024)
o[!is.na(o$owner_cvr), c("cvr", "year", "owner_cvr", "share")]
} # }
```
