# The register as it stood on a date

Reads the tables from
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md)
at given dates: the name, address, legal form, industry and status in
force, whether the company existed, and its employment that year. It is
how the register meets the accounts – a panel from
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
has a `cvr` and a `period_end` on every row, and the register is read as
it stood on that day.

## Usage

``` r
cvr_register_at(register, at, date = "period_end")
```

## Arguments

- register:

  A list of tables from
  [`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md).
  Only the tables in it are read, so a register built with
  `tables = "industries"` adds only the industry.

- at:

  Either a single date, for a snapshot of every company in the register,
  or a data frame with a `cvr` column and a date column, such as a
  panel.

- date:

  The name of the date column in `at`, when `at` is a data frame.

## Value

With a data frame, `at` with the register's columns added, row for row
and in the same order. A column whose name `at` already uses – a panel
has its own `name` and `form` – is added with a `register_` prefix. With
a single date, a tibble with one row per company: `cvr`, `date`, and the
same columns. Where no spell covers a date, the columns are `NA`;
`alive` is `FALSE`.

## Details

A spell is in force on a date when it began on or before it and has not
ended before it. Where the register holds two spells of the same kind
that both cover the date, the one that began last wins. Employment is
matched by calendar year: the year of the date.

Roles and owners are not read: a company has many people at once, and
they belong in tables of their own, not in a column.

## See also

[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md),
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)

Other cvr_register:
[`cvr_missing_filings()`](https://dataniel.github.io/cvrr/reference/cvr_missing_filings.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_query()`](https://dataniel.github.io/cvrr/reference/cvr_register_query.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md),
[`cvr_register_search()`](https://dataniel.github.io/cvrr/reference/cvr_register_search.md),
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md),
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)

## Examples

``` r
if (FALSE) { # \dontrun{
register <- cvr_register_query(postcode = 3900:3999) |>
  cvr_register_search() |>
  cvr_register_tables()

# Every company as it stood at the end of 2023
cvr_register_at(register, "2023-12-31")

# The register on the day each accounting year ended
p <- xbrl_panel(read_xbrl("materiale/xbrl"))
p <- cvr_register_at(register, p)
table(p$industry_code, p$alive)
} # }
```
