# The register beside your own data

Adds the register to a data frame with a CVR number and a period or a
date on each row – a panel from
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md),
the hits from
[`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md),
or a list of your own – row for row and in the same order. It is how the
register meets the accounts: each row is read as the register stood for
that company on that row's own day.

## Usage

``` r
cvr_register_join(
  x,
  register,
  when = c("end", "start", "during"),
  cvr = NULL,
  start = NULL,
  end = NULL
)
```

## Arguments

- x:

  A data frame with a CVR number and a period or a date on each row.

- register:

  A register from
  [`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md).

- when:

  The day each row is read on: the `"end"` of its period, its `"start"`,
  or the last day `"during"` it the company was registered. See the
  section above.

- cvr, start, end:

  The columns of `x` holding the CVR number and the period. By default
  the first of `cvr` and `cvrnummer`, of `period_start` and `startdato`,
  and of `period_end` and `slutdato` that it has – the names in a panel
  and in the hits.

## Value

`x` with `registered`, the columns of
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)
that describe the period (`first_day`, `last_day`, `days`,
`active_all_year`, `new`, `ceased`, `entry`, `exit`), each measured over
the row's own period, `age` and `age_class` in the year the period ends,
and the register's columns, as in
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md).
A column whose name `x` already uses – a panel has its own `name` and
`form` – is added with a `register_` prefix, so the two can be compared.

## Which day

A row's period is its accounting period, which need not be a calendar
year: one from 1 July 2024 to 30 June 2025 is a report of 2025. `when`
decides the day the register is read and what `registered` asks:

- `"end"` (default): the last day of the period. `registered` says the
  company was registered on it.

- `"start"`: the first day of the period, likewise.

- `"during"`: the last day of the period the company was registered.
  `registered` says it was registered on at least one day of it.

No row is dropped. Where the company was not registered on the days
`when` asks for, `registered` is `FALSE` and the register's columns are
`NA`: a name or an address that outlived the company is not read. A
filing outside every life span the register knows is worth a look: it is
either a register gap or the wrong CVR number.

## Without a start

With `when = "end"`, `x` needs only a CVR number and a date, and `end`
can name any date column. The columns that describe the period –
`first_day`, `last_day`, `days`, `active_all_year`, `new`, `ceased`,
`entry` and `exit` – are then left out, since there is no period to
describe.

## See also

[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md)
for every company on one date, and
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md)
for the companies that should have filed.

Other cvr_register:
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md),
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_demography()`](https://dataniel.github.io/cvrr/reference/cvr_register_demography.md),
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md),
[`cvr_register_screen()`](https://dataniel.github.io/cvrr/reference/cvr_register_screen.md),
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)

## Examples

``` r
if (FALSE) { # \dontrun{
register <- cvr_register(cvr_register_fetch(postcode = 3900:3999))

# The register on the day each accounting year ended
p <- xbrl_panel(read_xbrl("materiale/xbrl")) |>
  cvr_register_join(register)
table(p$industry_code, p$registered)
table(filing = p$form, register = p$form_code, useNA = "ifany")

# The register on dates of your own
visits |>
  cvr_register_join(register, end = "visit_date")
} # }
```
