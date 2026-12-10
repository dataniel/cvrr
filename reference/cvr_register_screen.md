# Screen the register for what does not hold together

Runs a set of checks over a register from
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md)
and returns what they found, one row per finding, ranked so that the
ones that change a count come first. It is the question to ask of a pull
before building a statistic on it: where does the register leave a hole,
contradict itself, or hold something the other functions quietly pass
over?

The other functions read the register as it is. A registered company
with no legal form on a day gets `NA`, a spell that ends before it
begins is left out, and of two spells that cover the same day the one
that began last is read. Each is the right reading of a single day, and
each changes a count without saying so: a company without a form on 31
December is never `expected` to file in
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
so it can never be missing either. This function says how often it
happens, and where.

## Usage

``` r
cvr_register_screen(
  register,
  what = c("gap", "spell", "status", "address", "employment", "lifespans")
)
```

## Arguments

- register:

  A register from
  [`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md).
  It needs `lifespans`; each check uses the tables it names above.

- what:

  Which checks to run: any of `"gap"`, `"spell"`, `"status"`,
  `"address"`, `"employment"` and `"lifespans"`. All of them by default.

## Value

A tibble with one row per finding, most severe and longest first: `cvr`,
`name` (the latest), `check`, `table` (the register table the finding is
in), `finding`, `from` and `to` (the days it covers; `to` is `NA` for
one still open), `days` (counted up to the day the register was fetched
for an open one) and `severity`. Count it with
`table(s$check, s$severity)`, or by year with `format(s$from, "%Y")`.

## What it looks for

`check` names the kind of finding:

- `"gap"` – days the company was registered with no spell in force in a
  table: no legal form, no address, no industry, no status, no name. On
  those days the table's columns are `NA` in every other function. A gap
  still open on the day the register was fetched has `to` `NA`.

- `"spell"` – a spell that ends before it begins, and is therefore never
  read; or two spells of a table with different values that cover the
  same days, of which only the one that began last is read.

- `"status"` – the status says the company is dissolved (`OPLØST`,
  `TVANGSOPLØST`, `OPHØRT`, `SLETTET`) for more than a day of a life
  span; or a life span has ended for good while the status after it is
  still `NORMAL`.

- `"address"` – an address in Denmark or Greenland with no postcode,
  which the `postcode` of
  [`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)
  cannot place; or a postcode and a country that disagree (3900 to 3999
  is Greenland).

- `"employment"` – employment reported for a year in which the company
  was not registered on any day.

- `"lifespans"` – a company registered three times or more. Every return
  is an `entry` in
  [`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)
  and every closing an `exit`, so a company that comes and goes inflates
  both.

A check whose tables the register lacks is skipped, and the skipped ones
are named in a message.

## How it ranks

By whether a finding changes something the package computes:

- `"high"` – it changes who is counted or expected: a registered company
  without a legal form, a life span that ends before it begins.

- `"medium"` – it changes a column the counts are cut by, or a status
  the frame relies on: gaps in the address, industry or status, a spell
  of them that is never read, two legal forms at once, a status that
  disagrees with the life span, an address without a postcode.

- `"low"` – a lead: overlapping addresses or industries, gaps in the
  name, a postcode that disagrees with the country, employment outside
  the life span, a company that keeps coming back.

A gap of a month or less moves down one level: the register often dates
a new spell a few days after the old one ended, and such a gap moves no
count of a year.

## What it does not do

A finding is a reason to look, not a verdict. A gap can be a company
that truly had no address for a while, and a status that disagrees with
the life span can be the register catching up. A life span with no start
date is dropped when the register is built and cannot be seen here. The
annual reports are not looked at:
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md)
puts the register beside them.

## See also

[`xbrl_screen()`](https://dataniel.github.io/cvrr/reference/xbrl_screen.md)
for the annual reports, and
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md)
for the register beside them.

Other cvr_register:
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md),
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_demography()`](https://dataniel.github.io/cvrr/reference/cvr_register_demography.md),
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md),
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)

## Examples

``` r
if (FALSE) { # \dontrun{
register <- cvr_register(cvr_register_fetch(postcode = 3900:3999))
s <- cvr_register_screen(register)
table(s$finding, s$severity)

# Registered without a legal form: never expected to file
s[s$check == "gap" & s$table == "forms", ]

# Only the gaps, by the year they begin
g <- cvr_register_screen(register, what = "gap")
table(g$table, format(g$from, "%Y"))
} # }
```
