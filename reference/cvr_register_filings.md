# The register and the annual reports, company by company and year

One row per company and year for every company registered at some point
in the year: how the register stood for it, whether it filed an annual
report for the year, and whether it was expected to. It is the frame of
a statistic built on the annual reports – the population from the
register, the response from the filings – and the figures are joined to
it from a panel on `cvr` and `period_end`.

## Usage

``` r
cvr_register_filings(
  register,
  filings,
  year,
  form = c(60L, 70L, 80L, 81L),
  exempt_status = "UNDER KONKURS",
  as_of = Sys.Date(),
  postcode = NULL,
  cvr = NULL,
  start = NULL,
  end = NULL
)
```

## Arguments

- register:

  A register from
  [`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md).
  It needs `lifespans`; `forms` unless `form` is `NULL`, `statuses`
  unless `exempt_status` is `NULL`, and `addresses` for `before_cvr`.
  The other tables add their columns, as in
  [`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md).

- filings:

  The annual reports: the hits from
  [`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md)
  (one row per document; repeated rows are fine), a panel from
  [`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md),
  or any data frame with a CVR number and the end of the accounting
  period on each row.

- year:

  The years, such as `2024` or `2020:2024`.

- form:

  Legal-form codes (`form_code` in the register) that must file. `NULL`
  expects every company registered all year, whatever its form.

- exempt_status:

  Statuses that lift the duty to file, as the register writes them;
  matched without regard to case. `NULL` exempts none.

- as_of:

  The date the filings were fetched, for `overdue`. Default today; set
  it when the filings were fetched earlier.

- postcode:

  Optional postcodes, such as `3900:3999` for Greenland: a company
  counts only in the years it was registered there. See the section *An
  area*.

- cvr, start, end:

  The columns of `filings` holding the CVR number and the accounting
  period. By default the first of `cvr` and `cvrnummer`, of
  `period_start` and `startdato`, and of `period_end` and `slutdato`
  that it has. Without a start column, `period_start`, `period_months`
  and `long_period` are `NA`.

## Value

A tibble with one row per company and year: the columns of
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)
– `cvr`, `year`, `first_day`, `last_day`, `days`, `active_all_year`,
`new`, `ceased`, `entry`, `exit` and the register's columns – then
`founded` (the day the first life span began), `filed`, `reports`,
`period_start`, `period_end`, `period_months`, `long_period`,
`expected`, `exempt`, `before_cvr`, `long_first_year`, `due` (31 May of
the year after), `overdue` and `missing`. The count per year is in
`attr(x, "coverage")`: `registered`, `expected`, `filed` (of the
expected), `missing`, `missing_overdue`, `filed_all` (every company that
filed, expected or not) and `outside`.

## The year

A year is 1 January to 31 December. A report belongs to the year its
accounting period ends in – the window
[`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md)
uses – so a company with an accounting year from 1 July to 30 June files
its report of 2025 when the period ends on 30 June 2025. The register is
read on the last day of the year the company was registered, as in
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md).

## What was filed

`filed` says whether `filings` holds a report whose period ends in the
year. `reports` counts the distinct periods that do: two are a short
period and a full one in the same year, as when a company changes its
accounting year. `period_start`, `period_end` and `period_months`
describe the last of them. `long_period` is a report of more than a year
that runs over 31 December: a first year or a change of accounting year,
which covers the year without ending in it.

`filings` must hold the reports of the years asked about, for the
companies in `register`:
[`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md)
for those CVR numbers, with `enddate_from` and `enddate_to` spanning the
years. A company whose reports were not fetched looks exactly like one
that did not file. A year with no reports at all is warned about,
because that is almost always a fetch that did not cover it. Reports
from companies the register does not have in the year are counted in the
coverage as `outside`.

## An area

With `postcode`, the rows are the companies registered with an address
at one of the postcodes in the year, as in
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md),
and "registered every day of the year" below means registered there. A
company that moved in or out during the year is in the frame, and may
have filed, but is not expected to; a report from a company that was not
in the area at all that year counts as `outside`. Without `postcode`, a
company fetched by postcode is in the frame every year it existed,
wherever it was.

## Who is expected to file

`expected` is `TRUE` for a company that

- was registered on every day of the year,

- had one of the legal forms in `form` on 31 December,

- was not in one of `exempt_status` on 31 December, and

- was not a Greenlandic company in a year before 2018 (`before_cvr`).

The default `form` is the codes the register uses for the forms that
must always file under the Danish Financial Statements Act: 60
*aktieselskab* (A/S), 70 *kommanditaktieselskab/partnerselskab* (P/S),
80 *anpartsselskab* (ApS) and 81 *iværksætterselskab* (IVS). Others file
only in some cases – a K/S or I/S whose fully liable partners are all
companies, a commercial foundation, a cooperative with limited liability
above a size – and their codes are added where those cases are known to
hold. `table(register$forms$form_code, register$forms$form)` shows the
codes and what the register calls them.

A company in bankruptcy stays registered until its estate is wound up,
which can take years, and the estate does not file annual reports.
Without `exempt_status` every such year would count as a missing report.
A company being compulsorily dissolved is not exempt: that is what
follows from not filing.

Greenland's register was folded into CVR on 3 January 2018, and reports
from before then are not reachable under a CVR number. A company whose
address on the day the register is read is in Greenland (postcode 3900
to 3999, or country `GL`) has `before_cvr` `TRUE` for the years before
2018. Without the `addresses` table, `before_cvr` is `NA` and nothing is
excluded on it.

## Missing is not the same as late

`missing` is an expected report that is not in `filings`. Two columns
say why one may still be in order:

- `long_first_year`: the company was founded after 30 June of the year
  before. A first accounting period can run up to 18 months, so its
  first report may end in the year after.

- `overdue`: `as_of` is after 31 May of the year after, the latest
  deadline for a report of the year (five months after an accounting
  year that ends on 31 December). Before that, a missing report may
  simply not be due yet.

`long_period` explains a missing report too. The rows that remain once
the explanations are taken out – the deadline passed, no first year that
may run past the year, no long period over New Year – are the companies
that did not file:

    f[f$missing & f$overdue & !f$long_first_year & !f$long_period %in% TRUE, ]

It is the fault no check of a filing can find, because the filing is not
there to check. The register's `status` on 31 December often says what
followed: a company that does not file is in time compulsorily dissolved
(*tvangsopløst*).

## See also

[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)
for the register of a year,
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
for the register beside each filing, and
[`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md)
for the filings.

Other cvr_register:
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md),
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_demography()`](https://dataniel.github.io/cvrr/reference/cvr_register_demography.md),
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md),
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md),
[`cvr_register_screen()`](https://dataniel.github.io/cvrr/reference/cvr_register_screen.md),
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)

## Examples

``` r
if (FALSE) { # \dontrun{
register <- cvr_register_fetch(postcode = 3900:3999, year = 2020:2024) |>
  cvr_register()

# The reports of the same companies and years, 1000 CVR numbers at a time
ids <- unique(register$lifespans$cvr)
hits <- lapply(split(ids, ceiling(seq_along(ids) / 1000)), function(b) {
  cvr_query(b, "2020-01-01", "2024-12-31") |>
    cvr_search(contact = "you@example.com", scroll = TRUE) |>
    cvr_hits()
})
hits <- do.call(rbind, hits)

f <- cvr_register_filings(register, hits, 2020:2024)
attr(f, "coverage")

# Response by legal form and municipality
e <- f[f$expected, ]
tapply(e$filed, list(e$form, e$municipality), mean)

# The figures beside the frame: a panel row is a company and a period end
p <- xbrl_panel(read_xbrl("materiale/xbrl"))
f <- merge(f, p, by = c("cvr", "period_end"), all.x = TRUE,
           suffixes = c("", "_filing"))
} # }
```
