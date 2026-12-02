# Companies that should have filed an annual report and did not

The missing reports from
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md):
the companies that were expected to file for a year and have no report
ending in it. It is the fault no check of a filing can find, because the
filing is not there to check. Who is expected, and what may still
explain a missing report, is described there.

## Usage

``` r
cvr_missing_filings(register, filings, year, ...)
```

## Arguments

- register:

  A list of tables from
  [`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md),
  with `lifespans` among them; `forms` unless `form` is `NULL`,
  `statuses` unless `exempt_status` is `NULL`, and `addresses` for
  `before_cvr`. The other tables add their columns, as in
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

- ...:

  Passed to
  [`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md):
  `form`, `exempt_status`, `as_of`, `cvr`, `start`, `end`.

## Value

The rows of
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md)
with `missing` `TRUE`, and its `coverage` attribute.

## Details

The rows that remain once the explanations are taken out – the deadline
passed, no first year that may run past the year, no long period over
New Year – are the companies that did not file. The register's `status`
on 31 December often says what followed: a company that does not file is
in time compulsorily dissolved (*tvangsopløst*).

## See also

[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md)

Other cvr_register:
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_query()`](https://dataniel.github.io/cvrr/reference/cvr_register_query.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md),
[`cvr_register_search()`](https://dataniel.github.io/cvrr/reference/cvr_register_search.md),
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md),
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)

## Examples

``` r
if (FALSE) { # \dontrun{
m <- cvr_missing_filings(register, hits, 2020:2024)
attr(m, "coverage")
m[m$overdue & !m$long_first_year & !m$long_period %in% TRUE,
  c("cvr", "year", "name", "form", "status")]
} # }
```
