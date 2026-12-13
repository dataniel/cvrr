# Printed accounts as a panel: one row per company and year

The same panel as
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
gives for the filings, from printed accounts: one row per company,
period, basis and scenario, with the statement figures as named
variables (`revenue`, `gross_profit`, `staff_costs`, `operating_profit`,
`profit`, `assets`, `equity`, `cash`, `bank_debt`, `cf_operating`, ...).
The two can be bound together, so that a company's internal accounts
stand beside its filings and other companies'.

## Usage

``` r
pdf_panel(x, basis = "parent", scenario = c("actual", "budget", "variance"))
```

## Arguments

- x:

  What
  [`read_pdf_accounts()`](https://dataniel.github.io/cvrr/reference/read_pdf_accounts.md)
  returned.

- basis:

  `"parent"` (default), `"consolidated"`, or both.

- scenario:

  The scenarios to keep. By default all; per cent columns are no amounts
  and are left out unless asked for.

## Value

A tibble of class `cvrr_panel`, as
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md),
with `scenario`, `comparative`, `verified`, `figures` and
`source = "pdf"`.

## Details

Each variable is read from the elements
[`pdf_lines()`](https://dataniel.github.io/cvrr/reference/pdf_lines.md)
gives the lines, in the order
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
reads them, from the statement first and its notes after. A variable no
line is named as is `NA`. The signs are those of
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md):
costs are positive amounts, and `tax`, `net_financials` and `ebitda` are
worked out as there.

A year read only as last year's figures in the next year's report is a
row too, with `comparative = TRUE`. Budget and variance are rows of
their own, by `scenario`.

## How far to trust a row

`income_reconciled`, `balance_reconciled` and `cashflow_reconciled` say
whether every figure of that statement in the row is verified (see
[`pdf_lines()`](https://dataniel.github.io/cvrr/reference/pdf_lines.md)),
and are `NA` where the row has none. `verified` counts the variables
that are, and `figures` those that are there.

## See also

[`pdf_lines()`](https://dataniel.github.io/cvrr/reference/pdf_lines.md)
for every fact,
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
for the filings.

## Examples

``` r
if (FALSE) { # \dontrun{
a <- read_pdf_accounts("internt", xbrl = read_reports("materiale/xbrl"))
p <- pdf_panel(a)
p[c("name", "period_end", "scenario", "revenue", "gross_profit", "profit", "equity")]

# Beside the filings
both <- dplyr::bind_rows(pdf = p, xbrl = xbrl_panel(read_xbrl("materiale/xbrl")), .id = "from")
} # }
```
