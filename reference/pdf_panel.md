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
pdf_panel(
  x,
  basis = "parent",
  scenario = c("actual", "budget", "variance"),
  .facts = NULL
)
```

## Arguments

- x:

  What
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
  returned.

- basis:

  `"parent"` (default), `"consolidated"`, or both.

- scenario:

  The scenarios to keep. By default all; per cent columns are no amounts
  and are left out unless asked for.

- .facts:

  For use within the package: the facts of `x` for these scenarios,
  where the caller has them already.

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
costs are positive amounts, and below nought where the statement adds
them, as a gain on a sale printed with the depreciation; `tax`,
`net_financials` and `ebitda` are worked out as there.

A report prints what a company has, so one with no long term debt prints
no line of it. Where the balance sheet adds up and one figure of an
identity is missing (assets as non-current and current assets;
non-current assets as intangible, tangible and financial; the total of
liabilities as equity, provisions, long term and short term debt), the
others say what it is: nought where the rest leaves nothing, or the rest
where it stands printed in the balance sheet as a line that was not
named.

And a report may print the parts of a line and not the line, as wages
and pensions with no staff costs, or go from the external expenses to
the staff costs with no gross profit between. Where the details of the
income statement come to the result and each has its place in the
standard levels (see
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)),
such a variable is the sum of its level, and a result is what the groups
down to it come to. A gross profit the report does print is left as the
report has it, though it may be without the other operating income:
`level_1` in
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
is the one that is the same for all.

`derived` names the variables filled in these two ways, and they are not
counted in `figures` or `verified`. Over 330 public reports read in 2026
it was 351 figures of the balance sheet, of which the filings had 298
and 297 were the same, and 99 of the income statement, of which the
filings had 50 and 45 were the same.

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
a <- pdf_verify(pdf_text("internt"), xbrl = read_reports("materiale/xbrl"))
p <- pdf_panel(a)
p[c("name", "period_end", "scenario", "revenue", "gross_profit", "profit", "equity")]

# Beside the filings
both <- dplyr::bind_rows(pdf = p, xbrl = xbrl_panel(read_xbrl("materiale/xbrl")), .id = "from")
} # }
```
