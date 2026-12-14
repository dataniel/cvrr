# The filed income statement, balance sheet, cash flow or fixed assets, in the shape of [`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)

The statements of XBRL filings, one row per figure, with the columns of
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md):
each line replaced by the lines under it in the taxonomy where they add
up to it, so that the details come to the result for the year, to the
total of assets and of liabilities, or to the change in cash. Costs are
negative, as in a printed income statement.

A filing tags what the taxonomy has a name for, which is the lines of
the statements and some of the notes. The specifications that only the
printed report has, as the rent under other external costs, are in
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md);
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
with `xbrl` puts the two together.

## Usage

``` r
xbrl_extract(
  x,
  what = c("income", "balance", "cash_flow", "fixed_assets"),
  verified = TRUE,
  basis = c("parent", "consolidated")
)
```

## Arguments

- x:

  What
  [`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
  returned, or a tibble from
  [`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
  or
  [`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md).

- what:

  `"income"`, `"balance"`, `"cash_flow"` or `"fixed_assets"`.

- verified:

  Only what adds up? With `FALSE`, all of it, with `verified` on each
  row.

- basis:

  `"parent"`, `"consolidated"`, or both (default).

## Value

A tibble with the columns of
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md),
and the status of each filing in `attr(, "status")`. `page` and `note`
are `NA`.

## How the lines are found

The lines under a line are taken in the taxonomy's order. A subtotal
among them, as the gross profit in the income statement, is either what
the lines before it come to, and then a check on them, or it is not, and
then it is taken as it stands in place of them: a filing that tags the
gross profit and only some of what makes it up is set out from the gross
profit. Signs are taken as tagged, or where that does not add up, from
whether the line is a debit or a credit. `kept` in the status counts the
lines taken as they stand because what is under them did not add up.

## See also

[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
for the same from PDFs;
[`pdf_compare()`](https://dataniel.github.io/cvrr/reference/pdf_compare.md)
to hold the two against each other;
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
with `xbrl` to put them together.

## Examples

``` r
if (FALSE) { # \dontrun{
filed <- read_reports("materiale/xbrl")
xbrl_extract(filed, "income")
b <- xbrl_extract(filed, "balance")
attr(b, "status")
xbrl_extract(filed, "fixed_assets")
} # }
```
