# The filed income statement, balance sheet, cash flow, fixed assets or key figures, in the shape of [`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)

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
  what = c("income", "balance", "cash_flow", "fixed_assets", "key_figures"),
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

  `"income"`, `"balance"`, `"cash_flow"`, `"fixed_assets"` or
  `"key_figures"`.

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

A report may have a line on the other side of a result than the taxonomy
has it, as other operating income after the operating profit. Where the
lines before a result come to it but for one, or up to three together,
those are taken to stand after it.

The taxonomy lists the debts by their kind, each in a long term and a
short term part, and a report by their term. Here they are under the
total of their term, as in the report, so that both can be divided into
their lines. Over every third of 4,304 filings, 1 of 1,438 has debts
that could not be.

## Levels

`level_1`, `level_2` and on are the plan
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
has for the printed reports: the group, the line of the act, and what is
told under it. So the filed and the printed accounts can be added and
compared line by line, whichever of them a company is read from.

## Key figures

A larger company files a table of its main amounts and ratios for five
years. The three oldest are nowhere else in the filing, so a filing for
2023 has figures back to 2019. `year` says which year a figure is for.

Two things are put right on the way. Some filings date the older years
to 2002, 2001 and 2000 whatever the year of the report: they are put in
their order, with `redated = TRUE`. And some have 0 for the assets, the
equity and the result of an earlier year, as if there had been no
company: that year is left out. Over 4,304 filings, 187 had such a
table; 32 of them were dated wrong and 46 had a year of noughts. In the
printed reports, where they were at hand, the years and the amounts were
right (10 of 10, and 13 of 13).

A figure is `verified` where it is the amount in the statements of this
year or last, or the amount in the filing for its own year where that
was read too, or where it follows from the amounts beside it: the equity
ratio is the equity over the total assets in each of the five years.
`restated` says that the filing for its own year, or last year's, has
another amount.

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

# Five years of revenue from one filing
k <- xbrl_extract(filed, "key_figures")
k[k$element %in% "Revenue", c("name", "year", "value", "redated")]
} # }
```
