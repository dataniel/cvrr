# The income statement, balance sheet, cash flow, fixed assets or equity, tidy and verified

The last of three steps:
[`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
reads the PDFs,
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
finds the statements and checks them, and `pdf_extract()` takes one of
them out, one row per figure.

- `"income"`, `"balance"` and `"cash_flow"`: each line of the statement,
  replaced by the lines of its note where they add up to it, and those
  by theirs, so that the details come to the result for the year, to the
  total of assets and of liabilities, or to the cash at the end of the
  year less that at its start.

- `"fixed_assets"`: the intangible and tangible fixed assets, class by
  class, from cost and depreciation at the start through additions,
  disposals and depreciation to the end and the carrying amount.

- `"equity"`: each reserve and the total from the start through the year
  to the end.

## Usage

``` r
pdf_extract(
  x,
  what = c("income", "balance", "cash_flow", "fixed_assets", "equity"),
  verified = TRUE,
  scenario = "actual",
  comparative = FALSE,
  xbrl = NULL
)
```

## Arguments

- x:

  What
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
  returned.

- what:

  `"income"`, `"balance"`, `"cash_flow"`, `"fixed_assets"` or
  `"equity"`.

- verified:

  Only what has proved itself? See the section.

- scenario:

  For the statements: `"actual"` (default), `"budget"` or `"variance"`,
  where the columns of internal accounts give them.

- comparative:

  For the statements: also the earlier years printed beside a report's
  own, where no report of their own was read?

- xbrl:

  The filings of the same companies, as
  [`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
  returned them, to put together with the PDFs. See the section.

## Value

A tibble, with the status of each report in `attr(, "status")`.

For the statements: `cvr`, `name`, `period_start`, `period_end`, `basis`
(`"parent"` or `"consolidated"`), `scenario`, `statement` (`"income"`,
`"assets"`, `"liabilities"` or `"cash flow"`), `kind` (`"detail"`;
`"total"` for the result or the total of a side; `"opening"` and
`"closing"` for the cash at the start and the end), `depth`,
`statement_line` (the line of the statement), `detail_1` (the line of
its note), `detail_2` (of the note to that), and so on as deep as any
goes, `label`, `element` (the XBRL element, where the name tells),
`value`, `residual` (the rest of a line its note in the income statement
does not come to, labelled `"Residual"`), `verified`, `confirmed` (the
same amount stands in two places), `note`, `page` and `file`. The
details add up to the total; costs are negative.

For fixed assets and equity: `cvr`, `name`, `period_start`,
`period_end`, `what`, `category` (`"intangible"`, `"tangible"`,
`"equity"`), `class` (the element of the class, or the reserve; `NA` for
the total of equity), `heading`, `layer` (`"cost"`, `"depreciation"`,
`"revaluation"`, `"carrying"`, `"equity"`), `item` (`"opening"`,
`"additions"`, `"disposals"`, `"transfers"`, `"charge"`, `"reversals"`,
..., `"closing"`; for equity `"movement"` between), `label`, `value`
(signed, so that the opening and what moved come to the closing),
`adds_up`, `in_balance`, `verified`, `page` and `file`.

## Verified

With `verified = TRUE`, the default, only what has proved itself is
given: a statement whose details come to its total (and for the balance
sheet, assets equal to liabilities); a class of fixed assets whose every
layer comes from its start to its end, whose carrying amount is the line
in the balance sheet, and whose start is the line a year before; equity
whose every reserve comes from its start to its end and whose total is
that of the balance sheet. A note that does not come to its line is not
taken: the line stands as printed. A note to a line of the income
statement that ends in the line without adding up to it is taken, with a
residual for the rest (see
[`pdf_detail()`](https://dataniel.github.io/cvrr/reference/pdf_detail.md));
its lines are `verified = FALSE`. With `verified = FALSE` all of it is
given, with `verified` on each row.

## With the filings

Given `xbrl`, the printed and the filed are put together. For a report
that has both, each line of the filing is set out with the lines of the
PDF that make it, where they come to it: the PDF's specifications under
the filing's lines, and lines the filing has no element for, as ships
among the fixed assets, where they come to the line the filing has for
them. A line of the filing that the PDF does not come to is taken from
the filing. A report that is only filed is taken from the filing, one
that is only printed from the PDF. `source` on each row says which:
`"xbrl"`, `"pdf"`, or `"both"` where the two have the same line and
agree. Only what is verified on either side is used.
[`pdf_compare()`](https://dataniel.github.io/cvrr/reference/pdf_compare.md)
shows where they differ.

What passed and what failed for each report is in `attr(, "status")`,
and printing what
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
returned gives it for all the statements.

## See also

[`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
and
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md),
the steps before;
[`pdf_write()`](https://dataniel.github.io/cvrr/reference/pdf_write.md)
for all of it in a workbook.

## Examples

``` r
if (FALSE) { # \dontrun{
a <- pdf_verify(pdf_text("internt"))
income <- pdf_extract(a, "income")
attr(income, "status")                 # what passed, and why not

# The details at the level of the note
aggregate(value ~ name + period_end + statement_line + detail_1,
          data = income[income$kind == "detail", ], sum, na.action = na.pass)

pdf_extract(a, "balance")
pdf_extract(a, "cash_flow")
fixed <- pdf_extract(a, "fixed_assets")
fixed[fixed$item == "additions", c("name", "period_end", "class", "value")]
pdf_extract(a, "equity")
} # }
```
