# Printed accounts as tidy data: each fact once, and how sure it is

Takes what
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
returned and makes data of it: one row per fact, with what it is, for
which period, and whether it is verified. A figure printed in several
places is one row, from the best of them, and standing in two places
verifies it.

## Usage

``` r
pdf_lines(x, scenario = c("actual", "budget", "variance"), .places = FALSE)
```

## Arguments

- x:

  What
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
  returned.

- scenario:

  The scenarios to keep. By default all; per cent columns are no amounts
  and are left out unless asked for.

- .places:

  For use within the package: each place a fact stands, once in each
  report, with what is known of the fact, so that a report can be set
  out as it was printed.

## Value

A tibble of class `cvrr_pdf_lines`, one row per fact: the key (`cvr`,
`name`, `period_start`, `period_end`), `basis`, `scenario`, `statement`
(`"income"`, `"assets"`, `"liabilities"`, `"cash flow"`, `"equity"`),
`part` (`"statement"` or `"note"`), `level` (0 for the statement, 1 for
a note to it, 2 for a note to a line of that note), `note`, `heading`
(of the note), `explains` (the line of the statement or note a note
belongs to), `line` (its place in its table), `role` (`"line"` or
`"sum"`), `element`, `label`, `member`, `value`, and the trust:
`verified`, `reconciled`, `confirmed`, `as_filed`, `corrected`, `ocr`,
`sources`, `conflict`; then where it is from: `report_end` (the period
end of the report it was read in), `page` and `file`.

## The columns of a report

Each column is given its meaning by the words over it. `scenario` is
`"actual"`, `"budget"` (budget, forecast, prognose), `"variance"`
(afvigelse, ændring) or `"per cent"`. A column whose words are neither a
period nor a scenario is a part of the whole, such as a class of assets
in the fixed asset note or a reserve in the statement of changes in
equity, and its words are `member`; `NA` is the whole. `basis` is
`"consolidated"` where the column says koncern or group, or where a
report has two income statements or balance sheets and only the other
one has shares in subsidiaries, and else `"parent"`. The period is the
report's, moved by the year over the column (2022 beside 2023 is the
year before), or the quarter or month it names, as internal accounts
often have.

A balance is at a point in time, and `period_start` is then `NA`. A line
of a balance at the start of the period, as cash or equity "primo", is a
balance at the end of the period before: cash at 1 January 2023 is cash
at 31 December 2022, and so it stands with it.

## Each fact once

A fact is a company, basis, scenario, period, statement, element and
member; a line with no element is known by its name within its note. Of
the places it is printed the one kept is, in this order: verified; in
the report for its own year rather than as last year's figure in the
next; in a statement rather than a note; on a page with its text rather
than a scanned one. `sources` counts the places.

Places that give another amount are not always the same fact. A note
that tells a part of its line, as the depreciation on tangible assets
under the line for all, is a fact of its own, and so are two lines of
one table that are one element, as debt to banks over and under a year
where the report does not say which. Two places of one kind that
disagree, as the report for a year and the next one's figures for it,
are one fact restated or misread in one of them: `conflict` is `TRUE`
where such a place is verified itself. The figure kept is the report's
own, as filed then.

## Verified

`verified` is `TRUE` where the figure adds up with the others in its
table (`reconciled`), stands with the same amount in another place
(`confirmed`), or is the amount in the filing (`as_filed`), and the
filing does not give another. A figure in a report in thousands and the
same in kroner are one amount where they differ by the rounding.

It vouches for the amount, not for the name: `element` is told by the
line's words (see
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)).
Held against the filings of 341 public reports, 94 to 96 of 100 verified
amounts in the statements are in the filing for that company and date,
the rest mostly subtotals the filing does not tag, against 65 to 73 of
those not verified; and 96 to 97 of 100 verified lines with an element
the filing has are that element's amount.

## See also

[`pdf_panel()`](https://dataniel.github.io/cvrr/reference/pdf_panel.md)
for one row per company and year with named variables, as
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
gives for the filings.

## Examples

``` r
if (FALSE) { # \dontrun{
a <- pdf_verify(pdf_text("internt"))
l <- pdf_lines(a)
# Staff costs, actual and budget, over the years
l[l$element %in% "EmployeeBenefitsExpense", c("period_end", "scenario", "value", "verified")]
# Only what is verified
l[l$verified, ]
} # }
```
