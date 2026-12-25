# Printed accounts as a workbook to read

Writes what
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
returned to an Excel workbook made for looking it over: what was found
and what was verified first, then each statement as it was printed, then
every figure for analysis.

## Usage

``` r
pdf_write(x, file, overwrite = TRUE)
```

## Arguments

- x:

  What
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
  returned.

- file:

  The workbook to write, ending in `.xlsx`.

- overwrite:

  Replace `file` if it is there?

## Value

`file`, invisibly.

## Details

The sheets:

- **Overview**: one row per report. Each statement is green where it
  adds up, yellow where this year adds up and an earlier column does
  not, red where it was found and does not add up, and grey where it was
  not found or not read.

- **To review**: each check that said no, as
  [`pdf_review()`](https://dataniel.github.io/cvrr/reference/pdf_review.md),
  with its cause, what it is off by and the pages to open; the reports
  nearest to verified first. A small difference is yellow, a material
  one red.

- **Checks**: every check of every report, with what was found where one
  says no.

- **Panel**: one row per company and year, as
  [`pdf_panel()`](https://dataniel.github.io/cvrr/reference/pdf_panel.md),
  the named figures beside each other.

- **Side by side**: the income statement, the balance sheet and the cash
  flow of all the reports beside each other, by the levels that are the
  same for every report (see
  [`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)):
  a column for each, and the staff costs on the same line in all of
  them, however it was printed. The words at the top of a statement say
  whether the details of a report come to its total; where they do not,
  its lines say less than the report does.

- **Income statement**, **Balance sheet**, **Cash flow** and **Equity**:
  one block per report, with the lines down and the columns as printed.
  Sums are in bold, and a block that does not add up has a red heading.
  The heading of a column that does not add up is red, and a figure
  whose sign was turned because recognition lost it (`corrected`) is
  yellow. The XBRL element of each line, as far as its name tells, is to
  the right.

- **Notes**: the notes to all of them, with the line each explains.

- **Fixed assets**: the fixed asset notes set out as notes: a block for
  each report, for its intangible and its tangible assets, and for the
  group and the parent, with the classes across and the lines down, from
  the cost at the start to the carrying amount at the end. A class is
  green where every layer adds up and what is left is its line in the
  balance sheet, yellow where it adds up and is another amount there,
  and red where it does not add up. A figure in grey is not printed but
  follows from the others.

- **Fixed asset data**: the same, one row per figure, as
  [`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
  gives them.

- **Key figures**: the main amounts and ratios of several years ("Hoved-
  og nøgletal"), where a report has them: a row for each, with the year
  of the report first and the years before it after. Green is a figure
  that agrees with the statements or follows from the amounts beside it,
  yellow one that does not.

- **Tax**: the tax tables behind the accounts, `tax` of
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md),
  where a report has any: the computation of taxable income, the
  depreciation for tax, the deferred tax, the losses carried forward and
  the owner's tax, each with its `kind`.

- **Details**: the figures behind the lines side by side, as far down as
  the notes go: one row for each, with its `level_1`, `level_2` and
  `level_3`, the line and the notes it was printed under, and `placed`,
  how its place among the levels was found. Yellow is one placed by
  where it stands and its sign alone, as nothing in its name said more:
  the ones to look at.

- **Data**: each fact once, as
  [`pdf_lines()`](https://dataniel.github.io/cvrr/reference/pdf_lines.md),
  with a filter on every column; a verified figure is green, one that
  the next year's report gives otherwise yellow.

- **All figures**: `accounts` as it is, with a filter on every column.

## See also

[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)

## Examples

``` r
if (FALSE) { # \dontrun{
a <- pdf_verify(pdf_text("internt"), xbrl = read_reports("materiale/xbrl"))
pdf_write(a, "regnskaber.xlsx")
} # }
```
