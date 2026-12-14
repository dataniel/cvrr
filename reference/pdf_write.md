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

- **Checks**: every check of every report, with what was found where one
  says no.

- **Panel**: one row per company and year, as
  [`pdf_panel()`](https://dataniel.github.io/cvrr/reference/pdf_panel.md),
  the named figures beside each other.

- **Income statement**, **Balance sheet**, **Cash flow** and **Equity**:
  one block per report, with the lines down and the columns as printed.
  Sums are in bold, and a block that does not add up has a red heading.
  The heading of a column that does not add up is red, and a figure
  whose sign was turned because recognition lost it (`corrected`) is
  yellow. The XBRL element of each line, as far as its name tells, is to
  the right.

- **Notes**: the notes to all of them, with the line each explains.

- **Fixed assets**: the fixed asset note, as
  [`read_pdf_movements()`](https://dataniel.github.io/cvrr/reference/read_pdf_movements.md).

- **Tax**: the tax tables behind the accounts, `tax` of
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md),
  where a report has any: the computation of taxable income, the
  depreciation for tax, the deferred tax, the losses carried forward and
  the owner's tax, each with its `kind`.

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
