# Printed accounts as a workbook to read

Writes what
[`read_pdf_accounts()`](https://dataniel.github.io/cvrr/reference/read_pdf_accounts.md)
returned to an Excel workbook made for looking it over: what was found
and what was verified first, then each statement as it was printed, then
every figure for analysis.

## Usage

``` r
write_pdf_accounts(x, file, overwrite = TRUE)
```

## Arguments

- x:

  What
  [`read_pdf_accounts()`](https://dataniel.github.io/cvrr/reference/read_pdf_accounts.md)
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

- **Data**: each fact once, as
  [`pdf_lines()`](https://dataniel.github.io/cvrr/reference/pdf_lines.md),
  with a filter on every column; a verified figure is green, one that
  the next year's report gives otherwise yellow.

- **All figures**: `accounts` as it is, with a filter on every column.

## See also

[`read_pdf_accounts()`](https://dataniel.github.io/cvrr/reference/read_pdf_accounts.md)

## Examples

``` r
if (FALSE) { # \dontrun{
a <- read_pdf_accounts("internt", xbrl = read_reports("materiale/xbrl"))
write_pdf_accounts(a, "regnskaber.xlsx")
} # }
```
