# Printed accounts, put together and checked

The whole route in one call: whose reports they are, the income
statement with its notes, the movements in fixed assets, and a check of
each figure that has something to be checked against. Made for reports
that are not in the register, such as a company's internal accounts with
specifications of revenue and costs. Nothing leaves the machine.

## Usage

``` r
read_pdf_accounts(path, xbrl = NULL)
```

## Arguments

- path:

  PDF files, or a folder of them.

- xbrl:

  The filings to hold the reports against: what
  [`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
  or
  [`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
  returned, or a folder of XBRL files. `NULL` for none.

## Value

A list of tibbles:

- `reports`:

  one row per report, as
  [`read_pdf_reports()`](https://dataniel.github.io/cvrr/reference/read_pdf_reports.md),
  with `verified` and the checks that said no in `failed`

- `accounts`:

  the statement and the notes, as
  [`read_pdf_income()`](https://dataniel.github.io/cvrr/reference/read_pdf_income.md),
  with `as_filed`: is the amount in the filing for the same year?

- `movements`:

  the fixed asset note, as
  [`read_pdf_movements()`](https://dataniel.github.io/cvrr/reference/read_pdf_movements.md)

- `checks`:

  one row per report and check: `check`, `ok`, `detail`

The list can be given to `writexl::write_xlsx()` as it is, for one sheet
each.

## The checks

- **statement adds up**: the lines come to the result for the year.

- **notes add up**: the notes the statement refers to come to the
  amounts of their lines. `detail` names those that do not, and those
  where no figures were found, which may be notes in words.

- **assets in the balance sheet**: the carrying amount of each class in
  the fixed asset note is on another page of the report as well.

- **result as filed**, **gross profit as filed** and **period as
  filed**: the same as in the XBRL filing for that company and year.
  Asked only where `xbrl` has it.

Two more tell what to look into, and do not count against a report:

- **gross profit is specified**: is there anything to show what gross
  profit is made up of, in the statement or in a note? Published
  accounts may leave that out; it is what internal ones are for.

- **depreciation agrees**: the year's charge in the fixed asset note is
  the one in the statement or its notes. It is not where gains and
  losses on sales are in the same line.

`ok` is `NA` where there was nothing to ask. A report is `verified` if
its statement adds up and none of the first six says no; look at the
others by hand.

## See also

[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
for the same from XBRL;
[`read_pdf_tables()`](https://dataniel.github.io/cvrr/reference/read_pdf_tables.md)
for what is in neither part.

## Examples

``` r
if (FALSE) { # \dontrun{
filed <- read_reports("materiale/xbrl")
a <- read_pdf_accounts("internt", xbrl = filed)
a$reports[!a$reports$verified, c("cvr", "period_end", "failed")]

# From revenue to gross profit, with the notes to each line
x <- a$accounts[a$accounts$role == "line" & a$accounts$column == 1, ]
x[c("cvr", "year", "explains", "label", "value", "as_filed")]

writexl::write_xlsx(a, "regnskaber.xlsx")
} # }
```
