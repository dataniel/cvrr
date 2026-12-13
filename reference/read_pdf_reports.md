# The reports in a PDF: whose, and for which period

Finds the company and the accounting period in the text of a printed
report, and tells the reports apart where several are bound together in
one file.
[`read_pdf_income()`](https://dataniel.github.io/cvrr/reference/read_pdf_income.md)
and
[`read_pdf_movements()`](https://dataniel.github.io/cvrr/reference/read_pdf_movements.md)
do this by themselves; use this function to see what they go by.

## Usage

``` r
read_pdf_reports(path, cores = 1)
```

## Arguments

- path:

  PDF files, or folders of them. Accounts in several documents, as the
  statements in one and the notes in another, go in one folder for each
  company, with the year in the file name where the document does not
  say.

- cores:

  Processes to read with. A single file has its pages shared between
  them.

## Value

A tibble with one row per report and document: `id` (the same for
documents that are put together), `cvr`, `name`, `period_start`,
`period_end`, `holds` (`"statement"`, `"notes"` to the one with the same
`id`, or `"no statement"`), `report` (its number in the file),
`first_page`, `last_page` and `file`. What the text does not say is
`NA`.

## Details

The CVR number is one that says it is one, has a valid check digit, and
does not stand beside the auditor's name, whose own number is in most
reports. The period is the one the report mentions most often.

A file is split where there is an income statement on both sides of a
new front page, or of page numbers that begin again, and where a second
income statement follows in full some pages after the first, as when
specifications are bound in behind the accounts. The statements of a
group and of its parent are in one report and stay together. A part that
does not say whose it is gets the company and the period of the one
before it.

A document with no income statement of its own is taken to be the notes
to one that has, for the same company and period. See the section on
accounts in several documents in
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md).

Where the file holds one report and has a name such as
`12345678_2023-12-31.pdf`, the name decides.

## See also

[`read_pdf_income()`](https://dataniel.github.io/cvrr/reference/read_pdf_income.md),
[`read_pdf_movements()`](https://dataniel.github.io/cvrr/reference/read_pdf_movements.md)

## Examples

``` r
if (FALSE) { # \dontrun{
read_pdf_reports("internt/regnskab og specifikationer.pdf")
} # }
```
