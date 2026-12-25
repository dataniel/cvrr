# The income statement of a printed report, and its notes

Reads the income statement out of a PDF line by line, with every column
it has, and then the notes the lines refer to. Made to work also for
reports that were never filed, such as a company's own accounts with
specifications: no line has to have a name that is known beforehand.

## Usage

``` r
read_pdf_income(path, cores = 1)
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

A tibble with one row per figure: `id`, `cvr`, `name`, `period_start`,
`period_end` and `report` as
[`read_pdf_reports()`](https://dataniel.github.io/cvrr/reference/read_pdf_reports.md)
finds them, `part` (`"statement"` or `"note"`), `level` (0 for the
statement, 1 for a note to it, 2 for a note to a line of that note),
`note` (its number, for a line of the statement the one it refers to),
`heading` (of the note), `explains` (the line the note belongs to; a
note to several, such as fixed assets with a column for each class,
names them all with `"; "` between), `under` (the heading a line of the
statement stands under), `line` (numbered down the statement or the
note), `label`, `role` (`"line"` or `"sum"`), `column` (from the left),
`header` (the words over the column, such as the year, budget, or
group), `year` (the one in the header, `NA` for a budget), `value` (in
kroner, or the currency of the report, also where it is in thousands),
`turned` (was the sign changed, see below?), `unit`, `reconciled`,
`corrected` (was the sign that recognition gave changed? See below),
`ocr` (was the page a picture?), `page` and `file`.

## Details

The statement is found by its sums. A line that is the total of those
above it is marked `"sum"`, whatever it is called, and the statement
ends where everything has been added into the result for the year. The
notes are found by number, and where a report has none, by a table
further on that adds up to the line's amount. The lines of a note may
have notes of their own, such as revenue by market and one of the
markets by product, and they are followed too.

## Signs

A note on wages says 500 where the statement says -500. The note gets
the sign of its line in the statement, so that the two can be held
together, and a statement that prints its costs without a minus gets
one: every sum is then the plain sum of its lines, and a cost is below
zero everywhere. `turned` marks the figures whose sign is not the
printed one. It takes a sum to know which way to turn, so where
`reconciled` is `FALSE` the signs are as printed.

A page that was a picture may have lost a minus in recognition. There,
and only there, a figure is given the other sign where that makes a sum
right to the krone and the sum is either called a total or right as
printed in another column. So too where one digit, read as one that
looks like it (3 for 8, 1 for 7), or a single digit read for the dash
that stands for nothing, is the only one that makes a column add up.
`corrected` marks those figures; their `value` is not as recognised. In
a report that has its text, a sign is never changed this way: a wrong
one is the report's own.

## How far to trust it

Amounts are given as printed and nothing is put in their place, but for
the signs above. `reconciled` says if they vouch for each other. For the
statement: do the lines add up to the result for the year? That is told
column by column, so that a figure misread in last year's column leaves
this year's reconciled. For a note: is the amount of its line in the
statement in it, as the sum of the lines above or under the same name? A
note that says something else than how the amount is made up, such as
the number of employees alone, is `FALSE` without being wrong. Reports
with no statement that could be read, or one that does not add up, are
named in a warning.

## See also

[`read_pdf_reports()`](https://dataniel.github.io/cvrr/reference/read_pdf_reports.md)
for whose report it is and for files with more than one,
[`read_pdf_movements()`](https://dataniel.github.io/cvrr/reference/read_pdf_movements.md)
for the fixed asset note,
[`read_pdf_tables()`](https://dataniel.github.io/cvrr/reference/read_pdf_tables.md)
for every line of the report.

## Examples

``` r
if (FALSE) { # \dontrun{
p <- read_pdf_income("materiale/pdf")
p[p$part == "statement" & p$column == 1, c("note", "label", "role", "value")]
# What the staff costs are made up of
p[p$part == "note" & grepl("personale", p$explains, ignore.case = TRUE), ]
} # }
```
