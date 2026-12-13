# The tables of a printed report

Reads every line with a figure in it out of a PDF, with the words beside
it and the column it stands in. For what the XBRL file does not have:
notes that are printed and not tagged, and reports there is only a PDF
of.

## Usage

``` r
read_pdf_tables(path, cores = 1)
```

## Arguments

- path:

  PDF files, or a folder of them, such as
  [`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md)
  fills with `type = "pdf"`.

- cores:

  How many R processes to share the files between. `1`, the default,
  uses only this session. A single scanned file has its pages shared
  between them instead. See the section on many reports.

## Value

A tibble with one row per figure: `id`, `cvr`, `period_end` and `report`
as
[`read_pdf_reports()`](https://dataniel.github.io/cvrr/reference/read_pdf_reports.md)
finds them, `page`, `table` (numbered down the page), `title` (the
nearest line of words over it), `line` (on the page), `label` (the words
of the line, with those of the lines above it that had no figures and
ran on into it), `role` (`"sum"` for a line that is the total of those
above it, else `"line"`), `column` (from left to right within a run of
lines), `header` (the words printed above the column), `value` as
printed, and `file`. An amount in parentheses, or with a minus before or
after it, is below zero. Whether a table is in thousands is in its
`header`, or in the words above it.

## Details

The figures come without element names, so a line is known by its words.
For the fixed asset note
[`read_pdf_movements()`](https://dataniel.github.io/cvrr/reference/read_pdf_movements.md)
does the reading for you, and checks it.

A scanned report is a picture and has no words in it. With the package
tesseract its pages are recognised on this machine, as described under
scanned reports in
[`read_pdf_accounts()`](https://dataniel.github.io/cvrr/reference/read_pdf_accounts.md);
without it, such a file is named in a warning and gives no rows. A digit
read wrong looks like any other digit, so a table read this way is to be
checked by its sums before it is trusted.

## See also

[`read_pdf_movements()`](https://dataniel.github.io/cvrr/reference/read_pdf_movements.md)
for the fixed asset note,
[`xbrl_note_tables()`](https://dataniel.github.io/cvrr/reference/xbrl_note_tables.md)
for tables inside the XBRL file.

## Examples

``` r
if (FALSE) { # \dontrun{
fetch_reports("12345678", 2023, "materiale/pdf", type = "pdf")
t <- read_pdf_tables("materiale/pdf")
t[grepl("personale|gager", t$label, ignore.case = TRUE), ]
} # }
```
