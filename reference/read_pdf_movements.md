# The fixed asset note of a printed report

Reads the note on fixed assets out of a PDF and checks it: the cost
rolls forward, the depreciation rolls forward, and the one less the
other is the carrying amount. For classes the note in the XBRL file
leaves out, see `movements_missing` in
[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md),
and for telling purchases from sales, which
[`xbrl_movements()`](https://dataniel.github.io/cvrr/reference/xbrl_movements.md)
cannot where it works a class out.

## Usage

``` r
read_pdf_movements(path, reconciled_only = TRUE, cores = 1)
```

## Arguments

- path:

  PDF files, or a folder of them, such as
  [`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md)
  fills with `type = "pdf"`.

- reconciled_only:

  Return only classes whose sums hold? `TRUE` by default. With `FALSE`
  the others come too, to see what was read.

- cores:

  Processes to read with. A single file has its pages shared between
  them.

## Value

A tibble in the shape of
[`xbrl_movements()`](https://dataniel.github.io/cvrr/reference/xbrl_movements.md),
one row per line of the note and class: `id` and `cvr`, `period_end`,
`report` (its number in the file, see
[`read_pdf_reports()`](https://dataniel.github.io/cvrr/reference/read_pdf_reports.md)),
`basis` (`"parent"` or `"consolidated"`, by the words over the columns,
`NA` where they do not say), `category`, `class` (the taxonomy's name,
`NA` where the heading was not recognised), `heading` (as printed),
`layer`, `item`, `label` (as printed), `value`, with a disposal below
zero, and in kroner also where the note is in thousands, `unit` (1 or
1,000), `reconciled`, `page`, `table` (which note on the page), `column`
(which column of it) and `file`. The total column is left out.

## How far to trust it

A figure in a PDF has no name, so `reconciled` is what there is to go
by. It is `TRUE` for a class where all three sums hold. A digit misread,
a column taken for another or a line left out breaks one of them.

The sums do not see a wrong `unit`, since they hold in thousands as well
as in kroner, nor a wrong `class`. The carrying amount is also in the
balance sheet: compare the two before the figures are used beside
others.

Danish and English reports are read, and those in both languages. The
words and the set-up are those of companies under the Danish Financial
Statements Act; banks, insurers and IFRS groups have not been tried. A
report that has fixed assets in its balance sheet and no note that could
be read is named in a warning, and so is one where a class was left out
because its sums do not hold. No rows and no warning means no fixed
assets were seen.

## See also

[`read_pdf_tables()`](https://dataniel.github.io/cvrr/reference/read_pdf_tables.md)
for everything else in the report.

## Examples

``` r
if (FALSE) { # \dontrun{
d <- read_reports("materiale/xbrl")
lacks <- d$panel[!is.na(d$panel$movements_missing), ]
fetch_reports(lacks$cvr, 2023, "materiale/pdf", type = "pdf")
read_pdf_movements("materiale/pdf")
} # }
```
