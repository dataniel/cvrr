# Printed accounts, put together and checked

The whole route in one call: whose reports they are, the income
statement, the balance sheet, the cash flow and the statement of changes
in equity, each with its notes, the movements in fixed assets, and a
check of each figure that has something to be checked against. Made for
reports that are not in the register, such as a company's internal
accounts with specifications of revenue and costs. Nothing leaves the
machine.
[`write_pdf_accounts()`](https://dataniel.github.io/cvrr/reference/write_pdf_accounts.md)
sets it all out in a workbook to read.

## Usage

``` r
read_pdf_accounts(path, xbrl = NULL, cores = 1, ocr = TRUE, all = FALSE)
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

- cores:

  How many R processes to share the files between. `1`, the default,
  uses only this session. A single scanned file has its pages shared
  between them instead. See the section on many reports.

- ocr:

  Read pages that are a picture with text recognition? Needs the package
  tesseract. See the section on scanned reports.

- all:

  Of a scanned report, read every statement, and not only the income
  statement and its notes? It takes longer.

## Value

A list of tibbles:

- `reports`:

  one row per report, as
  [`read_pdf_reports()`](https://dataniel.github.io/cvrr/reference/read_pdf_reports.md),
  with the `documents` it was read from, `verified`, the checks that
  said no in `failed`, how many of those that count said yes in
  `passed`, and for `income`, `balance`, `cash_flow` and `equity`
  whether it was found and adds up: `"adds up"`, `"adds up this year"`
  (an earlier column does not), `"does not add up"`, `"not found"`, or
  `"not read"` (a scanned report read without `all`). `notes` is the
  number of notes read, `figures` the number of figures, `ocr_pages` the
  number of pages read by text recognition.

- `accounts`:

  every statement and its notes, as
  [`read_pdf_income()`](https://dataniel.github.io/cvrr/reference/read_pdf_income.md),
  with `statement` (`"income"`, `"assets"`, `"liabilities"`,
  `"cash flow"` or `"equity"`; for a note, the statement its line is
  in), `as_filed`: is the amount in the filing for the same year?, and
  `element`: what the line is in the Danish XBRL taxonomy, as far as its
  name tells. See the section on elements.

- `movements`:

  the fixed asset note, as
  [`read_pdf_movements()`](https://dataniel.github.io/cvrr/reference/read_pdf_movements.md)

- `checks`:

  one row per report and check: `check`, `ok`, `detail`

## The statements

Each is found the same way: it adds up, line by line, to its last line.
What tells them apart is the title on the page and what that line is
called: the result for the year, assets and liabilities in total, cash
at the end of the year, equity at the end of the year. No other line has
to have a name known beforehand. The balance sheet is two statements,
`"assets"` and `"liabilities"`, also where both are on one page. All but
the income statement need a title on their page, as "Balance",
"Passiver", "Pengestrømsopgørelse" or "Egenkapital", for a table that
adds up to a balance at the end of the year is found in many notes.

A note to the income statement adds up to its line. A note to the others
may instead end in it, as the fixed asset note ends in the carrying
amount after the movements of the year, and that counts as well.

## Accounts in several documents

Put the documents in one folder. The income statement may be in one of
them and the notes in others: a document with no income statement of its
own is taken to be the notes to one that has, and they are read as one.

They are matched by company, as CVR number or name, and by period. Where
a document does not say whose it is, it goes with the accounts in its
folder, if they are all one company's; where it does not say for which
period, by the year in its file name or over its columns. So with
several companies, give each a folder, and with several years put the
year in the file name, such as `noter 2023.pdf`. A document that could
belong to more than one is left by itself and named in a warning.
`documents` in `reports` lists what was put together, and `file` and
`page` say where each figure is from.

Two documents that each have an income statement, such as the filed
report and the internal one, stay two reports. Notes go with the longer
of them. A line may be explained in the accounts and again in another
document; both are returned, so take one `file` at a time when adding up
notes.

## Many reports

A report takes a second or two. With `cores` the files are shared out
between that many R processes, which needs the package mirai; the result
is the same. It takes some seconds to start them, so it pays from some
twenty files on. A single scanned file is the exception: its pages are
shared out instead, which pays at once, as a page takes a second or two
to recognise.

## Scanned reports

A scanned report, or one printed to PDF as an image, is a picture with
no words in it. With the package tesseract installed, with Danish, such
pages are recognised, on this machine. It takes a second or two a page,
and only those pages are recognised.

By default a scanned report is read for its income statement and its
notes. All pages are first recognised coarsely, which is quick and
enough to find the income statement; that page, the pages of figures
after it but for the other statements, and the front page are then
recognised well. The balance sheet, cash flow and equity of such a
report are `"not read"` in `reports`. With `all = TRUE` every page is
recognised well and every statement read, as in a report that has its
text. A report with its text is read in full either way. A digit read
wrong looks like any other, so a figure from such a page is no more to
be trusted than the checks make it: what does not add up is not
verified. `ocr` in `accounts` marks those figures, and `ocr_pages` in
`reports` counts the pages.

A page with a statement on it that does not add up is recognised again,
in up to four other ways: closer, as one column, in black and white, and
as the page lays itself out. The reading where most adds up is kept, so
a poor scan takes longer. A minus that recognition lost is put back
where a sum shows it and so is a digit read as one that looks like it
(see `corrected` in
[`read_pdf_income()`](https://dataniel.github.io/cvrr/reference/read_pdf_income.md)).
A dash that stands for nothing may be read as "-9" or "-1": where a
column worked out from others shows it (see the check **columns
agree**), a single digit among amounts is taken for one, and where a
line across holds with one figure read as it may have been, and that
figure alone, that is put right too.

Internal accounts are often put together of both: pages printed from a
program, and pages scanned or pasted in as a picture. Each page is taken
as it is. A page whose words are only a heading, a stamp or a signature
over a table that is a picture is recognised too, and what is printed as
text on it is kept as it is; so is a page whose text is no text, a font
without its letters. Only a report that is mostly pictures is read for
its income statement alone without `all`.

What was recognised is kept for the session, so that reading the same
file again is quick. It is kept in the session's temporary folder and
gone when R closes, as the words of internal accounts are not to lie
about. With `options(cvrr.ocr_cache = "<folder>")` it is kept there
between sessions, and with `options(cvrr.ocr_cache = FALSE)` nothing is
kept.

Install it with `install.packages("tesseract")` and then
`tesseract::tesseract_download("dan")`.

## Elements

`element` in `accounts` says what a line is in the Danish XBRL taxonomy,
such as `OtherExternalExpenses`, so that internal accounts, which have
no XBRL, can be put side by side with each other and with the filings.
It is told by the line's name, from a dictionary learned from public
reports, where both the print and the XBRL are to be had: what a line is
called in many of them, and which element the same amount is in the
filing. It knows the names more than one company uses. A line in a
statement whose name it does not know is asked of the taxonomy's own
names, so that a line no public report has may be named all the same;
where a name is several elements there, as "Anden gæld" is short and
long term debt, the total the line is under tells which, and the newest
element is taken. The notes are not asked of the taxonomy: there its
names were wrong as often as right. `element` is `NA` where neither
knows.

A name does not say whether a debt or a receivable is long or short
term: "Gæld til pengeinstitutter" is printed under both. The total a
line is under does, as "Langfristede gældsforpligtelser" or
"Omsætningsaktiver", and so does a line's own name; a note is the term
of the line it explains. The total is the one the line is added into,
traced by the amounts, and not the first after it: long term debt of one
line with no total of its own is no part of the short term debt below
it. Held against public reports it learned nothing from, it names nine
lines of ten in the statements and six of ten in the notes, and names
them right 19 times of 20 in the statements and 9 of 10 in the notes. A
name is not a definition: hold `element` against the line where it
matters.

## The checks

Within the statements:

- **income statement adds up**: the lines come to the result for the
  year.

- **balance sheet adds up**: assets and liabilities each come to their
  total.

- **assets equal liabilities**: the two totals are one amount.

- **cash flow adds up**: down to the cash at the end of the year.

These three are told by this year's column. Where an earlier column does
not add up, the check says yes all the same and `detail` says which.

- **notes add up**: the notes the statements refer to come to the
  amounts of their lines, or end in them. `detail` names those that do
  not, and those where no figures were found, which may be notes in
  words. A note that tells only a part of its line is named as a part of
  it, and is not against: the staff costs among the administration
  costs, under the line's own name and with less; what falls due after
  five years; or a note that is not half of its line, as the fee to the
  auditor. Nor is a note to a line of nothing. Where only this year's
  column of a note comes to its line, that column is reconciled and the
  others are not. A line with two notes, as the depreciation on
  intangible and tangible assets, is a line of each together.

- **notes add up in themselves**: each note by itself, whatever the
  statement says: a total in it, "i alt", at the end of the year, or
  with no name under a rule, is the sum of the lines above it, and what
  an asset is worth is its cost less its depreciation, with its
  write-ups. `detail` names the note and the total that is not.

- **columns agree**: a column worked out from the others is what they
  give. Internal accounts set the budget beside the year and the
  variance beside both, or the months or quarters beside the year: the
  variance is the one less the other, either way round, a per cent
  column is the variance over the one or the one over the other, and a
  total is the columns next to it. Such columns are found by their
  figures, in the statements and the notes, where three lines of four or
  more hold; no header has to say what they are. `detail` says what was
  found, or the lines where it does not hold. `NA` where no column
  follows from others, as in most published reports. A column worked out
  from others is `reconciled` where it holds on every line and they are
  reconciled, as a per cent column is that is never added.

Between them:

- **cash as in the balance sheet**: the cash at the end of the cash flow
  is a line of the assets.

- **equity as in the balance sheet**: the statement of changes in equity
  ends in the equity of the balance sheet.

- **assets in the balance sheet**: the carrying amount of each class in
  the fixed asset note is on another page of the report as well.

Against the filing, asked only where `xbrl` has it:

- **result as filed**, **gross profit as filed**, **assets as filed**
  and **period as filed**: the same as in the XBRL filing for that
  company and year.

Four more tell what to look into, and do not count against a report:

- **result carried over**: the result for the year is in the cash flow
  or the statement of changes in equity. Where it is split between
  reserves there, it is not found as one amount.

- **gross profit is specified**: is there anything to show what gross
  profit is made up of, in the statement or in a note? Published
  accounts may leave that out; it is what internal ones are for.

- **depreciation agrees**: the year's charge in the fixed asset note is
  the one in the income statement, the cash flow or their notes. It is
  not where gains and losses on sales are in the same line.

- **last year as reported then**: where the report for the year before
  is read too, the figures for last year in this one are those it gave
  for its year. It says no where a statement ends elsewhere than it did,
  as the result or the total of assets restated since, or misread in
  either. Where only figures have been put on other lines and the
  statements end where they did, it says yes and `detail` names those
  lines. A year in thousands may be a thousand off one in kroner.

`ok` is `NA` where there was nothing to ask. A report is `verified` if
its income statement adds up and no check that counts says no; look at
the others by hand.

## See also

[`pdf_lines()`](https://dataniel.github.io/cvrr/reference/pdf_lines.md)
for tidy data, each fact once, and
[`pdf_panel()`](https://dataniel.github.io/cvrr/reference/pdf_panel.md)
for one row per company and year as
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md);
[`write_pdf_accounts()`](https://dataniel.github.io/cvrr/reference/write_pdf_accounts.md)
to read it in a workbook;
[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
for the same from XBRL;
[`read_pdf_tables()`](https://dataniel.github.io/cvrr/reference/read_pdf_tables.md)
for what is in none of the parts.

## Examples

``` r
if (FALSE) { # \dontrun{
filed <- read_reports("materiale/xbrl")
a <- read_pdf_accounts("internt", xbrl = filed)
a$reports[c("cvr", "period_end", "verified", "income", "balance", "cash_flow")]

# From revenue to gross profit, with the notes to each line
x <- a$accounts[a$accounts$statement == "income" & a$accounts$column == 1, ]
x[c("cvr", "year", "explains", "label", "value", "as_filed")]

# The balance sheet, both sides
a$accounts[a$accounts$statement %in% c("assets", "liabilities") &
             a$accounts$part == "statement", c("statement", "label", "year", "value")]

write_pdf_accounts(a, "regnskaber.xlsx")
} # }
```
