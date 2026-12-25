# The statements in PDFs, found and checked

The second of three steps:
[`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
reads the PDFs, `pdf_verify()` finds whose reports they are, the income
statement, the balance sheet, the cash flow and the statement of changes
in equity, each with its notes, and the movements in fixed assets, and
checks each figure that has something to be checked against;
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
takes out what is wanted, tidy and verified. Printed, it says for each
report what passed and what failed.

Made for reports that are not in the register, such as a company's
internal accounts with specifications of revenue and costs. Nothing
leaves the machine.
[`pdf_write()`](https://dataniel.github.io/cvrr/reference/pdf_write.md)
sets it all out in a workbook to read.

## Usage

``` r
pdf_verify(x, xbrl = NULL, cores = 1, previous = NULL)
```

## Arguments

- x:

  What
  [`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
  returned; or PDF files or folders, to be read first.

- xbrl:

  The filings to hold the reports against: what
  [`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
  or
  [`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
  returned, or a folder of XBRL files. `NULL` for none.

- cores:

  How many R processes to share the reports between. `1`, the default,
  uses only this session. See the section on many reports.

- previous:

  What `pdf_verify()` returned for earlier years, to hold each report's
  figures for last year against: `NULL` for none. A report for the year
  before read in the same run is used first. So last year's reports,
  verified once, need not be read again.

## Value

An object of class `cvrr_pdf_accounts`, a list of tibbles:

- `reports`:

  one row per report, as
  [`read_pdf_reports()`](https://dataniel.github.io/cvrr/reference/read_pdf_reports.md),
  with the `documents` it was read from, `verified`, the checks that
  said no in `failed`, how many of those that count said yes in
  `passed`, and for `income`, `balance`, `cash_flow` and `equity`
  whether it was found and adds up: `"adds up"`, `"adds up this year"`
  (an earlier column does not), `"does not add up"` or `"not found"`.
  `notes` is the number of notes read, `figures` the number of figures,
  `ocr_pages` the number of pages read by text recognition. `currency`
  is the currency the report says it is in (`"DKK"`, `"USD"`, `"EUR"`,
  ...): in a sentence on how it is presented, else over its columns,
  else in its text; `NA` where it says none. `unit` is what most figures
  of the statements were printed in, 1 or 1,000, and `value` is in
  units; 1,000,000 for a report in millions, whose figures are as
  printed and named in a warning. `group` says if it has the statements
  of a group, by the words over a column or by two statements of which
  the parent's holds its shares in subsidiaries; see `basis` in
  [`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md).
  `why` is `"verified"` or why not, as
  [`pdf_review()`](https://dataniel.github.io/cvrr/reference/pdf_review.md)
  tells it.

- `accounts`:

  every statement and its notes, as
  [`read_pdf_income()`](https://dataniel.github.io/cvrr/reference/read_pdf_income.md),
  with `statement` (`"income"`, `"assets"`, `"liabilities"`,
  `"cash flow"` or `"equity"`; for a note, the statement its line is
  in), `under` (the heading a line of a statement stands under, as
  "Kortfristede gældsforpligtelser", until the next sum; `NA` in the
  notes, which have `heading`), `basis` (`"parent"` or `"consolidated"`:
  by the words over the column, else by the balance sheet its amounts
  end in), `as_filed`: is the amount in the filing for the same year?,
  and `element`: what the line is in the Danish XBRL taxonomy, as far as
  its name tells. See the section on elements.

- `movements`:

  the fixed asset note, as
  [`read_pdf_movements()`](https://dataniel.github.io/cvrr/reference/read_pdf_movements.md)

- `tax`:

  the tax pages, one row per line and column, with the figures as
  printed. `kind` is `"computation"` (of taxable income),
  `"depreciation"` (for tax, pool by pool), `"deferred"` (the value in
  the accounts and for tax, the difference, and the tax of it),
  `"losses"` (carried forward) or `"personal"` (the owner's tax). `role`
  is `"start"` (the first line, as the result before tax), `"line"`
  (what is added or taken off), `"sum"`, `"end"` (what it comes to, as
  the taxable income) or `"tax"` (the tax at the rate after that; in the
  owner's tax, the taxes and what is paid). `rate` is the rate a figure
  is of the one it is worked out from, as 0.22 of the taxable income or
  0.25 of the basis for depreciation, where it is one. `section` is the
  words over a part, as "Permanente forskelle"; `heading` the heading of
  the table, or of the note it stands in; `reconciled` that it adds up
  from its first line to its end. The lines are named as lines of the
  accounts, as "Indtægter af kapitalandele i dattervirksomheder", but
  they are no part of the statements or their notes: a note ends where a
  tax table begins, and a note that begins with the computation of
  taxable income is what comes after it, the tax at the rate and what is
  added to that.

- `key_figures`:

  the main amounts and ratios of several years, one row per figure and
  year: `title`, `section` and `label` as printed, `table` and `line`
  (which table on the page, which row of it), `measure` (`"amount"`,
  `"ratio"` or `"number"`), `column`, `header`, `year`, `value` (amounts
  in units), `unit` and `step` (the last digit printed), `element`,
  `statement_line` (the line of the statements it is) and `agrees`: with
  the statements, or with the amounts beside it. `NA` where there was
  nothing to hold it against.

- `checks`:

  one row per report and check: `check`, `ok`, `detail`, `diff` (what it
  is off by, where it can tell) and `share` (that over the total assets)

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

## The tax pages

Internal accounts often have the accountant's tax pages behind them: the
computation of taxable income, the depreciation for tax, the deferred
tax, the losses carried forward, and behind the accounts of a business
that is taxed in its owner, the owner's tax. Their lines are named as
lines of the accounts, but they are corrections with the sign the tax
law gives them, values for tax, or the owner's: none of them is a
statement or a note.

They are found by a heading the tax law gives, as "Opgørelse af
skattepligtig indkomst", "Skattemæssige afskrivninger" or "Opgørelse af
udskudt skat", and with none by a result where the lines under it come
to the taxable income; each ends where its sums do. A table that begins
at a subtotal of the income statement and ends in an amount the
statement does not have carries the statement on, to the taxable income
or the tax result of a business, and is no second income statement,
whatever its heading says. The owner's tax is told by its lines,
whatever its heading: personal and capital income, the labour market
contribution, the taxes to the state and the municipality. Each table is
read into `tax` with its kind and held against the accounts in the
checks below; the owner's tax is never held against the business. None
of those checks counts against a report: the tax pages are kept apart
from the statements, and a computation that does not add up as read says
the table was misread, not the accounts.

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

A report with text in it takes about half a second: 40 took 21 seconds
with one process and 10 with eight, 360 took 40 with eight. With `cores`
the files are shared out between that many R processes, which needs the
package mirai; the result is the same. It takes some seconds to start
them, so it does not pay for a few files. A single scanned file is the
exception: its pages are shared out instead, which pays at once, as a
page takes a second or two to recognise.

## Scanned reports

A scanned report, or one printed to PDF as an image, is a picture with
no words in it. With the package tesseract installed, with Danish, such
pages are recognised, on this machine. It takes a second or two a page,
and only those pages are recognised. RapidOCR, through the package
reticulate, reads scans better and faster; see
[`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
for the choice of engine.

That is done by
[`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md),
for every page, once: keep what it gives, and the recognition need not
be done again. A digit read wrong looks like any other, so a figure from
such a page is no more to be trusted than the checks make it: what does
not add up is not verified. `ocr` in `accounts` marks those figures, and
`ocr_pages` in `reports` counts the pages.

A page with a statement on it that does not add up is recognised again,
in up to four other ways: closer, as one column, in black and white, and
as the page lays itself out (with RapidOCR only closer, and in black and
white). The reading where most adds up is kept, so a poor scan takes
longer. A minus that recognition lost is put back where a sum shows it
and so is a digit read as one that looks like it (see `corrected` in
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
without its letters.

What was recognised is kept for the session, so that reading the same
file again is quick. It is kept in the session's temporary folder and
gone when R closes, as the words of internal accounts are not to lie
about. With `options(cvrr.ocr_cache = "<folder>")` it is kept there
between sessions, and with `options(cvrr.ocr_cache = FALSE)` nothing is
kept.

Install it with `install.packages("tesseract")` and then
`tesseract::tesseract_download("dan")`, or for RapidOCR
`install.packages("reticulate")`.

## Elements

`element` in `accounts` says what a line is in the Danish XBRL taxonomy,
such as `OtherExternalExpenses`, so that internal accounts, which have
no XBRL, can be put side by side with each other and with the filings.
It is told by the line's name, from a dictionary learned from public
reports, where both the print and the XBRL are to be had: what a line is
called in many of them, and which element the same amount is in the
filing. It knows the names more than one company uses. A line in a
statement whose name it does not know is asked of the taxonomy's own
names, Danish and English, so that a line no public report has may be
named all the same; where a name is several elements there, as "Anden
gæld" is short and long term debt, the total the line is under tells
which, and the newest element is taken. The notes are not asked of the
taxonomy: there its names were wrong as often as right.

A name that is not known as it stands is asked by the stems of its words
("Øvrige tilgodehavender" is "Andre tilgodehavender"), and then as a
known name with a letter wrong, as a scan may give it. `element` is `NA`
where none of it tells.

A name does not say whether a debt or a receivable is long or short
term: "Gæld til pengeinstitutter" is printed under both. The heading or
the total a line is under does, as "Langfristede gældsforpligtelser" or
"Omsætningsaktiver", and so does a line's own name; a note is the term
of the line it explains. The total is the one the line is added into,
traced by the amounts, and not the first after it: long term debt of one
line with no total of its own is no part of the short term debt below
it. The headings are in `under`, and a sum with no name of its own is
named by its heading.

Held against public reports it learned nothing from, it names 97 figures
of 100 in the statements and 77 of 100 in the notes, and 97 of 100 of
them right in both. A name is not a definition: hold `element` against
the line where it matters.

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
  write-ups. A total over parts with sums of their own, as the external
  costs over those of the premises, the cars and the office, is all of
  them; and a line named as at the end of the year that the total below
  takes in, as the stock taken off the goods for sale, is a line. As in
  the statements, this year's column is what counts; `detail` names the
  note and the total that is not, or that is not in an earlier column
  only.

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
  is a line of the assets, by itself or less what is drawn on the bank:
  a line of the liabilities that makes up the difference in both years.
  In a report with the accounts of both group and parent it is asked of
  the one the cash flow is for.

- **equity as in the balance sheet**: the statement of changes in equity
  ends in the equity of the balance sheet, the group's in the group's
  and the parent's in the parent's.

- **assets in the balance sheet**: the carrying amount of each class in
  the fixed asset note is on another page of the report as well.

Against the filing, asked only where `xbrl` has it:

- **result as filed**, **gross profit as filed**, **assets as filed**
  and **period as filed**: the same as in the XBRL filing for that
  company and year.

Eighteen more tell what to look into, and do not count against a report:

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

- **taxable income adds up**: the computation of taxable income
  ("Opgørelse af skattepligtig indkomst"), where the report has one,
  comes through what it adds and takes off to the taxable income, and
  begins at a line of the income statement: the result before tax where
  it says so, or another, as the operating result where a business works
  out its tax result from that. A taxable income in kroner printed only
  rounded down to a hundred adds up. See the tax pages above and `tax`
  below. In 68 internal reports read in 2026, 24 of 56 computations did
  not, as read.

- **tax at the rate**: the taxable income at the rate the computation
  names is the tax in it, or else a tax in the notes or the statement.
  Where no rate is named, the tax is the Danish 22 per cent of it, or
  the Greenlandic 25 per cent, and up to 26.5 with the surcharge of 6
  per cent on what was not paid on account. A loss carried forward,
  joint taxation or a deferred tax may well make it otherwise. The
  taxable income is rounded down to a hundred kroner first, so it may be
  that much off.

- **tax depreciation agrees**: the depreciation for tax is a line of a
  computation of taxable income: all of it, each pool, or each table of
  it, or what it is more or less than the depreciation in the accounts.

- **depreciation in the computation agrees**: the depreciation in the
  accounts that a computation of taxable income adds back is that of the
  income statement, its notes or the cash flow: one line of it, or the
  lines together. A computation may add up and still be of other
  figures, as a draft's.

- **deferred tax as in the balance sheet**: the deferred tax at the
  rate, in the table of what stands at one value in the accounts and
  another for tax, is the provision, or the asset, in the balance sheet.

- **change in deferred tax agrees**: the deferred tax of the year, in
  the note on the tax or the statement, is what the provision less the
  asset moved by in the balance sheet over the year; or, where a note
  shows how the provision moved from last year's amount, one of its
  lines, for the rest may have gone through the equity, come with a
  merger or followed a new rate. It is asked of any report with deferred
  tax, and needs no tax pages. Over 149 public reports it was asked of
  49, and 44 agreed; in the other five the printed notes disagree with
  each other too, or a company was bought.

And the statements against each other, as
[`check_cashflow()`](https://dataniel.github.io/cvrr/reference/check_cashflow.md)
and the checks between the statements of
[`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md)
hold a filing. A cash flow can add up and still be wrong, for an amount
read onto the wrong line leaves every total as it was; the rest of the
report shows it. None of these is an identity, so they are judged within
5 per cent of the larger amount, and `detail` says which way a gap runs,
for that tells a reason from a mistake. A thousand apart is said to be a
unit read wrong.

- **purchases as in the fixed asset note**: what the cash flow says was
  bought is what the note says was added. Less is a lease, or assets
  that came with a company bought; more is cash spent on what the note
  never received.

- **depreciation in the cash flow agrees**: what the cash flow adds back
  is the charge in the income statement.

- **inventories as in the balance sheet**: the change in the cash flow
  is the change between the two years of the balance sheet.

- **debt as in the balance sheet**: debt raised less repaid is what the
  long term debt, with the part of it due within a year, moved by; or
  with short term bank debt too. Borrowed more than owed is the one to
  look into: it is what a grant booked as a loan looks like.

- **capital as in the balance sheet**: a capital increase for cash is
  what the capital and the share premium moved by.

- **dividend as proposed**: the dividend paid is the one proposed at the
  end of last year.

- **equity carried forward**: last year's equity, the result for the
  year and at most three of what else the report shows moved it (the
  dividend, the capital, treasury shares, the lines of the statement of
  changes in equity) come to this year's. It needs no statement of
  changes in equity, which internal accounts often leave out. Over 149
  public reports read in 2026 it was asked of 123, and 114 agreed.

- **key figures as in the statements**: the table of several years
  ("Hoved- og nøgletal") has the amounts of the statements in this year
  and last, and in every year of it a ratio is what the amounts beside
  it give, and the change in cash what the three cash flows come to.
  `detail` names the row and the year. A ratio by another definition is
  not held against the usual one. See the section below.

Each check that says no has the amount it is off by in `diff`, where it
can tell, and that over the total assets in `share`: a krone out and
half the balance sheet out are both a no.
[`pdf_review()`](https://dataniel.github.io/cvrr/reference/pdf_review.md)
sorts them by cause and size, with the pages to open.

## Key figures

A management's review sets out the main amounts and ratios for five
years. Three of those years are in no statement of the report, so a
report for 2023 has figures back to 2019. They are read into
`key_figures`, one row per figure and year;
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
with `"key_figures"` gives them tidy.

What a row is needs no name known beforehand: one with the amounts of a
line of the statements in both years is that line, and takes its element
from it. A table that does not say whether it is in thousands or
millions is in what makes its rows lines of the statements. The three
older years are held against the ratios: the equity ratio printed for
2019 is the equity for 2019 over the total assets for 2019, or one of
the three was misread or misprinted. Over 360 public reports read in
2026, 55 had such a table, and the ones that did not hold were misprints
in the report every time they were looked up.

## What verified is

`ok` is `NA` where there was nothing to ask. A report is `verified` if
its income statement adds up and no check that counts says no; look at
the others by hand.

## See also

[`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md),
the step before;
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md),
the step after;
[`pdf_write()`](https://dataniel.github.io/cvrr/reference/pdf_write.md)
to read it all in a workbook;
[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
for the same from XBRL;
[`read_pdf_tables()`](https://dataniel.github.io/cvrr/reference/read_pdf_tables.md)
for what is in none of the statements.

## Examples

``` r
if (FALSE) { # \dontrun{
t <- pdf_text("internt")
a <- pdf_verify(t, xbrl = read_reports("materiale/xbrl"))
a                                    # what passed and what failed
pdf_review(a)                        # what failed, why, and where to look

# Next year, with this year's verified reports to hold last year against
b <- pdf_verify(pdf_text("internt-2024"), previous = a)
pdf_extract(a, "income")
pdf_write(a, "regnskaber.xlsx")
} # }
```
