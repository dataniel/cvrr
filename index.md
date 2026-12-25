[![R-CMD-check](https://github.com/dataniel/cvrr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/dataniel/cvrr/actions/workflows/R-CMD-check.yaml)
[![License:
MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![pkgdown](https://img.shields.io/badge/docs-pkgdown-blue.svg)](https://dataniel.github.io/cvrr)

> **Experimental.** From a list of CVR numbers to analysable accounting
> data, in one package: search Erhvervsstyrelsens distribution service,
> download what it found, and read it, the XBRL filings and the printed
> reports alike. Danish and Greenlandic companies alike — Greenland’s
> own register was folded into CVR in 2018, and its companies file under
> the same taxonomy. Split out of
> [daos](https://github.com/dataniel/daos), and named for the functions
> it has always been made of.

## Installation

``` r
pak::pak("dataniel/cvrr")
```

## Two functions

``` r
library(cvrr)

fetch_reports(c("12345678", "87654321"), 2020:2024, "materiale",
              contact = "you@example.com")
d <- read_reports("materiale")

d$panel             # one row per company and year: figures, ratios, checks
d$income_statement  # lines, in statement order; also balance, cash_flow, ...
d$findings          # what does not hold together, most serious first
d$corrections       # what was put right, as filed and as corrected
d$left_out          # the reports that are not in the data, and why
```

[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md)
finds every annual report and downloads the XBRL. Any number of
companies will do, and an interrupted run is finished by running the
same call again. `type = c("xbrl", "pdf")` fetches the printed report as
well, `"xhtml"` is what listed companies file, and `"all"` is all three.
With `fallback = TRUE` the formats are an order of preference: the PDF
only for the reports that have no XBRL.

To look before you download, search with
[`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md).
The hits are kept as `hits.rds` in the folder, so they can be seen again
another day, and another format fetched without a new search:

``` r
hits <- find_reports("12345678", 2020:2024, "materiale", contact = "you@example.com")
hits                                    # which reports, in which formats
fetch_reports(hits[hits$period_end >= "2023-01-01", ])

hits <- read_hits("materiale")          # another day
fetch_reports(hits, type = "pdf")
```

Put your address in `.Renviron` as `CVR_CONTACT=you@example.com`, and
`contact` can be left out.

[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
reads the filings, corrects the figures that are demonstrably tagged
wrong, runs the checks and builds the tables, all from the same
corrected facts. A report that does not add up is marked and not
removed. It reads XBRL; a report that exists only as PDF or XHTML is
listed in `left_out`, and the PDFs have [a route of their
own](#the-printed-report). Give it the register, and the panel has each
company’s industry and compares within it:

``` r
d <- read_reports("materiale", register = cvr_register("register.rds"))
xbrl_report(d, "12345678.html", cvr = "12345678")
```

With thousands of reports, `cores` shares the work between several R
processes. It needs the package mirai, and the result is the same. 4,304
reports took about a minute with one core and 23 seconds with eight.
Below some 500 reports one core is as fast:

``` r
d <- read_reports("materiale", cores = 8)
```

### One statement, some years, only what passed the checks

The statements hold every company and year. `all_passed` is on every
row:

``` r
library(dplyr)

d$income_statement |>
  filter(format(period_end, "%Y") %in% 2022:2024, all_passed)
```

`d$balance` and `d$cash_flow` work the same way. `all_passed` is `TRUE`
for a report that passed every check, `FALSE` for one that failed any,
named in `failed_checks` in `d$panel`, and `NA` where a statement could
not be checked. A fixed asset note that leaves a class out, such as
ships, is completed from the rest of the report, and `movements_missing`
names the class. A report without a cash flow statement, as most small
companies’ are, passes on what it has: it has no rows in `d$cash_flow`,
and `has_cash_flow` is `FALSE`. `reconciled` is the narrower question,
whether that one statement adds up.

`value` is the figure as the filer wrote it, with costs mostly positive.
`contribution` has the sign it has in the result, and 0 for subtotals,
so a statement can simply be summed:

``` r
d$income_statement |>
  filter(all_passed) |>
  summarise(result = sum(contribution), .by = c(cvr, period_end))
```

### Do the statements agree with each other?

Three more checks are in `d$panel`, each with the amount it is off by.
They do not count in `all_passed`, because a difference often has a
legitimate reason:

| Column | The question | The amount |
|----|----|----|
| `equity_explained` | Opening equity, the result, dividends and capital changes give the closing equity | `equity_gap` |
| `depreciation_matches_note` | The income statement’s depreciation is the fixed asset note’s | `depreciation_gap` |
| `subtotals_add_up` | No subtotal in the balance sheet is less than its lines | `subtotal_gap` |

`d$subtotals` lists the balance sheet subtotals that are not the sum of
their lines.

That is the daily use. Everything below is the parts these two are made
of, for when a step is wanted on its own or done differently.

## The steps, one by one

``` r
cvr_query(
  cvr          = c("12345678", "87654321"),
  enddate_from = "2020-01-01",
  enddate_to   = "2024-12-31"
) |>
  cvr_search(contact = "you@example.com", scroll = TRUE) |>
  cvr_hits() |>
  subset(dokumentmimetype == "application/xml") |>
  cvr_download("materiale/xbrl", name_by = c("cvrnummer", "slutdato"))

# a whole directory, taxonomy and all
x <- read_xbrl("materiale/xbrl")

a <- xbrl_accounts(x)
a$company           # who the company is
a$location          # where it is
a$audit             # who audited it, who filed it, with what tool
a$checks            # whether any of it adds up
a$income_statement  # lines, in statement order
a$balance           # lines, with the ones the filer left out derived
a$cash_flow         # the cash flow statement, as reported
a$movements         # the fixed asset note, movement by movement
a$prose             # what management wrote
```

Every table opens with the same key — `cvr`, `name`, `period_start`,
`period_end` — and ends with `file`, so moving between them needs no
looking and every figure can be traced back to the document it came
from. The three statements carry `reconciled` on every row, so filtering
to the lines that add up needs no join, and `checks` gathers the
per-filing verdicts in one place.

## Validate once, use many times

Screening, the panel and the reports all need the same work done first:
the tagging put right, the three statements checked and solved line by
line.
[`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md)
does it once and attaches it to the facts, and every later step reads it
instead of doing it again:

``` r
v <- read_xbrl("materiale/xbrl") |>
  xbrl_validate()
s <- xbrl_screen(v)
p <- xbrl_panel(v)
xbrl_report(v, "12345678.html", cvr = "12345678", peers = p)
```

The result is still the facts, not a panel. A panel keeps a few dozen
variables per company and year and drops the rest: the notes and the
dimensions, the lines beyond its variables, and where each figure came
from. A subset of whole filings (`v[v$cvr == "12345678", ]`) keeps the
work. Each filing is fingerprinted, so a figure changed after validation
is never read from stale work. That filing is simply done again.

## A panel to analyse

[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
turns the filings into one row per company and year, with the statement
figures as named variables (`revenue`, `gross_profit`,
`operating_profit`, `profit`, `assets`, `equity`, `cash`,
`cf_operating`, …) beside the company’s background and how far its
figures can be trusted. A company’s time series and a cross-section of
many companies are the same table:

``` r
p <- xbrl_panel(x)
p[p$cvr == "12345678", c("period_end", "gross_profit", "operating_profit", "equity")]
```

It is built from the statements as
[`xbrl_lines()`](https://dataniel.github.io/cvrr/reference/xbrl_lines.md)
gives them, after the tagging has been put right. One sign convention
holds throughout: costs are positive amounts, a loss is negative, and
tax is signed by the two results on either side of it. A cost the
statement adds, as depreciation written back, is in truth an income and
is below zero. A figure the filing does not report is `NA` and never an
estimate. Most class B filings start at the gross profit, so `revenue`
is there for 13% of the corpus and `gross_profit` for 97%. In 99.9% of
rows the assets equal equity, provisions and debt.

## Ratios, and how robust a company is

[`xbrl_ratios()`](https://dataniel.github.io/cvrr/reference/xbrl_ratios.md)
adds the ratios statistics offices publish, the change from the previous
year, and each company’s place among comparable companies the same year.
[`xbrl_robustness()`](https://dataniel.github.io/cvrr/reference/xbrl_robustness.md)
adds the signs of financial vulnerability: negative equity, capital
lost, thin equity, two losses, heavy short-term debt, weak interest
cover, a return well under peers, youth, and a going concern
uncertainty. It also says how far the gross profit could fall before the
operating profit is gone, and how many months of wages the cash covers:

``` r
r <- xbrl_robustness(xbrl_panel(x))
r[r$n_factors >= 3, c("cvr", "name", "period_end", "n_factors")]
```

The factors are held against the data. A company that files no annual
report in the next two years has most often ceased. With weak interest
cover, capital lost or a weak return that happened 2.6-2.7 times as
often as without, and with four or more factors 13.5% of the time
against 4.8% with none. A branch of industry is the better comparison
group, but it is not in a filing. Join it from a register extract and
pass `group = "branch"`.

## A report

[`xbrl_report()`](https://dataniel.github.io/cvrr/reference/xbrl_report.md)
runs the whole chain (standardise, screen, panel, ratios, robustness)
and writes one self-contained HTML page. The data decides which report
it is: one company in one year, one company over time, many companies in
one year, or many over time. `type` overrides that. The page opens with
what matters most, in sentences, and has the tables behind them
underneath:

``` r
xbrl_report(x, "12345678.html", cvr = "12345678", peers = xbrl_panel(x))
xbrl_report(x, "all.html")
```

The content is also there as data.
[`xbrl_report_data()`](https://dataniel.github.io/cvrr/reference/xbrl_report_data.md)
returns the tables and the sentences, so a report of one’s own can be
built from the same parts. The page needs nothing outside R, no pandoc
and no internet. It is in Danish by default, and `lang = "en"` gives
English.

## Which filings are worth reading?

[`xbrl_screen()`](https://dataniel.github.io/cvrr/reference/xbrl_screen.md)
runs every check over a pile of filings and returns what they found, one
row per finding, ranked by how much it would change what a reader takes
from the accounts:

``` r
s <- xbrl_screen(x)
s[s$severity == "high", ]
```

The checks cover an auditor’s qualified, adverse or missing opinion and
a going concern uncertainty, a balance sheet that does not balance, an
income statement step no signs explain, a cash flow statement that does
not add up or reports borrowing the balance sheet does not owe, balances
that reopen on a different amount in the next year’s filing, equity that
moved without a reason, notes that do not come to their line, and what
is hardly plausible, such as staff costs with no employees. Each finding
carries its amount and its share of total assets, so a rounding
difference at a large company does not outrank a real gap at a small
one.

The tagging is put right before the accounts are screened.
[`xbrl_standardise()`](https://dataniel.github.io/cvrr/reference/xbrl_standardise.md)
finds figures tagged in thousands where the filing is in kroner and puts
them back. It also reverses a cash flow sign where the activity adds up
only that way. A sign the activity adds up with is left alone, because
then it means something. It keeps the figure as tagged beside the
corrected one. Over 4,304 Danish and Greenlandic filings for 2020-2024,
148 figures and 17 signs are corrected first. Then 957 filings have a
finding and 90 a serious one. The serious findings are 81 auditor’s
opinions that are qualified, adverse or missing, and 11 cash flow
figures that do not add up. Each finding carries the filing’s background
(accounting class, legal form, level of assurance, part of a group or
not), so like can be compared with like.

A finding is a reason to read the report, not a conclusion about it.

## A cash flow statement that adds up, and is still wrong

Greenland Airports’ 2025 group accounts reported a DKK 400 million state
grant as new long-term borrowing. Every total in the cash flow statement
still added up, because moving an amount between activities leaves the
totals alone.
[`check_cashflow()`](https://dataniel.github.io/cvrr/reference/check_cashflow.md)
holds the statement against the balance sheet, the income statement and
the fixed asset note, and on that filing it finds 364 million of
borrowing the balance sheet does not owe. It also names the line in
investing that takes the same amount back out: a grant taken to income,
tagged in the XBRL as `SaleOfOtherCompany`.

``` r
cf <- check_cashflow(x)
cf[cf$verdict == "borrowed more than owed", ]
```

## The printed report

A filing usually exists as both a PDF and an XML file. The XML is XBRL,
the machine-readable form, and
[`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
turns it into a tibble with one row per reported fact: its value, its
context dates, its unit, the namespace that identifies it in the
taxonomy, and every dimension the context carries.

The PDF has what the XBRL leaves out, such as the specifications in the
notes. Internal accounts, which are never filed, are in a PDF only.
Three steps read it, on your own machine:

``` r
t <- pdf_text("internt")                # the words; scanned pages recognised
saveRDS(t, "internt.rds")               # the slow step, done once

a <- pdf_verify(t)                      # the statements, read and checked
a                                       # what passed and what failed
pdf_review(a)                           # why it failed, and the page to open

pdf_extract(a, "income")                # tidy, and only what holds
pdf_write(a, "regnskaber.xlsx")         # all of it as a workbook
```

A figure read from a page may be read wrong, so a report counts as
verified only where its statements add up and agree with each other. Of
330 public reports with text in the PDF, 299 did. Some of the others
disagree with themselves in print. With the filings at hand,
`pdf_verify(t, xbrl = )` holds the two against each other.

Two reports seldom print staff costs at the same depth. So
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
gives every line the same place in all reports beside the printed one:
`level_1` is the group, `level_2` the line of the Danish Financial
Statements Act, and `level_3` what is told under it. `placed` says how
the place was found, and `place = c("Fremmed arbejde" = "Vareforbrug")`
puts a name where you want it.

## Signs

XBRL amounts often arrive without a meaningful sign: costs can be
reported as positive numbers, and the convention varies between
preparers.
[`find_signs()`](https://dataniel.github.io/cvrr/reference/find_signs.md)
recovers them, because an income statement has to reconcile — it
searches for the `+1`/`-1`/`0` assignment that makes the line items sum
to the reported total.

``` r
find_signs(income, elementid, value,
           total_label = "ProfitLoss",
           by = c(cvr, period_end))
```

Nothing is dropped: every row comes back with a `status` of `unique`,
`ambiguous`, `unsolved`, `no_total` or `duplicate_total`, and items that
every candidate assignment agreed on are filled in even when the group
as a whole is ambiguous.

The search is tested against an exhaustive one, every assignment
enumerated, on random cases from kroner to a group’s hundred billion.
That test found a precision fault that turned unique answers ambiguous
on large amounts, and the fault is fixed. There is no official answer to
check it against. In 13 versions of the Danish taxonomy, 2010-2025, the
only calculation linkbase is a 2020 income statement for one kind of
education institution. Erhvervsstyrelsen publishes no weights for the
ordinary statements. What the taxonomy does publish is each line’s debit
or credit marking, and on 8,633 solved income statement lines the
recovered sign agrees with it 99.8% of the time.

## The taxonomy is where the meaning lives

An XBRL instance carries facts and no readable text at all: labels, the
statement hierarchy and the debit/credit markings are in the taxonomy
the filing names in one `schemaRef`. Point
[`read_taxonomy()`](https://dataniel.github.io/cvrr/reference/read_taxonomy.md)
at the package Erhvervsstyrelsen publishes and the rest follows.

``` r
tax  <- read_taxonomy("XBRL20241001.zip")
tidy <- read_xbrl("data/xml/13645183_2024-12-31.xml") |>
  add_taxonomy(tax)

check_statement(tidy)
```

Every figure arrives with a stable accounting code from the taxonomy’s
own numbering, its Danish label, whether it is debit or credit, and —
decided by the taxonomy’s declared dimension default rather than by
guesswork — whether it is the group’s figure or the parent company’s.

## The company register

The published reports are one half of what Erhvervsstyrelsen
distributes. The other is the register itself: each company’s names,
addresses, legal form, industry, status, employment and people, every
one of them with the dates it held. The register needs a username and
password, which Erhvervsstyrelsen issues on request; put them in
`.Renviron` as `CVR_USERNAME` and `CVR_PASSWORD`.

``` r
register <- cvr_register_fetch(postcode = 3900:3999) |>   # ever in Greenland
  cvr_register()

# the register on the day each accounting year ended
p <- xbrl_panel(x) |>
  cvr_register_join(register)

# the companies in Greenland each year, and how they came and went
g <- cvr_register_years(register, 2015:2025, postcode = 3900:3999)
table(g$year, g$entry)   # founded, moved_in, reregistered
```

The fetch asks the server only for the fields the tables use, a small
part of a company record: the people attached to a company are the bulk
of it, and are fetched only with `people = TRUE`. A pull saved with
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) is read again with
`cvr_register("pull.rds")`. Ownership shares are the lower bound of the
band they were reported in (5, 10, 15, 20, 25, 33.33, 50, 66.67, 90 or
100 percent).

## Using the service well

[`cvr_search()`](https://dataniel.github.io/cvrr/reference/cvr_search.md)
requires a `contact` email address and sends it as the `User-Agent`
header: Erhvervsstyrelsen asks requests to identify their sender. The
function refuses an empty contact, but it cannot check that the address
is honest — that part is yours.
[`vignette("cvrr")`](https://dataniel.github.io/cvrr/articles/cvrr.md)
covers the rest of the habits worth having: query volume, `scroll` for
complete results, testing small first, and the legal frame around
*reklamebeskyttelse*.

## Functions

**Start here**

| Function | Description |
|----|----|
| [`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md) | From CVR numbers and years to annual reports in a folder: search, download, and a record of everything found |
| [`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md) | From that folder to checked and corrected data: the panel, the statements, the findings, and what was left out |
| [`xbrl_report()`](https://dataniel.github.io/cvrr/reference/xbrl_report.md) | The report as one self-contained HTML page |

The rest are the parts, in the order the route runs.

**Find and fetch**

| Function | Description |
|----|----|
| [`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md) | What the companies have published, and in which formats, without downloading it; the hits can be kept |
| [`read_hits()`](https://dataniel.github.io/cvrr/reference/read_hits.md) | The hits of an earlier search again, and which documents have been downloaded since |
| [`clean_cvr()`](https://dataniel.github.io/cvrr/reference/clean_cvr.md) | Standardise CVR numbers to 8 digits: strip a DK prefix, spaces and dashes |
| [`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md) | Build an Elasticsearch query for published annual reports |
| [`cvr_search()`](https://dataniel.github.io/cvrr/reference/cvr_search.md) | Send a query to Erhvervsstyrelsens distribution service |
| [`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md) | Flatten a response into a tibble, one row per document |
| [`cvr_download()`](https://dataniel.github.io/cvrr/reference/cvr_download.md) | Download the documents found by a search |

**The company register**

| Function | Description |
|----|----|
| [`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md) | Fetch every company in the register matching a CVR number, postcode, legal form or year, with credentials |
| [`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md) | The register as tables – names, life spans, addresses, legal forms, industries, statuses, employment, roles and owners, one row per spell – from a fetch or a saved pull |
| [`cvr_register_screen()`](https://dataniel.github.io/cvrr/reference/cvr_register_screen.md) | What in the register does not hold together – registered days with no legal form or address, spells never read, statuses and addresses that contradict the rest – ranked by whether it changes a count |
| [`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md) | Every company as it stood on a date |
| [`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md) | The companies registered during a year, or on its first or last day, how each came and left (founded, moved in or out, ceased) and the register on the day; `postcode` counts a company only while it is there |
| [`cvr_register_demography()`](https://dataniel.github.io/cvrr/reference/cvr_register_demography.md) | The standard table of business demography: per year and group (industry, size class, age class, legal form, municipality), the companies at the start, the end and during the year, how many were founded, moved in, ceased or moved out, and the birth and death rates |
| [`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md) | The register beside each row of a panel or the hits, read on each row’s own day and measured over its own accounting period |
| [`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md) | One row per company and year: the register, whether an annual report ends in the year, whether one was expected, and whether it is missing – the frame of a statistic on the reports |
| [`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md), [`cvr_register_owners()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md) | The board, management, auditors and owners of each company, one row per company, year and person, at the end or the start of the year or during it |

**Read, and divide up**

| Function | Description |
|----|----|
| [`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md) | Read one filing, a list of them, or a directory, into one tibble with the taxonomy on it |
| [`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md) | The filings divided into nine keyed tables: the company, where it is, the audit trail, the checks, the three statements, the fixed asset note and the prose |
| [`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md) | Standardise and check the filings once, and carry the work to every later step |
| [`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md) | One row per company and year: the statement figures as named variables, background and trust columns |
| [`xbrl_ratios()`](https://dataniel.github.io/cvrr/reference/xbrl_ratios.md) | Key ratios, the change from last year, the place among peers, and the OECD’s zombie companies |
| [`xbrl_robustness()`](https://dataniel.github.io/cvrr/reference/xbrl_robustness.md) | Signs of financial vulnerability, held against which companies stopped filing, and what the figures could absorb |
| [`xbrl_report_data()`](https://dataniel.github.io/cvrr/reference/xbrl_report_data.md) | What a report should say, as tables and sentences, for one company or many, one year or several |
| [`xbrl_company()`](https://dataniel.github.io/cvrr/reference/xbrl_company.md) | The company behind a filing: identity, legal form, class, group, auditor and opinion, going concern, employees, activity |
| [`xbrl_lines()`](https://dataniel.github.io/cvrr/reference/xbrl_lines.md) | One statement, line by line, in statement order |
| [`xbrl_movements()`](https://dataniel.github.io/cvrr/reference/xbrl_movements.md) | The fixed asset note as a roll-forward: cost, depreciation and revaluation at each end of the year, and the movements between |

**Name and place the facts**

| Function | Description |
|----|----|
| [`add_taxonomy()`](https://dataniel.github.io/cvrr/reference/add_taxonomy.md) | Give a filing’s facts their statement, code, label and sign convention |
| [`read_taxonomy()`](https://dataniel.github.io/cvrr/reference/read_taxonomy.md) | Open a taxonomy package and read its catalog, labels and defaults |
| `cvrr_line`, `cvrr_entry` | Twelve taxonomies as tables, so no package is needed on disk |
| [`xbrl_fill()`](https://dataniel.github.io/cvrr/reference/xbrl_fill.md) | Derive the subtotals and components a filing left out |
| [`xbrl_resolve()`](https://dataniel.github.io/cvrr/reference/xbrl_resolve.md) | Choose between two figures reported for the same line |
| [`xbrl_period()`](https://dataniel.github.io/cvrr/reference/xbrl_period.md) | Read the accounting period a filing declares for itself |
| [`xbrl_note_tables()`](https://dataniel.github.io/cvrr/reference/xbrl_note_tables.md) | Read the tables inside a filing’s text notes |

**Read the printed report** (needs `pdftools`)

| Function | Description |
|----|----|
| [`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md) | Step 1: the text of every page, with its place; scanned pages and pictures recognised on the machine. Keep it with [`saveRDS()`](https://rdrr.io/r/base/readRDS.html), and the recognition is done once |
| [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md) | Step 2: whose reports they are, the income statement, balance sheet, cash flow and equity with their notes, and the fixed assets, checked within each statement, between them and against the XBRL filing; the tax pages behind internal accounts read apart and held against them; printed, what passed and what failed for each report |
| [`pdf_review()`](https://dataniel.github.io/cvrr/reference/pdf_review.md) | What failed, why, and the pages to open, sorted by cause and size |
| [`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md) | Step 3: `"income"`, `"balance"`, `"cash_flow"`, `"fixed_assets"`, `"equity"`, `"key_figures"` or the `"panel"`, tidy and verified: the statements as far down as the notes go, so the details come to the result, the totals or the change in cash; fixed assets class by class and equity reserve by reserve from start to end, ending in the balance sheet |
| [`pdf_compare()`](https://dataniel.github.io/cvrr/reference/pdf_compare.md) | The printed accounts against the filed, line by line: which agree, which differ, and which are in one of them only |
| [`xbrl_extract()`](https://dataniel.github.io/cvrr/reference/xbrl_extract.md) | The filed income statement, balance sheet, cash flow or fixed assets in the shape of [`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md), each line set out from those under it where they add up; `pdf_extract(xbrl = )` puts the two together, the filing’s lines with the PDF’s specifications, and what one leaves out from the other |
| [`pdf_write()`](https://dataniel.github.io/cvrr/reference/pdf_write.md) | All of it as a workbook to read: what was found and verified, each statement as printed, and every figure |
| [`pdf_copy_ascii()`](https://dataniel.github.io/cvrr/reference/pdf_copy_ascii.md) | Copy PDFs to names R can read, where a folder has names it cannot |
| [`read_pdf_tables()`](https://dataniel.github.io/cvrr/reference/read_pdf_tables.md) | Every table in a PDF, line by line, with its title, columns, and which lines are sums |

**Does it add up?**

| Function | Description |
|----|----|
| [`xbrl_screen()`](https://dataniel.github.io/cvrr/reference/xbrl_screen.md) | Every check over a pile of filings, findings ranked by how much they matter |
| [`xbrl_standardise()`](https://dataniel.github.io/cvrr/reference/xbrl_standardise.md) | Put the tagging right before screening: figures in the wrong unit, cash flow signs the wrong way |
| [`check_statement()`](https://dataniel.github.io/cvrr/reference/check_statement.md) | Reconcile every subtotal against the lines below it |
| [`check_cascade()`](https://dataniel.github.io/cvrr/reference/check_cascade.md) | Reconcile an income statement step by step to the result for the year |
| [`check_cashflow()`](https://dataniel.github.io/cvrr/reference/check_cashflow.md) | Reconcile a cash flow statement, and tie it to the balance sheet, the income statement and the fixed asset note |
| [`check_breakdown()`](https://dataniel.github.io/cvrr/reference/check_breakdown.md) | Reconcile a dimensional breakdown against the line it breaks down |
| [`check_movement()`](https://dataniel.github.io/cvrr/reference/check_movement.md) | Reconcile an opening balance and its movements to the closing balance |
| [`check_continuity()`](https://dataniel.github.io/cvrr/reference/check_continuity.md) | Does the balance a company closed on reopen in the next filing? |
| [`check_inclusion()`](https://dataniel.github.io/cvrr/reference/check_inclusion.md) | Find lines a note says are contained in another |
| [`find_signs()`](https://dataniel.github.io/cvrr/reference/find_signs.md) | Recover the signs that reconcile line items to a total |

## Where the package stops

cvrr hands out the accounting figures the filings actually carry, with
the label, the code and the sign convention the taxonomy gives them.
Mapping those onto a particular statistic’s variable definitions is
yours to make: which element counts as turnover depends on the
definitions in force, and a package that decided it for you would be
wrong the year they changed.
