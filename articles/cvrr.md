# From CVR numbers to accounting data

The `cvr_*` functions fetch published annual reports from
Erhvervsstyrelsens distribution service, and
[`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
turns the machine-readable ones into data. The `cvr_register_*`
functions fetch the register from the same service — who the companies
are, where, in what industry, owned by whom — and put it beside the
accounts. The service is official, free, and built for system-to-system
access, and annual reports are public documents by law. Using it is
legitimate. Using it *well* is a matter of a few habits, and this
article is as much about those as about the function calls.

## Two functions

Most work needs two calls: one fetches the annual reports, the other
reads them.

``` r
fetch_reports(
  cvr     = c("12345678", "87654321"),
  year    = 2020:2024,
  path    = "materiale",
  contact = "you@example.com"
)
d <- read_reports("materiale")
```

[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md)
makes the choices the rest of this article explains: every hit is
fetched, only the XBRL is downloaded, files are named by company and
period, and what is already there is skipped. Run the same call again to
finish an interrupted download. You choose the format with `type`
(`"xbrl"`, `"pdf"`, `"xhtml"`, several of them, or `"all"`). With
`fallback = TRUE` they are an order of preference, and each report comes
in the first it exists in.

To look first, search with
[`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md).
It downloads nothing and keeps the hits, one row per document, as
`hits.rds` in the folder.
[`read_hits()`](https://dataniel.github.io/cvrr/reference/read_hits.md)
gives them back in a later session, with what has been downloaded since:

``` r
hits <- find_reports("12345678", 2020:2024, "materiale", contact = "you@example.com")
hits                                   # which reports, in which formats

hits <- read_hits("materiale")         # another day
hits <- hits[hits$period_end >= "2023-01-01", ]
fetch_reports(hits, type = "pdf")
```

The PDF has what the XBRL file leaves out, and accounts that were never
filed, such as internal ones with specifications of revenue and costs,
are only in a PDF. Reading them is three steps.
[`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
reads the text of every page; a scanned page, or a table pasted in as a
picture, is recognised with the package tesseract, on the machine. That
is the slow step, so keep what it gives.
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
finds whose reports they are and the income statement, the balance
sheet, the cash flow and the statement of changes in equity with their
notes and the notes to those, and the movements in fixed assets, and
checks them: within each statement, between them, and against the XBRL
filing for the same company and year. Printed, it says what passed and
what failed. Nothing leaves the machine:

``` r
t <- pdf_text("internt", cores = 4)
saveRDS(t, "internt-tekst.rds")             # recognised once

a <- pdf_verify(t, xbrl = read_reports("materiale"))
a                                           # per report: found, adds up, verified
a$checks[a$checks$ok %in% FALSE, ]          # why not
pdf_review(a)                               # why it failed, and where to look
pdf_write(a, "regnskaber.xlsx")             # to read: overview first
```

The accountant’s tax pages behind internal accounts are no part of the
statements, though their lines have the same names: the computation of
taxable income, the depreciation for tax, the deferred tax, the losses
carried forward, and the owner’s tax behind a business that is taxed in
its owner. They are read apart, into `a$tax` with their `kind`, and held
against the accounts: the computation against the result before tax, the
depreciation for tax against the computation, the deferred tax against
the balance sheet. The owner’s tax is never held against the business,
and none of these checks counts against a report: the statements are
verified by themselves.

[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
takes out what is wanted, tidy, one row per figure, and only what has
proved itself. The income statement, the balance sheet and the cash flow
come as far down as the notes go, each line replaced by the lines of its
note where they add up to it, so that the details come to the result for
the year, to the total of each side, or to the cash at the end less that
at the start. Fixed assets come class by class, and equity reserve by
reserve, from the start of the year to its end, which is the line in the
balance sheet; the start of a class is the line a year before. A note
that leaves out a cost or a depreciation at the start or the end has it
worked out from the rest, and taken where the balance sheet says so. The
public report and the internal one for the same year are one report, set
out from the one with most lines:

``` r
income <- pdf_extract(a, "income")
attr(income, "status")                      # per report: adds up? kept as printed?
income[income$kind == "detail", ]           # statement_line, detail_1, detail_2: sums to the result

pdf_extract(a, "balance")
pdf_extract(a, "cash_flow")                 # opening, the flows, closing
pdf_extract(a, "fixed_assets")              # opening, additions, ..., closing
pdf_extract(a, "equity")
```

A filing has the same statements in the same shape with
[`xbrl_extract()`](https://dataniel.github.io/cvrr/reference/xbrl_extract.md).
Where a company has both,
[`pdf_compare()`](https://dataniel.github.io/cvrr/reference/pdf_compare.md)
holds them against each other, line by line, and
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
with `xbrl` puts them together: the filing’s lines, with the
specifications of the PDF under them where they add up to them, and the
lines the filing left out, as ships among the fixed assets, from the
PDF. `source` says where each figure came from:

``` r
filed <- read_reports("materiale")
xbrl_extract(filed, "balance")
cmp <- pdf_compare(a, filed, "income")
cmp[cmp$status == "differ", ]               # where they disagree
pdf_extract(a, "income", xbrl = filed)      # together; see source
```

The income statement and its notes may be in separate documents. Put
them in the same folder, one for each company, and with the year in the
file name if the document does not say; `a$reports$documents` shows what
was put together. Where the reports for two years of one company are
read together, last year’s figures in the newer one are held against the
older one.

What is in none of the statements,
[`read_pdf_tables()`](https://dataniel.github.io/cvrr/reference/read_pdf_tables.md)
gives: every table, line by line, with its title and columns:

``` r
t <- read_pdf_tables("materiale")
t[grepl("gager", t$label), c("cvr", "period_end", "label", "column", "value")]
```

[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
reads the folder, corrects what is demonstrably tagged wrong, runs the
checks, and returns the tables, all cut from the same corrected facts:

``` r
d$panel                                     # one row per company and year
d$balance                                   # the statements, line by line
d$findings[d$findings$severity == "high", ] # what to look at first
d$corrections                               # as filed, and as corrected
table(d$left_out$reason)                    # what is not in the data
```

The statements hold every company and year, and `all_passed` on each row
says whether the report passed every check:

``` r
d$income_statement |>
  dplyr::filter(format(period_end, "%Y") %in% 2022:2024, all_passed)
d$panel[!d$panel$all_passed %in% TRUE, c("cvr", "period_end", "failed_checks")]
```

A report without a cash flow statement passes on what it has, has no
rows in `d$cash_flow`, and is `FALSE` in `has_cash_flow`.

In the income statement, `value` is the figure as the filer wrote it,
with costs mostly positive. `contribution` has the sign the figure has
in the result, and 0 for subtotals, so it sums to the result for the
year:

``` r
d$income_statement |>
  dplyr::filter(all_passed) |>
  dplyr::summarise(result = sum(contribution), .by = c(cvr, period_end))
```

Whether the statements agree with *each other* is asked separately, and
does not count in `all_passed`: equity also moves for reasons a small
company gives only in words. Each answer has the amount beside it:

``` r
d$panel[c("cvr", "period_end", "equity_explained", "equity_explained_by",
          "equity_gap", "depreciation_matches_note", "depreciation_gap",
          "subtotals_add_up", "subtotal_gap")]
d$subtotals   # balance sheet subtotals that are not the sum of their lines
```

With thousands of reports, `read_reports("materiale", cores = 8)` shares
the work between eight R processes. It needs the package mirai, the
result is the same, and a bar shows how far it is.

A report that does not add up is marked and not removed, because leaving
it out would skew the data without saying so. `d$facts` holds every
fact, and the functions below take it: `xbrl_lines(d$facts, "equity")`.
Given a register, the panel has the industry too, and companies are
compared within it (see [The register on a
date](#the-register-on-a-date)).

The rest of this article is the steps one by one, and the habits behind
the choices.

## The pipeline

Four functions, one step each: build the query, send it, extract the
hits, download the documents.

``` r
cvr_query(
  cvr          = c("12345678", "87654321"),
  enddate_from = "2024-01-01",
  enddate_to   = "2024-12-31"
) |>
  cvr_search(contact = "you@example.com") |>
  cvr_hits() |>
  cvr_download("data/pdf")
```

- [`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md)
  builds the Elasticsearch query (pure, no network). Matches by CVR
  number (max 1000 per query) and accounting-period end date.
- [`cvr_search()`](https://dataniel.github.io/cvrr/reference/cvr_search.md)
  posts the query and returns the parsed response.
- [`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md)
  flattens the response into a tibble with one row per document
  (`cvrnummer`, `dokumenturl`, …).
- [`cvr_download()`](https://dataniel.github.io/cvrr/reference/cvr_download.md)
  downloads the documents and returns the hits tibble with a `path` and
  a `downloaded` column, so every file can be traced back to the row it
  came from.

Everything before
[`cvr_search()`](https://dataniel.github.io/cvrr/reference/cvr_search.md)
is local; that line is the first real API call.

CVR numbers from a spreadsheet or another register often carry a `DK`
prefix, spaces or dashes, and
[`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md)
accepts only 8 digits.
[`clean_cvr()`](https://dataniel.github.io/cvrr/reference/clean_cvr.md)
brings them to that form without inventing digits, so a seven-digit
number stays visibly wrong:

``` r
clean_cvr(c("DK12345678", "12 34 56 78", "1234567"))
#> [1] "12345678" "12345678" "1234567"
```

## Greenlandic companies

Greenland’s own business register (GER) was folded into CVR on 3 January
2018. Greenlandic companies therefore have ordinary 8-digit CVR numbers,
appear in the same distribution service, and file under the same Danish
GAAP taxonomy — nothing in this package treats them differently. The one
consequence to plan for is the start date: filings from before 2018 are
not reachable here under a CVR number.

## Identify yourself

The `contact` argument is mandatory and is sent as the `User-Agent`
header. Erhvervsstyrelsen asks requests to identify the sender, so use a
real email address you can be reached at. The function refuses to run
with an empty contact, but it cannot check that the address is honest;
that part is yours.

## Be polite about volume

Each hit is one published annual report, and its `dokumenter` array
typically holds several files (PDF, XML/XBRL, sometimes XHTML), so
expect roughly 3-5 document rows per company per year in the hits
tibble.

The query selects *companies and periods*. Selecting which *documents*
to download is done in R, between
[`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md)
and
[`cvr_download()`](https://dataniel.github.io/cvrr/reference/cvr_download.md):

``` r
hits <- hits[hits$dokumentmimetype == "application/pdf", ]
```

The arithmetic matters: 1000 companies for one year is ~1000 hits but
3000-5000 documents, which at the default `sleep = 3` is 2.5-4 hours of
downloading. Filtering to one mimetype first cuts it to ~1000 files
(under an hour). Always look at the hits tibble before you call
[`cvr_download()`](https://dataniel.github.io/cvrr/reference/cvr_download.md);
it tells you exactly what you are about to fetch.

[`cvr_download()`](https://dataniel.github.io/cvrr/reference/cvr_download.md)
enforces a delay of at least 1 second between requests (default 3). By
default it refuses to start if any of the files it would write already
exist. A run of that size will sometimes be interrupted, so to carry on
where it stopped:

``` r
files <- cvr_download(hits, "data/pdf", overwrite = "skip")
files[!files$downloaded, ]      # what still needs another attempt
```

Files are named by CVR number alone, which means a company’s filings for
different years are told apart only by a `_2`, `_3` suffix in whatever
order the API returned them. When you are pulling several years, name
them by period instead:

``` r
cvr_download(hits, "data/xml", name_by = c("cvrnummer", "slutdato"))
```

## Complete results: `scroll`

A single response holds at most `query$size` hits (default 2999).
[`cvr_search()`](https://dataniel.github.io/cvrr/reference/cvr_search.md)
warns if the response is full, since the result may then be truncated.
For large pulls (many companies across many years), use the scroll API
to fetch every matching hit in batches:

``` r
response <- cvr_query(many_cvrs, "2015-01-01", "2024-12-31") |>
  cvr_search(contact = "you@example.com", scroll = TRUE)
```

`scroll` affects the *completeness of the search result* only. It does
not reduce the number of documents you download afterwards. A scroll of
a large panel makes hundreds of requests, so transient failures are
retried with a backoff rather than discarding the whole pull.

## Test small first

Before a big pull, run the pipeline on a handful of companies and a
narrow date range, inspect the hits tibble, and only then scale up. If
you want to see the scroll mechanics work without load, force small
batches: `scroll = 2` on a query with a few hits walks through the whole
flow in a couple of requests.

## Working with the XBRL files

The PDF is the human-readable version of the annual report. For data
work, the XML file next to it is usually the better download: it is
XBRL, the machine-readable filing, and
[`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
parses it into a tidy tibble with one row per reported fact.

``` r
hits_xml <- hits[hits$dokumentmimetype == "application/xml", ]
cvr_download(hits_xml, "materiale/xbrl")

x <- read_xbrl("materiale/xbrl")
```

That is the whole read.
[`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
takes a directory, a vector of paths or a single file; it binds the
filings into one table, resolves the taxonomy on the way in, and carries
each filing’s own identity — `file`, `cvr`, `period_start`, `period_end`
— on every row.

Binding filings by hand is the part worth not doing yourself: each
contributes only the dimension columns it actually uses, so
`do.call(rbind, ...)` fails and `rbindlist(fill = TRUE)` is needed.

Four things to know about the result:

- **`value` is the figure, `fact` is the text.** The conversion happens
  once, on the way in. A fact the filer declared numeric that will not
  parse is reported rather than silently dropped to `NA`.
- **A filing carries several accounting years.** `period` is the date a
  fact belongs to and `period_end` is the year the filing is about, so
  `x$period == x$period_end` is the closing column.
- **`prefix` and `namespace` identify the element.** A Danish filing
  binds six or more namespaces at once, and the taxonomy is keyed by the
  namespace plus the local name, not by `elementid` alone.
- **`dimensions` and `explicit_member` carry the breakdowns**, including
  `ConsolidatedSoloDimension`. Roughly a fifth of the contexts in a real
  filing carry two dimensions, and consolidated figures sit next to the
  parent company’s own. `is_line` marks the figures that are the
  statement line itself rather than a breakdown of it.

## The tables

[`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md)
divides the facts into what an analysis reads.

``` r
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
`period_end` — so moving between them needs no looking, and every table
ends with `file`, so a figure can be traced back to the document it came
from. The three statements carry `reconciled` on every row, so filtering
to the lines that add up needs no join; `a$checks` gathers the
per-filing verdicts, and they are several columns rather than one
because a filing can have a balance sheet that closes and an income
statement that does not.

`a$movements` is the fixed asset schedule as it is printed: one row per
movement, per asset class, per filing, with `layer` naming the block
(`cost`, `depreciation`, `revaluation`, `carrying`), `item` the row
within it (`opening`, `additions`, `disposals`, `transfers`, `charge`,
`reversals`, `closing`) and `label` the two of them as a note prints the
line — “Kostpris primo”, “Tilgang”, “Årets af- og nedskrivninger”. The
labels are the package’s own: opening and closing are the same taxonomy
element at two dates, so the taxonomy’s label names both and
distinguishes neither.

The signs are solved and applied. A Danish filing writes a disposal
positive about as often as negative, so `value` carries the sign that
makes the block roll forward — a disposal is negative in it whatever the
filer wrote — and `tagged` keeps the filer’s own number beside it.
`sign_source` says where the sign came from: `balance` for a stated
opening or closing amount, `solved` where the block’s arithmetic settled
it, and `convention` where nothing could be solved and the direction was
taken from what the row is.

``` r
# what these companies invested in tangible assets, per year
add <- a$movements[a$movements$category == "tangible" &
                     a$movements$item == "additions", ]
tapply(add$value, format(add$period_end, "%Y"), sum)
```

The three functions behind it —
[`xbrl_company()`](https://dataniel.github.io/cvrr/reference/xbrl_company.md),
[`xbrl_lines()`](https://dataniel.github.io/cvrr/reference/xbrl_lines.md)
and
[`xbrl_movements()`](https://dataniel.github.io/cvrr/reference/xbrl_movements.md)
— can be called on their own when only one table is wanted, and
[`xbrl_lines()`](https://dataniel.github.io/cvrr/reference/xbrl_lines.md)
reaches the statements
[`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md)
does not return:

``` r
xbrl_lines(x, "equity")
```

## Validate once

Everything from here on needs the same work done first: the tagging put
right, the statements checked and solved.
[`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md)
does it once and attaches it to the facts, so the screen, the panel and
every report read it instead of repeating it:

``` r
v <- xbrl_validate(x)
```

`v` is still the facts, one row per fact. A panel is a view cut from
them, and it would drop the notes, the dimensions and where each figure
came from. Keep `v` and cut what is needed. A subset of whole filings
keeps the work, and a filing whose figures have changed since is done
again rather than read from stale work.

## A panel to analyse

The tables above are the filings as they are presented. For analysis the
same figures are wanted as variables: one row per company and year.
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
builds that from the statements, after the tagging has been put right:

``` r
p <- xbrl_panel(v)
p[c("cvr", "period_end", "gross_profit", "operating_profit", "equity",
    "balance_reconciled")]
```

Costs are positive amounts, except one the statement adds, which is
below zero; a loss is negative, and tax is the result before tax less
the result after it, so its sign is right whatever the filer wrote.
`net_financials` is found the same way and is the complete figure;
`finance_income` and `finance_expenses` are only the lines with those
names. A figure the filing does not report stays `NA`. Each row carries
the company’s class, form, assurance and group, and three verdicts on
whether its statements add up. Excluding a row on them is left to the
analysis.

Two functions read the panel.
[`xbrl_ratios()`](https://dataniel.github.io/cvrr/reference/xbrl_ratios.md)
adds the published ratios, the change from the previous annual report,
and the median and percentile among comparable companies.
[`xbrl_robustness()`](https://dataniel.github.io/cvrr/reference/xbrl_robustness.md)
adds the signs of vulnerability from Danmarks Nationalbank’s bankruptcy
model, with capital lost and going concern added, and two buffers:

``` r
r <- xbrl_robustness(p)
attr(r, "validation")    # each factor against the companies that stopped filing
```

Comparable means the same accounting class unless told otherwise. A
branch of industry is better and is not in a filing;
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
adds it from the register (see [The register on a
date](#the-register-on-a-date)), and its column is then passed as
`group`.

### A report

The whole chain ends in a page.
[`xbrl_report()`](https://dataniel.github.io/cvrr/reference/xbrl_report.md)
writes one HTML file, and which report it is follows from the filings
given: one company in one year, one company over time, many companies in
one year, or many over several:

``` r
xbrl_report(v, "company.html", cvr = "12345678", peers = p)
xbrl_report(v, "all.html")
```

It opens with what matters most, as sentences. Each sentence is a rule
with a threshold: the auditor’s opinion, a loss for the second year
running, an equity ratio that fell five points or more, cash that covers
less than a month’s wages, a place in the bottom tenth among peers. The
tables follow.
[`xbrl_report_data()`](https://dataniel.github.io/cvrr/reference/xbrl_report_data.md)
returns the same content as data, so a report of one’s own can use it.

## Signs

XBRL amounts often arrive without a meaningful sign: costs can be
reported as positive numbers, and the convention varies between
preparers.
[`find_signs()`](https://dataniel.github.io/cvrr/reference/find_signs.md)
recovers them, because the income statement has to reconcile — it
searches for the `+1`/`-1` assignment that makes the line items sum to
the reported total.

The reconciliation is per company and per year, so say so with `by`.
Without it, every company’s `ProfitLoss` row lands in the same group and
nothing reconciles:

``` r
income <- x[x$elementid %in% c(
  "Revenue", "ExternalExpenses", "EmployeeBenefitsExpense",
  "TaxExpense", "ProfitLoss"
), ]

signs <- find_signs(income, elementid, value,
                    total_label = "ProfitLoss",
                    by = c(cvr, period_end))

table(signs$status)
```

Nothing is dropped. Every input row comes back with a `status`:

- `unique` — one assignment reaches the total.
- `ambiguous` — several do, but items every candidate agreed on are
  still filled in, flagged `certain = TRUE`.
- `unsolved` — none did, usually because the set of line items is
  incomplete.
- `no_total` / `duplicate_total` — the group had no `ProfitLoss` row, or
  more than one.

Read `unique` as “only one combination reaches the total”, not as “this
combination is right”. If the true assignment was excluded, a
coincidental one can fit alone. The element names depend on the taxonomy
the company filed under, so start by looking at the `elementid` values
in your own data before hardcoding a selection.

## The taxonomy

Everything above works on the numbers alone. The names, the statement
each figure belongs to, and its debit/credit convention live in the
taxonomy the filing points at with a single `link:schemaRef` — and that
URI is an identifier, not a download address. Get the package from
Erhvervsstyrelsen, once per year of taxonomy, and open it:

``` r
tax <- read_taxonomy("XBRL20241001.zip")
x   <- read_xbrl("materiale/xbrl", taxonomy = tax)

bs <- x[grepl("^BalanceSheet", x$statement) & x$is_line, ]
bs[order(bs$code), c("code", "label", "balance", "basis", "value")]
```

The `code` is the taxonomy’s own numbering, so `400.00.020.010.020` is
“Assets, non-current, property plant and equipment” and sorts into
statement order by itself. It is stable across companies and years.

Pass a list of taxonomies when the filings span versions — and they
will. The version a filing declares follows when it was *prepared*, so a
single accounting year routinely spans several.

### Parent company or group

`basis` says which, and `basis_source` says how it was decided. Group
figures are tagged with a member of `ConsolidatedSoloDimension`;
parent-company figures are **not tagged at all**. Reading that absence
as “parent” is only legitimate because the taxonomy declares a default
member for the dimension, which
[`read_taxonomy()`](https://dataniel.github.io/cvrr/reference/read_taxonomy.md)
reads rather than assumes. Never add the two together.

### Reconciling

``` r
bs <- x[grepl("^BalanceSheet", x$statement) & x$basis == "parent", ]
checks <- check_statement(bs)
table(checks$verdict)
#>              complete        over-specified           sides agree
#>                 33658                    18                  4304
#>         two groupings unspecified remainder
#>                  4173                    50
```

Each subtotal is compared with the nearest reported lines below it —
nearest, because a filer may report a figure while leaving its
intermediate parent empty. Three outcomes matter:

- `complete` — the reported detail exhausts the subtotal and can be used
  as it stands. This is the normal result: an unreported line means “not
  applicable”, not “unknown”.
- `two groupings` — the same figures under two groupings. A Danish
  balance sheet lists debt both by counterparty and by maturity, so the
  children sum to a multiple of the subtotal. Not an error.
- `unspecified remainder` — real detail the filing did not break down.
- `sides differ` — the statement’s debit and credit sides do not meet.
  It does not appear above because every one of the 4,304 balance sheets
  closes; on an income statement the sides are not meant to meet at all,
  since it is a cascade, which is what
  [`check_cascade()`](https://dataniel.github.io/cvrr/reference/check_cascade.md)
  walks.

The income statement is not checked this way, because its lines carry
signs. That is what
[`find_signs()`](https://dataniel.github.io/cvrr/reference/find_signs.md)
is for, and the two are independent: one reads a published file, the
other only adds up the numbers in front of it.

### Screening a pile of filings

Each check answers one question about one statement.
[`xbrl_screen()`](https://dataniel.github.io/cvrr/reference/xbrl_screen.md)
asks all of them of every filing and returns the answers worth reading,
one row per finding, most serious and largest first:

``` r
s <- xbrl_screen(x)
s[c("cvr", "name", "period_end", "check", "finding", "share", "severity")]
```

`share` is the amount against the filing’s total assets, and a finding
under 1% of them moves down a level, so the list is ordered by what
matters rather than by kroner.

The tagging is put right first. A filing now and then tags a line in
thousands where it is in kroner, most often in its comparative column,
and screened as it stands that outranks every real finding.
[`xbrl_screen()`](https://dataniel.github.io/cvrr/reference/xbrl_screen.md)
therefore runs
[`xbrl_standardise()`](https://dataniel.github.io/cvrr/reference/xbrl_standardise.md)
before it looks. A comparative is corrected where the filing disagrees
with itself: its own year and the earlier filing agree, and the
comparative is a thousand off. A cash flow sign is reversed where its
activity adds up only that way. A contrary sign the activity adds up
with stays, because then it means something. Greenland Airports’ sale of
a company reported negative is one of those. Everything else is left as
tagged and listed in `attr(s, "technical")`, apart from the findings:

``` r
attr(s, "technical")    # the units and signs corrected, and the undecided
```

What is left is the accounts and what the auditor said about them. Over
the 4,304 filings of 2020-2024, 148 units and 17 signs are corrected,
and 957 filings have a finding. The serious ones are 81 auditor’s
opinions that are qualified, adverse or missing, and 11 cash flow
figures that do not add up. Each row carries the filing’s class, legal
form, level of assurance and whether it belongs to a group, so a finding
can be set beside its kind. A unit error shows only when a filing is set
beside the one before it, because everything inside a single filing is
consistent, so pass several years.

The screen reads the filings and nothing else. Two faults show only
against the register: a filing under a CVR number the register did not
have on the day the accounting year ended, and a filing whose name says
one legal form while the register says another.
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
puts the register beside each filing so you can check both (see [The
register on a date](#the-register-on-a-date)).

### The cash flow statement, against the rest

A cash flow statement can be wrong in a way its own arithmetic never
shows. Move an amount from one activity to another and every total still
adds up. That is what happened in Greenland Airports’ 2025 group
accounts (CVR 12859724). A state grant of DKK 400 million was reported
as “Optagelse af langfristet gæld”, and 364 million of it was taken to
income and then put under investing as an outflow, tagged in the XBRL as
`SaleOfOtherCompany`.
[`check_cashflow()`](https://dataniel.github.io/cvrr/reference/check_cashflow.md)
holds the statement against the balance sheet, the income statement and
the fixed asset note:

``` r
x  <- read_xbrl("gai")   # the group's filings, from cvr_download()
cf <- check_cashflow(x)
cf[cf$check %in% c("activities", "rollforward", "cash vs balance",
                   "debt vs balance"),
   c("check", "reported", "expected", "residual", "offset_by", "verdict")]
#>   check              reported    expected   residual offset_by                     verdict
#>   activities       -298706000  -298706000          0 <NA>                          agrees
#>   rollforward        65251000    65251000          0 <NA>                          agrees
#>   cash vs balance    65251000    65251000          0 <NA>                          agrees
#>   debt vs balance  1157390000   793390000  364000000 investing: SaleOfOtherCompany borrowed more than owed
```

Every internal check passes. The borrowing does not appear in the
balance sheet, and `offset_by` names the line in investing that takes
the same amount back out. A reclassification has to leave a gap in two
places, equal and opposite, and that pair is what separates it from the
ordinary reasons debt and cash part company. Across the 328 Danish
filings in the corpus that tag a cash flow statement, that pairing with
borrowing the balance sheet does not owe turns up nowhere.

### Movements through the year

[`check_statement()`](https://dataniel.github.io/cvrr/reference/check_statement.md)
compares instants with instants and
[`check_cascade()`](https://dataniel.github.io/cvrr/reference/check_cascade.md)
durations with durations. Neither touches the identity that binds them,
and it is the one an accounts statistic most needs, because the
movements are where a company states what it invested:

``` r
schedules <- c("StatementOfChangesInEquityLongVersion", "DisclosureOfEquity",
               "DisclosureOfAssets")
moves <- check_movement(x, statement = schedules)
moves[c("group", "member", "opening", "closing", "status")]
```

Scoping matters here. A roll-forward is recognised by its shape — one
balance at both ends of the year, movements beside it — and two other
kinds of group have that shape without the meaning. A five-year summary
sets assets, equity and provisions at two dates each, so nothing says
which of them the profit in the same group explains; those are skipped
because they hold more than one balance. The related-party note quotes
equity and profit alone, which is exactly the shape of an equity
statement, and no structural rule can tell them apart. Naming the
statements is what separates them.

Where a filer tags the movements only per class and leaves the total
column untagged, the classes are summed and `movements` says so — the
identity then tests that sum as well.

### Handing it to a statistic

The package stops at the filing’s own lines. Which element is turnover,
which is staff costs, and what to do when a filing gives neither, are
decisions that belong to the statistic’s variable definitions and change
when those change. cvrr’s job is to hand over the lines with their
taxonomy label, their code and their sign convention, and to be honest
about which of them are derived.

Two things about the Danish and Greenlandic corpus are worth knowing
before picking elements, because neither is visible in a spot check.

**A top line is not necessarily turnover.** A company in accounting
class B may present a gross figure instead of turnover, and most do: 82%
of the 4,304 filings carry `GrossProfitLoss` and 19% `GrossResult`,
against 14% that carry `Revenue` at all. Gross profit is turnover *net
of* cost of sales, so treating the two as one column produces a turnover
series that is quietly too small for four filings in five — and nothing
downstream can tell, because a number is a number.

``` r
inc <- a$income_statement
table(inc$elementid[inc$elementid %in% c("Revenue", "GrossProfitLoss")])
```

**Staff costs come split or whole.** Of the 2,873 filings that report
them at all, 1,650 give wages, pension or social security separately and
1,334 give only `EmployeeBenefitsExpense`. Adding that total into a
wages column overstates wages by the pension and social security it
contains.

And a limit that is in the source rather than in the parsing: 59 of the
82 variables Danmarks Statistik’s Regnskabsstatistik asks for live in
the taxonomy’s own `InformationForStatisticsDenmark` section — turnover
split into own production and goods for resale, rent excluding heating,
additions to buildings separately from land — and not one filing of
4,304 fills in any of it.

## The balance sheet, repaired

`xbrl_lines(x, "balance")` returns the balance sheet as lines, in
statement order, with the ones the filer left out solved from the
identities and marked as solved:

``` r
b <- xbrl_lines(x, "balance")
b[b$source != "reported", c("elementid", "value", "source")]
```

The repair matters more than it sounds. Half the filings never state
long-term debt — not because it is secret, but because there is none, or
because the total and the short-term part already say what it is.
Reading that as “unknown” throws away half the population:

                                        reported   after solving
    long-term debt                          49%            97%
    provisions                              55%            98%
    non-current assets                      85%            99%
    current assets                          94%           100%

The hierarchy alone cannot do this. `LiabilitiesOtherThanProvisions` has
33 children in the taxonomy, because the same debts are presented twice
— by kind, and by term — so summing the reported ones counts every krone
twice. Five named identities are partitions rather than presentations,
and each is solved for its single unknown. Each was checked first: all
five hold to within a krone for 99–100% of the filings that state every
term.

How right is a solved figure? It was held out and checked: on 400
filings that *do* state long-term debt, the figure was hidden and solved
for. It came back exactly right for 397 and within a tenth of a percent
for 398.

Nothing derived is called reported. About two thousand of the recovered
long-term figures are nought, which is a value and not a gap — but it is
a value the filing did not write down, and `source` says so.

## The company behind the figures

Accounts on their own are not a statistic.
[`xbrl_company()`](https://dataniel.github.io/cvrr/reference/xbrl_company.md)
reads the background out of the same filing — identity, period,
accounting class, auditor, employees, and the management’s own
description of what the company does and how the year went:

``` r
xbrl_company(x)
```

[`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md)
divides that row into four: `company` for who this is, `location` for
where, `audit` for how the report came to be, and `prose` for what
management wrote. It is 40 columns as one row, and the prose fields run
to hundreds of characters.

Every filing states its CVR number, name, accounting class, the type of
auditor’s assistance, its period and the date of the general meeting.
Most state the address (82%), what the company does (79%), the audit
firm and its CVR number (78%), how the year went (76%) and the average
number of employees (74%). 99% say something about either their activity
or their year.

`reporting_class` keeps the filing’s own words — it is where
“mikrovirksomhed” is visible — and `class` carries just the letter,
which matters because 13 filings write the class in English and grouping
on the verbatim field would quietly make two populations out of one.

Two things are worth knowing before relying on it.

**The industry is not in the filing.** The taxonomy has a place for it
and not one filing of 4,304 uses it. A company’s industry has to come
from the register —
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md),
below, brings it as a code and a label for the day each accounting year
ended. No empty column is returned for it here, because an always-`NA`
column reads as “unknown” rather than “never asked for”.

**Nor is the legal form** – the taxonomy has no element for it at all.
But company law puts it in the name, so `form` is read from there: 99.6%
of 4,304 filings carry a recognisable one. That is a reading of a string
the law decides the contents of, not a guess; where it matters, the
register is the authority.

**The activity description is not under the name you would guess.**
`DisclosureOfMainActivitiesAndAccountingAndFinancialMatters` sounds
right and is used by 7% of filings;
`DescriptionOfPrimaryActivitiesOfEntity` is used by 72%. Both are read,
and `activity_source` says which one answered. `development` works the
same way, falling back from the tagged description of the year to the
management’s review as a whole.

### Not everything is in kroner

`currency` is what the filing states its amounts in, and it is worth
checking before anything is added up. Of 4,304 filings, 4,293 are kroner
— and eight are not: six report in Canadian dollars and two in US
dollars, all of them Greenlandic companies with foreign owners. Three
more are US dollars throughout with a single stray nil fact tagged DKK,
and come back as `"DKK+USD"` so that filtering on `"DKK"` does not
quietly let them in.

Nothing is converted. Every table that hands out amounts carries the
column, so the currency travels with the figure:

``` r
kroner <- a$balance[a$balance$currency == "DKK", ]
tapply(kroner$value[kroner$elementid == "Assets"],
       format(kroner$period_end[kroner$elementid == "Assets"], "%Y"), sum)
```

Eight filings in four thousand is the kind of thing that survives every
spot check and then puts Canadian dollars into a krone total.

### Persons

A filing names people: the auditor, the executive board, the chairman of
the general meeting. Those are personal data and an accounts statistic
does not need them — the audit *firm* and its CVR number answer “who
audited this” without naming anyone — so they are left out unless asked
for:

``` r
xbrl_company(x, persons = TRUE)[c("auditor_name", "executive_board")]
```

Use it where there is a reason, and remember the result then carries
names that should not be redistributed casually.

## The company register

The annual reports are one half of what the distribution service holds.
The other is the CVR register itself: each company’s names, addresses,
legal form, industry, status, employment, and the people and companies
attached to it, every one of them with the dates it held. It is where
the industry and the authoritative legal form come from, and it knows
about companies in years they filed nothing.

The register needs a username and password, which Erhvervsstyrelsen
issues on request. Keep them out of scripts: put them in `.Renviron`,

    CVR_USERNAME=...
    CVR_PASSWORD=...

and
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md)
reads them from there. The route is two calls:

``` r
register <- cvr_register_fetch(postcode = 3900:3999) |>
  cvr_register()
register
```

- [`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md)
  fetches every company matching a CVR number, postcode, legal form or
  year, the filters combined with AND, in batches through the scroll
  API. It takes any number of CVR numbers; the limit of 1000 belongs to
  the reports.
- [`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md)
  turns the records into the register: a list of tables that remembers
  when it was fetched and how the companies were chosen, and prints as a
  summary of both.

Every function after these takes the register as it is, and reads the
tables it needs from it.

A postcode matches every company that has *ever* had an address there,
which is what a panel over several years needs: a company that moved
from Nuuk to Aarhus in 2019 is still found for 2016. `history = FALSE`
matches the latest address only. A legal form is matched against the
latest form.

### Ask only for what is used

A company record is large, and most of it is the people around the
company — every board member, director and owner, each with their own
names and addresses over time. The fetch therefore names the fields the
tables need, and the server sends nothing else: in a simulation, about
an eighth of the full record. The people are fetched only when they are
asked for, and then the whole record comes:

``` r
register <- cvr_register_fetch(cvr = my_cvrs, people = TRUE) |>
  cvr_register()
```

A pull is worth keeping.
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) the records from
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md),
and
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md)
reads them again without a new pull, from the object or straight from
the file:

``` r
records <- cvr_register_fetch(postcode = 3900:3999, people = TRUE)
saveRDS(records, "cvr_records.rds", compress = "xz")

register <- cvr_register("cvr_records.rds")
```

Records saved by an earlier version of the package are read the same
way; the people are built when the records hold them, and the day the
file was last modified stands in for the day it was fetched, unless
`fetched` says otherwise.

### Spells

Every table but `employment` has one row per spell: a name, an address,
a legal form, from the date it took effect to the date it ended. Each
opens with `cvr` and closes with `valid_from` and `valid_to`, and
`valid_to` is `NA` while the spell is still running:

``` r
register$industries
```

`lifespans` are the periods the company existed. The register can hold
overlapping or back-to-back periods for one company; they are merged, so
two spells of a company are always separated by at least a day without
it. `employment` is one row per year, with the exact numbers where the
register has them and the interval codes it gives where they are
confidential.

### Screen the register before counting

The functions below read the register as it is. A registered company
with no legal form on a day gets `NA`, a spell that ends before it
begins is never read, and of two spells that cover the same day the
later one wins. Each is the right reading of one day, and each changes a
count without saying so: a company without a legal form on 31 December
is never expected to file, so it can never be missing either.
[`cvr_register_screen()`](https://dataniel.github.io/cvrr/reference/cvr_register_screen.md)
says how often that happens, and where, ranked by whether it changes a
count:

``` r
s <- cvr_register_screen(register)
table(s$finding, s$severity)

# registered without a legal form, by the year the gap begins
g <- s[s$check == "gap" & s$table == "forms", ]
table(format(g$from, "%Y"))
```

It looks for registered days without a legal form, address, industry,
status or name; spells that are never read; a status that says the
company is dissolved while it is registered, or normal after it ceased;
addresses without a postcode, or whose postcode and country disagree;
employment in a year without registration; and companies registered
three times or more.
[`xbrl_screen()`](https://dataniel.github.io/cvrr/reference/xbrl_screen.md)
does the same for the annual reports.

### The register on a date

Spells are what the register holds; an analysis usually wants a state.
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md)
reads the tables as they stood on a date, for every company:

``` r
cvr_register_at(register, "2023-12-31")
```

[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
reads them for each row of your own data instead: a panel, the hits, or
any data frame with a CVR number and a date. By default it reads the
register on the day each row’s accounting year ended, and adds the
columns to the data row for row:

``` r
p <- xbrl_panel(v) |>
  cvr_register_join(register)
p[c("cvr", "period_end", "industry_code", "status", "registered",
    "employees", "register_employees")]
```

That is the branch of industry the filings do not have. Peers by the
main group of DB07 instead of by accounting class:

``` r
p$industry_group <- substr(p$industry_code, 1, 2)
xbrl_ratios(p, group = c("class", "industry_group"))
```

A spell covers a date when it began on or before it and had not ended
before it; where two of the same kind cover it, the one that began last
counts. Employment is matched by calendar year. A panel already has a
`name`, a `form` and `employees` of its own, read from the filing, and
the register’s arrive beside them as `register_name`, `register_form`
and `register_employees`, so the two can be compared rather than one
silently replacing the other. `registered` is `FALSE` for a filing dated
outside every life span the register knows, and the register’s columns
are then `NA`. Such a filing is worth a look: it is either a register
gap or the wrong CVR number.

``` r
p[!p$registered %in% TRUE, c("cvr", "name", "period_end")]
table(filing = p$form, register = p$form_code, useNA = "ifany")
```

The filing’s `form` is read from the name, as “ApS” or “A/S”; the
register’s is a code (`form_code`, 80 for ApS and 60 for A/S) and a
description (`register_form`). Compare them with the code. A filing
whose name has no form shows as `NA` in the first column and has its
form only in the register.

### A year of the register

A statistic is usually for a year, not a day.
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)
gives the companies registered in a year, one row per company and year,
with when in the year each existed, whether it was there all year, and
whether it was founded or ceased in it:

``` r
register <- cvr_register_fetch(postcode = 3900:3999, year = 2025) |>
  cvr_register()

y <- cvr_register_years(register, 2025)
table(new = y$new, ceased = y$ceased)
```

A year is 1 January to 31 December — the same window
[`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md)
uses for the annual reports of a year, so the register of 2025 and the
reports of 2025 are the same year. The `year` of
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md)
uses it too, and has the server send only the companies registered in
it.

Who is counted is `when`. The default, `"during"`, is every company
registered on at least one day of the year, with the register read on
the last day it existed — the population for business demography.
`"start"` and `"end"` are the stock on 1 January and on 31 December,
*primo* and *ultimo*, read on that day:

``` r
nrow(cvr_register_years(register, 2025, when = "start"))   # primo
nrow(cvr_register_years(register, 2025, when = "end"))     # ultimo
```

The two differ by the companies that came after 1 January and left
before 31 December. `entry` and `exit` say how, and the count adds up
exactly: ultimo is primo plus the entries less the exits. A company
whose last life span ends on 31 December was registered on that day: it
is in the stock ultimo and has not left in that year.

### Moving in and out

A fetch by postcode finds every company that has *ever* had an address
there, so that one that moved away is not lost. But counted by its life
spans alone, a company that moved from Nuuk to Aarhus in 2019 is still
in the Greenlandic population in 2024. `postcode` counts a company only
while its address is there, and the register is read on its last day
there:

``` r
register <- cvr_register_fetch(postcode = 3900:3999) |>
  cvr_register()
g <- cvr_register_years(register, 2015:2025, postcode = 3900:3999)

table(g$year, g$entry, useNA = "ifany")   # founded, moved_in, reregistered
table(g$year, g$exit, useNA = "ifany")    # ceased, moved_out
```

A company that came in from elsewhere has `entry` `"moved_in"`, one that
left for elsewhere `exit` `"moved_out"`; a move within the postcodes is
no move. `new` and `ceased` stay about the company itself, wherever it
was: one that moved to Aarhus and closed there has left Greenland by
moving, and has also ceased.
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md)
takes the same `postcode`, so the frame of a Greenlandic statistic holds
the companies that were in Greenland that year.

### The standard tables of business demography

[`cvr_register_demography()`](https://dataniel.github.io/cvrr/reference/cvr_register_demography.md)
counts the years up: one row per year and group, with the companies at
the start, the end and during the year, how many were founded, moved in,
came back, ceased and moved out, and the birth and death rates. The
count adds up in every row: `end` is `start` plus the ones that came
less the ones that left.

``` r
cvr_register_demography(register, 2015:2025, postcode = 3900:3999)

# by Statistics Denmark's ten industry groups, and by size
cvr_register_demography(register, 2024, by = "industry_group",
                        postcode = 3900:3999)
cvr_register_demography(register, 2024, by = c("industry_group", "size_class"),
                        postcode = 3900:3999)
```

The groups are columns wherever the register is read. `industry_section`
is the section of the industry code, read from its first two digits:
DB25 letters its sections differently from DB07 but keeps the divisions,
so a register in which some companies have been recoded to DB25 and some
not is grouped alike throughout. `industry_group` is Statistics
Denmark’s ten-group grouping of the sections. `size_class` is `0`,
`1-4`, `5-9`, `10-49` or `50+` employees, from the register’s employment
that year, and from the interval code where the exact number is
withheld: no interval crosses a class. A company is counted in the group
it was in on its last day of the year.

`age_class` is `0`, `1-2`, `3-5`, `6-10` or `11+` years since the
company was founded. It is the grouping worth reaching for first: once
age is accounted for, size says little about growth, and young companies
either grow fast or close (Haltiwanger, Jarmin and Miranda, 2013). The
table that shows it:

``` r
cvr_register_demography(register, 2015:2024, by = c("age_class", "size_class"),
                        postcode = 3900:3999)
```

[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
adds `age` to a panel too, and
[`xbrl_ratios()`](https://dataniel.github.io/cvrr/reference/xbrl_ratios.md)
reads it for `zombie`: the OECD’s company at least ten years old whose
operating profit has not covered its interest three years running.

``` r
r <- xbrl_ratios(cvr_register_join(xbrl_panel(v), register))
tapply(r$zombie, format(r$period_end, "%Y"), mean, na.rm = TRUE)
```

For a statistic of the annual reports the population is a third one: the
companies that filed.
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
measures each filing — a panel row, or a hit from
[`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md) —
over its own accounting year, which for a broken financial year is not
the calendar year, and adds the same columns as
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md):

``` r
f <- xbrl_panel(v) |>
  cvr_register_join(register, when = "during")
f[!f$active_all_year, c("cvr", "period_start", "period_end", "days", "ceased")]
```

No filing is dropped. `registered` says whether the company was in the
register on the days `when` asks for: on the last day of the period by
default, on its first with `"start"`, and on any day of it with
`"during"`. A filing from a company the register does not have that year
is worth a look of its own.

### The register and the reports, year by year

A statistic built on the annual reports needs both sides in one table:
the population from the register, and whether each company filed.
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md)
gives one row per company and year for every company registered in the
year, with the register as it stood at the end of it (legal form,
industry, postcode, city, municipality, status, employment), whether a
report ends in the year and its period, and whether the company was
expected to file:

``` r
ids <- unique(register$lifespans$cvr)
hits <- cvr_query(ids, "2020-01-01", "2024-12-31") |>   # at most 1000 per query
  cvr_search(contact = "you@example.com", scroll = TRUE) |>
  cvr_hits()

f <- cvr_register_filings(register, hits, 2020:2024)
attr(f, "coverage")       # per year: registered, expected, filed, missing, ...

e <- f[f$expected, ]
tapply(e$filed, list(e$year, e$form), mean)    # response by year and form
```

A company is expected to file for a year when it was registered all of
it, its legal form on 31 December is one that must file (A/S, P/S, ApS
and IVS by default, codes 60, 70, 80 and 81 in `form`), it was not in
bankruptcy on 31 December, and it was not a Greenlandic company in a
year before 2018. A bankrupt company stays registered until the estate
is wound up, and the estate does not file; Greenland’s reports from
before 2018 are not reachable under a CVR number. `exempt` and
`before_cvr` say which rows that took out. A company that files without
being expected, such as one founded during the year, still has `filed`
`TRUE`.

The figures go beside the frame from a panel. `period_end` is the end of
the last report of the year, and a panel row is a company and a period
end, so each row of the frame meets at most one filing, even in a year
with two reports:

``` r
f <- merge(f, xbrl_panel(v), by = c("cvr", "period_end"), all.x = TRUE,
           suffixes = c("", "_filing"))
```

### Reports that never came

`missing` is `TRUE` in that table where a report was expected and none
ends in the year:

``` r
m <- f[f$missing, ]
```

Not every missing report is a fault. `long_first_year` marks a company
founded after 30 June of the year before, whose first accounting period,
up to 18 months, may end in the year after. `long_period` marks one with
a filed report longer than a year that runs over New Year, which is a
first year or a change of accounting year. `overdue` says whether 31 May
of the year after has passed, the latest deadline. What is left are the
companies that did not file, and the register’s `status` often says what
followed:

``` r
m[m$overdue & !m$long_first_year & !m$long_period %in% TRUE,
  c("cvr", "year", "name", "form", "status")]
```

A company whose reports were not fetched looks exactly like one that did
not file, so query the reports for the same CVR numbers and years as the
register. A year with no reports at all is warned about.

### Roles and owners

`roles` are the people and companies attached to a company — board,
management, founders, auditors — one row per role and spell, with the
participant’s `unit_number` (*enhedsnummer*, the register’s own key for
a person) and the `body` it sits in.

`owners` are who owns the company, and how much. `owner_register` is the
register the owner is in, as the register names it: `EJERREGISTER` for
the legal owners. Beneficial owners (*reelle ejere*) have not been
public since 1 September 2025, and an ordinary access to the register no
longer includes them. `share` and `voting_share` change on different
days, so an owner’s history is one row per spell in which neither
changed. An owner that is itself a company has its CVR number in
`owner_cvr`, and that is how a chain of ownership is followed:

``` r
o <- register$owners
parents <- o[!is.na(o$owner_cvr) & is.na(o$valid_to), c("cvr", "owner_cvr", "share")]
```

Read the shares as what they are. They are reported to the register in
bands — 5, 10, 15, 20, 25, 33.33, 50, 66.67, 90 and 100 percent — and
the register holds the lower bound, so `0.3333` is at least a third and
less than a half. A sum of shares across owners is a lower bound too,
and an owner below 5 percent need not be registered at all.

For a statistic, the people are wanted year by year, like the companies.
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md)
and
[`cvr_register_owners()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md)
give one row per company, year and person, in force on 31 December by
default, or on 1 January (`when = "start"`), or on any day of the year
(`when = "during"`). `body` keeps the bodies named, as the register
writes them in `body_name`:

``` r
board <- cvr_register_roles(register, 2020:2024, body = "Bestyrelse")
owners <- cvr_register_owners(register, 2020:2024)

# board members per company and year, beside the frame
n <- aggregate(unit_number ~ cvr + year, board, function(x) length(unique(x)))
f <- merge(f, n, by = c("cvr", "year"), all.x = TRUE)
```

They are keyed by `cvr` and `year`, the same two columns as
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)
and
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
so a count per company and year joins straight onto either.

Both tables name people, and the same goes for them as for
`persons = TRUE` above: fetch them where there is a reason, and do not
pass the names on casually.

### Volume

A register pull is one request per 2000 companies, with a second between
them: tens of thousands of companies are tens of requests. The records
then take a few seconds per ten thousand companies to become tables;
`roles` and `owners`, which walk every person attached to every company,
take longest. If the package `RcppSimdJson` is installed, the responses
are read with it, which is faster than `jsonlite` and the more so the
larger the records.

## The legal frame

Annual reports are public by law, and the distribution service is the
channel Erhvervsstyrelsen provides for exactly this kind of retrieval.
Usage falls under the general terms for Danish open public data. The one
substantive restriction to know about is *reklamebeskyttelse*
(CVR-lovens paragraf 19): data on protected companies must not be used
for direct marketing. For statistical and analytical use of financial
statements, that restriction is irrelevant, but if your use case ever
drifts toward contacting the companies, check it.

The register is not a set of public documents in the same way: access to
it is granted, and its terms come with the username. Its `roles` and
`owners` name private persons, which makes a table of them personal data
under the GDPR whatever the source; the register being public does not
lift that.
