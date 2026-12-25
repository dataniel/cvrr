# cvrr: from CVR numbers to accounting data

Danish annual reports are public documents, and Erhvervsstyrelsen
publishes them through a free distribution service. `cvrr` is the route
from a list of CVR numbers to data you can analyse.

## Start here

Two functions make the whole route.
[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md)
finds the reports and downloads them, and
[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
reads them, corrects what is demonstrably tagged wrong, checks them and
builds the tables.

    library(cvrr)

    fetch_reports(c("12345678", "87654321"), 2020:2024, "materiale",
                  contact = "you@example.com")
    d <- read_reports("materiale")

    d$panel             # one row per company and year
    d$income_statement  # lines, in statement order; also balance, cash_flow
    d$findings          # what does not hold together, most serious first
    d$corrections       # what was put right
    d$left_out          # the reports that are not in the data, and why

    xbrl_report(d, "12345678.html", cvr = "12345678")

Every table opens with the same key – `cvr`, `name`, `period_start`,
`period_end` – so moving between them needs no looking.

Everything else in the package is either a step of that route taken on
its own, a way of asking whether a filing's figures add up, or the
company register, which begins at
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md).

## Two forms

A filing usually exists as both a PDF and an XML file. The XML is XBRL,
the machine-readable form, and
[`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
turns it into a tibble with one row per reported fact, its context and
its unit.

The PDF has what the XBRL leaves out, and accounts that were never filed
are in a PDF only. Three steps read it:
[`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
the words, scanned pages too;
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
the statements, checked;
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
what is wanted, tidy, and only what holds.

## What the filing does not say

An instance carries facts, contexts and units – and no readable text.
Every label, the statement hierarchy, and the debit/credit marking of
each element live in the taxonomy the filing names in a single
`schemaRef`. That URI is an identifier, not a download address, so the
package is obtained separately and resolved locally:
[`read_taxonomy()`](https://dataniel.github.io/cvrr/reference/read_taxonomy.md)
opens it,
[`add_taxonomy()`](https://dataniel.github.io/cvrr/reference/add_taxonomy.md)
joins a filing to it, and
[`check_statement()`](https://dataniel.github.io/cvrr/reference/check_statement.md)
reconciles the result.

It also settles a question the instance answers only by omission. Group
figures are tagged; parent-company figures are not tagged at all, and
reading their absence correctly depends on the dimension default the
taxonomy declares.

## Signs

XBRL amounts often arrive without a meaningful sign: costs can be
reported as positive numbers, and the convention varies between
preparers.
[`find_signs()`](https://dataniel.github.io/cvrr/reference/find_signs.md)
recovers them, because an income statement has to reconcile – it
searches for the `+1`/`-1`/`0` assignment that makes the line items sum
to the reported total. It knows nothing about XBRL and works on any
labelled values with a total.

## Using the service well

[`cvr_search()`](https://dataniel.github.io/cvrr/reference/cvr_search.md)
requires a `contact` email address and sends it as the `User-Agent`
header, because Erhvervsstyrelsen asks requests to identify their
sender. The function refuses an empty contact, but it cannot check that
the address is honest – that part is yours.
[`vignette("cvrr")`](https://dataniel.github.io/cvrr/articles/cvrr.md)
covers the rest of the habits worth having: query volume, `scroll` for
complete results, testing small first, and the legal frame.

## The functions

- **Start here:**
  [`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md),
  [`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md),
  [`xbrl_report()`](https://dataniel.github.io/cvrr/reference/xbrl_report.md)

- **Find and fetch:**
  [`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md)
  and
  [`read_hits()`](https://dataniel.github.io/cvrr/reference/read_hits.md);
  and, step by step,
  [`clean_cvr()`](https://dataniel.github.io/cvrr/reference/clean_cvr.md),
  [`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md),
  [`cvr_search()`](https://dataniel.github.io/cvrr/reference/cvr_search.md),
  [`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md),
  [`cvr_download()`](https://dataniel.github.io/cvrr/reference/cvr_download.md)

- **Read:**
  [`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
  – one filing, a list of them, or a directory, with the taxonomy
  resolved on the way in

- **Divide up:**
  [`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md),
  and
  [`xbrl_company()`](https://dataniel.github.io/cvrr/reference/xbrl_company.md),
  [`xbrl_lines()`](https://dataniel.github.io/cvrr/reference/xbrl_lines.md)
  and
  [`xbrl_movements()`](https://dataniel.github.io/cvrr/reference/xbrl_movements.md)
  for one table at a time

- **Validate once:**
  [`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md)
  – the tagging put right and the statements checked, carried along to
  everything below

- **Analyse:**
  [`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
  – one row per company and year, the figures as named variables – then
  [`xbrl_ratios()`](https://dataniel.github.io/cvrr/reference/xbrl_ratios.md)
  and
  [`xbrl_robustness()`](https://dataniel.github.io/cvrr/reference/xbrl_robustness.md)

- **Report:**
  [`xbrl_report()`](https://dataniel.github.io/cvrr/reference/xbrl_report.md)
  – one HTML page, chosen by the data – and
  [`xbrl_report_data()`](https://dataniel.github.io/cvrr/reference/xbrl_report_data.md)
  for its content as tables and sentences

- **Name and place:**
  [`add_taxonomy()`](https://dataniel.github.io/cvrr/reference/add_taxonomy.md),
  [`read_taxonomy()`](https://dataniel.github.io/cvrr/reference/read_taxonomy.md),
  [cvrr_taxonomy_tables](https://dataniel.github.io/cvrr/reference/cvrr_taxonomy_tables.md)

- **Derive:**
  [`xbrl_fill()`](https://dataniel.github.io/cvrr/reference/xbrl_fill.md)
  and
  [`xbrl_resolve()`](https://dataniel.github.io/cvrr/reference/xbrl_resolve.md),
  which
  [`xbrl_lines()`](https://dataniel.github.io/cvrr/reference/xbrl_lines.md)
  uses and which can be run on their own

- **Screen:**
  [`xbrl_screen()`](https://dataniel.github.io/cvrr/reference/xbrl_screen.md)
  – every check at once, the findings ranked, after
  [`xbrl_standardise()`](https://dataniel.github.io/cvrr/reference/xbrl_standardise.md)
  has put the tagging right

- **Reconcile:**
  [`check_statement()`](https://dataniel.github.io/cvrr/reference/check_statement.md),
  [`check_breakdown()`](https://dataniel.github.io/cvrr/reference/check_breakdown.md),
  [`check_cascade()`](https://dataniel.github.io/cvrr/reference/check_cascade.md),
  [`check_cashflow()`](https://dataniel.github.io/cvrr/reference/check_cashflow.md),
  [`check_movement()`](https://dataniel.github.io/cvrr/reference/check_movement.md),
  [`check_continuity()`](https://dataniel.github.io/cvrr/reference/check_continuity.md),
  [`check_inclusion()`](https://dataniel.github.io/cvrr/reference/check_inclusion.md),
  [`find_signs()`](https://dataniel.github.io/cvrr/reference/find_signs.md)

- **Read the notes:**
  [`xbrl_note_tables()`](https://dataniel.github.io/cvrr/reference/xbrl_note_tables.md),
  [`xbrl_period()`](https://dataniel.github.io/cvrr/reference/xbrl_period.md)

- **The printed report:**
  [`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md),
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md),
  [`pdf_review()`](https://dataniel.github.io/cvrr/reference/pdf_review.md),
  [`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md),
  [`pdf_write()`](https://dataniel.github.io/cvrr/reference/pdf_write.md),
  and against the filing
  [`pdf_compare()`](https://dataniel.github.io/cvrr/reference/pdf_compare.md)
  and
  [`xbrl_extract()`](https://dataniel.github.io/cvrr/reference/xbrl_extract.md)

- **The company register:**
  [`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md),
  [`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md)

The package stops at the accounting figures. Mapping them onto a
statistic's own variable definitions is the user's to make, and depends
on the definitions in force.

## See also

Useful links:

- <https://dataniel.github.io/cvrr>

- <https://github.com/dataniel/cvrr>

- Report bugs at <https://github.com/dataniel/cvrr/issues>

## Author

**Maintainer**: Daniel Madsen <danielmadsen@live.dk>

Authors:

- Daniel Madsen <danielmadsen@live.dk>
