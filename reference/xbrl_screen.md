# Screen a pile of filings for the ones worth reading

Runs the package's checks over every filing in `x` and returns what they
found, one row per finding, ranked so that the filings worth a closer
look come first. It is the question to ask of a corpus before trusting
it, or of a company before reading its report: where does this not add
up, and how much does it matter?

## Usage

``` r
xbrl_screen(
  x,
  basis = c("parent", "consolidated"),
  what = c("auditor", "balance", "income", "cashflow", "continuity", "statements",
    "notes", "plausibility"),
  materiality = 0.01,
  standardise = TRUE
)
```

## Arguments

- x:

  A tibble from
  [`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md):
  any number of filings, any number of companies. Several years of the
  same company add the checks between filings. From
  [`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md),
  the checks it ran are read rather than run again.

- basis:

  `"parent"` and `"consolidated"`, the default, screens both; a group's
  cash flow statement is usually only consolidated.

- what:

  Which checks to run: any of `"auditor"`, `"balance"`, `"income"`,
  `"cashflow"`, `"continuity"` (between filings), `"statements"`
  (between statements), `"notes"` and `"plausibility"`. All of them by
  default.

- materiality:

  Share of total assets under which a finding moves down a level.
  Default `0.01`.

- standardise:

  Put the tagging right before screening, with
  [`xbrl_standardise()`](https://dataniel.github.io/cvrr/reference/xbrl_standardise.md):
  figures in the wrong unit, and cash flow signs an activity adds up
  only reversed. Default `TRUE`. See the section below.

## Value

A tibble with one row per finding, most severe and largest first: the
key (`cvr`, `name`, `period_start`, `period_end`), `basis`, `check`,
`finding`, `amount` (the gap in the reporting currency, where the check
gives one), `share` (`amount` against total assets), `severity`,
`detail` (what the check said, in its own words), the filing's
background – `class`, `form`, `assurance`, `in_group`, `group_accounts`,
from
[`xbrl_company()`](https://dataniel.github.io/cvrr/reference/xbrl_company.md)
– and `file`. Filings with no finding have no rows;
`attr(s, "screened")` says how many were looked at. It prints as one
line per filing, its most serious finding first; the rows underneath are
an ordinary tibble.

## What it looks for

Each finding comes from a check that can be run on its own, and `check`
names it:

- `"auditor"` – the auditor qualified the opinion, gave an adverse one
  or none at all, or drew attention to a material uncertainty about the
  company continuing as a going concern
  ([`xbrl_company()`](https://dataniel.github.io/cvrr/reference/xbrl_company.md)).
  The first three are an auditor saying the accounts are wrong or cannot
  be judged, and rank with the arithmetic; the last is a risk, not an
  error.

- `"balance sheet"` – the debit side does not equal the credit side, one
  line is stated twice with two amounts, or a subtotal is less than the
  lines below it
  ([`check_statement()`](https://dataniel.github.io/cvrr/reference/check_statement.md)).

- `"income statement"` – a step of the cascade that no assignment of
  signs explains
  ([`check_cascade()`](https://dataniel.github.io/cvrr/reference/check_cascade.md)).

- `"cash flow"` – the statement does not add up, does not roll the cash
  forward, or closes on a cash figure the balance sheet does not carry;
  or it reports borrowing the balance sheet does not owe, the pattern of
  a grant booked as a loan
  ([`check_cashflow()`](https://dataniel.github.io/cvrr/reference/check_cashflow.md)).

- `"between filings"` – a balance that reopened on a different amount in
  the next filing
  ([`check_continuity()`](https://dataniel.github.io/cvrr/reference/check_continuity.md)),
  or a report in another currency than the year before. Income statement
  comparatives are left out, because they are reclassified routinely.
  With `standardise = FALSE`, also a figure written in the other unit.

- `"between statements"` – equity that moved by more than the result and
  the movements the filing states, depreciation that is not the fixed
  asset note's, or a group whose equity is not its parent's.
  [`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md)
  says how each is worked out.

- `"notes"` – a note on staff costs, finance items or tax whose parts do
  not come to its total, or a distribution that does not come to the
  result.

- `"plausibility"` – something that adds up and still cannot be right,
  or hardly can. See the section below.

## Hardly can be right

Held against a date, the law or last year's report instead of a sum. In
parentheses, how many of 4,304 filings each found:

- the report is signed or approved before the year ended (13), or more
  than a year after its end (2);

- the share capital is below the least the law has allowed for the legal
  form (35). Often the whole equity has been tagged as share capital, or
  the currency is not the kroner it says;

- the proposed dividend is more than the free reserves (3);

- revenue, or a line of the balance sheet outside equity, is below zero
  (5);

- there are staff costs of more than 200,000 and no employees (26);

- the result and total assets are last year's to the krone (1);

- the equity ratio the filing states is not the one its figures give (3
  of 135 that state one);

- the filing says accounting class B and has been over two of the three
  size limits two years running (5);

- the key figures of several years are dated to other years (32), as
  2002, 2001 and 2000 in a report for 2023, or are 0 for the assets, the
  equity and the result of an earlier year (46). The printed report was
  at hand for 10 and 13 of them, and had the right years and amounts
  every time: it is the tagging that is wrong. See
  [`xbrl_extract()`](https://dataniel.github.io/cvrr/reference/xbrl_extract.md),
  which puts the years in order.

## The tagging first, the accounts second

A figure tagged in thousands where the filing is in kroner is a fact
about the tagging, not about the company. Screened as it stands it
outranks every real finding: in a 4,304-filing corpus, 41 of the 54
serious findings were that, and once the figures are standardised the 13
left are all cash flow statements that do not add up. So by default the
figures are standardised first, and the screen looks at the accounts as
they were meant. What was corrected, and what could not be settled, is
kept apart in `attr(s, "technical")` and named in one line when the
screen prints. `standardise = FALSE` screens the figures as tagged, and
then a figure in the other unit is a finding of its own.

## How it ranks

By how much a finding would change what a reader takes from the
accounts. `share` is the amount against the filing's total assets, and
`severity` combines the kind of finding with its size:

- `"high"` – an auditor's qualified, adverse or missing opinion, or the
  statements do not hold together: a balance sheet whose sides differ, a
  cash flow statement that does not add up, or borrowing the balance
  sheet does not owe with its other half found elsewhere in the
  statement. Unstandardised, also a figure off by a factor of a
  thousand.

- `"medium"` – a going concern uncertainty, or something is unexplained
  but the statements still close: borrowing without debt to match, an
  income statement step no signs explain, a line stated with two
  amounts, a subtotal less than its lines, a dividend beyond the
  reserves, an amount below zero that cannot be, last year's figures
  handed in again; or equity moved, unexplained, by more than a quarter
  of total assets.

- `"low"` – a lead: a figure restated between filings, two places that
  do not agree, a date or a capital that looks wrong.

A finding under `materiality` of total assets moves down one level, so a
rounding difference on a large company does not sit above a real one on
a small company, and one that ends at `"low"` that way is left out. A
finding with no amount keeps its level.

## What it does not do

A finding is a reason to read the report, not a conclusion about it.
Every one has an innocent explanation as well as a guilty one, and the
checks cannot tell them apart: a restatement can be a correction of
policy or of an error, borrowing without debt can be a facility drawn
and repaid within the year. The function says where to look.

It does not look at the prose or at anything the filing did not tag. A
misstatement that is consistent everywhere, scaled or restated
throughout, is invisible inside one filing and is found only between
filings, so pass several years to see that kind.

## See also

[`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md),
whose `checks` table answers the same questions as yes or no;
[`check_statement()`](https://dataniel.github.io/cvrr/reference/check_statement.md),
[`check_cascade()`](https://dataniel.github.io/cvrr/reference/check_cascade.md),
[`check_cashflow()`](https://dataniel.github.io/cvrr/reference/check_cashflow.md)
and
[`check_continuity()`](https://dataniel.github.io/cvrr/reference/check_continuity.md)
for the detail behind a finding.

Other taxonomy:
[`add_taxonomy()`](https://dataniel.github.io/cvrr/reference/add_taxonomy.md),
[`check_breakdown()`](https://dataniel.github.io/cvrr/reference/check_breakdown.md),
[`check_cascade()`](https://dataniel.github.io/cvrr/reference/check_cascade.md),
[`check_cashflow()`](https://dataniel.github.io/cvrr/reference/check_cashflow.md),
[`check_continuity()`](https://dataniel.github.io/cvrr/reference/check_continuity.md),
[`check_inclusion()`](https://dataniel.github.io/cvrr/reference/check_inclusion.md),
[`check_movement()`](https://dataniel.github.io/cvrr/reference/check_movement.md),
[`check_statement()`](https://dataniel.github.io/cvrr/reference/check_statement.md),
[`read_taxonomy()`](https://dataniel.github.io/cvrr/reference/read_taxonomy.md),
[`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md),
[`xbrl_company()`](https://dataniel.github.io/cvrr/reference/xbrl_company.md),
[`xbrl_fill()`](https://dataniel.github.io/cvrr/reference/xbrl_fill.md),
[`xbrl_lines()`](https://dataniel.github.io/cvrr/reference/xbrl_lines.md),
[`xbrl_movements()`](https://dataniel.github.io/cvrr/reference/xbrl_movements.md),
[`xbrl_note_tables()`](https://dataniel.github.io/cvrr/reference/xbrl_note_tables.md),
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md),
[`xbrl_period()`](https://dataniel.github.io/cvrr/reference/xbrl_period.md),
[`xbrl_ratios()`](https://dataniel.github.io/cvrr/reference/xbrl_ratios.md),
[`xbrl_report()`](https://dataniel.github.io/cvrr/reference/xbrl_report.md),
[`xbrl_report_data()`](https://dataniel.github.io/cvrr/reference/xbrl_report_data.md),
[`xbrl_resolve()`](https://dataniel.github.io/cvrr/reference/xbrl_resolve.md),
[`xbrl_robustness()`](https://dataniel.github.io/cvrr/reference/xbrl_robustness.md),
[`xbrl_standardise()`](https://dataniel.github.io/cvrr/reference/xbrl_standardise.md),
[`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md)

## Examples

``` r
if (FALSE) { # \dontrun{
x <- read_xbrl("materiale/xbrl")
s <- xbrl_screen(x)
s

# the filings with something serious, one row each
s[s$severity == "high" & !duplicated(s$file), ]
} # }
```
