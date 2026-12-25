# A pile of filings as the tables an analysis reads

Takes the fact table from
[`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
and divides it: who the company is, where it is, how the report was
audited, what its statements say, what its fixed asset note shows,
whether any of it adds up, and what management wrote. One named list of
tibbles, every one of them opening with the same key, so that moving
between them needs no looking.

## Usage

``` r
xbrl_accounts(
  x,
  what = NULL,
  basis = c("parent", "consolidated"),
  persons = FALSE,
  taxonomy = NULL
)
```

## Arguments

- x:

  A tibble from
  [`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md),
  or from
  [`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md).

- what:

  Which tables to build. Any of `"company"`, `"audit"`, `"location"`,
  `"checks"`, `"income_statement"`, `"balance"`, `"cash_flow"`,
  `"movements"` and `"prose"`; all nine by default.

- basis:

  `"parent"` (default) or `"consolidated"`, for the statements and the
  note. An untagged figure is the parent's – see
  [`add_taxonomy()`](https://dataniel.github.io/cvrr/reference/add_taxonomy.md).

- persons:

  Include the names of the auditor, the boards and the chairman in
  `audit`. Personal data, so off by default – see
  [`xbrl_company()`](https://dataniel.github.io/cvrr/reference/xbrl_company.md).

- taxonomy:

  Passed to
  [`xbrl_lines()`](https://dataniel.github.io/cvrr/reference/xbrl_lines.md).
  `NULL` uses the packaged tables.

## Value

A list of tibbles of class `cvrr_accounts`, named by `what` and in that
order. The filings that could not be read are carried through in
`attr(a, "failed")`.

## The key comes first, and is the same everywhere

`cvr`, `name`, `period_start`, `period_end`, in that order, at the front
of every table, and `file` at the back of it – the key is what a reader
joins and groups on, and the file name is what a figure is traced back
to. `name` is repeated rather than left to a join: R keeps one copy of
each distinct string and a pointer per row, so 127,000 balance sheet
lines cost about a megabyte for never having to fetch a company's name
in order to read its figures.

## Why nine tables and not one

The company row is 40 columns wide and they answer different questions.
`development` runs to 486 characters in the median filing, so keeping
the prose beside the accounting class means every glance at the class
drags a paragraph with it. And the verdicts are not attributes of a
company at all; they are what the checks concluded about one filing.

- `company`:

  Who this is: legal form, when it was founded, accounting class,
  employees, currency.

- `location`:

  Where it is: street, postcode, city, country and the registered office
  it states.

- `audit`:

  How the report came to be, and how far to trust its tagging: who
  audited it and with what opinion, who submitted it, when it was
  approved, and which tool wrote the XBRL. With `persons`, the names
  that signed it.

- `checks`:

  What the checks concluded, one row per filing.

- `income_statement`:

  One row per line, in statement order, as reported. See
  [`xbrl_lines()`](https://dataniel.github.io/cvrr/reference/xbrl_lines.md).

- `balance`:

  One row per line, with the lines the filer left out derived and marked
  in `source`. See
  [`xbrl_lines()`](https://dataniel.github.io/cvrr/reference/xbrl_lines.md).

- `cash_flow`:

  One row per line of the cash flow statement, as reported, and no rows
  for a filing without one. Class B may leave the statement out, and a
  parent company that presents group accounts usually has one only on
  `basis = "consolidated"`. See
  [`check_cashflow()`](https://dataniel.github.io/cvrr/reference/check_cashflow.md).

- `movements`:

  The fixed asset note, one row per movement per asset class. See
  [`xbrl_movements()`](https://dataniel.github.io/cvrr/reference/xbrl_movements.md).

- `prose`:

  What management wrote: the activity, the year's development, events
  after the reporting period, mortgages and contingent liabilities.

`what` builds only the tables named, and skips the work they do not
need. The checks are the expensive part, and they are run for `checks`
and for the statements: `what = "company"` runs none of them.

## Whether it adds up

`income_statement`, `balance` and `cash_flow` carry `reconciled` on
every row, so the commonest filter – give me only the lines that add up
– needs no join. `movements` carries four verdicts of its own. And
`checks` gathers the per-filing conclusions in one place, at the grain
the question is asked:

- `balance_reconciled` – the balance sheet's debit side equals its
  credit side, from
  [`check_statement()`](https://dataniel.github.io/cvrr/reference/check_statement.md).

- `income_reconciled` – every step of the income statement's cascade
  arrives at its subtotal, from
  [`check_cascade()`](https://dataniel.github.io/cvrr/reference/check_cascade.md).

- `cashflow_reconciled` – the activities sum to the change in cash, the
  change rolls the cash forward, and the closing cash is the balance
  sheet's, from
  [`check_cashflow()`](https://dataniel.github.io/cvrr/reference/check_cashflow.md).

- `cashflow_debt_backed` – every krone the cash flow statement says was
  borrowed shows up as long-term debt in the balance sheet. It is
  `FALSE` for Greenland Airports' 2025 group accounts, whose internal
  arithmetic is perfect, and that is why it is a column of its own.

- `movements_reconciled` – every block of the fixed asset note that
  could be checked rolls forward.
  [`xbrl_movements()`](https://dataniel.github.io/cvrr/reference/xbrl_movements.md)
  says what is tried before a block is said not to.

- `movements_cover` – the notes together account for the fixed assets
  the balance sheet carries, if need be with classes the note leaves out
  taken from the balance sheet. `movements_missing` then names them.

They are six columns because a filing can pass any of them and fail the
rest: a balance sheet that closes says nothing about whether the income
statement does, and a fixed asset schedule that rolls forward perfectly
for land and buildings says nothing about the machinery it never
mentions. `NA` means there was nothing of that kind to check, which is
not the same as failing.

Four more sum them up:

- `all_passed` – `TRUE` where the filing failed none of the six and
  every statement it presents could be checked, `FALSE` where it failed
  at least one, and `NA` where it failed none but has a statement that
  could not be checked. A filing *without* a cash flow statement or a
  fixed asset note is not held back by it.

- `failed_checks` – the names of the checks it failed, `NA` if none. Use
  it to set one aside: `movements_cover` alone means an incomplete note,
  not a wrong figure.

- `movements_missing` – the classes the balance sheet has and the note
  does not, such as `"Ships"`. Where `movements_cover` is `TRUE` they
  are in `movements` with figures from the rest of the report, which
  [`xbrl_movements()`](https://dataniel.github.io/cvrr/reference/xbrl_movements.md)
  describes, and `is.na(movements_missing)` keeps the notes that are
  whole as filed. Where it is `FALSE` they do not account for the
  difference.

- `has_cash_flow` – whether the filing has a cash flow statement, which
  tells an `NA` in `cashflow_reconciled` for want of a statement from
  one for want of figures to check it by.

Each is a summary of something you can go and look at:
[`check_cascade()`](https://dataniel.github.io/cvrr/reference/check_cascade.md)
on one filing's facts gives the income statement's steps one row each,
and `movements` gives the note's blocks one row per movement.

Figures are allowed to miss by what rounding explains: half a unit of
the precision the filing states, for each figure that goes into the sum,
and never less than one krone. A filing that states thousands but gives
its amounts to the krone is held to the krone.

## Between the statements

Each statement can add up and still not belong with the others. These
columns of `checks` compare them. They are **not** part of `all_passed`,
because a difference often has an explanation the filing gives only in
words. The amount is there too, so you can draw the line yourself. `NA`
is a filing that lacks one of the figures.

- `equity_explained` – opening equity plus the result for the year, and
  the dividends, capital changes and adjustments the filing tags, is the
  closing equity. `equity_explained_by` says what it took: `"profit"`,
  or `"profit, DividendPaid"`. It looks in the statement of changes in
  equity, in the distribution of the result, in last year's proposed
  dividend, and at the change in paid-in capital in the balance sheet.
  `equity_gap` is the change in equity that the result does not account
  for, and 0 where it is explained. Up to four tagged amounts are
  combined to close the gap, so the explanation is the shortest that
  fits and not proof that it is the filer's.

- `depreciation_matches_note` – the depreciation in the income statement
  is the year's charge in the fixed asset note. `depreciation_gap` is
  the note less the income statement; below zero, the note leaves
  something out, such as an impairment or a gain or loss on a sale
  booked with the depreciation. `NA` too where the note is short and
  leaves out assets the balance sheet has: the rest may be there, and
  the two cannot be compared.

- `subtotals_add_up` – no subtotal in the balance sheet is less than the
  lines below it, and no line is stated with two amounts. `subtotal_gap`
  is the largest difference.
  [`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
  lists them in `subtotals`.

- `notes_add_up` – the notes that itemise a line of the income
  statement, such as staff costs, finance items and tax, come to that
  line. `notes_gap` is the largest difference. A part may have either
  sign, because filers write a refund or a deduction both ways. In 4,304
  filings 1,892 have such a note, and 18 of them do not add up.

- `distribution_adds_up` – the dividends, the reserves and what is
  carried forward come to the result for the year. `distribution_gap` is
  what is missing: often an extraordinary dividend that only the text
  mentions. Of 1,856 distributions 8 do not add up.

## The income statement as a sum

`value` in `income_statement` is the figure as the filer wrote it, and
costs are mostly written as positive amounts. `contribution` is the same
figure with the sign it has in the result: income positive, costs
negative, and 0 for subtotals and for lines that only itemise another.
So `sum(contribution)` over a filing is its result for the year. The
signs are the ones
[`check_cascade()`](https://dataniel.github.io/cvrr/reference/check_cascade.md)
found to make the statement add up. Where it found none, or found some
of the costs only in the notes, the column is `NA` for the whole filing.

## As tagged, or put right

The tables are cut from the facts as they are given. Straight from
[`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
that is every figure as the filer tagged it. From
[`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md)
it is the standardised figures – a comparative in the wrong unit put
back, a cash flow sign reversed where the statement adds up only that
way – and the checks validation ran are read rather than run again.
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
standardises by default, so to set a line here beside a figure there,
validate first and give both the same facts.

## See also

[`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
for what goes in,
[`xbrl_lines()`](https://dataniel.github.io/cvrr/reference/xbrl_lines.md),
[`xbrl_company()`](https://dataniel.github.io/cvrr/reference/xbrl_company.md)
and
[`xbrl_movements()`](https://dataniel.github.io/cvrr/reference/xbrl_movements.md)
for the tables one at a time,
[`check_cascade()`](https://dataniel.github.io/cvrr/reference/check_cascade.md),
[`check_statement()`](https://dataniel.github.io/cvrr/reference/check_statement.md)
and
[`check_cashflow()`](https://dataniel.github.io/cvrr/reference/check_cashflow.md)
for the detail behind `reconciled`.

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
[`xbrl_screen()`](https://dataniel.github.io/cvrr/reference/xbrl_screen.md),
[`xbrl_standardise()`](https://dataniel.github.io/cvrr/reference/xbrl_standardise.md),
[`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md)

## Examples

``` r
if (FALSE) { # \dontrun{
x <- read_xbrl("materiale/xbrl")
a <- xbrl_accounts(x)
a

a$balance
subset(a$income_statement, reconciled)

# the tables join on the key they share
merge(a$checks, a$audit)

# just the one table, and only the work it needs
xbrl_accounts(x, what = "company")
} # }
```
