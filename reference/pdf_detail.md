# A statement in full detail, and what passed

The income statement or the balance sheet of each report with every line
replaced by the lines of its note, and those by the lines of theirs, as
far down as they go, so that the details add up to the result for the
year, or to the total of assets and of liabilities; and beside it, for
each report, what passed and what failed.

A line is replaced by its note only where the lines of the note add up
to it. A note that tells a part of its line, or another thing, or that
was read wrong, is left out and the line stands as printed; `status`
names it. So the details always come to the statement's own lines, and
these to its total, wherever the statement itself adds up.

A note to a line of the income statement may end in the line's amount
and still not add up to it: the specification may be incomplete, added
wrong, or partly unread. The available lines are kept, with a detail
named `"Residual"` for the rest of the line, so that the details come to
it. The note's own total must agree with the statement line. This is
never in the balance sheet or the cash flow, whose notes end in the
line's amount by chance more often than they add up wrong. The lines of
such a note are not verified, nor is the residual, and `residual` marks
it.

A note of how a line moved over the year, as the cost and depreciation
of fixed assets, is no breakdown of it: that is in
[`pdf_movements()`](https://dataniel.github.io/cvrr/reference/pdf_movements.md).

Each detail has its place twice: where the report printed it (`depth`,
`statement_line`, `detail_1` and on), and in one plan for all reports
(`level_1`, `level_2` and on), so that the staff costs are at one level
whatever the report. See the section on levels in
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md).

## Usage

``` r
pdf_detail(
  x,
  statement = c("income", "balance", "cash_flow"),
  scenario = "actual",
  comparative = FALSE,
  place = NULL
)
```

## Arguments

- x:

  What
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
  returned.

- statement:

  `"income"` (default) or `"balance"`: assets and liabilities, each to
  its total, and the two equal.

- scenario:

  `"actual"` (default), `"budget"` or `"variance"`.

- comparative:

  Also the earlier years printed beside a report's own, where no report
  of their own was read? By default only the year each report is for. A
  statement is always set out as one report printed it, as the next
  report may print last year with other lines.

- place:

  Where lines with names of the company's own belong in the levels, as
  `c("Fremmed arbejde" = "Vareforbrug")`; see
  [`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md).

## Value

A list of two tibbles:

- `status`:

  one row per company, year and basis: `copies` (the number of reports
  for it that were read; the same accounts read twice, as a draft and
  the signed copy, or the public report and the internal one that sets
  out the costs, are set out once, from the best: one whose statement
  adds up, then the one with most lines, then the verified; a line the
  best has no note to is set out by the note of another copy, where that
  comes to it, and `file` and `page` in `lines` say so), `differ` (do
  those copies give other figures for the lines they both print, as a
  draft and the final report? Which is the last cannot be told from
  them; a warning names them), `verified` and `failed` as in
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md),
  `printed` (does the statement add up as printed: `"adds up"`,
  `"does not add up"`, `"not found"`...), `notes` (do the notes come to
  their lines: `"add up"`, `"do not add up"` or `"none"`), `details`
  (the rows in `lines` but the totals), `expanded` (statement lines
  replaced by their notes), `residual` (of those, the lines whose note
  ends in them without adding up, and is made up by a residual), `kept`
  (statement lines with a note that does not come to them, and so kept
  as printed, by name), `total` (the result for the year, or the total
  of assets), `adds_up` (do the details come to the total, and for the
  balance sheet are assets and liabilities equal? `FALSE` where the
  statement was not read), `difference` (the largest by which they do
  not), `unverified` (details that are not verified), `by_place`
  (details whose level was told only by where they stand and their
  sign), and `file` (the report set out).

- `lines`:

  one row per figure: the key and `basis`, `scenario`, `statement`
  (`"income"`, `"assets"` or `"liabilities"`), `kind` (`"detail"`, or
  `"total"` for the result for the year or the total of a side of the
  balance sheet), `depth` (0 a line of the statement, 1 of its note, 2
  of a note to that), `statement_line` (the line of the statement it is
  part of), `detail_1` (the line of its note), `detail_2` (of the note
  to that), and so on as deep as any goes, `NA` below the depth of a
  figure; `level_1` (the group), `level_2` (the line of the act),
  `level_3` and on (what is told under it), the same for every report,
  and `placed`, how that was found; then `label` (its own line),
  `element`, `value`, `residual` (is it the rest of a line its note does
  not come to?), `verified`, `confirmed`, `note`, `page` and `file`. The
  details of a statement add up to its total where `adds_up` is `TRUE`.

## Why it exists

[`pdf_lines()`](https://dataniel.github.io/cvrr/reference/pdf_lines.md)
gives every fact, statement and notes alike, and the totals of notes
beside their lines: summed as they are, they count the same amount
twice. Taking only the lines that add up, and each at the lowest level
that does, gives a table that can be summed, pivoted or put beside
another company's without knowing how either report was set out.

## See also

[`pdf_movements()`](https://dataniel.github.io/cvrr/reference/pdf_movements.md)
for how fixed assets and equity moved over the year,
[`pdf_lines()`](https://dataniel.github.io/cvrr/reference/pdf_lines.md)
for every fact,
[`pdf_panel()`](https://dataniel.github.io/cvrr/reference/pdf_panel.md)
for named variables,
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
for what is read.

## Examples

``` r
if (FALSE) { # \dontrun{
a <- pdf_verify(pdf_text("internt"))
d <- pdf_detail(a)
d$status

# The details of the reports that add up, and the result
ok <- d$status[d$status$adds_up, c("cvr", "name", "period_end")]
x <- merge(d$lines, ok)
x[c("name", "period_end", "statement_line", "detail_1", "detail_2", "value")]

# The balance sheet the same way
b <- pdf_detail(a, "balance")
b$lines[b$lines$statement == "assets", ]
} # }
```
