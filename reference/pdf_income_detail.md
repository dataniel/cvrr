# The income statement in full detail, and what passed

The income statement of each report with every line replaced by the
lines of its note, and those by the lines of theirs, as far down as they
go, so that the details add up to the result for the year; and beside
it, for each report, what passed and what failed.

A line is replaced by its note only where the lines of the note add up
to it. A note that tells a part of its line, or another thing, or that
was read wrong, is left out and the line stands as printed; `status`
names it. So the details always come to the statement's own lines, and
these to the result, wherever the statement itself adds up.

## Usage

``` r
pdf_income_detail(x, scenario = "actual", comparative = FALSE)
```

## Arguments

- x:

  What
  [`read_pdf_accounts()`](https://dataniel.github.io/cvrr/reference/read_pdf_accounts.md)
  returned.

- scenario:

  `"actual"` (default), `"budget"` or `"variance"`.

- comparative:

  Also the earlier years printed beside a report's own, where no report
  of their own was read? By default only the year each report is for. A
  statement is always set out as one report printed it, as the next
  report may print last year with other lines.

## Value

A list of two tibbles:

- `status`:

  one row per company, year and basis: `copies` (the number of reports
  for it that were read; the same report read twice, as a draft and the
  signed copy, is set out once, from the best: the verified, then the
  one whose statement adds up), `differ` (do those copies give other
  figures, as a draft and the final report? Which is the last cannot be
  told from them; a warning names them), `verified` and `failed` as in
  [`read_pdf_accounts()`](https://dataniel.github.io/cvrr/reference/read_pdf_accounts.md),
  `income` (does the statement add up?), `notes` (do the notes come to
  their lines: `"add up"`, `"do not add up"` or `"none"`), `details`
  (the rows in `lines` but the result), `expanded` (statement lines
  replaced by their notes), `kept` (statement lines with a note that
  does not come to them, and so kept as printed, by name), `result`,
  `adds_up` (do the details come to the result? `FALSE` where no income
  statement was read), `difference`, `unverified` (details that are not
  verified), and `file` (the report set out).

- `lines`:

  one row per figure: the key and `basis`, `scenario`, `kind`
  (`"detail"`, or `"result"` for the result for the year), `depth` (0 a
  line of the statement, 1 of its note, 2 of a note to that),
  `statement_line` (the line of the statement it is part of), `detail_1`
  (the line of its note), `detail_2` (of the note to that), and so on as
  deep as any goes, `NA` below the depth of a figure; then `label` (its
  own line), `element`, `value`, `verified`, `confirmed`, `note`, `page`
  and `file`. The details add up to the result where `adds_up` is
  `TRUE`.

## Why it exists

[`pdf_lines()`](https://dataniel.github.io/cvrr/reference/pdf_lines.md)
gives every fact, statement and notes alike, and the totals of notes
beside their lines: summed as they are, they count the same amount
twice. Taking only the lines that add up, and each at the lowest level
that does, gives a table that can be summed, pivoted or put beside
another company's without knowing how either report was set out.

## See also

[`pdf_lines()`](https://dataniel.github.io/cvrr/reference/pdf_lines.md)
for every fact,
[`pdf_panel()`](https://dataniel.github.io/cvrr/reference/pdf_panel.md)
for named variables,
[`read_pdf_accounts()`](https://dataniel.github.io/cvrr/reference/read_pdf_accounts.md)
for what is read.

## Examples

``` r
if (FALSE) { # \dontrun{
a <- read_pdf_accounts("internt")
d <- pdf_income_detail(a)
d$status

# The details of the reports that add up, and the result
ok <- d$status[d$status$adds_up, c("cvr", "name", "period_end")]
x <- merge(d$lines, ok)
x[c("name", "period_end", "statement_line", "detail_1", "detail_2", "value")]

# They come to the result
tapply(x$value[x$kind == "detail"], x$name[x$kind == "detail"], sum)
} # }
```
