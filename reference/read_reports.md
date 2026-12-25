# Read annual reports, checked and corrected

From a folder of annual reports to data ready to use, in one call. It
reads every XBRL filing, puts right what is demonstrably tagged wrong,
runs the checks, and returns the figures as a panel and as the
statements, beside what the checks found.

## Usage

``` r
read_reports(
  path,
  register = NULL,
  basis = c("parent", "consolidated"),
  group = NULL,
  taxonomy = TRUE,
  cores = 1
)
```

## Arguments

- path:

  A folder, with its subfolders, or XBRL files.

- register:

  Optional register from
  [`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md).
  Its columns are added to the panel as it stood on the last day of each
  accounting period, and companies are compared within their industry.

- basis:

  `"parent"` (default) for the company's own figures, or
  `"consolidated"` for the group's. `findings` covers both.

- group:

  Columns of the panel that make companies comparable, for the medians
  and ranks of
  [`xbrl_ratios()`](https://dataniel.github.io/cvrr/reference/xbrl_ratios.md).
  By default `"industry_group"` where the register gives it, and
  otherwise `"class"`, the accounting class.

- taxonomy:

  As in
  [`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md):
  a taxonomy from
  [`read_taxonomy()`](https://dataniel.github.io/cvrr/reference/read_taxonomy.md)
  for filings newer than those the package knows.

- cores:

  How many R processes to share the work between. `1`, the default, uses
  only this session. See the section on many reports.

## Value

A list of tibbles of class `cvrr_reports`:

- `panel`: one row per company and year, with the figures, the ratios
  and the checks.

- `company`, `location`, `audit`, `checks`, `income_statement`,
  `balance`, `cash_flow`, `movements`, `prose`: as in
  [`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md).

- `subtotals`: the sums that are not what is below them, in the balance
  sheet, the notes and the distribution of the result, with the
  `residual`. In the balance sheet `"over-specified"` is more below than
  the subtotal holds, `"conflicting duplicates"` a line stated with two
  amounts, and `"unspecified remainder"` a detail the filing left out,
  which is no error.

- `findings`: what does not hold together, the most serious first, as in
  [`xbrl_screen()`](https://dataniel.github.io/cvrr/reference/xbrl_screen.md).

- `corrections`: every figure changed, with `value_tagged` as filed and
  `value` as corrected.

- `left_out`: the reports that are not in the data, with the `reason`.

- `facts`: every fact, validated. The other functions of the package
  take it, such as `xbrl_lines(d$facts, "equity")`. The figure as filed
  is in `value_tagged`.

## What it does

The steps, each a function of its own:

1.  [`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
    reads the filings and resolves them against the taxonomy.

2.  Of two filings for the same company and period, the one approved
    last is kept. See
    [`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md).

3.  [`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md)
    corrects figures in the wrong unit and cash flow signs the wrong
    way, and checks the statements.

4.  [`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md)
    gives the statements as tables, and
    [`xbrl_screen()`](https://dataniel.github.io/cvrr/reference/xbrl_screen.md)
    what does not hold together.

5.  [`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
    gives one row per company and year;
    [`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
    adds the register, if given;
    [`xbrl_ratios()`](https://dataniel.github.io/cvrr/reference/xbrl_ratios.md)
    and
    [`xbrl_robustness()`](https://dataniel.github.io/cvrr/reference/xbrl_robustness.md)
    the ratios and the signs of vulnerability.

Every table is cut from the same corrected facts, so a figure is the
same wherever it is read.

## Checked is not the same as correct

A report that does not add up is marked and not removed. Leaving it out
would skew the data without saying so, and whether it matters depends on
the analysis.

`all_passed` is in the panel and on every row of the statements, and
keeps the reports that passed every check:
`filter(d$balance, all_passed)`. It is `FALSE` where a check failed, and
`failed_checks` in the panel and in `checks` names which. It is `NA`
where a statement is there but could not be checked. A report with no
cash flow statement passes on what it does have; it has no rows in
`cash_flow`, and `has_cash_flow` is `FALSE`.

`reconciled`, on the statements, is about that one statement: use it
where the rest of the report does not matter.
[`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md)
explains each check. The auditor's opinion is not one of them; it is in
`findings`.

Whether the statements agree with each other is a separate question, and
not part of `all_passed`: `equity_explained`,
`depreciation_matches_note`, `subtotals_add_up`, `notes_add_up` and
`distribution_adds_up` in the panel, each with the amount it is off by.

To add up an income statement, sum `contribution` and not `value`: there
costs are negative and subtotals 0.

What is not in the data is in `left_out`, with the reason: a file that
could not be read, a report replaced by a later one, a year missing
between two of a company's reports, and, where the folder was filled by
[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md),
a report that was found but exists only as PDF or XHTML, or was not
downloaded.

## Save the result

A hundred filings take a couple of seconds, and 4,304 of them took a
minute. Keep the object with `saveRDS(d, "reports.rds")` and read it
back with [`readRDS()`](https://rdrr.io/r/base/readRDS.html) instead of
checking the same folder again.

## Many reports

`cores = 1` runs everything in your own session and needs nothing
installed. With more, the reports are shared out between that many R
processes, which needs the package mirai. The result is the same. It
takes a second or two to start them, so it pays from about 500 reports:
1,500 took 21 seconds with one process and 10 with eight, and 4,304 took
62 and 24.

Each process holds its own share of the figures, so leave a core or two
for everything else, and use fewer where memory is short. On a computer
where new processes are blocked, stay with `cores = 1`.

## See also

[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md)
for the step before, and
[`xbrl_report()`](https://dataniel.github.io/cvrr/reference/xbrl_report.md)
for a page to read.

Other reports:
[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md),
[`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md),
[`read_hits()`](https://dataniel.github.io/cvrr/reference/read_hits.md)

## Examples

``` r
if (FALSE) { # \dontrun{
d <- read_reports("materiale")
d

d$panel[c("cvr", "period_end", "gross_profit", "equity_ratio")]
d$findings[d$findings$severity == "high", ]
table(d$left_out$reason)

# The income statements of some years, from reports that passed every check
year <- format(d$income_statement$period_end, "%Y")
d$income_statement[year %in% 2022:2024 & d$income_statement$all_passed %in% TRUE, ]

# A large folder, shared between eight processes
d <- read_reports("materiale", cores = 8)

# With the register, and compared within the industry
d <- read_reports("materiale", register = cvr_register("register.rds"))

# One page on one company, ranked among the others
xbrl_report(d, "12345678.html", cvr = "12345678")
} # }
```
