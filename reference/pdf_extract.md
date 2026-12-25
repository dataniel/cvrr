# The income statement, balance sheet, cash flow, fixed assets, equity, key figures or a panel, tidy and verified

The last of three steps:
[`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
reads the PDFs,
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
finds the statements and checks them, and `pdf_extract()` takes one of
them out, one row per figure.

- `"income"`, `"balance"` and `"cash_flow"`: each line of the statement,
  replaced by the lines of its note where they add up to it, and those
  by theirs, so that the details come to the result for the year, to the
  total of assets and of liabilities, or to the cash at the end of the
  year less that at its start.

- `"fixed_assets"`: the intangible and tangible fixed assets, class by
  class, from cost and depreciation at the start through additions,
  disposals and depreciation to the end and the carrying amount.

- `"equity"`: each reserve and the total from the start through the year
  to the end.

- `"key_figures"`: the main amounts and ratios of several years, as set
  out under "Hoved- og nøgletal": one row per figure and year, with the
  three years that are in no statement of the report.

- `"panel"`: one row per company and year with the figures as variables
  (`revenue`, `gross_profit`, `profit`, `assets`, `equity`, ...), the
  same as
  [`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
  gives for the filings.
  [`xbrl_ratios()`](https://dataniel.github.io/cvrr/reference/xbrl_ratios.md)
  takes it.

## Usage

``` r
pdf_extract(
  x,
  what = c("income", "balance", "cash_flow", "fixed_assets", "equity", "key_figures",
    "panel"),
  verified = TRUE,
  scenario = "actual",
  comparative = FALSE,
  xbrl = NULL,
  place = NULL
)
```

## Arguments

- x:

  What
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
  returned. PDF files, a folder of them, or what
  [`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
  returned will do as well: the steps before are then run first. Reading
  is the slow one, so for more than one question, keep what
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
  returns.

- what:

  `"income"`, `"balance"`, `"cash_flow"`, `"fixed_assets"`, `"equity"`,
  `"key_figures"` or `"panel"`.

- verified:

  Only what has proved itself? See the section.

- scenario:

  For the statements: `"actual"` (default), `"budget"` or `"variance"`,
  where the columns of internal accounts give them.

- comparative:

  For the statements: also the earlier years printed beside a report's
  own, where no report of their own was read?

- xbrl:

  The filings of the same companies, as
  [`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
  returned them, to put together with the PDFs. See the section.

- place:

  For the statements: where lines with names of your company's own
  belong, as `c("Fremmed arbejde" = "Vareforbrug")`: the name as
  printed, and the `level_2` it is part of. It goes before what the
  package finds. A name of a group (`level_1`) makes it a line of that
  group.

## Value

A tibble, with the status of each report in `attr(, "status")`.

For the statements: `cvr`, `name`, `period_start`, `period_end`, `basis`
(`"parent"` or `"consolidated"`), `scenario`, `statement` (`"income"`,
`"assets"`, `"liabilities"` or `"cash flow"`), `kind` (`"detail"`;
`"total"` for the result or the total of a side; `"opening"` and
`"closing"` for the cash at the start and the end), `level_1`,
`level_2`, `level_3` and on (the group, the line and what is told under
it, the same for every report) and `placed`: see the section on levels;
`depth`, `statement_line` (the line of the statement), `detail_1` (the
line of its note), `detail_2` (of the note to that), and so on as deep
as any goes, `label`, `element` (the XBRL element, where the name
tells), `value`, `residual` (the rest of a line its note in the income
statement does not come to, labelled `"Residual"`), `verified`,
`confirmed` (the same amount stands in two places), `note`, `page`,
`file` and `currency` (as the report says, see `reports` in
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)).
The details add up to the total; costs are negative.

For fixed assets and equity: `cvr`, `name`, `period_start`,
`period_end`, `basis` (`"parent"` or `"consolidated"`; the equity is the
parent's), `what`, `category` (`"intangible"`, `"tangible"`,
`"equity"`), `class` (the element of the class, or the reserve; `NA` for
the total of equity, and for a class the taxonomy has no name for, as
fishing quotas), `heading` (the class as printed), `layer` (`"cost"`,
`"depreciation"`, `"revaluation"`, `"carrying"`, `"equity"`), `item`
(`"opening"`, `"additions"`, `"disposals"`, `"transfers"`, `"charge"`,
`"reversals"`, ..., `"closing"`; for equity `"movement"` between),
`label` (`NA` where the figure is not printed but follows from the
others), `value` (signed, so that the opening and what moved come to the
closing), `adds_up`, `in_balance`, `verified`, `page`, `file` and
`currency`. Where a note only follows the carrying amount from the start
of the year to its end, all of it is in the layer `"carrying"`.

For the key figures: `cvr`, `name`, `period_start` and `period_end` of
the report, `basis` (`NA` from a PDF: where group and parent each have a
table, `table` tells them apart), `section` (the heading of a part of
the table), `label`, `element`, `measure` (`"amount"`, `"ratio"` or
`"number"`, as of employees), `year` (the year of the figure), `value`
(amounts in units, a ratio as printed), `statement_line` (the line of
the statements it is), `verified`, `table`, `page`, `file` and
`currency`.

For the panel: the columns of
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md),
with `scenario`, `derived` (the figures that follow from the rest of the
balance sheet, as a long term debt of nought that no line was printed
for), `figures` and `verified` (how many there are, and how many of them
are verified) and `source`. With `verified = TRUE` the figures of a
statement that has not proved itself are `NA`.

## Verified

With `verified = TRUE`, the default, only what has proved itself is
given: a statement whose details come to its total (and for the balance
sheet, assets equal to liabilities); a class of fixed assets whose every
layer comes from its start to its end and whose carrying amount is the
line in the balance sheet, alone or with others that share the line;
equity whose every reserve comes from its start to its end and whose
total is that of the balance sheet. A note that does not come to its
line is not taken: the line stands as printed. A note to a line of the
income statement that ends in the line without adding up to it is taken,
with a residual for the rest (see
[`pdf_detail()`](https://dataniel.github.io/cvrr/reference/pdf_detail.md));
its lines are `verified = FALSE`. With `verified = FALSE` all of it is
given, with `verified` on each row.

A key figure is verified where its row is a line of the statements in
this year and last, or where the amounts beside it give it: an equity
ratio, a margin, the change in cash. A number of employees, or a ratio
by a definition of the company's own, is held against nothing and needs
`verified = FALSE`.

## With the filings

Given `xbrl`, the printed and the filed are put together. For a report
that has both, each line of the filing is set out with the lines of the
PDF that make it, where they come to it: the PDF's specifications under
the filing's lines, and lines the filing has no element for, as ships
among the fixed assets, where they come to the line the filing has for
them. A line of the filing that the PDF does not come to is taken from
the filing. A report that is only filed is taken from the filing, one
that is only printed from the PDF. `source` on each row says which:
`"xbrl"`, `"pdf"`, or `"both"` where the two have the same line and
agree. Only what is verified on either side is used.
[`pdf_compare()`](https://dataniel.github.io/cvrr/reference/pdf_compare.md)
shows where they differ. In the panel, a figure is the filing's where it
has one and the PDF's where it does not, as the revenue often is.

What passed and what failed for each report is in `attr(, "status")`,
and printing what
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
returned gives it for all the statements.

## Levels

How deep a figure stands in a report tells how the report was printed,
not what the figure is: one has the staff costs in the statement and the
wages in a note, the next has the wages in the statement itself, and a
third has the staff costs in a note to the capacity costs. `depth`,
`statement_line`, `detail_1` and on are that print as it stands.
`level_1`, `level_2`, `level_3` and on are one plan for all reports, so
that figures can be added and compared across them:

- `level_1` is the group. In the income statement `"Bruttofortjeneste"`
  (revenue, goods, external expenses), `"Driftsomkostninger"` (staff,
  depreciation), `"Finansielle poster"` and `"Skat"`; in the balance
  sheet `"Materielle anlægsaktiver"`, `"Tilgodehavender"`,
  `"Kortfristede gældsforpligtelser"` and so on; in the cash flow
  `"Driftsaktivitet"`, `"Investeringsaktivitet"` and
  `"Finansieringsaktivitet"`.

- `level_2` is the line of the Danish Financial Statements Act:
  `"Personaleomkostninger"`, `"Andre eksterne omkostninger"`; and in the
  balance sheet `"Gæld til kreditinstitutter"`, with no word of its
  term, which `level_1` has.

- `level_3` and on is what is told under it: `"Lønninger"`,
  `"Pensioner"`.

The groups of the income statement end where the act's own lines do. The
gross profit is what section 32 lets a small company print as one
amount: the first five lines of the schedule by nature, or by function
the revenue, the production costs and the other operating income,
wherever a report has that last one. A report may print a gross profit
without it; `level_1` has it in for all of them.

Staff costs are `level_2` and wages `level_3` wherever they were
printed. `placed` says how the line of the plan was found: `"name"` (it,
or a line it is told under, has a name the package knows), `"total"` (it
is printed under a total or a heading that has one), `"word"` (by a word
in its name, as "Gager, kontor"), `"place"` (by where it stands between
the results of the statement, and by its sign) or `"own"` (by your
`place`). The last but one is the least certain, and `attr(, "status")`
counts those in `by_place`: look at them, and where one is wrong, say
where it belongs with `place`.

Over 330 public reports read in 2026, the groups came to the same amount
as in the filing for 99.8 of 100 in the income statement, 99.8 in the
balance sheet and 99.2 in the cash flow, and the lines both had for
99.9, 99.4 and 98.4 of 100. That is not what to expect of internal
accounts: a public report has few lines of a company's own making, and
an internal one many. `placed` and `by_place` are there for those.

## See also

[`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
and
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md),
the steps before;
[`pdf_write()`](https://dataniel.github.io/cvrr/reference/pdf_write.md)
for all of it in a workbook.

## Examples

``` r
if (FALSE) { # \dontrun{
a <- pdf_verify(pdf_text("internt"))
income <- pdf_extract(a, "income")
attr(income, "status")                 # what passed, and why not

# The same lines for every company, however each report was printed
aggregate(value ~ name + period_end + level_1 + level_2, data = income, sum)

# And the wages, pensions and so on under the staff costs
staff <- income[income$level_2 %in% "Personaleomkostninger", ]
staff[c("name", "period_end", "level_3", "value")]

# What was placed by where it stands: look at it, and say if it is wrong
income[income$placed %in% "place", c("name", "label", "level_2", "value")]
pdf_extract(a, "income", place = c("Fremmed arbejde" = "Vareforbrug"))

pdf_extract(a, "balance")
pdf_extract(a, "cash_flow")
fixed <- pdf_extract(a, "fixed_assets")
fixed[fixed$item == "additions", c("name", "period_end", "class", "value")]
pdf_extract(a, "equity")

# Five years of the main amounts from one report
k <- pdf_extract(a, "key_figures")
k[k$element %in% "Assets", c("name", "year", "value")]

# One row per company and year, and the ratios on it
p <- pdf_extract(a, "panel")
p[c("name", "period_end", "revenue", "gross_profit", "profit", "equity")]
xbrl_ratios(p, group = "currency")
} # }
```
