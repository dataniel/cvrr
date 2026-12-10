# Key ratios, the change from last year, and the place among peers

Takes a panel from
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
and adds what an analysis reads off it: the ratios the statistics
offices publish, how each company moved since its previous filing, and
where it stands among comparable companies the same year.

## Usage

``` r
xbrl_ratios(p, group = "class", min_peers = 5)
```

## Arguments

- p:

  A panel from
  [`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md).

- group:

  Columns of `p` that make companies comparable. Default `"class"`.

- min_peers:

  Smallest group a median and a rank are computed for. Default `5`.

## Value

`p` with the ratios, the changes, `low_coverage_3y` and `zombie`, and
the peer columns added.

## The ratios

The definitions are the statistics offices', not corporate finance's, so
that a figure here can be set beside a published one:

- `equity_ratio` – equity / assets (soliditetsgrad).

- `return_on_assets` – profit after tax / assets (afkastningsgrad, as
  Statistics Greenland publishes it).

- `operating_return` – operating profit / assets: the return before
  interest and tax, which is what a company's operation earns on what it
  has.

- `return_on_equity` – profit / equity, `NA` where equity is not
  positive.

- `operating_margin` – operating profit / revenue (overskudsgrad);
  `operating_share_of_gross` the same against the gross profit, which is
  what a class B filing has.

- `current_ratio` – current assets / short-term debt (likviditetsgrad);
  `cash_ratio` cash / short-term debt.

- `debt_ratio` – debt other than provisions / assets;
  `shortterm_debt_share` short-term debt / assets.

- `interest_coverage` – operating profit / finance expenses.

- `staff_share` – staff costs / gross profit (lonkvote). The gross
  profit of a Danish filing is revenue less goods and external costs,
  which is value added at factor cost, so `value_added` is it.

- `value_added_per_employee`, `profit_per_employee`.

A ratio whose denominator is missing, nought, or of the wrong sign for
the ratio to mean anything is `NA`.

## The change from last year

For a company with a filing for the year before – its previous period
ending 11 to 13 months earlier – `gross_profit_growth`,
`revenue_growth`, `assets_growth` and `equity_growth` are the relative
changes and `equity_ratio_change` is the change in percentage points. A
company whose previous figure was not positive has no growth rate,
because a change from a loss is not a percentage.

## Zombies

The OECD calls a company a zombie when it is at least ten years old and
its operating profit has not covered its interest three years running:
`interest_coverage` below 1 in three consecutive annual reports
(McGowan, Andrews and Millot, 2017, *The Walking Dead?*, OECD Economics
Department Working Paper 1372). A high share of them in an industry goes
with less investment and slower job growth in the healthy companies
around them.

`low_coverage_3y` is the coverage half: `TRUE` for a report whose own
coverage and that of the two before it are below 1, `FALSE` where any of
the three is 1 or more, or the company had no finance expenses, and `NA`
where a year is missing or not known. `zombie` adds the age: it is
`low_coverage_3y` for a company at least ten years old in the year the
report ends. The age is `p`'s `age` column where it has one – the
register's, which
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
adds – and otherwise the founding date the filing states, `founded`;
`NA` where neither is known. The register's is the better: not every
filing states when the company was founded. The share of zombies by year
and industry group:

    r <- xbrl_ratios(cvr_register_join(p, register))
    tapply(r$zombie, list(format(r$period_end, "%Y"), r$industry_group), mean,
           na.rm = TRUE)

## Among peers

`group` names the panel's columns that make companies comparable. The
default is the accounting class, because that is in every filing. A
branch of industry is a better comparison and is not in a filing:
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
adds `industry_code` from the register, and that column, or a coarser
one made from it, is named here. For each group and year, the median of
`equity_ratio`, `operating_return`, `current_ratio` and
`return_on_equity` is added, with each company's percentile rank among
its peers (`*_pct`, 0 to 100). A group with fewer than `min_peers`
companies gets neither: a median of three companies is mostly one
company's figure. Nor does a company whose group is `NA`: the companies
with no class stated are not a class.

## See also

[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md),
[`xbrl_robustness()`](https://dataniel.github.io/cvrr/reference/xbrl_robustness.md)
for how vulnerable a company is, and
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
for the industry to compare by.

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
p <- xbrl_panel(read_xbrl("materiale/xbrl"))
r <- xbrl_ratios(p)
r[c("cvr", "period_end", "equity_ratio", "equity_ratio_pct")]

# against the main group of the industry, from the register
register <- cvr_register(cvr_register_fetch(cvr = unique(p$cvr)))
p <- cvr_register_join(p, register)
p$industry_group <- substr(p$industry_code, 1, 2)
r <- xbrl_ratios(p, group = c("class", "industry_group"))
} # }
```
