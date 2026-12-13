# How fixed assets and equity moved over the year, and what passed

The fixed asset notes and the statement of changes in equity of each
report, one row per figure, with signs such that the start and what
moved come to the end; and for each report what passed: do the movements
add up, and is the end the line in the balance sheet?

For fixed assets, each class (land and buildings, plant, goodwill...)
has the layers `cost`, `depreciation` (depreciation and impairment, as a
positive sum), `revaluation` and `carrying` (cost less depreciation,
plus revaluation: the line in the balance sheet). Disposals and the
depreciation reversed on them are negative. Transfers and adjustments
have the sign that makes their layer add up.

For equity, each reserve (`class`) and the total (`class` `NA`) runs
from the start (`"opening"`) through the year (`"movement"`, by its own
name in `label`) to the end (`"closing"`).

## Usage

``` r
pdf_movements(x)
```

## Arguments

- x:

  What
  [`read_pdf_accounts()`](https://dataniel.github.io/cvrr/reference/read_pdf_accounts.md)
  returned.

## Value

A list of two tibbles:

- `status`:

  one row per report: `fixed_classes` (classes of fixed assets read),
  `fixed_adds_up` (do all of them come from their start to their end,
  and is the carrying amount cost less depreciation?),
  `fixed_in_balance` (is the carrying amount of each the line in the
  balance sheet, where the balance sheet has a line for it? `NA` where
  none could be held against one), `reserves`, `equity_adds_up` (does
  each reserve and the total come from the start to the end?),
  `equity_in_balance` (is the equity at the end that of the balance
  sheet?), `verified` (all of these that could be checked hold), and
  `file`.

- `lines`:

  one row per figure: `cvr`, `name`, `period_start`, `period_end`,
  `what` (`"fixed assets"` or `"equity"`), `category` (`"intangible"`,
  `"tangible"` or `"equity"`), `class` (the element of the class of
  fixed assets, or the reserve), `heading` (the class as printed),
  `layer`, `item` (`"opening"`, `"additions"`, `"disposals"`,
  `"transfers"`, `"charge"`, `"reversals"`, ..., `"closing"`; for equity
  `"opening"`, `"movement"`, `"closing"`), `label`, `value`, `adds_up`
  (does its layer come from start to end?), `in_balance` (for the end of
  a class or of equity: is it the line in the balance sheet?),
  `verified`, `page` and `file`.

## See also

[`pdf_detail()`](https://dataniel.github.io/cvrr/reference/pdf_detail.md)
for the balance sheet line by line,
[`read_pdf_movements()`](https://dataniel.github.io/cvrr/reference/read_pdf_movements.md)
for the fixed asset notes alone.

## Examples

``` r
if (FALSE) { # \dontrun{
a <- read_pdf_accounts("internt", all = TRUE)
m <- pdf_movements(a)
m$status

# Additions to fixed assets that are verified, by class
x <- m$lines[m$lines$verified & m$lines$item == "additions", ]
aggregate(value ~ name + period_end + class, data = x, sum)
} # }
```
