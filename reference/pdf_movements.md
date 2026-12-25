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
pdf_movements(x, .lines = NULL)
```

## Arguments

- x:

  What
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
  returned.

- .lines:

  For use within the package: the lines of `x` as they were printed,
  where the caller has them already.

## Value

A list of two tibbles:

- `status`:

  one row per company and year: `fixed_classes` (classes of fixed assets
  read), `fixed_adds_up` (do all of them come from their start to their
  end, and is the carrying amount cost less depreciation?),
  `fixed_in_balance` (is the carrying amount of each the line in the
  balance sheet, at the end of the year and at its start, where the
  balance sheet has a line for it? `NA` where none could be held against
  one), `reserves`, `equity_adds_up` (does each reserve and the total
  come from the start to the end?), `equity_in_balance` (is the equity
  at the end that of the balance sheet?), `verified` (all of these that
  could be checked hold), `file`, and `copies` (the reports read for
  that company and year: the same accounts read twice, as the public
  report and the internal one, are set out once, from the verified copy,
  then the one with most classes).

- `lines`:

  one row per figure: `cvr`, `name`, `period_start`, `period_end`,
  `basis` (`"parent"` or `"consolidated"`), `what` (`"fixed assets"` or
  `"equity"`), `category` (`"intangible"`, `"tangible"` or `"equity"`),
  `class` (the element of the class of fixed assets, or the reserve),
  `heading` (the class as printed), `layer`, `item` (`"opening"`,
  `"additions"`, `"disposals"`, `"transfers"`, `"charge"`,
  `"reversals"`, ..., `"closing"`; for equity `"opening"`, `"movement"`,
  `"closing"`), `label`, `value`, `adds_up` (does its layer come from
  start to end?), `in_balance` (for the end of a class or of equity: is
  it the line in the balance sheet? For the start of a class: is cost
  less depreciation at the start the line a year before? A start read as
  a movement, or a movement as the start, is told by that; and a layer
  with no start is worked out back from its end, with no `label` or
  `page`, where that makes it so. Two classes that are one line in the
  balance sheet are held against it together), `verified` (a class can
  be though its start is not the line a year before, where it says "1.
  januar" itself: then the company has moved something or put last year
  right), `page` and `file`.

## See also

[`pdf_detail()`](https://dataniel.github.io/cvrr/reference/pdf_detail.md)
for the balance sheet line by line,
[`read_pdf_movements()`](https://dataniel.github.io/cvrr/reference/read_pdf_movements.md)
for the fixed asset notes alone.

## Examples

``` r
if (FALSE) { # \dontrun{
a <- pdf_verify(pdf_text("internt"))
m <- pdf_movements(a)
m$status

# Additions to fixed assets that are verified, by class
x <- m$lines[m$lines$verified & m$lines$item == "additions", ]
aggregate(value ~ name + period_end + class, data = x, sum)
} # }
```
