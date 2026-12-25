# Hold the printed accounts against the filed

For each report that is both read from a PDF and filed in XBRL, each
line of
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
against the same line in the filing: the same element, or the lines of
the filing it is made of. Which agree, which do not, and which are in
one of them only.

The filing has the lines of the statements and the PDF what is under
them as well, so a line of the PDF is held against the filing's line
with its element, or where the filing has none, against the sum of the
lines under it in the taxonomy, and the other way round.

For the fixed assets it is each figure of the notes, class by class:
cost, additions, disposals, depreciation and so on. The two may call a
class by different names, or one have in two what the other has in one,
so the classes are found by what they come to at the end of the year. A
nought in one that is not in the other is left out.

## Usage

``` r
pdf_compare(
  x,
  xbrl,
  what = c("income", "balance", "cash_flow", "fixed_assets")
)
```

## Arguments

- x:

  What
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
  returned.

- xbrl:

  What
  [`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
  returned, or a tibble from
  [`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md).

- what:

  `"income"`, `"balance"`, `"cash_flow"` or `"fixed_assets"`.

## Value

A tibble, one row per report and line: `cvr`, `name`, `period_end`,
`basis`, `element`, `label`, for the fixed assets `layer` and `item` as
in
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md),
`pdf`, `xbrl`, `difference` and `status`: `"agree"`, `"differ"`,
`"only pdf"` (a line the filing has no element for, nor any under it) or
`"only xbrl"`. In `attr(, "status")` one row per report: how many agree,
differ and are in one only. Amounts are signed as in
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md).

## See also

[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
with `xbrl` to put the two together.

## Examples

``` r
if (FALSE) { # \dontrun{
filed <- read_reports("materiale/xbrl")
a <- pdf_verify(pdf_text("materiale/pdf"), xbrl = filed)
cmp <- pdf_compare(a, filed, "balance")
attr(cmp, "status")
cmp[cmp$status == "differ", ]
} # }
```
