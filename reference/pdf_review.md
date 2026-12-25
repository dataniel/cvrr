# What failed in the printed accounts, why, and where to look

One row for each check of
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
that said no, with its cause, how much it is off by, and the file and
pages to open; ranked so that the reports nearest to verified, and the
largest differences, come first. A report fails for one of a few
reasons, and each asks for something else:

- `"not found"`: a statement was not found, or a scanned report was read
  for its income statement only. Nothing was checked, so nothing is
  wrong yet: look at the report to see if it has one.

- `"unit"`: two figures a thousand apart, as total assets of
  8.548.130.000 held against the 8.548.130 filed. One of them was read
  in thousands that is in kroner, or the other way round: the reading is
  wrong, not the accounts, and the size of the difference means nothing.

- `"scan"`: the figures the check is about were recognised from a
  picture. A digit read wrong looks like any other, so the first thing
  to suspect is the reading, not the accounts.
  [`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
  with RapidOCR may read it better.

- `"small"`: off by less than half a per cent of the total assets. A
  note that is a rounding out, or a line of a few kroner missed: the
  report is right in what matters, and one look settles it.

- `"material"`: off by more than that. Either a figure was misread or
  put on the wrong line, or the accounts do not hold together. Both are
  worth the look.

- `"unknown size"`: the check could not say by how much, as a statement
  that does not add up somewhere in its lines.

Half a per cent of the total assets is the bound because it is about the
smallest an auditor would call material in accounts of this size; with
no balance sheet read, the size is not known.

## Usage

``` r
pdf_review(x, advice = FALSE)
```

## Arguments

- x:

  What
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
  returned.

- advice:

  Include the checks that do not count against a report (see the checks
  in
  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md))?
  `FALSE` by default: those are for looking into, not for putting right.

## Value

A tibble with one row per check that said no: `cvr`, `name`,
`period_end`, `check`, `counts` (does it make the report unverified?),
`cause`, `diff` (what it is off by, in the report's currency, `NA` where
that is not known), `share` (`diff` over the total assets), `detail` (as
in `checks`), `others` (how many other checks that count said no for the
same report), `ocr` and `corrected` (were the figures recognised from a
picture, and how many of them did the sums put right), `file` and
`pages` (where the figures are). Its attribute `"reports"` has one row
per report with its `why`: `"verified"` or the cause that most explains
it.

## See also

[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md),
whose `checks` this sorts;
[`pdf_write()`](https://dataniel.github.io/cvrr/reference/pdf_write.md),
which puts it in a sheet of its own.

## Examples

``` r
if (FALSE) { # \dontrun{
a <- pdf_verify(pdf_text("internt"))
r <- pdf_review(a)
table(r$cause)
# The reports that one look would settle
r[r$cause == "small" & r$others == 0, ]
} # }
```
