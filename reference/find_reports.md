# Find annual reports

What the companies have published, and in which formats, without
downloading any of it. Look at the hits, keep them, and choose from
them:
[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md)
takes them in place of CVR numbers, and searches no more.

## Usage

``` r
find_reports(cvr, year, path = NULL, contact = NULL)
```

## Arguments

- cvr:

  CVR numbers, any number of them. They are cleaned with
  [`clean_cvr()`](https://dataniel.github.io/cvrr/reference/clean_cvr.md).

- year:

  The years the accounting periods end in, such as `2024` or
  `2020:2024`.

- path:

  Folder to keep the hits in. `NULL` (default) saves nothing.

- contact:

  Your email address. By default the option `cvrr.contact`, or else the
  environment variable `CVR_CONTACT`. See the section.

## Value

A tibble of class `cvrr_hits` with one row per document: `cvr`,
`period_start`, `period_end`, `format` (`"xbrl"`, `"pdf"` or `"xhtml"`),
`published`, `annual_report`, `file` (the name the document has or would
have), and the fields as the service gives them, such as `dokumenturl`.
With `path` also `path`, where the document is or would be, and
`downloaded`, whether it is there. The companies asked for are in
`attr(, "asked")`.

## See them again

With `path` the hits are saved as `hits.rds` in that folder, the one the
reports are downloaded to.
[`read_hits()`](https://dataniel.github.io/cvrr/reference/read_hits.md)
reads them in a later session, and says which documents have come since.
A later search with the same `path` adds to them.

## One row per document

A report is published in several formats, and each is a row, with its
`format`. Printed, the hits are shown as reports;
[`summary()`](https://rdrr.io/r/base/summary.html) gives the same as a
tibble, one row per report, with `"downloaded"`, `"available"` or `NA`
for each format. A filing can also hold the minutes of the general
meeting or an account of why a report was filed again: those rows have
`annual_report = FALSE`, and
[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md)
leaves them.

## Your address

Erhvervsstyrelsen asks that requests identify their sender, so a search
needs your email address. Say it once, as `CVR_CONTACT=you@example.com`
in `.Renviron` or as `options(cvrr.contact = "you@example.com")`, or in
each call with `contact`.

## See also

[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md)
to download them.

Other reports:
[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md),
[`read_hits()`](https://dataniel.github.io/cvrr/reference/read_hits.md),
[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)

## Examples

``` r
if (FALSE) { # \dontrun{
hits <- find_reports(c("12345678", "87654321"), 2020:2024, "materiale")
hits                                  # which reports, in which formats

# The reports that are not published as XBRL
s <- summary(hits)
s[is.na(s$xbrl), ]

fetch_reports(hits)                   # the XBRL
fetch_reports(hits, type = "pdf")     # and the printed reports

# In another session
hits <- read_hits("materiale")
fetch_reports(hits[hits$period_end >= "2023-01-01", ], type = "xhtml")
} # }
```
