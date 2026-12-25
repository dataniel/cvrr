# Fetch annual reports

From a list of CVR numbers and years to the annual reports in a folder,
in one call. It searches Erhvervsstyrelsens distribution service,
downloads what it finds in the format you want, and keeps a record of
everything it found, ready for
[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md).

## Usage

``` r
fetch_reports(
  cvr,
  year = NULL,
  path = NULL,
  type = "xbrl",
  contact = NULL,
  sleep = 3,
  fallback = FALSE
)
```

## Arguments

- cvr:

  CVR numbers, any number of them; or hits from
  [`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md),
  [`read_hits()`](https://dataniel.github.io/cvrr/reference/read_hits.md),
  [`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md)
  or an earlier call.

- year:

  The years the accounting periods end in, such as `2024` or
  `2020:2024`. With hits it is optional, and keeps those years.

- path:

  Folder to download to. Created if it does not exist. With hits that
  were kept in a folder, that folder by default. With CVR numbers and
  `NULL`, nothing is downloaded, as with
  [`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md).

- type:

  Formats to download: `"xbrl"` (default), `"pdf"`, `"xhtml"`, several
  of them, or `"all"`.

- contact:

  Your email address, for the search. By default the option
  `cvrr.contact` or the environment variable `CVR_CONTACT`; see
  [`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md).
  Not used with hits.

- sleep:

  Seconds from the start of one download to the start of the next, at
  least 1.

- fallback:

  Are the formats in `type` an order of preference, one for each report?
  `FALSE` (default) downloads every one of them.

## Value

The hits, as from
[`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md):
one row per document found, *also* those in a format that was not
downloaded, with `path` and `downloaded`. They are saved as `hits.rds`
in the folder as well, and a later call with the same `path` adds to
that file.

## In one call, or in two

With CVR numbers it searches and downloads. To look before you download,
search with
[`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md)
and give the hits in place of the CVR numbers. The hits are kept in the
folder, so another format can be fetched later without a new search:

    fetch_reports(c("12345678", "87654321"), 2020:2024, "materiale")

    hits <- read_hits("materiale")            # another day
    fetch_reports(hits, type = "pdf")         # the same reports, as printed
    fetch_reports(hits, 2024, type = "all")   # one year, every format

## Formats

- `"xbrl"` is the filing as data, an XML file, and what
  [`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
  reads best.

- `"pdf"` is the report as printed.
  [`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
  reads it.

- `"xhtml"` is what listed companies file; there is no parser for it
  here.

- `"all"` is all three.

Not every report exists in every format, and the function says how many
lack the ones asked for. With `fallback = TRUE` the formats are an order
of preference, and each report comes in the first it is published in:
`type = c("xbrl", "pdf"), fallback = TRUE` is the XBRL, and the PDF only
for the reports that have none.

## What is decided for you

- The CVR numbers are cleaned with
  [`clean_cvr()`](https://dataniel.github.io/cvrr/reference/clean_cvr.md)
  and split into the batches of 1000 the service allows, and every hit
  is fetched, however many there are.

- Only annual reports are downloaded. A filing can also hold the minutes
  of the general meeting or an account of why a report was filed again;
  those are in the hits, but are not downloaded.

- A file is named by company and the end of the accounting period,
  `12345678_2024-12-31.xml`. A report filed again for the same period
  gets `_2`, in the order the reports were published.

- A file that is already there is not downloaded again. An interrupted
  run, or one where some downloads failed, is finished by running the
  same call once more.

- A download that fails for a passing reason is tried again, and what
  arrives is looked at: a page that says the document is not there is
  not kept as a report.

## See also

[`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md)
to look first, and
[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
for the next step.
[`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md),
[`cvr_search()`](https://dataniel.github.io/cvrr/reference/cvr_search.md),
[`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md)
and
[`cvr_download()`](https://dataniel.github.io/cvrr/reference/cvr_download.md)
are the steps one by one.

Other reports:
[`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md),
[`read_hits()`](https://dataniel.github.io/cvrr/reference/read_hits.md),
[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)

## Examples

``` r
if (FALSE) { # \dontrun{
fetch_reports(c("12345678", "87654321"), 2020:2024, "materiale",
              contact = "you@example.com")
d <- read_reports("materiale")

# Every report in the best format it has
fetch_reports("12345678", 2015:2024, "materiale",
              type = c("xbrl", "pdf"), fallback = TRUE)

# Search first, choose, and download
hits <- find_reports("12345678", 2020:2024, "materiale")
fetch_reports(hits[hits$period_end >= "2023-01-01", ], type = "pdf")
} # }
```
