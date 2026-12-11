# Fetch annual reports

From a list of CVR numbers and years to the annual reports in a folder,
in one call. It searches Erhvervsstyrelsens distribution service,
downloads what it finds, and keeps a record of everything it found,
ready for
[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md).

## Usage

``` r
fetch_reports(
  cvr,
  year = NULL,
  path = NULL,
  type = "xml",
  contact = NULL,
  sleep = 3
)
```

## Arguments

- cvr:

  CVR numbers, any number of them; or hits from an earlier call, or from
  [`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md),
  to download.

- year:

  The years the accounting periods end in, such as `2024` or
  `2020:2024`. Not used with hits.

- path:

  Folder to download to. Created if it does not exist. `NULL` (default)
  searches only.

- type:

  Formats to download: `"xml"` (default), `"pdf"`, `"xhtml"`, or several
  of them.

- contact:

  Your email address. Erhvervsstyrelsen asks that requests identify
  their sender; see
  [`cvr_search()`](https://dataniel.github.io/cvrr/reference/cvr_search.md).
  Not used with hits.

- sleep:

  Seconds between downloads, at least 1.

## Value

A tibble with one row per document found, as from
[`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md),
with `file`, the name the document has or would have. With `path` also
`path`, where that is, and `downloaded`, whether it is there.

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

## The hits

The function returns the hits, one row per document found, *also* those
in a format that was not downloaded. They are saved as `hits.rds` in
`path` as well, and a later call with the same `path` adds to that file.

Without `path` nothing is downloaded and nothing is saved. Look at the
hits, filter them, save them, and give them back in place of the CVR
numbers to download them without searching again.

## Formats

`"xml"` is XBRL, the only format
[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
can read. `"pdf"` is the report as printed. `"xhtml"` is what listed
companies file; there is no parser for it here. Not every report exists
in every format, and the function says how many lack the ones asked for.

## See also

[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
for the next step.
[`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md),
[`cvr_search()`](https://dataniel.github.io/cvrr/reference/cvr_search.md),
[`cvr_hits()`](https://dataniel.github.io/cvrr/reference/cvr_hits.md)
and
[`cvr_download()`](https://dataniel.github.io/cvrr/reference/cvr_download.md)
are the steps one by one.

Other reports:
[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)

## Examples

``` r
if (FALSE) { # \dontrun{
fetch_reports(c("12345678", "87654321"), 2020:2024, "materiale",
              contact = "you@example.com")
d <- read_reports("materiale")

# Both the figures and the printed report
fetch_reports("12345678", 2024, "materiale", type = c("xml", "pdf"),
              contact = "you@example.com")

# Search first, download later
hits <- fetch_reports("12345678", 2020:2024, contact = "you@example.com")
hits <- hits[hits$slutdato >= "2023-01-01", ]
fetch_reports(hits, path = "materiale", type = "pdf")
} # }
```
