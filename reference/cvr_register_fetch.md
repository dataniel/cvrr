# Fetch company records from the CVR register

Fetches every company in the CVR register (`cvr-permanent`, in
Erhvervsstyrelsens distribution service) that matches the filters given:
its names, addresses, legal form, industry, status, employment and, if
asked for, its people, every one of them with the dates it held. Where
[`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md)
finds the annual reports a company has published, this finds the company
itself.
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md)
turns the records into tables.

## Usage

``` r
cvr_register_fetch(
  cvr = NULL,
  postcode = NULL,
  history = TRUE,
  form = NULL,
  year = NULL,
  people = FALSE,
  username = Sys.getenv("CVR_USERNAME"),
  password = Sys.getenv("CVR_PASSWORD"),
  contact = "cvrr",
  sleep = 1,
  retries = 3,
  timeout = 300,
  size = 2000,
  url = "http://distribution.virk.dk/cvr-permanent/virksomhed/_search"
)
```

## Arguments

- cvr:

  Optional vector of CVR numbers (8 digits each), any number of them.
  Use
  [`clean_cvr()`](https://dataniel.github.io/cvrr/reference/clean_cvr.md)
  first for numbers with a `DK` prefix, spaces or dashes.

- postcode:

  Optional vector of postcodes, e.g. `3900:3999` for Greenland.

- history:

  How `postcode` is matched. `TRUE` (default) matches a company that has
  had an address at one of the postcodes at any time, which is what a
  panel over several years needs; a company that moved away is still
  found. `FALSE` matches only the latest address.

- form:

  Optional vector of legal-form codes (`virksomhedsformkode`), e.g.
  `c(60, 80)` for A/S and ApS. Matched against the company's latest
  legal form.

- year:

  Optional vector of years. Matches a company that was registered on at
  least one day of one of them, by its life spans. A year is 1 January
  to 31 December, the same window
  [`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md)
  uses for the accounting periods ending in it, so register year 2025
  and the annual reports of 2025 cover the same companies.

- people:

  `FALSE` (default) fetches the fields of the company itself; `TRUE`
  fetches whole records, the people attached to the company included.
  See the section above.

- username, password:

  Credentials for the register.

- contact:

  Sent as the `User-Agent` header.

- sleep:

  Seconds to wait between scroll requests.

- retries, timeout:

  As in
  [`cvr_search()`](https://dataniel.github.io/cvrr/reference/cvr_search.md).

- size:

  Records per scroll request, at most 3000.

- url:

  The register's search endpoint.

## Value

A list with one company record (`Vrvirksomhed`) per company, named by
CVR number, of class `cvr_records`. It remembers the day it was fetched,
the filters and whether the people were fetched, and
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md)
reads them from it. Save it with
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) to build the tables
again without a new pull. The filters given are combined with AND; with
none, the whole register is fetched.

## Details

The register, unlike the published reports, requires a username and
password, which Erhvervsstyrelsen issues on request. Keep them out of
scripts: put `CVR_USERNAME` and `CVR_PASSWORD` in `.Renviron`
(`usethis::edit_r_environ()`), and the defaults pick them up.

## Ask only for what is used

A company record is large, and most of it is the people attached to the
company – every board member, director and owner, each with their own
names and addresses over time. By default the server is asked for the
fields the tables of
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md)
read and nothing else (Elasticsearch `_source` filtering), about an
eighth of the whole record. `people = TRUE` fetches the whole record
instead: the `roles` and `owners` tables need it, and a saved pull of
whole records can be read again for any table later.

Every matching record is fetched, in batches through the Elasticsearch
scroll API, whatever their number. Each batch is reduced to the company
records as it arrives, so the response envelopes are never held in
memory together.

## See also

[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md)
for the tables.

Other cvr_register:
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md),
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_demography()`](https://dataniel.github.io/cvrr/reference/cvr_register_demography.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md),
[`cvr_register_screen()`](https://dataniel.github.io/cvrr/reference/cvr_register_screen.md),
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Every company that has had a Greenlandic address
records <- cvr_register_fetch(postcode = 3900:3999)
register <- cvr_register(records)

# Named companies, with the people attached to them
cvr_register_fetch(c("12345678", "87654321"), people = TRUE)

# Every Greenlandic company registered at some point in 2025
cvr_register_fetch(postcode = 3900:3999, year = 2025)
} # }
```
