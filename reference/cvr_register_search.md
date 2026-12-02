# Fetch company records from the CVR register

Sends a query from
[`cvr_register_query()`](https://dataniel.github.io/cvrr/reference/cvr_register_query.md)
to the CVR register in Erhvervsstyrelsens distribution service and
returns every matching company record. The register, unlike the
published reports, requires a username and password, which
Erhvervsstyrelsen issues on request.

## Usage

``` r
cvr_register_search(
  query,
  username = Sys.getenv("CVR_USERNAME"),
  password = Sys.getenv("CVR_PASSWORD"),
  contact = "cvrr",
  sleep = 1,
  retries = 3,
  timeout = 300,
  url = "http://distribution.virk.dk/cvr-permanent/virksomhed/_search"
)
```

## Arguments

- query:

  A query list, typically from
  [`cvr_register_query()`](https://dataniel.github.io/cvrr/reference/cvr_register_query.md).

- username, password:

  Credentials for the register.

- contact:

  Sent as the `User-Agent` header.

- sleep:

  Seconds to wait between scroll requests.

- retries, timeout:

  As in
  [`cvr_search()`](https://dataniel.github.io/cvrr/reference/cvr_search.md).

- url:

  The register's search endpoint.

## Value

A list with one element per company, named by CVR number. Each element
is the company record (`Vrvirksomhed`) as the register holds it, cut to
the fields the query asked for. Saved with
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) it can be read again
and passed to
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md)
without a new pull.

## Details

Every matching record is fetched, in batches through the Elasticsearch
scroll API, whatever their number. Each batch is reduced to the company
records as it arrives, so the response envelopes are never held in
memory together.

Credentials are best kept out of scripts: put `CVR_USERNAME` and
`CVR_PASSWORD` in `.Renviron` (`usethis::edit_r_environ()`), and the
defaults pick them up.

## See also

[`cvr_register_query()`](https://dataniel.github.io/cvrr/reference/cvr_register_query.md),
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md)

Other cvr_register:
[`cvr_missing_filings()`](https://dataniel.github.io/cvrr/reference/cvr_missing_filings.md),
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_query()`](https://dataniel.github.io/cvrr/reference/cvr_register_query.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md),
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md),
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)

## Examples

``` r
if (FALSE) { # \dontrun{
greenland <- cvr_register_query(postcode = 3900:3999) |>
  cvr_register_search()

register <- cvr_register_tables(greenland)
} # }
```
