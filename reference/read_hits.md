# See the hits of an earlier search again

[`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md)
and
[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md)
keep what they found in the folder they were given. This reads it, all
the searches in that folder together, and looks at which documents are
there now.

## Usage

``` r
read_hits(path)
```

## Arguments

- path:

  The folder, or the `hits.rds` in it.

## Value

The hits, as from
[`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md).

## See also

[`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md),
[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md).

Other reports:
[`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md),
[`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md),
[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)

## Examples

``` r
if (FALSE) { # \dontrun{
hits <- read_hits("materiale")
hits
fetch_reports(hits, type = "pdf")
} # }
```
