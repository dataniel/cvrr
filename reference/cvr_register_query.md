# Build a query for companies in the CVR register

Constructs the query body used by
[`cvr_register_search()`](https://dataniel.github.io/cvrr/reference/cvr_register_search.md)
to fetch company records from the CVR register (`cvr-permanent`) in
Erhvervsstyrelsens distribution service. Where
[`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md)
finds the annual reports a company has published, this finds the company
itself: its names, addresses, legal form, industry, status and people
over time.

## Usage

``` r
cvr_register_query(
  cvr = NULL,
  postcode = NULL,
  history = TRUE,
  form = NULL,
  tables = .REGISTER_DEFAULT,
  size = 2000
)
```

## Arguments

- cvr:

  Optional vector of CVR numbers (8 digits each). Use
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

- tables:

  The tables the records are fetched for; see
  [`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md).
  Decides which fields the server sends. `"all"` fetches the whole
  record.

- size:

  Records per scroll request, at most 3000.

## Value

A nested list ready to be serialised as the JSON request body. The
filters given are combined with AND; with none, the query matches the
whole register.

## Details

The function is pure: it builds a nested list and makes no network call.

A company record in the register is large. Most of it is the people
attached to the company and their own names and addresses over time, and
a query that asks for the whole record moves tens of times more data
than the tables in
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md)
use. The query therefore names the fields it needs (Elasticsearch
`_source` filtering), chosen by `tables`, and the server sends nothing
else.

## See also

[`cvr_register_search()`](https://dataniel.github.io/cvrr/reference/cvr_register_search.md),
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md)

Other cvr_register:
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_search()`](https://dataniel.github.io/cvrr/reference/cvr_register_search.md),
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md)

## Examples

``` r
# Every company that has had a Greenlandic address, for the default tables
q <- cvr_register_query(postcode = 3900:3999)
str(q, max.level = 2)
#> List of 3
#>  $ query  :List of 1
#>   ..$ bool:List of 1
#>  $ size   : int 2000
#>  $ _source: 'AsIs' chr [1:28] "Vrvirksomhed.cvrNummer" "Vrvirksomhed.navne.navn" "Vrvirksomhed.navne.periode.gyldigFra" "Vrvirksomhed.navne.periode.gyldigTil" ...

# Named companies, with the people attached to them
cvr_register_query(c("12345678", "87654321"), tables = "roles")
#> $query
#> $query$bool
#> $query$bool$must
#> $query$bool$must[[1]]
#> $query$bool$must[[1]]$terms
#> $query$bool$must[[1]]$terms$Vrvirksomhed.cvrNummer
#> [1] 12345678 87654321
#> 
#> 
#> 
#> 
#> 
#> 
#> $size
#> [1] 2000
#> 
#> $`_source`
#> [1] "Vrvirksomhed.cvrNummer"                                        
#> [2] "Vrvirksomhed.deltagerRelation.deltager.enhedsNummer"           
#> [3] "Vrvirksomhed.deltagerRelation.deltager.enhedstype"             
#> [4] "Vrvirksomhed.deltagerRelation.deltager.navne"                  
#> [5] "Vrvirksomhed.deltagerRelation.organisationer.hovedtype"        
#> [6] "Vrvirksomhed.deltagerRelation.organisationer.organisationsNavn"
#> [7] "Vrvirksomhed.deltagerRelation.organisationer.medlemsData"      
#> 
```
