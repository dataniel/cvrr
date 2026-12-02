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
  year = NULL,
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

- year:

  Optional vector of years. Matches a company that was registered on at
  least one day of one of them, by its life spans. A year is 1 January
  to 31 December, the same window
  [`cvr_query()`](https://dataniel.github.io/cvrr/reference/cvr_query.md)
  uses for the accounting periods ending in it, so register year 2025
  and the annual reports of 2025 cover the same companies.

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
[`cvr_missing_filings()`](https://dataniel.github.io/cvrr/reference/cvr_missing_filings.md),
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md),
[`cvr_register_search()`](https://dataniel.github.io/cvrr/reference/cvr_register_search.md),
[`cvr_register_tables()`](https://dataniel.github.io/cvrr/reference/cvr_register_tables.md),
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)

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

# Every Greenlandic company registered at some point in 2025
cvr_register_query(postcode = 3900:3999, year = 2025)
#> $query
#> $query$bool
#> $query$bool$must
#> $query$bool$must[[1]]
#> $query$bool$must[[1]]$nested
#> $query$bool$must[[1]]$nested$path
#> [1] "Vrvirksomhed.beliggenhedsadresse"
#> 
#> $query$bool$must[[1]]$nested$query
#> $query$bool$must[[1]]$nested$query$terms
#> $query$bool$must[[1]]$nested$query$terms$Vrvirksomhed.beliggenhedsadresse.postnummer
#>   [1] 3900 3901 3902 3903 3904 3905 3906 3907 3908 3909 3910 3911 3912 3913 3914
#>  [16] 3915 3916 3917 3918 3919 3920 3921 3922 3923 3924 3925 3926 3927 3928 3929
#>  [31] 3930 3931 3932 3933 3934 3935 3936 3937 3938 3939 3940 3941 3942 3943 3944
#>  [46] 3945 3946 3947 3948 3949 3950 3951 3952 3953 3954 3955 3956 3957 3958 3959
#>  [61] 3960 3961 3962 3963 3964 3965 3966 3967 3968 3969 3970 3971 3972 3973 3974
#>  [76] 3975 3976 3977 3978 3979 3980 3981 3982 3983 3984 3985 3986 3987 3988 3989
#>  [91] 3990 3991 3992 3993 3994 3995 3996 3997 3998 3999
#> 
#> 
#> 
#> 
#> 
#> $query$bool$must[[2]]
#> $query$bool$must[[2]]$nested
#> $query$bool$must[[2]]$nested$path
#> [1] "Vrvirksomhed.livsforloeb"
#> 
#> $query$bool$must[[2]]$nested$query
#> $query$bool$must[[2]]$nested$query$bool
#> $query$bool$must[[2]]$nested$query$bool$must
#> $query$bool$must[[2]]$nested$query$bool$must[[1]]
#> $query$bool$must[[2]]$nested$query$bool$must[[1]]$range
#> $query$bool$must[[2]]$nested$query$bool$must[[1]]$range$Vrvirksomhed.livsforloeb.periode.gyldigFra
#> $query$bool$must[[2]]$nested$query$bool$must[[1]]$range$Vrvirksomhed.livsforloeb.periode.gyldigFra$lte
#> [1] "2025-12-31"
#> 
#> 
#> 
#> 
#> 
#> $query$bool$must[[2]]$nested$query$bool$should
#> $query$bool$must[[2]]$nested$query$bool$should[[1]]
#> $query$bool$must[[2]]$nested$query$bool$should[[1]]$range
#> $query$bool$must[[2]]$nested$query$bool$should[[1]]$range$Vrvirksomhed.livsforloeb.periode.gyldigTil
#> $query$bool$must[[2]]$nested$query$bool$should[[1]]$range$Vrvirksomhed.livsforloeb.periode.gyldigTil$gte
#> [1] "2025-01-01"
#> 
#> 
#> 
#> 
#> $query$bool$must[[2]]$nested$query$bool$should[[2]]
#> $query$bool$must[[2]]$nested$query$bool$should[[2]]$bool
#> $query$bool$must[[2]]$nested$query$bool$should[[2]]$bool$must_not
#> $query$bool$must[[2]]$nested$query$bool$should[[2]]$bool$must_not[[1]]
#> $query$bool$must[[2]]$nested$query$bool$should[[2]]$bool$must_not[[1]]$exists
#> $query$bool$must[[2]]$nested$query$bool$should[[2]]$bool$must_not[[1]]$exists$field
#> [1] "Vrvirksomhed.livsforloeb.periode.gyldigTil"
#> 
#> 
#> 
#> 
#> 
#> 
#> 
#> $query$bool$must[[2]]$nested$query$bool$minimum_should_match
#> [1] 1
#> 
#> 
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
#>  [1] "Vrvirksomhed.cvrNummer"                                    
#>  [2] "Vrvirksomhed.navne.navn"                                   
#>  [3] "Vrvirksomhed.navne.periode.gyldigFra"                      
#>  [4] "Vrvirksomhed.navne.periode.gyldigTil"                      
#>  [5] "Vrvirksomhed.livsforloeb.periode.gyldigFra"                
#>  [6] "Vrvirksomhed.livsforloeb.periode.gyldigTil"                
#>  [7] "Vrvirksomhed.beliggenhedsadresse.landekode"                
#>  [8] "Vrvirksomhed.beliggenhedsadresse.postnummer"               
#>  [9] "Vrvirksomhed.beliggenhedsadresse.postdistrikt"             
#> [10] "Vrvirksomhed.beliggenhedsadresse.kommune.kommuneKode"      
#> [11] "Vrvirksomhed.beliggenhedsadresse.periode.gyldigFra"        
#> [12] "Vrvirksomhed.beliggenhedsadresse.periode.gyldigTil"        
#> [13] "Vrvirksomhed.virksomhedsform.virksomhedsformkode"          
#> [14] "Vrvirksomhed.virksomhedsform.langBeskrivelse"              
#> [15] "Vrvirksomhed.virksomhedsform.periode.gyldigFra"            
#> [16] "Vrvirksomhed.virksomhedsform.periode.gyldigTil"            
#> [17] "Vrvirksomhed.hovedbranche.branchekode"                     
#> [18] "Vrvirksomhed.hovedbranche.branchetekst"                    
#> [19] "Vrvirksomhed.hovedbranche.periode.gyldigFra"               
#> [20] "Vrvirksomhed.hovedbranche.periode.gyldigTil"               
#> [21] "Vrvirksomhed.virksomhedsstatus.status"                     
#> [22] "Vrvirksomhed.virksomhedsstatus.periode.gyldigFra"          
#> [23] "Vrvirksomhed.virksomhedsstatus.periode.gyldigTil"          
#> [24] "Vrvirksomhed.aarsbeskaeftigelse.aar"                       
#> [25] "Vrvirksomhed.aarsbeskaeftigelse.antalAnsatte"              
#> [26] "Vrvirksomhed.aarsbeskaeftigelse.antalAarsvaerk"            
#> [27] "Vrvirksomhed.aarsbeskaeftigelse.intervalKodeAntalAnsatte"  
#> [28] "Vrvirksomhed.aarsbeskaeftigelse.intervalKodeAntalAarsvaerk"
#> 
```
