# The register as it stood on a date

Every company in the register as it stood on one day: the name, address,
legal form, industry and status in force, whether the company was
registered, and its employment that year.

## Usage

``` r
cvr_register_at(register, date)
```

## Arguments

- register:

  A register from
  [`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md).
  Only the tables in it are read, so `register["industries"]` adds only
  the industry.

- date:

  A single date.

## Value

A tibble with one row per company: `cvr`, `date`, `registered` (one of
its life spans covers the date), and the columns of the tables. Where no
spell covers the date, a column is `NA`. Beside the industry code come
`industry_section` and `industry_group`, and beside the employment
`size_class`: the groupings of the standard tables, described in
[`cvr_register_demography()`](https://dataniel.github.io/cvrr/reference/cvr_register_demography.md).

## Details

A spell is in force on a date when it began on or before it and has not
ended before it. Where the register holds two spells of the same kind
that both cover the date, the one that began last wins. Employment is
matched by calendar year: the year of the date.

Roles and owners are not read: a company has many people at once, and
they are in
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md)
and
[`cvr_register_owners()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md).

## See also

[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md)
for a date of its own on each row of your data, and
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)
for whole years.

Other cvr_register:
[`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md),
[`cvr_register_demography()`](https://dataniel.github.io/cvrr/reference/cvr_register_demography.md),
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md),
[`cvr_register_screen()`](https://dataniel.github.io/cvrr/reference/cvr_register_screen.md),
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)

## Examples

``` r
if (FALSE) { # \dontrun{
register <- cvr_register(cvr_register_fetch(postcode = 3900:3999))

# Every company as it stood at the end of 2023
cvr_register_at(register, "2023-12-31")
} # }
```
