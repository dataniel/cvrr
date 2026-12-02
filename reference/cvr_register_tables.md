# Tables from CVR register records

Turns company records from
[`cvr_register_search()`](https://dataniel.github.io/cvrr/reference/cvr_register_search.md)
into tables, one row per spell: a name, an address or a legal form, from
the date it took effect to the date it ended. Each table opens with
`cvr`, and `valid_from` and `valid_to` close it. `valid_to` is `NA`
while the spell is still running.

## Usage

``` r
cvr_register_tables(x, tables = .REGISTER_DEFAULT)
```

## Arguments

- x:

  A list of company records from
  [`cvr_register_search()`](https://dataniel.github.io/cvrr/reference/cvr_register_search.md).

- tables:

  Which tables to build. Defaults to every table but `roles` and
  `owners`.

## Value

A named list of tibbles.

## Details

- `names`: `name`.

- `lifespans`: the periods the company existed. The register can hold
  overlapping or back-to-back periods for one company; they are merged,
  so two spells are separated by at least one day without the company.
  `spell` numbers them.

- `addresses`: `country`, `postcode`, `city` and `municipality`.

- `forms`: legal form, `form_code` and `form`.

- `industries`: main industry, `industry_code` (DB07) and `industry`.

- `statuses`: `status`, e.g. `NORMAL` or `OPHOERT`.

- `employment`: annual employment, one row per `year`, with `employees`
  and `fte` (full-time equivalents) and the interval codes the register
  gives where the exact numbers are confidential.

- `roles`: the people and companies attached to the company – board,
  management, founders, auditors, owners – one row per role and spell,
  with the participant's `unit_number` (enhedsnummer, the register's own
  key for a person), `participant_type`, latest `participant_name`, the
  `body` it sits in and its `role`. Not fetched by default: it is by far
  the largest part of a record.

- `owners`: who owns the company, and how much, one row per owner and
  spell in which neither share changed. `owner_register` is the name of
  the register the owner is in, as the register writes it:
  `EJERREGISTER` for the legal owners. `share` is the ownership share
  and `voting_share` the share of the votes, as fractions between 0 and

  1.  An owner that is itself a company has its CVR number in
      `owner_cvr`, which is how a chain of ownership is followed. Not
      fetched by default, for the same reason as `roles`.

Shares are reported to the register in bands, not exactly, and the
register holds the lower bound of the band: `0.3333` is a share of at
least a third and less than a half. The bands are 5, 10, 15, 20, 25,
33.33, 50, 66.67, 90 and 100 percent. A sum of shares across owners is
therefore a lower bound too. An owner below 5 percent need not be
registered, and only some companies register them.

Beneficial owners (*reelle ejere*) have not been public since 1
September 2025 (lov nr. 988 af 30. juni 2025); the register gives them
only to authorities and to users with a contract for that access. With
an ordinary access, expect the legal owners and no beneficial ones, and
expect older pulls to differ from newer ones in this.

The records can be ones saved from an earlier pull, including records
fetched in full without `_source` filtering.

## See also

[`cvr_register_query()`](https://dataniel.github.io/cvrr/reference/cvr_register_query.md),
[`cvr_register_search()`](https://dataniel.github.io/cvrr/reference/cvr_register_search.md)

Other cvr_register:
[`cvr_missing_filings()`](https://dataniel.github.io/cvrr/reference/cvr_missing_filings.md),
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_query()`](https://dataniel.github.io/cvrr/reference/cvr_register_query.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md),
[`cvr_register_search()`](https://dataniel.github.io/cvrr/reference/cvr_register_search.md),
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md)

## Examples

``` r
if (FALSE) { # \dontrun{
register <- cvr_register_query(postcode = 3900:3999) |>
  cvr_register_search() |>
  cvr_register_tables()

register$industries
} # }
```
