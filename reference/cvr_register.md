# The CVR register as tables

Builds the register from company records: one table per kind of
information, one row per spell – a name, an address or a legal form,
from the date it took effect to the date it ended. The records can come
straight from
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md),
or from a pull saved earlier, as an `.rds` file or already read.

## Usage

``` r
cvr_register(x, fetched = NULL)
```

## Arguments

- x:

  Company records from
  [`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md),
  the path of an `.rds` file holding saved records, or a list of tables
  saved earlier.

- fetched:

  The day the records were fetched, if not the one they carry; see the
  section above.

## Value

A named list of tibbles of class `cvr_register`. It prints as a summary,
and every table is at hand as `register$names` and so on.
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
[`cvr_register_years()`](https://dataniel.github.io/cvrr/reference/cvr_register_years.md),
[`cvr_register_join()`](https://dataniel.github.io/cvrr/reference/cvr_register_join.md),
[`cvr_register_filings()`](https://dataniel.github.io/cvrr/reference/cvr_register_filings.md),
[`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md)
and
[`cvr_register_owners()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md)
read it.

## Details

Every table opens with `cvr`, and `valid_from` and `valid_to` close it.
`valid_to` is `NA` while the spell is still running.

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
  `body` it sits in and its `role`. Only when the people were fetched;
  see
  [`cvr_register_roles()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md).

- `owners`: who owns the company, and how much, one row per owner and
  spell in which neither share changed. `owner_register` is the name of
  the register the owner is in, as the register writes it:
  `EJERREGISTER` for the legal owners. `share` is the ownership share
  and `voting_share` the share of the votes, as fractions between 0 and

  1.  An owner that is itself a company has its CVR number in
      `owner_cvr`, which is how a chain of ownership is followed. Only
      when the people were fetched; see
      [`cvr_register_owners()`](https://dataniel.github.io/cvrr/reference/cvr_register_roles.md).

## Shares and beneficial owners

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

## Saved pulls

Any list of company records the register has sent can be read: the
records from
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md),
records saved by an earlier version of the package, records fetched
whole without `_source` filtering, and hits still in their Elasticsearch
envelope. `roles` and `owners` are built when the records hold the
people: when they were fetched with `people = TRUE`, or, for records
saved without that note, when any record has its `deltagerRelation`.

A list of tables saved by an earlier version of the package is taken as
it is.

The day the records were fetched is kept with the register. Records from
[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md)
carry it; for a file without it, the day the file was last modified is
used. Give `fetched` where neither is right.

## See also

[`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md)
for the records.

Other cvr_register:
[`cvr_register_at()`](https://dataniel.github.io/cvrr/reference/cvr_register_at.md),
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
register <- cvr_register_fetch(postcode = 3900:3999) |>
  cvr_register()
register
register$industries

# A pull saved earlier
register <- cvr_register("data/all_vks_02.rds")
} # }
```
