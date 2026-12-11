# The fixed asset note, movement by movement

A filing's fixed asset schedule as it is printed: cost at the start of
the year, the year's additions, disposals and transfers, cost at the
end, then the same for accumulated depreciation and revaluation, and the
carrying amount that falls out of them. One row per movement, per asset
class, per filing.

## Usage

``` r
xbrl_movements(
  x,
  category = c("tangible", "intangible"),
  basis = c("parent", "consolidated"),
  fill = TRUE
)
```

## Arguments

- x:

  A tibble from
  [`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md).

- category:

  Which note: `"tangible"`, `"intangible"`, or both, which is the
  default. Financial assets are deliberately not here – buying shares in
  a subsidiary is not capital formation, and a note that swept them in
  would not be the fixed asset note.

- basis:

  `"parent"` (default) or `"consolidated"`. A group and its parent both
  report a fixed asset note, and the two sit next to each other
  undimensioned by class – without choosing, the same block comes back
  twice with different figures. An untagged figure is the parent's,
  because the taxonomy says so; see
  [`add_taxonomy()`](https://dataniel.github.io/cvrr/reference/add_taxonomy.md).

- fill:

  Derive a block the filer left out from the other two. `FALSE` returns
  only what was reported.

## Value

A tibble in note order: the key – `cvr`, `name`, `period_start`,
`period_end` – then what the row is (`category`, `class`, `layer`,
`item`, `label`, `elementid`), what it says (`value` with the sign
applied, `tagged` as the filer wrote it, `currency`, `source`), and how
far to trust it (`sign`, `sign_source`, `reconciled`, `covers_balance`,
`covers_fixed_assets`, `continuous`), with `file` last. A movement the
filing does not report has no row.

## Why long and not wide

The note is a roll-forward, and its point is that the arithmetic closes:
opening plus additions less disposals equals closing, on each of three
layers, and the three layers together give the carrying amount. A row
per movement lets that be followed, checked, and filtered on. The note's
own printed layout is one `pivot_wider()` away.

## What the columns mean

`layer` is which of the note's blocks the row belongs to – `"cost"`,
`"depreciation"` (accumulated depreciation, amortisation and
impairment), `"revaluation"`, or `"carrying"` for the net figure the
balance sheet carries. `item` is the row within the block: `"opening"`
and `"closing"` for the balances, and `"additions"`, `"disposals"`,
`"transfers"`, `"charge"`, `"reversals"` or `"revaluations"` for the
movements between them. `label` is the two of them in Danish, as a
printed note writes the line: "Kostpris primo", "Tilgang", "Årets af- og
nedskrivninger".

The label is the package's own and not the taxonomy's, because the
taxonomy's cannot name these rows. Opening and closing are the same
element at two dates – `PropertyPlantAndEquipmentGross` is cost, and
which balance it is depends on the instant it is tagged against – so the
element's label names both and distinguishes neither. The filing's own
declared period is what decides: `period_end` is the closing instant and
the preceding period's end is the opening one. A row derived from the
other two layers has no element at all, and is labelled just the same.

## The signs are solved, and applied

A Danish filer tags a disposal as a positive number about as often as a
negative one, so the figures as tagged do not roll forward. What decides
the sign is the arithmetic: a layer closes for one assignment of plus
and minus and not for the others, and there are few enough movements in
a block to enumerate them.

`value` is the figure with that sign applied – a disposal is negative in
it whatever the filer wrote – so a block sums: opening plus its
movements is closing, and `sum(value)` over a company's additions is
what it invested. `tagged` keeps the filer's own number beside it, `NA`
on a derived row because no one tagged it.

`sign_source` says how the sign was arrived at, and the three answers
are not equally strong:

- `"balance"` – an opening or closing balance. A stated amount is not a
  movement and needs no sign; it is `+1` and always was.

- `"solved"` – the block's arithmetic closes for exactly this
  assignment.

- `"convention"` – nothing could be solved, so the direction is taken
  from what the row is: a disposal or a reversal reduces its layer,
  everything else keeps the sign it was given. Checked against the rows
  where the arithmetic *did* settle it, the rule agrees 5,121 times out
  of 5,148.

Over the corpus that is 23,135 rows signed as balances, 5,148 solved and
498 by convention – and no row left without a figure to add up.

A caller who will only accept solved arithmetic filters on
`sign_source`; one who wants the note as the filer wrote it reads
`tagged`.

The check was tested by planting errors in blocks that rolled forward,
one movement at a time, in 500 filings. A figure off by 9,000, or
written in kroner where the note is in thousands, stopped the block
rolling forward in 129 of 129 blocks each time. The same movement with
its sign flipped was absorbed in 130 of 130. That is what solving the
signs is for, because filers write a disposal either way.

## A block that does not close as tagged

Two things are tried before a block is said not to roll forward, and
each is kept only if the block then does.

- One balance is below zero and the other above, as when accumulated
  depreciation is 3,689,000 at the start of the year and -3,991,000 at
  the end. The negative one is turned: `tagged` is as filed, `sign` is
  -1.

- A movement is tagged with an element few use: an impairment beside the
  depreciation, what came with a merger, a change of accounting policy
  or of exchange rates. It is added to the row of its kind, or has a row
  of its own, with `item` `"adjustments"` for the last two. Where the
  block closes without them they are left out, because they are then a
  detail of a figure already there.

Of the 59 filings in the corpus with a block that did not close, 54 did
after this.

## Classes the note leaves out

A note may stop at buildings and fixtures where the balance sheet also
has ships. Read alone it then shows too little depreciation and too few
purchases. The rest of the report is enough for a short schedule of such
a class, and with `fill = TRUE` it is put in:

- its opening and closing carrying amount, with `source`
  `"balance sheet"`;

- its `charge`, the depreciation in the income statement less what the
  note gives to the other classes, with `source`
  `"derived: income statement"`;

- its `net additions`, the change in the carrying amount plus that
  charge: purchases less sales, and transfers to and from other classes.
  Gross purchases cannot be told from sales this way, so there is no row
  called `additions`.

It is done only where the classes then add up to the balance sheet
total. The last two are given only where one class alone is missing, and
not for investment property, which often changes because it is revalued.

How good is it? One class was taken out of each of 1,113 notes that had
them all, and worked out again. The charge came back in 668 of them,
within 10 kroner of the note's own in 585. Where the note and the income
statement agree on the depreciation to begin with it was 552 of 560, and
where they do not, 9 of 83. Whether they do cannot be seen when a class
is missing, so filter on `source` for figures the filer stated. In four
reports where the printed note was looked up, the ships were in it, only
not tagged, and both figures agreed to the krone.

The carrying amounts of the classes are also corrected where they do not
add up to the balance sheet total and then do: from cost less
depreciation, as where the filer tagged the sum of two years, or from
thousands to kroner.

## What is derived, and what is checked

`source` is `"reported"`, `"derived: layers"`, `"derived: first year"`
for the opening balance of a company that did not yet exist, or one of
the two above. The three blocks are a partition of one asset – carrying
= cost - depreciation + revaluation at any instant – so a block the
filer left out is determined by the other two. Over the whole corpus the
identity closes to within a krone for 2,290 of the 2,358 blocks stating
all three; read with depreciation added rather than subtracted it closes
for 176. `fill = FALSE` returns only what was reported.

Four columns say whether to trust the result, and they answer different
questions. A note can pass any one of them and fail another.

- `reconciled` – does this block's roll-forward close *within* the year?
  Per filing, per class, per layer. `NA` where the filing gives no
  movements to check.

- `covers_balance` – do the note's classes add up to the balance sheet
  line they belong to? A note covering land and buildings and stopping
  there is not wrong, but a figure taken from it is not the company's
  fixed assets. Over 4,304 filings, 1,379 class-broken notes cover their
  line and 98 do not. `NA` where the note has no class breakdown,
  because then the note's figure and the balance sheet's are the same
  fact and comparing them would be a tautology reported as a check.

- `covers_fixed_assets` – do the two notes *together* account for the
  fixed assets the balance sheet carries? Per filing. A note can pass
  `covers_balance` and fail this: a filing that breaks down its tangible
  assets in full and says nothing about its intangibles is complete on
  the line it covers and silent on the rest. 1,200 filings pass and 107
  fail; the remainder have no class-broken note to judge.

- `continuous` – is the block's opening balance last year's closing
  balance? A schedule can close perfectly in every year and still break
  between them, when a company restates its cost or a filer starts the
  note over. The comparison is made on the opening row and the verdict
  is carried across the block, like the other three. Of 10,965 opening
  balances in the corpus, 7,387 had a preceding filing to compare with:
  6,875 matched and 512 did not. `NA` where the company has no preceding
  filing **in `x`** – read one year and every row is `NA`, which is the
  commonest reason for seeing no `TRUE` at all.

## The asset class

A note is tagged per class – land and buildings, plant and machinery,
fixtures and fittings – with the total column often left untagged,
because the balance sheet already carries it. `class` is the class where
the filing tagged one and `NA` for the undimensioned figure. Summing
across classes *and* the `NA` row counts everything twice.

## How much of this a filing actually has

3,521 of 4,304 filings state a note at all, and most of them state very
little of it. Counted by how many filings use each tangible-asset
element: the carrying amount 3,471, cost 1,297, accumulated depreciation
1,181, the year's charge 1,120, additions 790, disposals 406, transfers
99. Intangible assets are a fraction of that again. The carrying amount
and the charge are near-universal and the full schedule is a minority,
so the rows simply do not appear where the filing is silent.

## See also

[`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md),
which returns this beside the statements,
[`check_movement()`](https://dataniel.github.io/cvrr/reference/check_movement.md)
for the same reconciliation run over the raw facts, and
[`find_signs()`](https://dataniel.github.io/cvrr/reference/find_signs.md)
for the sign search on its own.

Other taxonomy:
[`add_taxonomy()`](https://dataniel.github.io/cvrr/reference/add_taxonomy.md),
[`check_breakdown()`](https://dataniel.github.io/cvrr/reference/check_breakdown.md),
[`check_cascade()`](https://dataniel.github.io/cvrr/reference/check_cascade.md),
[`check_cashflow()`](https://dataniel.github.io/cvrr/reference/check_cashflow.md),
[`check_continuity()`](https://dataniel.github.io/cvrr/reference/check_continuity.md),
[`check_inclusion()`](https://dataniel.github.io/cvrr/reference/check_inclusion.md),
[`check_movement()`](https://dataniel.github.io/cvrr/reference/check_movement.md),
[`check_statement()`](https://dataniel.github.io/cvrr/reference/check_statement.md),
[`read_taxonomy()`](https://dataniel.github.io/cvrr/reference/read_taxonomy.md),
[`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md),
[`xbrl_company()`](https://dataniel.github.io/cvrr/reference/xbrl_company.md),
[`xbrl_fill()`](https://dataniel.github.io/cvrr/reference/xbrl_fill.md),
[`xbrl_lines()`](https://dataniel.github.io/cvrr/reference/xbrl_lines.md),
[`xbrl_note_tables()`](https://dataniel.github.io/cvrr/reference/xbrl_note_tables.md),
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md),
[`xbrl_period()`](https://dataniel.github.io/cvrr/reference/xbrl_period.md),
[`xbrl_ratios()`](https://dataniel.github.io/cvrr/reference/xbrl_ratios.md),
[`xbrl_report()`](https://dataniel.github.io/cvrr/reference/xbrl_report.md),
[`xbrl_report_data()`](https://dataniel.github.io/cvrr/reference/xbrl_report_data.md),
[`xbrl_resolve()`](https://dataniel.github.io/cvrr/reference/xbrl_resolve.md),
[`xbrl_robustness()`](https://dataniel.github.io/cvrr/reference/xbrl_robustness.md),
[`xbrl_screen()`](https://dataniel.github.io/cvrr/reference/xbrl_screen.md),
[`xbrl_standardise()`](https://dataniel.github.io/cvrr/reference/xbrl_standardise.md),
[`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md)

## Examples

``` r
if (FALSE) { # \dontrun{
x <- read_xbrl("materiale/xbrl")
m <- xbrl_movements(x)

# the note as it is printed
tidyr::pivot_wider(m, names_from = c(layer, item), values_from = value)

# what the companies invested in tangible assets, by year
a <- m[m$category == "tangible" & m$item == "additions", ]
tapply(a$value, format(a$period_end, "%Y"), sum)

# the same, on the schedules that close and nothing assumed
b <- a[a$reconciled %in% TRUE & a$sign_source == "solved", ]
} # }
```
