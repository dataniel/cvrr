#' The fixed asset note, movement by movement
#'
#' A filing's fixed asset schedule as it is printed: cost at the start of the
#' year, the year's additions, disposals and transfers, cost at the end, then
#' the same for accumulated depreciation and revaluation, and the carrying
#' amount that falls out of them. One row per movement, per asset class, per
#' filing.
#'
#' @section Why long and not wide:
#' The note is a roll-forward, and its point is that the arithmetic closes:
#' opening plus additions less disposals equals closing, on each of three
#' layers, and the three layers together give the carrying amount. A row per
#' movement lets that be followed, checked, and filtered on. The note's own
#' printed layout is one `pivot_wider()` away.
#'
#' @section What the columns mean:
#' `layer` is which of the note's blocks the row belongs to -- `"cost"`,
#' `"depreciation"` (accumulated depreciation, amortisation and impairment),
#' `"revaluation"`, or `"carrying"` for the net figure the balance sheet
#' carries. `item` is the row within the block: `"opening"` and `"closing"` for
#' the balances, and `"additions"`, `"disposals"`, `"transfers"`, `"charge"`,
#' `"reversals"` or `"revaluations"` for the movements between them. `label`
#' is the two of them in Danish, as a printed note writes the line: "Kostpris
#' primo", "Tilgang", "Årets af- og nedskrivninger".
#'
#' The label is the package's own and not the taxonomy's, because the
#' taxonomy's cannot name these rows. Opening and closing are the same element
#' at two dates -- `PropertyPlantAndEquipmentGross` is cost, and which balance
#' it is depends on the instant it is tagged against -- so the element's label
#' names both and distinguishes neither. The filing's own declared period is
#' what decides: `period_end` is the closing instant and the preceding period's
#' end is the opening one. A row derived from the other two layers has no
#' element at all, and is labelled just the same.
#'
#' @section The signs are solved, and applied:
#' A Danish filer tags a disposal as a positive number about as often as a
#' negative one, so the figures as tagged do not roll forward. What decides the
#' sign is the arithmetic: a layer closes for one assignment of plus and minus
#' and not for the others, and there are few enough movements in a block to
#' enumerate them.
#'
#' `value` is the figure with that sign applied -- a disposal is negative in it
#' whatever the filer wrote -- so a block sums: opening plus its movements is
#' closing, and `sum(value)` over a company's additions is what it invested.
#' `tagged` keeps the filer's own number beside it, `NA` on a derived row
#' because no one tagged it.
#'
#' `sign_source` says how the sign was arrived at, and the three answers are
#' not equally strong:
#'
#' * `"balance"` -- an opening or closing balance. A stated amount is not a
#'   movement and needs no sign; it is `+1` and always was.
#' * `"solved"` -- the block's arithmetic closes for exactly this assignment.
#' * `"convention"` -- nothing could be solved, so the direction is taken from
#'   what the row is: a disposal or a reversal reduces its layer, everything
#'   else keeps the sign it was given. Checked against the rows where the
#'   arithmetic *did* settle it, the rule agrees 5,121 times out of 5,148.
#'
#' Over the corpus that is 23,135 rows signed as balances, 5,148 solved and 498
#' by convention -- and no row left without a figure to add up.
#'
#' A caller who will only accept solved arithmetic filters on `sign_source`;
#' one who wants the note as the filer wrote it reads `tagged`.
#'
#' The check was tested by planting errors in blocks that rolled forward, one
#' movement at a time, in 500 filings. A figure off by 9,000, or written in
#' kroner where the note is in thousands, stopped the block rolling forward
#' in 129 of 129 blocks each time. The same movement with its sign flipped was
#' absorbed in 130 of 130. That is what solving the signs is for, because
#' filers write a disposal either way.
#'
#' @section A block that does not close as tagged:
#' Two things are tried before a block is said not to roll forward, and each is
#' kept only if the block then does.
#'
#' * One balance is below zero and the other above, as when accumulated
#'   depreciation is 3,689,000 at the start of the year and -3,991,000 at the
#'   end. The negative one is turned: `tagged` is as filed, `sign` is -1.
#' * A movement is tagged with an element few use: an impairment beside the
#'   depreciation, what came with a merger, a change of accounting policy or of
#'   exchange rates. It is added to the row of its kind, or has a row of its
#'   own, with `item` `"adjustments"` for the last two. Where the block closes
#'   without them they are left out, because they are then a detail of a figure
#'   already there.
#'
#' Of the 59 filings in the corpus with a block that did not close, 54 did
#' after this.
#'
#' @section Classes the note leaves out:
#' A note may stop at buildings and fixtures where the balance sheet also has
#' ships. Read alone it then shows too little depreciation and too few
#' purchases. The rest of the report is enough for a short schedule of such a
#' class, and with `fill = TRUE` it is put in:
#'
#' * its opening and closing carrying amount, with `source` `"balance sheet"`;
#' * its `charge`, the depreciation in the income statement less what the note
#'   gives to the other classes, with `source` `"derived: income statement"`;
#' * its `net additions`, the change in the carrying amount plus that charge:
#'   purchases less sales, and transfers to and from other classes. Gross
#'   purchases cannot be told from sales this way, so there is no row called
#'   `additions`.
#'
#' It is done only where the classes then add up to the balance sheet total.
#' The last two are given only where one class alone is missing, and not for
#' investment property, which often changes because it is revalued.
#'
#' How good is it? One class was taken out of each of 1,113 notes that had
#' them all, and worked out again. The charge came back in 668 of them, within
#' 10 kroner of the note's own in 585. Where the note and the income statement
#' agree on the depreciation to begin with it was 552 of 560, and where they
#' do not, 9 of 83. Whether they do cannot be seen when a class is missing, so
#' filter on `source` for figures the filer stated. In four reports where the
#' printed note was looked up, the ships were in it, only not tagged, and both
#' figures agreed to the krone.
#'
#' The carrying amounts of the classes are also corrected where they do not add
#' up to the balance sheet total and then do: from cost less depreciation, as
#' where the filer tagged the sum of two years, or from thousands to kroner.
#'
#' @section What is derived, and what is checked:
#' `source` is `"reported"`, `"derived: layers"`, `"derived: first year"`
#' for the opening balance of a company that did not yet exist, or one of the
#' two above. The three blocks are a
#' partition of one asset -- carrying = cost - depreciation + revaluation at
#' any instant -- so a block the filer left out is determined by the other two.
#' Over the whole corpus the identity closes to within a krone for 2,290 of the
#' 2,358 blocks stating all three; read with depreciation added rather than
#' subtracted it closes for 176. `fill = FALSE` returns only what was reported.
#'
#' Four columns say whether to trust the result, and they answer different
#' questions. A note can pass any one of them and fail another.
#'
#' * `reconciled` -- does this block's roll-forward close *within* the year?
#'   Per filing, per class, per layer. `NA` where the filing gives no movements
#'   to check.
#' * `covers_balance` -- do the note's classes add up to the balance sheet line
#'   they belong to? A note covering land and buildings and stopping there is
#'   not wrong, but a figure taken from it is not the company's fixed assets.
#'   Over 4,304 filings, 1,379 class-broken notes cover their line and 98 do
#'   not. `NA` where the note has no class breakdown, because then the note's
#'   figure and the balance sheet's are the same fact and comparing them would
#'   be a tautology reported as a check.
#' * `covers_fixed_assets` -- do the two notes *together* account for the fixed
#'   assets the balance sheet carries? Per filing. A note can pass
#'   `covers_balance` and fail this: a filing that breaks down its tangible
#'   assets in full and says nothing about its intangibles is complete on the
#'   line it covers and silent on the rest. 1,200 filings pass and 107 fail;
#'   the remainder have no class-broken note to judge.
#' * `continuous` -- is the block's opening balance last year's closing
#'   balance? A schedule can close perfectly in every year and still break
#'   between them, when a company restates its cost or a filer starts the note
#'   over. The comparison is made on the opening row and the verdict is carried
#'   across the block, like the other three. Of 10,965 opening balances in the
#'   corpus, 7,387 had a preceding filing to compare with: 6,875 matched and
#'   512 did not. `NA` where the company has no preceding filing **in `x`** --
#'   read one year and every row is `NA`, which is the commonest reason for
#'   seeing no `TRUE` at all.
#'
#' @section The asset class:
#' A note is tagged per class -- land and buildings, plant and machinery,
#' fixtures and fittings -- with the total column often left untagged, because
#' the balance sheet already carries it. `class` is the class where the filing
#' tagged one and `NA` for the undimensioned figure. Summing across classes
#' *and* the `NA` row counts everything twice.
#'
#' @section How much of this a filing actually has:
#' 3,521 of 4,304 filings state a note at all, and most of them state very
#' little of it. Counted by how many filings use each tangible-asset element:
#' the carrying amount 3,471, cost 1,297, accumulated depreciation 1,181, the
#' year's charge 1,120, additions 790, disposals 406, transfers 99. Intangible
#' assets are a fraction of that again. The carrying amount and the charge are
#' near-universal and the full schedule is a minority, so the rows simply do
#' not appear where the filing is silent.
#'
#' @param x A tibble from [read_xbrl()].
#' @param category Which note: `"tangible"`, `"intangible"`, or both, which is
#'   the default. Financial assets are deliberately not here -- buying shares in
#'   a subsidiary is not capital formation, and a note that swept them in would
#'   not be the fixed asset note.
#' @param basis `"parent"` (default) or `"consolidated"`. A group and its
#'   parent both report a fixed asset note, and the two sit next to each other
#'   undimensioned by class -- without choosing, the same block comes back twice
#'   with different figures. An untagged figure is the parent's, because the
#'   taxonomy says so; see [add_taxonomy()].
#' @param fill Derive a block the filer left out from the other two. `FALSE`
#'   returns only what was reported.
#'
#' @return A tibble in note order: the key -- `cvr`, `name`, `period_start`,
#'   `period_end` -- then what the row is (`category`, `class`, `layer`,
#'   `item`, `label`, `elementid`), what it says (`value` with the sign
#'   applied, `tagged` as the filer wrote it, `currency`, `source`), and how
#'   far to trust it (`sign`, `sign_source`, `reconciled`, `covers_balance`,
#'   `covers_fixed_assets`, `continuous`), with `file` last. A movement the
#'   filing does not report has no row.
#'
#' @examples
#' \dontrun{
#' x <- read_xbrl("materiale/xbrl")
#' m <- xbrl_movements(x)
#'
#' # the note as it is printed
#' tidyr::pivot_wider(m, names_from = c(layer, item), values_from = value)
#'
#' # what the companies invested in tangible assets, by year
#' a <- m[m$category == "tangible" & m$item == "additions", ]
#' tapply(a$value, format(a$period_end, "%Y"), sum)
#'
#' # the same, on the schedules that close and nothing assumed
#' b <- a[a$reconciled %in% TRUE & a$sign_source == "solved", ]
#' }
#'
#' @seealso [xbrl_accounts()], which returns this beside the statements,
#'   [check_movement()] for the same reconciliation run over the raw facts, and
#'   [find_signs()] for the sign search on its own.
#' @family taxonomy
#'
#' @importFrom cli cli_abort
#' @importFrom data.table rbindlist
#' @importFrom tibble tibble as_tibble
#' @export
xbrl_movements <- function(x, category = c("tangible", "intangible"),
                           basis = c("parent", "consolidated"), fill = TRUE) {
  x <- .facts(x)
  category <- .one_of(category, c("tangible", "intangible"), several = TRUE, arg = "category")
  basis <- .one_of(basis, c("parent", "consolidated"), arg = "basis")
  need <- c("file", "cvr", "elementid", "value", "period_end", "instant",
            "enddate")
  gone <- setdiff(need, names(x))
  if (length(gone) > 0)
    cli::cli_abort(c(
      "{cli::qty(length(gone))}Column{?s} not found in {.arg x}: {.val {gone}}.",
      "i" = "{.arg x} must be a tibble from {.fn read_xbrl}."))

  map <- .MOVEMENT_MAP[.MOVEMENT_MAP$category %in% category, , drop = FALSE]
  d <- .plain(x, c("file", "cvr", "period_start", "period_end", "prev_end",
                   "elementid", "value", "instant", "enddate", "dimensions",
                   "explicit_member", "basis", "decimals", "is_line"))
  d <- d[!is.na(d$value) & d$elementid %in%
           c(map$elementid, .RARE_MOVEMENTS$elementid,
             unlist(lapply(category, .asset_lines)),
             .PANEL_VARS$depreciation$el), , drop = FALSE]

  # A group and its parent both report a fixed asset note, and the two sit next
  # to each other undimensioned by class. Without this the same block appears
  # twice with different figures, the roll-forward is checked against the wrong
  # closing balance, and a pivot comes back as list columns. 549 of 28,889
  # blocks in the corpus are this.
  if ("basis" %in% names(d))
    d <- d[d$basis %in% basis, , drop = FALSE]
  if (nrow(d) == 0) return(.empty_movements())

  # The filings by number, in the order of their names, with what each says of
  # itself. Every step below works on all of them at once: a filing at a time,
  # each step had its own small table to cut and put together again, and that
  # was nine tenths of the work.
  of <- factor(d$file)
  o <- order(of)
  d <- d[o, , drop = FALSE]
  d$filing <- as.integer(of)[o]
  d$class <- .movement_class(d)
  files <- levels(of)
  at <- match(seq_along(files), d$filing)
  # Which filings are a company's first. Computed over the whole fact table,
  # not the note: an instant earlier than the year end anywhere in the filing
  # is a comparative, and a comparative means the company existed.
  has_prev <- unique(x$file[which(!is.na(x$prev_end) | x$instant < x$period_end)])
  filing <- data.frame(
    file = files, cvr = d$cvr[at], name = unname(.filing_names(x)[files]),
    currency = unname(.filing_currencies(x$unit, x$file)[files]),
    end = as.numeric(d$period_end[at]), prev = .as_days(d$prev_end[at], length(at)),
    start = .as_days(d$period_start[at], length(at)),
    first_year = !files %in% has_prev, stringsAsFactors = FALSE)

  out <- .schedule_rows(d, map, filing)
  if (nrow(out) == 0) return(.empty_movements())
  out <- .rescue_blocks(out, d, filing)
  if (fill) {
    out <- .first_year_opening(out, filing)
    out <- .fill_layers(out)
    out <- .correct_closing(out, d, filing)
  }
  out <- .reconcile_layers(out)
  if (fill) out <- .add_missing_classes(out, d, filing)
  out <- .note_coverage(out, d, filing)

  # Across years, which is why it cannot happen inside a filing.
  out$file <- filing$file[out$filing]
  out$cvr <- filing$cvr[out$filing]
  out$name <- filing$name[out$filing]
  out$currency <- filing$currency[out$filing]
  out$period_start <- d$period_start[at][out$filing]
  out$period_end <- d$period_end[at][out$filing]
  out <- .carry_forward(out, filing)

  # The sign, applied. `value` is the figure that rolls forward -- a disposal
  # is negative in it whatever the filer wrote -- and `tagged` is that filer's
  # own number, kept so the reading can be checked and so nothing is quietly
  # rewritten. A derived row has no tagged figure, because no one tagged it.
  # `flip` takes a corrected figure back to the one tagged: -1 for a balance
  # whose own sign was turned, which `sign` then has too, and a thousandth for
  # a note in thousands.
  out$tagged <- ifelse(out$source == "reported", out$value * out$flip, NA_real_)
  out$value  <- out$value * out$sign
  out$sign   <- out$sign * ifelse(out$flip < 0, -1, 1)

  tibble::as_tibble(out[intersect(.MOVEMENT_COLUMNS, names(out))])
}

# Dates as days, for a column that may not be there.
.as_days <- function(v, n) if (is.null(v)) rep(NA_real_, n) else as.numeric(v)


# The order the columns come back in: what the row is, then what it says, then
# how far to trust it. Written once, because .empty_movements() has to match a
# full table exactly.
.MOVEMENT_COLUMNS <- c(
  .KEYS, "category", "class", "layer", "item", "label", "elementid",
  "value", "tagged", "currency", "source", "sign", "sign_source",
  "reconciled", "covers_balance", "covers_fixed_assets", "continuous", "file")


# Which element carries which row of the note, per asset category.
#
# Not derivable from the taxonomy: it publishes the presentation hierarchy and
# the labels, but nothing that says "this element is the opening cost and that
# one is the year's charge". So the map is curated -- and curated against the
# corpus rather than against the element list, which is why the near-synonyms
# are here. A filing writes disposals as `DisposalsOf...` or, when it sold a
# division, `DisposalsOf...ByDivisionAndSaleOfOtherCompany`, and a map that
# knew only the first would report no disposals for the filings that had the
# largest.
#
# Opening and closing share an element and are told apart by the instant, which
# is why both rows name the same one.
.mv <- function(category, layer, item, periodtype, ...)
  data.frame(category = category, layer = layer, item = item,
             periodtype = periodtype, elementid = c(...),
             stringsAsFactors = FALSE)


.MOVEMENT_MAP <- rbind(
  # ---- tangible ----------------------------------------------------------
  .mv("tangible", "cost", "opening", "instant", "PropertyPlantAndEquipmentGross"),
  .mv("tangible", "cost", "additions", "duration",
      "AdditionsToPropertyPlantAndEquipment",
      "AdditionsToPropertyPlantAndEquipmentThroughMergersAndBusinessCombinations"),
  .mv("tangible", "cost", "disposals", "duration",
      "DisposalsOfPropertyPlantAndEquipment",
      "DisposalsOfPropertyPlantAndEquipmentByDivisionAndSaleOfOtherCompany"),
  .mv("tangible", "cost", "transfers", "duration",
      "IncreaseDecreaseOfPropertyPlantAndEquipmentThroughTransfers"),
  .mv("tangible", "cost", "closing", "instant", "PropertyPlantAndEquipmentGross"),

  .mv("tangible", "depreciation", "opening", "instant",
      "AccumulatedImpairmentLossesAndDepreciationOfPropertyPlantAndEquipment"),
  .mv("tangible", "depreciation", "charge", "duration",
      "DepreciationOfPropertyPlantAndEquipment"),
  .mv("tangible", "depreciation", "reversals", "duration",
      "ReversalsOfImpairmentLossesAndDepreciationOfDisposedPropertyPlantAndEquipment",
      "ImpairmentLossesAndDepreciationOfDisposedPropertyPlantAndEquipment"),
  .mv("tangible", "depreciation", "transfers", "duration",
      "TransferImpairmentLossesAndDepreciationOfPropertyPlantAndEquipment"),
  .mv("tangible", "depreciation", "closing", "instant",
      "AccumulatedImpairmentLossesAndDepreciationOfPropertyPlantAndEquipment"),

  .mv("tangible", "revaluation", "opening", "instant",
      "AccumulatedRevaluationOfPropertyPlantAndEquipment"),
  .mv("tangible", "revaluation", "revaluations", "duration",
      "RevaluationsOfPropertyPlantAndEquipment"),
  .mv("tangible", "revaluation", "reversals", "duration",
      "ReversalsOfRevaluationsOfDisposedPropertyPlantAndEquipment",
      "ReversalsOfRevaluationsOfPropertyPlantAndEquipmentFromPreviousPeriods"),
  .mv("tangible", "revaluation", "closing", "instant",
      "AccumulatedRevaluationOfPropertyPlantAndEquipment"),

  .mv("tangible", "carrying", "opening", "instant", "PropertyPlantAndEquipment"),
  .mv("tangible", "carrying", "closing", "instant", "PropertyPlantAndEquipment"),

  # ---- intangible --------------------------------------------------------
  .mv("intangible", "cost", "opening", "instant", "IntangibleAssetsGross"),
  .mv("intangible", "cost", "additions", "duration",
      "AdditionsToIntangibleAssets",
      "AdditionsToIntangibleAssetsThroughMergersAndBusinessCombinations",
      "AcquiredIntangibleAssets"),
  .mv("intangible", "cost", "disposals", "duration",
      "DisposalsOfIntangibleAssets"),
  .mv("intangible", "cost", "transfers", "duration",
      "IncreaseDecreaseOfIntangibleAssetsThroughTransfers"),
  .mv("intangible", "cost", "closing", "instant", "IntangibleAssetsGross"),

  .mv("intangible", "depreciation", "opening", "instant",
      "AccumulatedImpairmentLossesAndAmortisationOfIntangibleAssets"),
  .mv("intangible", "depreciation", "charge", "duration",
      "AmortisationOfIntangibleAssets"),
  .mv("intangible", "depreciation", "reversals", "duration",
      "ReversalsOfImpairmentLossesAndAmortisationOfDisposedIntangibleAssets",
      "ReversalsOfImpairmentLossesOfIntangibleAssetsFromPreviousPeriods"),
  .mv("intangible", "depreciation", "closing", "instant",
      "AccumulatedImpairmentLossesAndAmortisationOfIntangibleAssets"),

  .mv("intangible", "carrying", "opening", "instant", "IntangibleAssets"),
  .mv("intangible", "carrying", "closing", "instant", "IntangibleAssets")
)


# What the note calls the row, in Danish.
#
# The taxonomy has a label for every element in the map -- "Tilgang til
# materielle anlaegsaktiver", "Afskrivninger paa materielle anlaegsaktiver" --
# and it cannot be used here, for two reasons. Opening and closing are the
# *same element* at two instants, so the taxonomy's label names both and
# distinguishes neither: cost opening and cost closing would both read
# "Materielle anlaegsaktiver i alt". And a row this function derives from the
# other two layers has no element at all, so there would be nothing to look
# up for 2,634 rows of the corpus.
#
# So the label names the row, the way a printed note does, and `category` and
# `class` beside it say which asset it is about. Every combination the map can
# produce has one; a row can never come back unlabelled.
#
# Written with escapes because R CMD check requires ASCII source. In order:
# Kostpris primo / Tilgang / Afgang / Overfoersel / Kostpris ultimo /
# Af- og nedskrivninger primo / Aarets af- og nedskrivninger / Tilbagefoersel
# ved afgang / Af- og nedskrivninger ultimo / Opskrivninger primo / Aarets
# opskrivninger / Tilbagefoerte opskrivninger / Opskrivninger ultimo /
# Regnskabsmaessig vaerdi primo / Regnskabsmaessig vaerdi ultimo. Tilgang ved
# fusion and Regulering are the rare ones, from .RARE_MOVEMENTS.
.MOVEMENT_LABELS <- c(
  "cost/opening"              = "Kostpris primo",
  "cost/additions"            = "Tilgang",
  "cost/disposals"            = "Afgang",
  "cost/transfers"            = "Overf\u00f8rsel",
  "cost/adjustments"          = "Regulering",
  "cost/closing"              = "Kostpris ultimo",

  "depreciation/opening"      = "Af- og nedskrivninger primo",
  "depreciation/charge"       = "\u00c5rets af- og nedskrivninger",
  "depreciation/reversals"    = "Tilbagef\u00f8rsel ved afgang",
  "depreciation/transfers"    = "Overf\u00f8rsel",
  "depreciation/additions"    = "Tilgang ved fusion",
  "depreciation/adjustments"  = "Regulering",
  "depreciation/closing"      = "Af- og nedskrivninger ultimo",

  "revaluation/opening"       = "Opskrivninger primo",
  "revaluation/revaluations"  = "\u00c5rets opskrivninger",
  "revaluation/reversals"     = "Tilbagef\u00f8rte opskrivninger",
  "revaluation/additions"     = "Tilgang ved fusion",
  "revaluation/transfers"     = "Overf\u00f8rsel",
  "revaluation/adjustments"   = "Regulering",
  "revaluation/closing"       = "Opskrivninger ultimo",

  "carrying/opening"          = "Regnskabsm\u00e6ssig v\u00e6rdi primo",
  "carrying/net additions"    = "Nettotilgang",
  "carrying/closing"          = "Regnskabsm\u00e6ssig v\u00e6rdi ultimo")

.movement_label <- function(layer, item)
  unname(.MOVEMENT_LABELS[paste(layer, item, sep = "/")])


# Every filing's schedule as it is tagged, in note order: one row per line of
# the note and asset class.
#
# Over the map's *groups*, not its rows. Several elements can carry one row of
# the note -- a filing writes disposals as `DisposalsOf...` or, having sold a
# division, `DisposalsOf...ByDivisionAndSaleOfOtherCompany` -- and a filing
# that tags two of them was coming back with two rows for one line, which
# double-counted the block and turned a pivot into list columns.
.schedule_rows <- function(d, map, filing) {
  grp <- unique(map[c("category", "layer", "item", "periodtype")])
  g <- match(.row_key(map[names(grp)]), .row_key(grp))

  # An opening and a closing balance are one element, so the map has it twice.
  twice <- which(duplicated(map$elementid))
  one <- match(d$elementid, map$elementid)
  two <- twice[match(d$elementid, map$elementid[twice])]
  i <- c(which(!is.na(one)), which(!is.na(two)))
  k <- g[c(one[!is.na(one)], two[!is.na(two)])]
  f <- d$filing[i]

  # The date. An instant element carries both balances, and which one a fact is
  # depends on when. The opening balance is dated the last day of the year
  # before or the first day of this one.
  instant <- as.numeric(d$instant)[i]
  is_start <- instant == filing$prev[f] | instant == filing$start[f]
  is_end <- filing$end[f] ==
    ifelse(grp$periodtype[k] == "duration", as.numeric(d$enddate)[i], instant)
  o <- which(ifelse(grp$item[k] == "opening", is_start, is_end))
  o <- o[order(f[o], k[o], i[o])]
  i <- i[o]
  k <- k[o]
  f <- f[o]

  # A fact comes back once per statement that presents it.
  again <- duplicated(paste(f, k, d$elementid[i], d$class[i], d$value[i], sep = "\r"))
  i <- i[!again]
  k <- k[!again]
  f <- f[!again]

  # Then one row per class, summed over the elements that contribute to it.
  #
  # Several can. An ordinary purchase and an addition through a merger are
  # both additions, and a filing reporting both means both -- taking the
  # first would drop a real movement and leave the block unable to close.
  # Checked against the corpus: of the eight filings using the merger
  # element, one uses the ordinary one beside it, and two of the eight using
  # the division-disposal element use the ordinary disposal too. The pair
  # that never co-occurs is the two spellings of the disposed depreciation,
  # where summing and taking the first are the same thing anyway.
  #
  # `elementid` keeps the element's name where one contributed and is NA where
  # several did: naming one of two would say the line came from somewhere it
  # only half came from.
  key <- paste(f, k, d$class[i], sep = "\r")
  row <- match(key, unique(key))
  first <- which(!duplicated(row))
  parts <- tabulate(row, length(first))
  i1 <- i[first]
  data.frame(
    filing = f[first], category = grp$category[k[first]], class = d$class[i1],
    layer = grp$layer[k[first]], item = grp$item[k[first]],
    label = .movement_label(grp$layer[k[first]], grp$item[k[first]]),
    elementid = ifelse(parts > 1, NA_character_, d$elementid[i1]),
    value = .sum_by(d$value[i], row, length(first)),
    decimals = if (is.null(d$decimals)) rep(NA_character_, length(i1)) else d$decimals[i1],
    source = rep("reported", length(i1)), stringsAsFactors = FALSE)
}


# The asset class a row is tagged against, from whichever classes dimension the
# note used. NA is the undimensioned total, not an unknown class.
#
# Read from `dimensions` and `explicit_member` rather than from the `dim_`
# columns, so it works whether or not the taxonomy was spread out -- and so a
# category whose dimension this function has never heard of still resolves.
.movement_class <- function(d) {
  m <- .dimension_member(d$dimensions, d$explicit_member, "ClassesOf")
  sub("Member$", "", sub("^[^:]+:", "", m))
}


# The blocks of the note by number, in the order they come: one layer of one
# class in one filing.
.block_of <- function(rows) {
  key <- paste(rows$filing, rows$category, rows$class, rows$layer, sep = "\r")
  match(key, unique(key))
}

# Where each block has its opening and closing balance, NA where it has none or
# more than one.
.block_ends <- function(rows, block, n) {
  one <- function(item) {
    i <- which(rows$item == item)
    at <- rep(NA_integer_, n)
    at[block[i]] <- i
    at[tabulate(block[i], n) != 1] <- NA
    at
  }
  list(open = one("opening"), close = one("closing"))
}

# Every +1/-1 assignment over a block's movements `v` that hits its `target`,
# counted, and the signs themselves where there is exactly one.
#
# The movements are reported without a usable sign -- a filer writes a disposal
# positive about as often as negative -- so the question is whether *some*
# assignment of plus and minus makes the block close. There are at most a
# handful of movements in a block, so the assignments are enumerated outright
# rather than solved: for all the blocks with two movements at once, then all
# with three. More than twelve is 4,096 combinations and counts as no answer.
.block_signs <- function(v, block, target, tol) {
  n <- length(target)
  size <- tabulate(block, n)
  sign <- rep(NA_real_, length(v))
  # Nothing to assign: the block closes if it stood still.
  fits <- as.integer(size == 0 & (abs(target) <= tol) %in% TRUE)
  by_block <- order(block)
  for (m in setdiff(unique(size), 0L)) {
    b <- which(size == m & !is.na(target))
    if (m > 12 || !length(b)) next
    i <- matrix(by_block[size[block[by_block]] == m & !is.na(target[block[by_block]])],
                nrow = m)
    grid <- as.matrix(expand.grid(rep(list(c(1, -1)), m)))
    ways <- nrow(grid)
    off <- abs(grid %*% matrix(v[i], nrow = m) - rep(target[b], each = ways))
    hit <- off <= rep(tol[b], each = ways)
    fits[b] <- as.integer(colSums(hit))
    one <- which(fits[b] == 1L)
    if (length(one)) {
      way <- which(hit[, one, drop = FALSE], arr.ind = TRUE)[, 1]
      sign[i[, one]] <- t(grid[way, , drop = FALSE])
    }
  }
  list(fits = fits, sign = sign)
}


# A company that did not exist held nothing.
#
# A first filing has a closing balance and the year's movements and no opening
# row at all, so the block has only one end and cannot be checked. But the
# opening is not missing: it is nought. Of the 232 filings whose note has a
# closing balance and no opening anywhere, 208 declare no preceding period.
#
# The absence of a declared comparative is not taken on its own -- the filing
# must also carry no instant earlier than its year end, so a comparative that
# was merely left untagged is not read as a beginning. That is the same guard
# the fixed asset figure used before this table replaced it.
.first_year_opening <- function(rows, filing) {
  block <- .block_of(rows)
  n <- max(block)
  has <- function(what) tabulate(block[what], n) > 0
  first <- which(!duplicated(block))
  add <- which(filing$first_year[rows$filing[first]] & !has(rows$item == "opening") &
                 has(rows$item == "closing") &
                 has(!rows$item %in% c("opening", "closing")))
  if (!length(add)) return(rows)

  r <- rows[first[add], , drop = FALSE]
  r$item <- "opening"
  r$label <- .movement_label(r$layer, "opening")
  r$elementid <- NA_character_
  r$value <- 0
  r$source <- "derived: first year"

  # In note order: an opening balance belongs at the top of its block.
  part <- paste(rows$filing, rows$category, rows$layer, sep = "\r")
  out <- rbind(rows, r)
  touched <- out$filing %in% r$filing
  part <- match(paste(out$filing, out$category, out$layer, sep = "\r"), unique(part))
  item <- match(out$item, c("opening", "additions", "disposals", "transfers",
                            "charge", "reversals", "revaluations", "adjustments",
                            "net additions", "closing"))
  out[order(out$filing, ifelse(touched, part, 0), ifelse(touched, item, 0)), ,
      drop = FALSE]
}


# carrying = cost - depreciation + revaluation, at one instant.
#
# The note's three blocks are a partition of the same asset, so a block the
# filer left out is determined by the other two -- the same argument the
# balance sheet identities rest on, and it holds as well: across the corpus
# the identity closes to within a krone for 2,290 of the 2,358 blocks that
# state all three. Read the other way round, with depreciation added rather
# than subtracted, it holds for 176. The convention is not in doubt.
#
# A revaluation block is absent far more often than it is nil, but a fixed
# asset that was never revalued has no revaluation, so absence is nought here.
# That is the one assumption in this function, and it is why a derived figure
# says so in `source`.
.fill_layers <- function(rows) {
  ends <- which(rows$item %in% c("opening", "closing"))
  if (!length(ends)) return(rows)
  key <- paste(rows$filing, rows$category, rows$class, rows$item, sep = "\r")[ends]
  k <- match(key, unique(key))
  n <- max(k)
  v <- function(layer) {
    i <- which(rows$layer[ends] == layer)
    out <- rep(NA_real_, n)
    out[k[i]] <- rows$value[ends[i]]
    out[tabulate(k[i], n) != 1] <- NA
    out
  }
  cost <- v("cost")
  dep <- v("depreciation")
  carry <- v("carrying")
  rev <- v("revaluation")
  rev[is.na(rev)] <- 0
  layer <- ifelse(is.na(cost), "cost", ifelse(is.na(dep), "depreciation", "carrying"))
  # More left than the asset cost is a write-up the note does not tag, and no
  # depreciation below zero.
  add <- which(is.na(cost) + is.na(dep) + is.na(carry) == 1 &
                 !(layer == "depreciation" & cost + rev - carry < -1))
  if (!length(add)) return(rows)

  r <- rows[ends[match(add, k)], , drop = FALSE]
  r$layer <- layer[add]
  r$label <- .movement_label(r$layer, r$item)
  r$elementid <- NA_character_
  r$value <- ifelse(layer == "cost", carry + dep - rev,
             ifelse(layer == "depreciation", cost - carry + rev, cost - dep + rev))[add]
  r$source <- "derived: layers"
  r$flip <- 1
  out <- rbind(rows, r)
  out[order(out$filing), , drop = FALSE]
}


# Does each block of the note close, and with which signs?
#
# A layer is a roll-forward: opening plus the year's movements equals closing.
# Every row ends with a sign, and `sign_source` says where it came from,
# because the three answers are not equally strong:
#
# * `"balance"` -- an opening or closing balance is a stated amount and not a
#   movement. There is nothing to solve, and a block that states nothing but a
#   carrying amount is not thereby unusable. This is most of the table: 23,135
#   of the corpus's 28,781 rows, and 15,583 of those sit in blocks with no
#   arithmetic at all. Signing them only where a block happened to close is
#   what made the table look half-finished.
# * `"solved"` -- the block closes for exactly this assignment.
# * `"convention"` -- nothing could be solved, so the direction is taken from
#   what the row is. See .conventional_sign().
.reconcile_layers <- function(rows, tol = 1) {
  block <- .block_of(rows)
  n <- max(block)
  ends <- .block_ends(rows, block, n)
  move <- !rows$item %in% c("opening", "closing")
  # A block with no opening, no closing, or nothing between them states no
  # arithmetic, so there is nothing to be right or wrong about.
  judged <- !is.na(ends$open) & !is.na(ends$close) & tabulate(block[move], n) > 0

  # A movement reported as nought says nothing about its own sign, and both
  # readings of it close the block. Leaving it in the search makes every such
  # block ambiguous and throws away the signs of the movements that are not
  # nil -- which is most of the corpus, because a filer who tags a nil
  # disposal tags a real addition beside it.
  move <- move & judged[block]
  nil <- move & abs(rows$value) <= tol
  real <- which(move & !nil)
  target <- ifelse(judged, rows$value[ends$close] - rows$value[ends$open], NA)
  got <- .block_signs(rows$value[real], block[real], target, rep(tol, n))
  # Then within the rounding the filing states. Only then: an exact reading
  # is the better one, and with more room more than one may fit.
  again <- which(judged & got$fits == 0)
  if (length(again)) {
    room <- pmax(tol, .sum_by(.half_unit(rows$decimals, rows$value), block, n))
    looser <- .block_signs(rows$value[real], block[real],
                           ifelse(seq_len(n) %in% again, target, NA), room)
    got$fits[again] <- looser$fits[again]
    i <- block[real] %in% again
    got$sign[i] <- looser$sign[i]
  }

  rows$reconciled <- ifelse(judged, got$fits > 0, NA)[block]
  rows$sign <- NA_real_
  rows$sign_source <- NA_character_
  bal <- rows$item %in% c("opening", "closing")
  rows$sign[bal | nil] <- 1
  rows$sign_source[bal] <- "balance"
  rows$sign_source[nil] <- "solved"
  solved <- !is.na(got$sign)
  rows$sign[real[solved]] <- got$sign[solved]
  rows$sign_source[real[solved]] <- "solved"

  todo <- is.na(rows$sign)
  rows$sign[todo] <- .conventional_sign(rows$item[todo], rows$value[todo])
  rows$sign_source[todo] <- "convention"
  rows
}


# The direction a movement has by what it is, for the rows the arithmetic could
# not settle.
#
# A disposal takes away from the layer it belongs to and an addition adds to
# it, whatever sign the filer wrote. So a disposal or a reversal tagged as a
# positive number is subtracted, and one already tagged negative is left alone;
# everything else keeps the sign it was given, which matters for the two
# elements that are signed by design -- transfers are named
# `IncreaseDecreaseOf...` and a revaluation can be downwards.
#
# Checked against the rows where the block did close and the sign is therefore
# known: the rule gives the same answer 5,121 times out of 5,148. The 27 it
# misses are 10 transfers, 8 reversals, 5 charges and 4 disposals. That is why
# it is a fallback and why `sign_source` says where a sign came from -- a
# caller who will only take solved arithmetic can filter on it.
.conventional_sign <- function(item, value) {
  ifelse(item %in% c("disposals", "reversals") & value > 0, -1, 1)
}


# Every +1/-1 assignment over `v` that hits `target`, deduplicated by the
# assignment itself. Nought is not offered: a movement the filing bothered to
# report is a movement that happened.
.sign_fits <- function(v, target, tol) {
  n <- length(v)
  if (n > 12) return(list())          # 4,096 combinations is already generous

  # Nothing to assign. The block closes if it stood still, and expand.grid()
  # with no arguments returns a 0x0 matrix that would answer "no" instead.
  if (n == 0)
    return(if (abs(target) <= tol) list(numeric(0)) else list())

  grid <- as.matrix(expand.grid(rep(list(c(1, -1)), n)))
  hit <- which(abs(as.vector(grid %*% v) - target) <= tol)
  unique(lapply(hit, function(r) as.vector(grid[r, ])))
}


# Does the note account for the whole of the asset the balance sheet carries?
#
# A note that covers land and buildings and stops there is not wrong, but a
# figure taken from it is not the company's fixed assets. The comparison is the
# note's closing carrying amount against the balance sheet line at the same
# date -- the total row where the filer tagged one, and the classes summed
# where it did not.
#
# One row per filing and one column per category in what follows.
.note_coverage <- function(rows, d, filing, tol = 1) {
  cats <- names(.ASSET_TOTAL)
  n <- nrow(filing)
  by_cat <- function(f) vapply(cats, f, numeric(n), USE.NAMES = FALSE) |>
    matrix(nrow = n)
  closing <- rows$layer %in% "carrying" & rows$item %in% "closing"

  # The note's own total: the class rows summed. Only a class-broken note says
  # anything here -- where the filer tagged one undimensioned figure, that
  # figure *is* the balance sheet line, and comparing them would be a tautology
  # reported as a check.
  note <- by_cat(function(cat) {
    i <- which(closing & rows$category == cat & !is.na(rows$class))
    s <- .sum_by(rows$value[i], rows$filing[i], n)
    ifelse(tabulate(rows$filing[i], n) > 0, s, NA_real_)
  })
  balance <- .balance_lines(d, filing$end)
  total <- balance[, .ASSET_TOTAL, drop = FALSE]

  # Every class was rounded on its own, so a sum of them may miss the line.
  half <- if (is.null(d$decimals)) numeric(nrow(rows)) else
    .half_unit(rows$decimals, rows$value)
  room <- by_cat(function(cat) {
    i <- which(closing & rows$category == cat & !is.na(rows$class))
    j <- match(paste(seq_len(n), .ASSET_TOTAL[[cat]]), paste(d$filing, d$elementid))
    .sum_by(half[i], rows$filing[i], n) +
      if (is.null(d$decimals)) 0 else .half_unit(d$decimals[j], d$value[j])
  })
  covers <- abs(note - total) <= pmax(tol, room)
  rows$covers_balance <- covers[cbind(rows$filing, match(rows$category, cats))]

  # And the two notes together against the whole of fixed assets. A note can
  # account for its own line and still leave the company's fixed assets
  # unexplained -- a filing that breaks down its tangible assets in full and
  # says nothing about its intangibles passes the check above twice over and
  # this one not at all. Financial assets are deliberately outside both: buying
  # shares in a subsidiary is not capital formation.
  #
  # Where the total is not stated, the lines it would be the sum of are.
  of_lines <- by_cat(function(cat) {
    b <- balance[, .asset_lines(cat), drop = FALSE]
    ifelse(rowSums(!is.na(b)) > 0, rowSums(b, na.rm = TRUE), NA_real_)
  })
  total <- ifelse(is.na(total), of_lines, total)
  # A category scheduled undivided, beside one that is broken down, is
  # accounted for in full.
  some_class <- tabulate(rows$filing[!is.na(rows$class)], n) > 0
  note <- ifelse(is.na(note), by_cat(function(cat) {
    here <- rows$category == cat
    i <- which(here & closing & is.na(rows$class))
    whole <- .sum_by(rows$value[i], rows$filing[i], n)
    undivided <- tabulate(rows$filing[here & !is.na(rows$class)], n) == 0 &
      tabulate(rows$filing[here & rows$layer != "carrying"], n) > 0 &
      tabulate(rows$filing[i], n) == 1
    ifelse(undivided & some_class, whole, NA_real_)
  }), note)

  # A line the balance sheet does not state is nought, not unknown: a company
  # with no intangible assets has no intangible assets. But a note that is
  # missing where the balance sheet does carry the line is exactly the gap this
  # is looking for, so that case counts as nought on the note's side and the
  # check fails, which is the point.
  known <- rowSums(!is.na(total)) > 0 & rowSums(!is.na(note)) > 0
  off <- abs(rowSums(note, na.rm = TRUE) - rowSums(total, na.rm = TRUE))
  rows$covers_fixed_assets <-
    ifelse(known, off <= pmax(tol, rowSums(room)), NA)[rows$filing]
  rows
}


# Last year's closing balance is this year's opening balance.
#
# A schedule can close perfectly in each year and still be wrong across them:
# a company that restated its cost, or a filer that started the note over,
# breaks the chain without breaking any single year's arithmetic. The check
# needs two filings for the same company, which is why it runs here and not
# inside one.
#
# The pairing is by date, not by position. A filing states the period its
# comparative belongs to, so the opening balance is matched to the closing
# balance of the filing that ended on that date -- a company with a gap in its
# filings gets no match rather than a wrong one.
.carry_forward <- function(d, filing, tol = 1) {
  d$continuous <- NA
  close <- which(d$item %in% "closing")
  if (!length(close)) return(d)

  key <- function(i, when)
    paste(d$cvr[i], d$category[i], d$class[i], d$layer[i], when, sep = "\r")
  open <- which(d$item %in% "opening")
  hit <- close[match(key(open, filing$prev[d$filing[open]]),
                     key(close, filing$end[d$filing[close]]))]
  # The comparative is often in thousands beside a year given to the krone.
  half <- .half_unit(d$decimals, d$value)
  d$continuous[open] <- abs(d$value[open] - d$value[hit]) <=
    pmax(tol, half[open] + half[hit])

  # The verdict belongs to the block, not to the one row the comparison was
  # made on. `reconciled` and the two coverage columns are already set on every
  # row of their block, and a column that is NA on three rows in four reads as
  # "nobody checked" rather than "this is asked of the opening balance".
  block <- .block_of(d)
  n <- max(block)
  known <- tabulate(block[!is.na(d$continuous)], n) > 0
  broken <- tabulate(block[d$continuous %in% FALSE], n) > 0
  d$continuous <- ifelse(known, !broken, NA)[block]
  d
}


# The same shape a full one has, keys and all: a filing with no note must not
# change the columns a caller is working with.
.empty_movements <- function() {
  d <- tibble::tibble(
    file = character(), cvr = character(), name = character(),
    period_start = as.Date(character()), period_end = as.Date(character()),
    category = character(), class = character(),
    layer = character(), item = character(), label = character(),
    elementid = character(), value = numeric(), tagged = numeric(),
    currency = character(), source = character(),
    sign = numeric(), sign_source = character(), reconciled = logical(),
    covers_balance = logical(), covers_fixed_assets = logical(),
    continuous = logical())
  d[.MOVEMENT_COLUMNS]
}

