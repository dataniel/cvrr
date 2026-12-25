# From a folder of printed reports to data that has been checked
#
# The figures of a PDF have to prove themselves, and there are four ways they
# can: by adding up, by standing in two places, by following from one part of
# the report to another, and by being what was filed. This file puts the parts
# together and asks for all four.

#' The statements in PDFs, found and checked
#'
#' @description
#' The second of three steps: [pdf_text()] reads the PDFs, `pdf_verify()` finds
#' whose reports they are, the income statement, the balance sheet, the cash
#' flow and the statement of changes in equity, each with its notes, and the
#' movements in fixed assets, and checks each figure that has something to be
#' checked against; [pdf_extract()] takes out what is wanted, tidy and
#' verified. Printed, it says for each report what passed and what failed.
#'
#' Made for reports that are not in the register, such as a company's internal
#' accounts with specifications of revenue and costs. Nothing leaves the
#' machine. [pdf_write()] sets it all out in a workbook to read.
#'
#' @section The statements:
#' Each is found the same way: it adds up, line by line, to its last line. What
#' tells them apart is the title on the page and what that line is called: the
#' result for the year, assets and liabilities in total, cash at the end of the
#' year, equity at the end of the year. No other line has to have a name known
#' beforehand. The balance sheet is two statements, `"assets"` and
#' `"liabilities"`, also where both are on one page. All but the income
#' statement need a title on their page, as "Balance", "Passiver",
#' "Pengestrømsopgørelse" or "Egenkapital", for a table that adds up to a
#' balance at the end of the year is found in many notes.
#'
#' A note to the income statement adds up to its line. A note to the others may
#' instead end in it, as the fixed asset note ends in the carrying amount after
#' the movements of the year, and that counts as well.
#'
#' @section The tax pages:
#' Internal accounts often have the accountant's tax pages behind them: the
#' computation of taxable income, the depreciation for tax, the deferred tax,
#' the losses carried forward, and behind the accounts of a business that is
#' taxed in its owner, the owner's tax. Their lines are named as lines of the
#' accounts, but they are corrections with the sign the tax law gives them,
#' values for tax, or the owner's: none of them is a statement or a note.
#'
#' They are found by a heading the tax law gives, as "Opgørelse af
#' skattepligtig indkomst", "Skattemæssige afskrivninger" or "Opgørelse af
#' udskudt skat", and with none by a result where the lines under it come to
#' the taxable income; each ends where its sums do. A table that begins at a
#' subtotal of the income statement and ends in an amount the statement does
#' not have carries the statement on, to the taxable income or the tax result
#' of a business, and is no second income statement, whatever its heading
#' says. The owner's tax is told by its lines, whatever its heading: personal
#' and capital income, the labour market contribution, the taxes to the state
#' and the municipality. Each table is read into `tax` with its kind and held
#' against the accounts in the checks below; the owner's tax is never held
#' against the business. None of those checks counts against a report: the
#' tax pages are kept apart from the statements, and a computation that does
#' not add up as read says the table was misread, not the accounts.
#'
#' @section Accounts in several documents:
#' Put the documents in one folder. The income statement may be in one of them
#' and the notes in others: a document with no income statement of its own is
#' taken to be the notes to one that has, and they are read as one.
#'
#' They are matched by company, as CVR number or name, and by period. Where a
#' document does not say whose it is, it goes with the accounts in its folder,
#' if they are all one company's; where it does not say for which period, by the
#' year in its file name or over its columns. So with several companies, give
#' each a folder, and with several years put the year in the file name, such as
#' `noter 2023.pdf`. A document that could belong to more than one is left by
#' itself and named in a warning. `documents` in `reports` lists what was put
#' together, and `file` and `page` say where each figure is from.
#'
#' Two documents that each have an income statement, such as the filed report
#' and the internal one, stay two reports. Notes go with the longer of them. A
#' line may be explained in the accounts and again in another document; both are
#' returned, so take one `file` at a time when adding up notes.
#'
#' @section Many reports:
#' A report with text in it takes about half a second: 40 took 21 seconds with
#' one process and 10 with eight, 360 took 40 with eight. With `cores` the files
#' are shared out between that many R processes, which needs the package mirai;
#' the result is the same. It takes some seconds to start them, so it does not
#' pay for a few files.
#' A single scanned file is the exception: its pages are shared out instead,
#' which pays at once, as a page takes a second or two to recognise.
#'
#' @section Scanned reports:
#' A scanned report, or one printed to PDF as an image, is a picture with no
#' words in it. With the package tesseract installed, with Danish, such pages
#' are recognised, on this machine. It takes a second or two a page, and only
#' those pages are recognised. RapidOCR, through the package reticulate, reads
#' scans better and faster; see [pdf_text()] for the choice of engine.
#'
#' That is done by [pdf_text()], for every page, once: keep what it gives, and
#' the recognition need not be done again. A digit read wrong
#' looks like any other, so a figure from such a page is no more to be trusted
#' than the checks make it: what does not add up is not verified. `ocr` in
#' `accounts` marks those figures, and `ocr_pages` in `reports` counts the pages.
#'
#' A page with a statement on it that does not add up is recognised again, in
#' up to four other ways: closer, as one column, in black and white, and as the
#' page lays itself out (with RapidOCR only closer, and in black and white). The reading where most adds up is kept, so a poor scan
#' takes longer. A minus that recognition lost is put back where a sum shows it
#' and so is a digit read as one that looks like it (see `corrected` in
#' [read_pdf_income()]). A dash that stands for nothing may be read as "-9" or
#' "-1": where a column worked out from others shows it (see the check
#' **columns agree**), a single digit among amounts is taken for one, and
#' where a line across holds with one figure read as it may have been, and
#' that figure alone, that is put right too.
#'
#' Internal accounts are often put together of both: pages printed from a
#' program, and pages scanned or pasted in as a picture. Each page is taken as
#' it is. A page whose words are only a heading, a stamp or a signature over a
#' table that is a picture is recognised too, and what is printed as text on it
#' is kept as it is; so is a page whose text is no text, a font without its
#' letters.
#'
#' What was recognised is kept for the session, so that reading the same file
#' again is quick. It is kept in the session's temporary folder and gone when R
#' closes, as the words of internal accounts are not to lie about. With
#' `options(cvrr.ocr_cache = "<folder>")` it is kept there between sessions,
#' and with `options(cvrr.ocr_cache = FALSE)` nothing is kept.
#'
#' Install it with `install.packages("tesseract")` and then
#' `tesseract::tesseract_download("dan")`, or for RapidOCR
#' `install.packages("reticulate")`.
#'
#' @section Elements:
#' `element` in `accounts` says what a line is in the Danish XBRL taxonomy,
#' such as `OtherExternalExpenses`, so that internal accounts, which have no
#' XBRL, can be put side by side with each other and with the filings. It is
#' told by the line's name, from a dictionary learned from public reports, where
#' both the print and the XBRL are to be had: what a line is called in many of
#' them, and which element the same amount is in the filing. It knows the names
#' more than one company uses. A line in a statement whose name it does not
#' know is asked of the taxonomy's own names, Danish and English, so that a
#' line no public report has may be named all the same; where a name is several
#' elements there, as "Anden gæld" is short and long term debt, the total the
#' line is under tells which, and the newest element is taken. The notes are
#' not asked of the taxonomy: there its names were wrong as often as right.
#'
#' A name that is not known as it stands is asked by the stems of its words
#' ("Øvrige tilgodehavender" is "Andre tilgodehavender"), and then as a known
#' name with a letter wrong, as a scan may give it. `element` is `NA` where
#' none of it tells.
#'
#' A name does not say whether a debt or a receivable is long or short term:
#' "Gæld til pengeinstitutter" is printed under both. The heading or the total
#' a line is under does, as "Langfristede gældsforpligtelser" or
#' "Omsætningsaktiver", and so does a line's own name; a note is the term of
#' the line it explains. The total is the one the line is added into, traced by
#' the amounts, and not the first after it: long term debt of one line with no
#' total of its own is no part of the short term debt below it. The headings
#' are in `under`, and a sum with no name of its own is named by its heading.
#'
#' Held against public reports it learned nothing from, it names 97 figures of
#' 100 in the statements and 77 of 100 in the notes, and 97 of 100 of them
#' right in both. A name is not a definition: hold `element` against the line
#' where it matters.
#'
#' @section The checks:
#' Within the statements:
#' * **income statement adds up**: the lines come to the result for the year.
#' * **balance sheet adds up**: assets and liabilities each come to their total.
#' * **assets equal liabilities**: the two totals are one amount.
#' * **cash flow adds up**: down to the cash at the end of the year.
#'
#' These three are told by this year's column. Where an earlier column does not
#' add up, the check says yes all the same and `detail` says which.
#'
#' * **notes add up**: the notes the statements refer to come to the amounts of
#'   their lines, or end in them. `detail` names those that do not, and those
#'   where no figures were found, which may be notes in words. A note that
#'   tells only a part of its line is named as a part of it, and is not
#'   against: the staff costs among the administration costs, under the
#'   line's own name and with less; what falls due after five years; or a
#'   note that is not half of its line, as the fee to the auditor. Nor is a
#'   note to a line of nothing. Where only this year's column of a note comes
#'   to its line, that column is reconciled and the others are not.
#'   A line with two notes, as the depreciation on intangible and tangible
#'   assets, is a line of each together.
#' * **notes add up in themselves**: each note by itself, whatever the
#'   statement says: a total in it, "i alt", at the end of the year, or with no
#'   name under a rule, is the sum of the lines above it, and what an asset is
#'   worth is its cost less its depreciation, with its write-ups. A total over
#'   parts with sums of their own, as the external costs over those of the
#'   premises, the cars and the office, is all of them; and a line named as at
#'   the end of the year that the total below takes in, as the stock taken off
#'   the goods for sale, is a line. As in the statements, this year's column
#'   is what counts; `detail` names the note and the total that is not, or that
#'   is not in an earlier column only.
#' * **columns agree**: a column worked out from the others is what they give.
#'   Internal accounts set the budget beside the year and the variance beside
#'   both, or the months or quarters beside the year: the variance is the one
#'   less the other, either way round, a per cent column is the variance over
#'   the one or the one over the other, and a total is the columns next to it.
#'   Such columns are found by their figures, in the statements and the notes,
#'   where three lines of four or more hold; no header has to say what they
#'   are. `detail` says what was found, or the lines where it does not hold.
#'   `NA` where no column follows from others, as in most published reports.
#'   A column worked out from others is `reconciled` where it holds on every
#'   line and they are reconciled, as a per cent column is that is never added.
#'
#' Between them:
#' * **cash as in the balance sheet**: the cash at the end of the cash flow is a
#'   line of the assets, by itself or less what is drawn on the bank: a line of
#'   the liabilities that makes up the difference in both years. In a report
#'   with the accounts of both group and parent it is asked of the one the cash
#'   flow is for.
#' * **equity as in the balance sheet**: the statement of changes in equity ends
#'   in the equity of the balance sheet, the group's in the group's and the
#'   parent's in the parent's.
#' * **assets in the balance sheet**: the carrying amount of each class in the
#'   fixed asset note is on another page of the report as well.
#'
#' Against the filing, asked only where `xbrl` has it:
#' * **result as filed**, **gross profit as filed**, **assets as filed** and
#'   **period as filed**: the same as in the XBRL filing for that company and
#'   year.
#'
#' Eighteen more tell what to look into, and do not count against a report:
#' * **result carried over**: the result for the year is in the cash flow or
#'   the statement of changes in equity. Where it is split between reserves
#'   there, it is not found as one amount.
#' * **gross profit is specified**: is there anything to show what gross profit
#'   is made up of, in the statement or in a note? Published accounts may leave
#'   that out; it is what internal ones are for.
#' * **depreciation agrees**: the year's charge in the fixed asset note is the
#'   one in the income statement, the cash flow or their notes. It is not where
#'   gains and losses on sales are in the same line.
#' * **last year as reported then**: where the report for the year before is
#'   read too, the figures for last year in this one are those it gave for its
#'   year. It says no where a statement ends elsewhere than it did, as the
#'   result or the total of assets restated since, or misread in either. Where
#'   only figures have been put on other lines and the statements end where
#'   they did, it says yes and `detail` names those lines. A year in
#'   thousands may be a thousand off one in kroner.
#' * **taxable income adds up**: the computation of taxable income ("Opgørelse
#'   af skattepligtig indkomst"), where the report has one, comes through what
#'   it adds and takes off to the taxable income, and begins at a line of the
#'   income statement: the result before tax where it says so, or another, as
#'   the operating result where a business works out its tax result from that.
#'   A taxable income in kroner printed only rounded down to a hundred adds
#'   up. See the tax pages above and `tax` below. In 68 internal reports read
#'   in 2026, 24 of 56 computations did not, as read.
#' * **tax at the rate**: the taxable income at the rate the computation names
#'   is the tax in it, or else a tax in the notes or the statement. Where no
#'   rate is named, the tax is the Danish 22 per cent of it, or the Greenlandic
#'   25 per cent, and up to 26.5 with the surcharge of 6 per cent on what was
#'   not paid on account. A loss carried forward, joint taxation or a deferred
#'   tax may well make it otherwise. The taxable income is rounded down to a
#'   hundred kroner first, so it may be that much off.
#' * **tax depreciation agrees**: the depreciation for tax is a line of a
#'   computation of taxable income: all of it, each pool, or each table of it,
#'   or what it is more or less than the depreciation in the accounts.
#' * **depreciation in the computation agrees**: the depreciation in the
#'   accounts that a computation of taxable income adds back is that of the
#'   income statement, its notes or the cash flow: one line of it, or the
#'   lines together. A computation may add up and still be of other figures,
#'   as a draft's.
#' * **deferred tax as in the balance sheet**: the deferred tax at the rate, in
#'   the table of what stands at one value in the accounts and another for tax,
#'   is the provision, or the asset, in the balance sheet.
#' * **change in deferred tax agrees**: the deferred tax of the year, in the
#'   note on the tax or the statement, is what the provision less the asset
#'   moved by in the balance sheet over the year; or, where a note shows how
#'   the provision moved from last year's amount, one of its lines, for the
#'   rest may have gone through the equity, come with a merger or followed a
#'   new rate. It is asked of any report with deferred tax, and needs no tax
#'   pages. Over 149 public reports it was asked of 49, and 44 agreed; in the
#'   other five the printed notes disagree with each other too, or a company
#'   was bought.
#'
#' And the statements against each other, as [check_cashflow()] and the
#' checks between the statements of [xbrl_accounts()] hold a filing. A cash
#' flow can add up and still be wrong, for an amount read onto the wrong line
#' leaves every total as it was; the rest of the report shows it. None of these
#' is an identity, so they are judged within 5 per cent of the larger amount,
#' and `detail` says which way a gap runs, for that tells a reason from a
#' mistake. A thousand apart is said to be a unit read wrong.
#' * **purchases as in the fixed asset note**: what the cash flow says was
#'   bought is what the note says was added. Less is a lease, or assets that
#'   came with a company bought; more is cash spent on what the note never
#'   received.
#' * **depreciation in the cash flow agrees**: what the cash flow adds back is
#'   the charge in the income statement.
#' * **inventories as in the balance sheet**: the change in the cash flow is
#'   the change between the two years of the balance sheet.
#' * **debt as in the balance sheet**: debt raised less repaid is what the
#'   long term debt, with the part of it due within a year, moved by; or with
#'   short term bank debt too. Borrowed more than owed is the one to look into:
#'   it is what a grant booked as a loan looks like.
#' * **capital as in the balance sheet**: a capital increase for cash is what
#'   the capital and the share premium moved by.
#' * **dividend as proposed**: the dividend paid is the one proposed at the
#'   end of last year.
#' * **equity carried forward**: last year's equity, the result for the year
#'   and at most three of what else the report shows moved it (the dividend,
#'   the capital, treasury shares, the lines of the statement of changes in
#'   equity) come to this year's. It needs no statement of changes in equity,
#'   which internal accounts often leave out. Over 149 public reports read in
#'   2026 it was asked of 123, and 114 agreed.
#' * **key figures as in the statements**: the table of several years
#'   ("Hoved- og nøgletal") has the amounts of the statements in this year and
#'   last, and in every year of it a ratio is what the amounts beside it give,
#'   and the change in cash what the three cash flows come to. `detail` names
#'   the row and the year. A ratio by another definition is not held against
#'   the usual one. See the section below.
#'
#' Each check that says no has the amount it is off by in `diff`, where it
#' can tell, and that over the total assets in `share`: a krone out and half
#' the balance sheet out are both a no. [pdf_review()] sorts them by cause and
#' size, with the pages to open.
#'
#' @section Key figures:
#' A management's review sets out the main amounts and ratios for five years.
#' Three of those years are in no statement of the report, so a report for 2023
#' has figures back to 2019. They are read into `key_figures`, one row per
#' figure and year; [pdf_extract()] with `"key_figures"` gives them tidy.
#'
#' What a row is needs no name known beforehand: one with the amounts of a line
#' of the statements in both years is that line, and takes its element from it.
#' A table that does not say whether it is in thousands or millions is in what
#' makes its rows lines of the statements. The three older years are held
#' against the ratios: the equity ratio printed for 2019 is the equity for 2019
#' over the total assets for 2019, or one of the three was misread or misprinted.
#' Over 360 public reports read in 2026, 55 had such a table, and the ones that
#' did not hold were misprints in the report every time they were looked up.
#'
#' @section What verified is:
#' `ok` is `NA` where there was nothing to ask. A report is `verified` if its
#' income statement adds up and no check that counts says no; look at the
#' others by hand.
#'
#' @param x What [pdf_text()] returned; or PDF files or folders, to be read
#'   first.
#' @param xbrl The filings to hold the reports against: what [read_reports()]
#'   or [read_xbrl()] returned, or a folder of XBRL files. `NULL` for none.
#' @param cores How many R processes to share the reports between. `1`, the
#'   default, uses only this session. See the section on many reports.
#' @param previous What `pdf_verify()` returned for earlier years, to hold
#'   each report's figures for last year against: `NULL` for none. A report
#'   for the year before read in the same run is used first. So last year's
#'   reports, verified once, need not be read again.
#'
#' @return An object of class `cvrr_pdf_accounts`, a list of tibbles:
#' \describe{
#'   \item{`reports`}{one row per report, as [read_pdf_reports()], with the
#'     `documents` it was read from, `verified`, the checks that said no in
#'     `failed`, how many of those that count said yes in `passed`, and for
#'     `income`, `balance`, `cash_flow` and `equity` whether it was found and
#'     adds up: `"adds up"`, `"adds up this year"` (an earlier column does not),
#'     `"does not add up"` or `"not found"`. `notes` is the
#'     number of notes read, `figures` the number of figures, `ocr_pages` the
#'     number of pages read by text recognition. `currency` is the currency
#'     the report says it is in (`"DKK"`, `"USD"`, `"EUR"`, ...): in a
#'     sentence on how it is presented, else over its columns, else in its text;
#'     `NA` where it says none. `unit` is what most figures of the statements
#'     were printed in, 1 or 1,000, and `value` is in units; 1,000,000 for a
#'     report in millions, whose figures are as printed and named in a warning.
#'     `group` says if it has the statements of a group, by the words over a
#'     column or by two statements of which the parent's holds its shares in
#'     subsidiaries; see `basis` in [pdf_extract()]. `why` is `"verified"`
#'     or why not, as [pdf_review()] tells it.}
#'   \item{`accounts`}{every statement and its notes, as [read_pdf_income()],
#'     with `statement` (`"income"`, `"assets"`, `"liabilities"`, `"cash flow"`
#'     or `"equity"`; for a note, the statement its line is in), `under` (the
#'     heading a line of a statement stands under, as "Kortfristede
#'     gældsforpligtelser", until the next sum; `NA` in the notes, which have
#'     `heading`), `basis` (`"parent"` or `"consolidated"`: by the words over the
#'     column, else by the balance sheet its amounts end in), `as_filed`: is the amount in the filing for the same year?,
#'     and `element`: what the line is in the Danish XBRL taxonomy, as far as
#'     its name tells. See the section on elements.}
#'   \item{`movements`}{the fixed asset note, as [read_pdf_movements()]}
#'   \item{`tax`}{the tax pages, one row per line and column, with the figures
#'     as printed. `kind` is `"computation"` (of taxable income),
#'     `"depreciation"` (for tax, pool by pool), `"deferred"` (the value in the
#'     accounts and for tax, the difference, and the tax of it), `"losses"`
#'     (carried forward) or `"personal"` (the owner's tax). `role` is
#'     `"start"` (the first line, as the result before tax), `"line"` (what is
#'     added or taken off), `"sum"`, `"end"` (what it comes to, as the taxable
#'     income) or `"tax"` (the tax at the rate after that; in the owner's tax,
#'     the taxes and what is paid). `rate` is the rate a figure is of the one
#'     it is worked out from, as 0.22 of the taxable income or 0.25 of the
#'     basis for depreciation, where it is one. `section` is the words over a
#'     part, as "Permanente forskelle"; `heading` the heading of the table, or
#'     of the note it stands in; `reconciled` that it adds up from its first
#'     line to its end. The lines are named as lines of the accounts, as
#'     "Indtægter af kapitalandele i dattervirksomheder", but they are no part
#'     of the statements or their notes: a note ends where a tax table begins,
#'     and a note that begins with the computation of taxable income is what
#'     comes after it, the tax at the rate and what is added to that.}
#'   \item{`key_figures`}{the main amounts and ratios of several years, one row
#'     per figure and year: `title`, `section` and `label` as printed, `table`
#'     and `line` (which table on the page, which row of it), `measure`
#'     (`"amount"`, `"ratio"` or `"number"`), `column`, `header`, `year`,
#'     `value` (amounts in units), `unit` and `step` (the last digit printed),
#'     `element`, `statement_line` (the line of the statements it is) and
#'     `agrees`: with the statements, or with the amounts beside it. `NA` where
#'     there was nothing to hold it against.}
#'   \item{`checks`}{one row per report and check: `check`, `ok`, `detail`,
#'     `diff` (what it is off by, where it can tell) and `share` (that over
#'     the total assets)}
#' }
#'
#' @seealso [pdf_text()], the step before; [pdf_extract()], the step after;
#'   [pdf_write()] to read it all in a workbook; [read_reports()] for the same
#'   from XBRL; [read_pdf_tables()] for what is in none of the statements.
#' @examples
#' \dontrun{
#' t <- pdf_text("internt")
#' a <- pdf_verify(t, xbrl = read_reports("materiale/xbrl"))
#' a                                    # what passed and what failed
#' pdf_review(a)                        # what failed, why, and where to look
#'
#' # Next year, with this year's verified reports to hold last year against
#' b <- pdf_verify(pdf_text("internt-2024"), previous = a)
#' pdf_extract(a, "income")
#' pdf_write(a, "regnskaber.xlsx")
#' }
#' @export
pdf_verify <- function(x, xbrl = NULL, cores = 1, previous = NULL) {
  if (is.character(x)) x <- pdf_text(x, cores)
  if (!inherits(x, "cvrr_pdf_text"))
    cli::cli_abort("{.arg x} must be what {.fn pdf_text} returned, or PDF files.")
  out <- read_pdf_accounts(NULL, xbrl, cores, text = x, previous = previous)
  class(out) <- c("cvrr_pdf_accounts", "list")
  out
}

# The route as one call, from files or from their text. For the package's own
# use and its tests; pdf_text() and pdf_verify() are the way in.
read_pdf_accounts <- function(path, xbrl = NULL, cores = 1, ocr = TRUE, all = FALSE, text = NULL,
                              previous = NULL) {
  if (!isTRUE(all) && !isFALSE(all)) cli::cli_abort("{.arg all} must be {.code TRUE} or {.code FALSE}.")
  if (!is.null(previous) && !inherits(previous, "cvrr_pdf_accounts"))
    cli::cli_abort("{.arg previous} must be what {.fn pdf_verify} returned for other years, or {.code NULL}.")
  facts <- .pdf_filed(xbrl)
  x <- .pdf_read(path, c("statements", "movements"), cores, ocr, all, text = text)
  accounts <- .pdf_income_table(x)
  tax <- .pdf_tax_table(x)
  key <- .pdf_key_rows(x)
  docs <- x$reports
  reports <- docs[docs$holds != "notes", ]
  reports <- tibble::as_tibble(reports[c("id", "cvr", "name", "period_start", "period_end",
                                         "report", "first_page", "last_page", "file")])
  of_doc <- split(seq_len(nrow(docs)), docs$id)
  reports$documents <- vapply(as.character(reports$id), function(i)
    paste(unique(basename(docs$file[of_doc[[i]]])), collapse = "; "), "", USE.NAMES = FALSE)
  reports$ocr_pages <- vapply(as.character(reports$id), function(i)
    as.integer(sum(docs$ocr[of_doc[[i]]])), 1L, USE.NAMES = FALSE)
  amounts <- x$amounts
  if (is.null(amounts)) amounts <- data.frame(report = integer(), page = integer(),
                                              value = numeric(), file = character())
  amounts$id <- docs$id[match(paste(amounts$file, amounts$report), paste(docs$file, docs$report))]

  # Plain data frames until the end: a tibble takes several times as long to
  # take rows out of, and it is done dozens of times for each report.
  accounts <- as.data.frame(accounts)
  tax <- as.data.frame(tax)
  accounts$as_filed <- rep(NA, nrow(accounts))
  # Across the columns: a misread figure put right, and the columns worked out
  # from others reconciled with them.
  accounts <- .pdf_columns_mend(accounts)
  accounts$element <- .pdf_elements(accounts)
  # Group or parent: a column over it says so, or two statements of which one
  # has the shares in subsidiaries and the other has not.
  basis <- .pdf_two_statements(accounts, .pdf_column_meaning(accounts$header, accounts$year, accounts$period_start,
                                                             accounts$period_end)$basis)
  accounts$basis <- basis
  x$movements <- .pdf_movements_judge(x$movements, accounts, basis)
  movements <- .pdf_movements_scale(as.data.frame(.pdf_movements_table(x)), accounts)
  movements <- .pdf_movements_name(movements, accounts, basis)
  key <- .pdf_key_work_out(.pdf_key_tie(key, accounts, reports), accounts)
  # Split once by report, and the filings by company: a run of 1,322 reports
  # would otherwise go through every table, and every fact filed, once for
  # each of them.
  ids <- as.character(reports$id)
  of <- function(d) split(seq_len(nrow(d)), factor(d$id, levels = ids))
  acc_of <- of(accounts)
  move_of <- of(movements)
  amount_of <- of(amounts)
  tax_of <- of(tax)
  key_of <- of(key)
  fact_of <- if (!is.null(facts)) split(seq_len(nrow(facts)), facts$cvr)
  # Last year's report: read in this run, or verified before and handed in as
  # `previous`, with ids of its own below nought.
  pool <- reports[c("id", "cvr", "period_end")]
  before_acc <- accounts[0, ]
  if (!is.null(previous) && nrow(previous$reports)) {
    p <- previous$reports[c("id", "cvr", "period_end")]
    p$id <- -abs(p$id)
    pool <- rbind(pool, p)
    before_acc <- as.data.frame(previous$accounts)
    before_acc$id <- -abs(before_acc$id)
  }
  before_of <- split(seq_len(nrow(before_acc)), before_acc$id)
  last_year <- function(i) {
    if (!length(i) || is.na(i)) return(accounts[0, ])
    if (i > 0) accounts[acc_of[[as.character(i)]], ] else before_acc[before_of[[as.character(i)]], ]
  }
  filed <- lapply(seq_len(nrow(reports)), function(k) {
    r <- reports[k, ]
    if (!is.na(r$cvr) && !is.null(fact_of[[r$cvr]])) .pdf_filing(facts[fact_of[[r$cvr]], ], r)
  })
  for (k in which(!vapply(filed, function(f) is.null(f$now), NA))) {
    i <- acc_of[[k]]
    i <- i[accounts$year[i] %in% as.integer(format(reports$period_end[k], "%Y"))]
    accounts$as_filed[i] <- .pdf_in(accounts$value[i], accounts$unit[i], filed[[k]]$now$value)
  }
  # Each report by itself, so that they can be shared between processes. It
  # takes some seconds to start those, and a hundred reports to make up for it.
  asked <- accounts[intersect(.PDF_CHECKED, names(accounts))]
  checks <- .run_portions(
    rep(1L, nrow(reports)),
    function(k) list(a = asked[acc_of[[k]], ], move = movements[move_of[[k]], ],
                     amounts = amounts[amount_of[[k]], ], r = reports[k, ], f = filed[[k]],
                     before = last_year(.pdf_year_before(pool, k)), tax = tax[tax_of[[k]], ],
                     key = key[key_of[[k]], ]),
    .pdf_checks_of, label = "Checking the reports", cores = if (nrow(reports) >= 100) cores else 1L,
    name = function(k) basename(reports$file[k]))
  checks <- if (length(checks)) {
    of_report <- rep(seq_len(nrow(reports)), each = length(.PDF_CHECKS))
    stack <- function(col) unlist(lapply(checks, `[[`, col), use.names = FALSE)
    tibble::tibble(reports[of_report, c("id", "cvr", "name", "period_end", "report")],
                   check = stack("check"), ok = stack("ok"), detail = stack("detail"),
                   diff = stack("diff"), share = stack("share"), unit_off = stack("unit_off"),
                   file = reports$file[of_report])
  } else
    tibble::tibble(id = integer(), cvr = character(), name = character(), period_end = as.Date(character()),
                   report = integer(), check = character(), ok = logical(),
                   detail = character(), diff = numeric(), share = numeric(), unit_off = logical(),
                   file = character())
  counts <- checks[!checks$check %in% .PDF_ADVICE, , drop = FALSE]
  count_of <- split(seq_len(nrow(counts)), factor(counts$id, levels = ids))
  each <- seq_len(nrow(reports))
  reports$verified <- vapply(each, function(k) {
    ok <- counts$ok[count_of[[k]]]
    isTRUE(ok[1]) && !any(ok %in% FALSE)
  }, NA)
  reports$failed <- vapply(each, function(k) {
    i <- count_of[[k]]
    no <- counts$check[i][counts$ok[i] %in% FALSE]
    if (length(no)) paste(no, collapse = ", ") else NA_character_
  }, "")
  reports$passed <- vapply(each, function(k) {
    ok <- counts$ok[count_of[[k]]]
    paste(sum(ok %in% TRUE), "of", sum(!is.na(ok)))
  }, "")
  # Each statement at a glance: found, and if so, does it add up?
  st_rows <- accounts[accounts$part == "statement", , drop = FALSE]
  st_of <- split(seq_len(nrow(st_rows)), factor(st_rows$id, levels = ids))
  state <- function(kinds) vapply(each, function(k) {
    x <- st_rows[st_of[[k]], , drop = FALSE]
    x <- x[x$statement %in% kinds, , drop = FALSE]
    # A scanned report read for its income statement only.
    if (!"income" %in% kinds && isTRUE(any(docs$focus[of_doc[[ids[k]]]]))) return("not read")
    if (!nrow(x)) return("not found")
    if (!all(kinds %in% x$statement)) return("does not add up")
    if (all(x$reconciled)) return("adds up")
    if (all(.pdf_this_year(x)$reconciled)) "adds up this year" else "does not add up"
  }, "")
  reports$income <- state("income")
  reports$balance <- state(c("assets", "liabilities"))
  reports$cash_flow <- state("cash flow")
  reports$equity <- state("equity")
  reports$notes <- vapply(each, function(k) {
    x <- accounts[acc_of[[k]], , drop = FALSE]
    x <- x[x$part == "note", , drop = FALSE]
    length(unique(paste(x$statement, x$explains, x$note)))
  }, 1L)
  reports$figures <- lengths(acc_of, use.names = FALSE)
  reports <- .pdf_report_money(reports, docs, accounts)
  reports$group <- reports$id %in% accounts$id[accounts$part %in% "statement" & basis == "consolidated"]
  # Why each report that is not verified is not: see pdf_review().
  reports$why <- attr(.pdf_review(reports, accounts, movements, tax, checks), "reports")$why
  tbl <- function(d) structure(d, class = c("tbl_df", "tbl", "data.frame"))
  list(reports = reports, accounts = tbl(accounts), movements = tbl(movements), tax = tbl(tax),
       key_figures = tbl(key), checks = checks)
}

# The checks, in the order they are shown. Those in .PDF_ADVICE tell what to
# look into and do not count against a report. The tax pages are among them:
# they are kept apart from the statements, and in 68 internal reports (2026)
# the computation of taxable income alone left 24 of 56 unverified, though an
# accountant's computation always adds up: what fails is the reading of it.
.PDF_CHECKS <- c("income statement adds up", "balance sheet adds up", "assets equal liabilities",
                 "cash flow adds up", "cash as in the balance sheet", "equity as in the balance sheet",
                 "result carried over", "notes add up", "notes add up in themselves", "columns agree",
                 "assets in the balance sheet",
                 "result as filed", "gross profit as filed", "assets as filed", "period as filed",
                 "gross profit is specified", "depreciation agrees", "last year as reported then",
                 "taxable income adds up", "tax at the rate", "tax depreciation agrees",
                 "depreciation in the computation agrees",
                 "deferred tax as in the balance sheet", "change in deferred tax agrees",
                 "purchases as in the fixed asset note", "depreciation in the cash flow agrees",
                 "inventories as in the balance sheet", "debt as in the balance sheet",
                 "capital as in the balance sheet", "dividend as proposed", "equity carried forward",
                 "key figures as in the statements")
.PDF_ADVICE <- c("result carried over", "gross profit is specified", "depreciation agrees", "taxable income adds up",
                 "last year as reported then", "tax at the rate", "tax depreciation agrees",
                 "depreciation in the computation agrees",
                 "deferred tax as in the balance sheet", "change in deferred tax agrees",
                 "purchases as in the fixed asset note", "depreciation in the cash flow agrees",
                 "inventories as in the balance sheet", "debt as in the balance sheet",
                 "capital as in the balance sheet", "dividend as proposed", "equity carried forward",
                 "key figures as in the statements")

# This year's column of a statement: the latest year over it, or the first.
.pdf_this_year <- function(s) {
  if (!nrow(s)) return(s)
  y <- s$year[!is.na(s$year)]
  s[if (length(y)) s$year %in% max(y) else s$column == min(s$column), ]
}

# This year's columns of each note.
.pdf_note_this_year <- function(n) {
  if (!nrow(n)) return(n)
  key <- paste(n$file, n$page, n$heading, n$note, n$explains)
  do.call(rbind, lapply(split(n, factor(key, unique(key))), .pdf_this_year))
}

# The first table of a statement: group and parent may each have one. One that
# goes over two pages is one table, with its lines numbered on overleaf.
.pdf_first_table <- function(s) {
  if (!nrow(s)) return(s)
  s <- s[s$file == s$file[1], , drop = FALSE]
  s[cumsum(.pdf_new_table(s$line)) == 0L, , drop = FALSE]
}

# Does a statement add up this year, and what of the other columns?
.pdf_adds_up <- function(s) {
  now <- all(.pdf_this_year(s)$reconciled)
  list(ok = nrow(s) > 0 && now,
       detail = if (nrow(s) && now && !all(s$reconciled)) "this year adds up, an earlier column does not" else NA)
}

# Cash at the end of a cash flow statement may be the cash of the balance sheet
# less what is drawn on the bank, or with the securities. The gap between the
# two is then one line of the balance sheet, a debt or an asset, this year and
# the year before. Which line, or NULL.
.pdf_cash_net <- function(cf, ast, lia) {
  end <- cf[cf$line == max(cf$line), ]
  k <- utils::head(sort(unique(end$column)), 2)
  end <- end$value[match(k, end$column)]
  # The lines of one side as a matrix, a row for each and the same columns.
  side <- function(d) {
    d <- d[d$role %in% "line", ]
    cols <- utils::head(sort(unique(d$column)), length(k))
    at <- unique(d$line)
    list(label = d$label[match(at, d$line)],
         v = vapply(cols, function(j) { v <- d$value[d$column == j][match(at, d$line[d$column == j])]; ifelse(is.na(v), 0, v) },
                    numeric(length(at))))
  }
  a <- side(ast)
  l <- side(lia)
  if (NCOL(a$v) < length(k) || NCOL(l$v) < length(k) || !length(a$label) || !length(l$label)) return(NULL)
  a$v <- matrix(a$v, ncol = length(k))
  l$v <- matrix(l$v, ncol = length(k))
  room <- if (any(c(cf$unit, ast$unit, lia$unit) == 1000)) 1001 else 1.01
  is_cash <- .says("likvid|cash|kasse|bank", tolower(a$label))
  own <- rbind(if (any(is_cash)) a$v[is_cash, , drop = FALSE], if (!any(is_cash)) rep(0, length(k)))
  fits <- function(m) which(rowSums(abs(m) >= 100) > 0 & rowSums(abs(m - rep(gap, each = nrow(m))) <= room) == length(k))
  for (i in seq_len(nrow(own))) {
    gap <- end - own[i, ]
    j <- fits(-abs(l$v))
    if (length(j)) return(paste("the cash less", dQuote(l$label[j[1]], FALSE)))
    j <- setdiff(fits(a$v), which(is_cash)[i])
    if (length(j)) return(paste("the cash and", dQuote(a$label[j[1]], FALSE)))
  }
  NULL
}

# What the checks look at in the accounts: taking rows out of fewer columns is
# half the work of a check.
.PDF_CHECKED <- c("id", "statement", "part", "level", "note", "heading", "explains", "line", "label", "role",
                  "column", "header", "year", "value", "unit", "reconciled", "page", "file", "element", "basis")

.pdf_checks_of <- function(x) do.call(.pdf_checks, x)

.pdf_checks <- function(a, move, amounts, r, f, before = NULL, tax = NULL, key = NULL) {
  check <- .PDF_CHECKS
  ok <- stats::setNames(rep(NA, length(check)), check)
  detail <- stats::setNames(rep(NA_character_, length(check)), check)
  # What a check that says no is off by, in kroner: x less the nearest of y.
  off <- stats::setNames(rep(NA_real_, length(check)), check)
  # And whether the two are a thousand apart: one of them was read in the
  # wrong unit, and the difference says nothing of the accounts.
  kilo <- stats::setNames(rep(FALSE, length(check)), check)
  gap <- function(x, y, what = NULL) {
    if (!length(y)) return(x)
    near_y <- y[which.min(abs(y - x))]
    if (!is.null(what)) kilo[what] <<- any(vapply(y, function(z) .pdf_thousand_apart(x, z), NA))
    x - near_y
  }
  kr <- function(x) paste(format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE), collapse = " / ")
  # Two amounts are one where they differ by less than the rounding of either.
  near <- function(x, ux, y, uy) abs(x - y) <= pmax(1.01, ifelse(ux == 1000 | uy == 1000, 501, 0))

  st <- a[a$part == "statement", ]
  # In a report with the accounts of both the group and the parent, each is
  # held against its own.
  if (is.null(st$basis)) st$basis <- rep("parent", nrow(st))
  first <- function(kind, whose = NULL) {
    s <- st[st$statement == kind, ]
    if (any(s$basis %in% whose)) s <- s[s$basis %in% whose, ]
    .pdf_first_table(s)
  }
  # The last line in the first column, this year's.
  total <- function(s) {
    if (!nrow(s)) return(NULL)
    s <- s[s$column == min(s$column), ]
    s[which.max(s$line), ]
  }
  s <- st[st$statement == "income", ]
  s1 <- first("income")
  s1 <- s1[s1$column == min(s$column, Inf), ]
  ast <- first("assets")
  lia <- first("liabilities")
  cf <- first("cash flow")
  eq <- first("equity")

  u <- .pdf_adds_up(s)
  ok["income statement adds up"] <- u$ok
  detail["income statement adds up"] <- if (!nrow(s)) "no income statement was found" else u$detail

  if (nrow(ast) || nrow(lia)) {
    ua <- .pdf_adds_up(ast)
    ul <- .pdf_adds_up(lia)
    ok["balance sheet adds up"] <- ua$ok && ul$ok
    detail["balance sheet adds up"] <- if (!nrow(ast)) "no assets were found" else if (!nrow(lia))
      "no liabilities were found" else if (!ua$ok && !ul$ok)
      "neither side adds up" else if (!ua$ok) "the assets do not add up" else
      if (!ul$ok) "the liabilities do not add up" else if (!is.na(ua$detail)) ua$detail else ul$detail
  }
  if (nrow(ast) && nrow(lia)) {
    x <- total(ast); y <- total(lia)
    ok["assets equal liabilities"] <- near(x$value, x$unit, y$value, y$unit)
    if (!ok["assets equal liabilities"])
      detail["assets equal liabilities"] <- paste(kr(x$value), "in assets,", kr(y$value), "in liabilities")
    if (!ok["assets equal liabilities"]) {
      off["assets equal liabilities"] <- x$value - y$value
      kilo["assets equal liabilities"] <- .pdf_thousand_apart(x$value, y$value)
    }
  }
  if (nrow(cf)) {
    u <- .pdf_adds_up(cf)
    ok["cash flow adds up"] <- u$ok
    detail["cash flow adds up"] <- u$detail
    x <- total(cf)
    its <- first("assets", x$basis)
    cash <- its[its$column == min(its$column, Inf) & .says("likvid|cash|kasse|bank", tolower(its$label)), ]
    if (nrow(its)) {
      # A company with no cash may leave the line out of the balance sheet.
      ok["cash as in the balance sheet"] <- if (x$value == 0 && !nrow(cash)) TRUE else
        any(near(abs(cash$value), cash$unit, abs(x$value), x$unit))
      net <- if (!ok["cash as in the balance sheet"]) .pdf_cash_net(cf, its, first("liabilities", x$basis))
      if (is.null(net) && !ok["cash as in the balance sheet"] && nrow(cash)) {
        # Or the report says under the statement what it ends in is made up of:
        # the cash less what is deposited, or drawn on the bank.
        own <- .pdf_note_this_year(a[a$part == "note" & a$statement == "cash flow" & a$reconciled &
                                       vapply(strsplit(as.character(a$explains), "; ", fixed = TRUE), function(e) x$label %in% e, NA), ])
        if (any(vapply(cash$value[cash$value != 0], function(v) any(near(own$value, own$unit, v, cash$unit[1])), NA)))
          net <- "the cash and more, as the report sets out"
      }
      if (!is.null(net)) {
        ok["cash as in the balance sheet"] <- TRUE
        detail["cash as in the balance sheet"] <- net
      }
      if (!ok["cash as in the balance sheet"]) off["cash as in the balance sheet"] <- gap(abs(x$value), abs(cash$value), "cash as in the balance sheet")
      if (!ok["cash as in the balance sheet"])
        detail["cash as in the balance sheet"] <- paste(kr(x$value), "at the end of the cash flow,",
                                                       if (nrow(cash)) kr(cash$value) else "no cash", "in the balance sheet")
    }
  }
  for (whose in unique(st$basis[st$statement == "equity"])) {
    what <- "equity as in the balance sheet"
    s <- first("liabilities", whose)
    own <- s[s$column == min(s$column, Inf) &
               .says("^\\W*(egenkapital|equity|total equity)( i ?alt)?\\W*$", tolower(s$label)), ]
    if (!nrow(own) || isFALSE(ok[[what]])) next
    # The last line of the statement of changes, in any of its columns: the total
    # is one of them, and which one is not always the last.
    end <- first("equity", whose)
    end <- end[end$line == max(end$line), ]
    # With no column of totals, the columns together.
    ok[what] <- any(near(end$value, end$unit, own$value[1], own$unit[1])) ||
      near(sum(end$value), max(end$unit), own$value[1], own$unit[1])
    if (ok[[what]]) next
    off[what] <- gap(own$value[1], c(end$value, sum(end$value)), what)
    detail[what] <- paste(kr(own$value[1]), "in the balance sheet,", kr(end$value), "at the end of the statement of changes")
  }
  if (nrow(s1) && (nrow(cf) || nrow(eq))) {
    res <- do.call(rbind, lapply(unique(st$basis[st$statement == "income"]), function(b) total(first("income", b))))
    later <- rbind(cf, eq)
    ok["result carried over"] <- any(vapply(seq_len(nrow(res)), function(i)
      any(near(abs(later$value), later$unit, abs(res$value[i]), res$unit[i])), NA))
    if (!ok["result carried over"])
      detail["result carried over"] <- paste(kr(res$value), "in the income statement is not in",
                                            paste(c(if (nrow(cf)) "the cash flow", if (nrow(eq)) "the statement of changes in equity"), collapse = " or "))
  }

  # Notes to every statement: those it refers to by number.
  n <- a[a$part == "note", ]
  bad <- if (nrow(n)) .pdf_note_totals(n, r$period_end)
  ref <- unique(st[!is.na(st$note), c("label", "note")])
  if (nrow(ref)) {
    # A table of the companies held, with where they live, the share of each
    # and its own equity and result, specifies no line of this report.
    note <- paste(n$page, n$heading, n$note)
    over <- tolower(n$header)
    others <- note %in% note[.says("ejerandel|stemmeandel|hjemsted|ownership|voting", over)] |
      (note %in% note[.says("egenkapital|equity", over)] & note %in% note[.says("resultat|result|profit", over)])
    # The lines each figure of the notes explains, and those of line k.
    lines_of <- strsplit(as.character(n$explains), "; ", fixed = TRUE)
    notes_to <- function(k) vapply(lines_of, function(e) ref$label[k] %in% e, NA) & !others
    keys <- .pdf_label_key(n$label)
    # A note read as part of another may still be the one the line points to.
    tied <- ref$label %in% .pdf_explained(n$explains[n$reconciled])
    read <- ref$label %in% .pdf_explained(n$explains[!others])
    listed <- ref$label %in% .pdf_explained(n$explains[others]) & !read & !tied
    # A line of nothing this year has nothing to tie: its note tells what there
    # was before.
    now <- do.call(rbind, lapply(split(st, st$statement), .pdf_this_year))
    live <- unique(now$label[now$value != 0])
    none <- !ref$label %in% live
    read <- read & !none
    here <- n[!others, ]
    here <- .pdf_note_this_year(here)
    # A note with a line for each of the lines that point to it, as interest
    # received and interest paid, ends in what they come to together; or it has
    # the amount of the line on a line of its own, too large to be there by
    # chance. Not as a total that is not what stands above it.
    void <- attr(bad, "where")
    here <- here[!paste(here$file, here$page, here$heading, here$note, here$explains, here$line) %in%
                   paste(void$key, void$line), ]
    held <- function(k) {
      v <- unique(now$value[now$label == ref$label[k] & now$note %in% ref$note[k] & now$value != 0])
      its <- here[vapply(strsplit(as.character(here$explains), "; ", fixed = TRUE), function(e) ref$label[k] %in% e, NA), ]
      if (!length(v) || !nrow(its)) return(FALSE)
      unit <- max(now$unit[now$label == ref$label[k]], its$unit)
      if (any(abs(v) >= 1000 * unit & vapply(v, function(x) any(abs(abs(its$value) - abs(x)) <= unit), NA))) return(TRUE)
      with <- now[now$note %in% ref$note[k], ]
      with <- with[with$column == min(with$column) & !duplicated(paste(with$statement, with$label)), ]
      nrow(with) > 1 && any(its$role == "sum" & its$value != 0 & abs(abs(its$value) - abs(sum(with$value))) <= unit * nrow(with))
    }
    tied <- tied | (read & !tied & vapply(seq_len(nrow(ref)), held, NA))
    # A note on staff costs under the administration costs tells what of them
    # is staff: a line of the note under the same name, and less than it. The
    # others of it are the staff of the other lines, by name.
    named <- .pdf_label_key(now$label)
    part <- read & !tied & vapply(seq_len(nrow(ref)), function(k) {
      its <- notes_to(k)
      mine <- n[its, ]
      whole <- abs(st$value[st$label == ref$label[k]][1])
      same <- keys[its] == .pdf_label_key(ref$label[k]) & nzchar(keys[its])
      # Or a share of it: what falls due after five years.
      share <- grepl("^\\W*(heraf|hvoraf|of which|andel)\\b|forfalder efter|falls due after", tolower(mine$label))
      # Or a note on a small part, as the fee to the auditor under the
      # external costs: all it has is not half of the line.
      small <- all(abs(mine$value) <= whole / 2, na.rm = TRUE)
      small || any((same | share) & abs(mine$value) < whole & mine$value != 0, na.rm = TRUE) &&
        (all(abs(mine$value) < whole, na.rm = TRUE) || any(same) && any(!same & keys[its] %in% named))
    }, NA)
    if (any(read & !part)) ok["notes add up"] <- all(tied[read & !part])
    # Off by: the line less the nearest amount of its note this year, the
    # largest of those that do not come to their line.
    wrong <- which(read & !tied & !part)
    if (length(wrong)) {
      by <- vapply(wrong, function(k) {
        line <- st$value[st$label == ref$label[k] & !is.na(st$value)]
        mine <- .pdf_this_year(n[notes_to(k), ])
        v <- mine$value[!is.na(mine$value)]
        if (!length(line) || !length(v)) return(NA_real_)
        gap(abs(line[1]), abs(v), "notes add up")
      }, 0)
      if (any(!is.na(by))) off["notes add up"] <- by[which.max(abs(by))]
    }
    say <- function(i, what) if (any(i))
      paste0(what, paste0(ref$label[i], " (note ", ref$note[i], ")", collapse = "; "))
    d <- c(say(read & !tied & !part, "another amount: "), say(part, "a part of it: "),
           say(listed, "about the companies held: "), say(!read & !none & !listed, "no figures found: "))
    if (length(d)) detail["notes add up"] <- paste(d, collapse = ". ")
  }
  # Each note by itself: its totals are what stands above them, this year.
  if (!is.null(bad)) {
    ok["notes add up in themselves"] <- !length(bad)
    earlier <- attr(bad, "earlier")
    if (length(bad)) detail["notes add up in themselves"] <- paste(bad, collapse = "; ") else
      if (length(earlier)) detail["notes add up in themselves"] <-
        paste("this year adds up, an earlier column does not:", paste(earlier, collapse = "; "))
  }
  # Across: a column worked out from others, as the variance from the budget.
  cw <- .pdf_columns_agree(a)
  if (!is.null(cw)) {
    ok["columns agree"] <- cw$ok
    detail["columns agree"] <- cw$detail
  }
  # The tax tables, held against the statements.
  tc <- .pdf_tax_checks(tax, a, near, kr)
  ok[names(tc$ok)] <- tc$ok
  detail[names(tc$detail)] <- tc$detail
  gross <- which(grepl("^\\W*(brutto(fortjeneste|resultat|avance)|gross (profit|result|margin|loss))", tolower(s1$label)))[1]
  if (!is.na(gross)) {
    g <- s1[gross, ]
    ok["gross profit is specified"] <- g$role == "sum" || g$label %in% .pdf_explained(n$explains[n$reconciled])
    if (!ok["gross profit is specified"]) detail["gross profit is specified"] <- "the report begins with it and has no note to it"
  }
  if (nrow(move)) {
    carry <- move[move$layer == "carrying" & move$item == "closing" & move$value != 0, ]
    if (nrow(carry)) {
      # On another page; in another document perhaps in other units.
      is_in <- function(v, i) {
        here <- amounts$file == carry$file[i]
        any(abs(amounts$value[!here | amounts$page != carry$page[i]] - abs(v)) <= 1.5) ||
          any(abs(amounts$value[!here] * 1000 - abs(v)) <= 501) ||
          any(abs(amounts$value[!here] - abs(v) * 1000) <= 501)
      }
      amount <- carry$value / carry$unit
      seen <- vapply(seq_len(nrow(carry)), function(i) is_in(amount[i], i), NA)
      if (is.null(carry$basis)) carry$basis <- rep("parent", nrow(carry))
      # The intangible assets may be one line in the balance sheet, whatever of
      # them stands by itself somewhere else.
      for (g in split(seq_along(amount), paste(carry$basis, carry$category)))
        if (!all(seen[g]) && length(g) > 1 && is_in(sum(amount[g]), g[1])) seen[g] <- TRUE
      # So may ships and equipment, and a class with one of a few thousand,
      # whose small figure is on some page.
      for (g in split(seq_along(amount), carry$basis)) {
        out <- g[!seen[g]]
        rest <- sum(amount[out])
        if (length(out) > 1 && is_in(rest, g[1])) seen[g] <- TRUE
        small <- g[seen[g] & abs(amount[g]) < 100]
        if (!all(seen[g]) && abs(rest) >= 10 && any(vapply(small, function(i) is_in(rest + amount[i], g[1]), NA)))
          seen[g] <- TRUE
      }
      ok["assets in the balance sheet"] <- all(seen)
      if (!all(seen)) detail["assets in the balance sheet"] <- paste(unique(carry$heading[!seen]), collapse = "; ")
    }
    # Of the parent, or of the group, not of both together.
    charge <- move$item == "charge"
    charge <- tapply(abs(move$value[charge]), move$basis[charge], sum)
    charge <- charge[order(names(charge) != "parent")]
    d <- a[a$statement %in% c("income", "cash flow") &
             grepl("afskriv|nedskriv|depreciation|amorti", tolower(a$label)) & a$value != 0, ]
    charge <- charge[charge > 0]
    if (nrow(d) && length(charge)) {
      room <- max(d$unit, move$unit) * 1.5 + 1
      apart <- abs(outer(abs(d$value), as.vector(charge), "-"))
      ok["depreciation agrees"] <- any(apart <= room)
      if (!ok["depreciation agrees"]) {
        charge <- charge[[which.min(apply(apart, 2, min))]]
        off["depreciation agrees"] <- gap(charge, abs(d$value), "depreciation agrees")
        detail["depreciation agrees"] <- paste(kr(charge), "in the note,", kr(abs(d$value[1])), "in the statement")
      }
    }
  }
  if (!is.null(f$now)) {
    same <- function(line, names, what) {
      v <- f$now$value[grepl(names, f$now$element)]
      if (is.null(line) || !length(v) || !nrow(line)) return()
      hit <- .pdf_in(line$value[1], line$unit[1], v, sign = TRUE)
      ok[what] <<- hit
      if (isFALSE(hit)) off[what] <<- gap(line$value[1], v, what)
      if (!isTRUE(hit)) detail[what] <<- paste(kr(line$value[1]), "here,", kr(unique(v)), "filed")
    }
    if (nrow(s1)) same(s1[nrow(s1), ], "^ProfitLoss$", "result as filed")
    if (!is.na(gross)) same(s1[gross, ], "^Gross(ProfitLoss|Result)$", "gross profit as filed")
    same(total(ast), "^Assets$", "assets as filed")
  }
  if (length(f$start) && !is.na(r$period_start)) {
    ok["period as filed"] <- r$period_start %in% f$start
    if (!ok["period as filed"]) detail["period as filed"] <- paste(r$period_start, "here,", paste(f$start, collapse = " / "), "filed")
  }
  # Last year here, and that year in the report for it.
  if (!is.null(before) && nrow(before)) {
    y <- as.integer(format(r$period_end, "%Y")) - 1L
    then <- .pdf_this_year(before[before$part == "statement", ])
    here <- st[st$year %in% y, ]
    kt <- paste(then$statement, .pdf_label_key(then$label))
    kh <- paste(here$statement, .pdf_label_key(here$label))
    # A name twice in a statement says nothing of which is which.
    one <- function(k) k[!k %in% k[duplicated(k)]]
    both <- intersect(one(kt), one(kh))
    if (length(both) >= 3) {
      x <- here[match(both, kh), ]
      z <- then[match(both, kt), ]
      # A year in thousands may be cut, not rounded, from the one in kroner.
      cut <- function(p, up, q, uq) abs(abs(p) - abs(q)) <= pmax(1.01, ifelse(up != uq, 999, ifelse(up == 1000, 501, 0)))
      same <- cut(x$value, x$unit, z$value, z$unit)
      # Last year's figures are often put on other lines the year after. That
      # is no error while each statement still ends where it did.
      last <- function(s) s[order(s$statement, -s$line), ][!duplicated(s$statement[order(s$statement, -s$line)]), ]
      eh <- last(here)
      et <- last(then)
      et <- et[match(eh$statement, et$statement), ]
      keep <- !is.na(et$value)
      ends <- cut(eh$value[keep], eh$unit[keep], et$value[keep], et$unit[keep])
      ok["last year as reported then"] <- all(ends)
      if (!all(ends)) off["last year as reported then"] <- {
        d <- eh$value[keep][!ends] - et$value[keep][!ends]
        d[which.max(abs(d))]
      }
      moved <- utils::head(which(!same), 5)
      what <- sprintf("%s: %s, then %s", x$label[moved], vapply(x$value[moved], kr, ""), vapply(z$value[moved], kr, ""))
      if (!all(ends)) {
        detail["last year as reported then"] <- paste(utils::head(c(
          paste0(eh$label[keep][!ends], ": ", vapply(eh$value[keep][!ends], kr, ""), ", then ",
                 vapply(et$value[keep][!ends], kr, "")),
          what), 5), collapse = "; ")
      } else if (!all(same)) {
        detail["last year as reported then"] <- paste0("put on other lines: ", paste(what, collapse = "; "))
      }
    }
  }
  # The statements against each other, as the filings are held.
  tie <- .pdf_tie_checks(a, move, kr)
  ok[names(tie$ok)] <- tie$ok
  detail[names(tie$detail)] <- tie$detail
  off[names(tie$diff)] <- tie$diff
  kilo[names(tie$thousand)] <- tie$thousand
  # And the figures of five years, against the statements and each other.
  kc <- .pdf_key_check(key)
  ok["key figures as in the statements"] <- kc$ok
  detail["key figures as in the statements"] <- kc$detail
  # How much it matters: what a check is off by, over the total assets. A
  # krone off and half the balance sheet off are both a no. The total is the
  # largest amount of the assets this year, which it is wherever they add up;
  # their last line was not always it, and 149 public reports had shares of 8.
  v <- abs(.pdf_this_year(ast)$value)
  size <- if (length(v) && any(!is.na(v))) max(v, na.rm = TRUE) else NA_real_
  share <- if (isTRUE(size > 0)) abs(off) / size else rep(NA_real_, length(off))
  # A thousand apart is a unit read wrong, and its size no size of anything.
  share[kilo] <- NA
  data.frame(check = check, ok = unname(ok), detail = unname(detail),
             diff = unname(off), share = unname(round(share, 4)), unit_off = unname(kilo & ok %in% FALSE))
}

# Is each amount one of the filed ones? To the thousand where either is.
.pdf_in <- function(v, unit, filed, sign = FALSE) {
  if (!length(v)) return(logical())
  if (!sign) { v <- abs(v); filed <- abs(filed) }
  room <- ifelse(filed %% 1000 == 0 & filed != 0, 501, 1.01)
  out <- vapply(seq_along(v), function(i)
    any(abs(filed - v[i]) <= pmax(room, if (unit[i] == 1000) 501 else 0)), NA)
  ifelse(v == 0, NA, out)
}

# The facts of the filings, whatever form they were given in.
.pdf_filed <- function(xbrl, call = parent.frame()) {
  if (is.null(xbrl)) return(NULL)
  force(call)
  if (is.character(xbrl)) xbrl <- read_xbrl(xbrl)
  f <- if (is.data.frame(xbrl)) xbrl else if (is.list(xbrl)) xbrl$facts
  need <- c("cvr", "period_start", "period_end", "elementid", "enddate", "value")
  if (!is.data.frame(f) || !all(need %in% names(f)))
    cli::cli_abort(c("{.arg xbrl} must be what {.fn read_reports} or {.fn read_xbrl} returned, or a folder of XBRL files.",
                     "i" = "It needs the columns {.field {need}}."), call = call)
  f <- as.data.frame(f)[need]
  f$element <- sub("^.*[:_]", "", f$elementid)
  f
}

# Those of one company and year.
.pdf_filing <- function(facts, r) {
  if (is.null(facts) || is.na(r$cvr) || is.na(r$period_end)) return(NULL)
  i <- which(facts$cvr == r$cvr & as.Date(facts$period_end) == r$period_end)
  if (!length(i)) return(NULL)
  f <- facts[i, ]
  now <- f[!is.na(f$value) & (is.na(f$enddate) | as.Date(f$enddate) == r$period_end), ]
  list(now = if (nrow(now)) now, start = unique(stats::na.omit(as.Date(f$period_start))))
}

# The lines notes explain: one note may name several, with "; " between.
.pdf_explained <- function(x) {
  x <- as.character(x)
  unique(unlist(strsplit(x[!is.na(x)], "; ", fixed = TRUE)))
}

# The report of the same company for the year before, if it is read too.
.pdf_year_before <- function(reports, k) {
  r <- reports[k, ]
  if (is.na(r$cvr) || is.na(r$period_end)) return(integer())
  gap <- as.numeric(r$period_end - reports$period_end)
  i <- which(reports$cvr %in% r$cvr & gap >= 330 & gap <= 400)
  reports$id[i][1]
}


# The totals of each note that are not what stands above them, by note and
# line, or NULL where no note has a total. A total is a line "i alt", at the
# end of the year, what an asset is worth, or one with no name under a rule.
# It is the sum of the lines since the total before, or, for what an asset is
# worth, its cost less its depreciation, and with its write-ups, at the date.
# A total over parts that each have a sum of their own, as the external costs
# over the costs of the premises, of the cars and of the office, is all the
# lines above it, or those sums. A line named as a total that is not what
# stands above it, but that the total below it takes in, is a line of that
# one: the stock at the end of the year, taken off the goods for sale.
#
# Only this year's column counts, as in the statements: the latest year over
# the note, or the first column. Totals that do not add up in an earlier
# column alone are in attr(, "earlier"); where those of this year stand, by
# note, line and column, in attr(, "where"). `end` is the last day of the
# accounting year. Over the 149 public reports,
# holding a note to this year's column moved three notes and one report; over
# 68 internal reports (2026) it moved none.
.pdf_note_totals <- function(n, end = NA) {
  n <- as.data.frame(n)
  key <- paste(n$file, n$page, n$heading, n$note, n$explains)
  keep <- !duplicated(cbind(key, n$line, n$column))
  n <- n[keep, , drop = FALSE]
  key <- key[keep]
  dates <- paste0("ultimo|primo|[0-9]{1,2}\\.? ?(jan|feb|mar|apr|maj|jun|jul|aug|sep|okt|nov|dec)|",
                  "[0-9]{1,2}/[0-9]{1,2}|[0-9]{2}\\.[0-9]{2}\\.|ved .rets (begyndelse|slutning)")
  any_total <- FALSE
  found <- lapply(split(seq_len(nrow(n)), key), function(i) {
    b <- n[i, , drop = FALSE]
    years <- b$year[!is.na(b$year)]
    now <- if (length(years)) unique(b$column[b$year %in% max(years)]) else min(b$column)
    lines <- sort(unique(b$line))
    at <- match(lines, b$line)
    lab <- b$label[at]
    low <- tolower(lab)
    role <- b$role[at]
    # A sentence with an amount in it is not a total.
    prose <- grepl("indg.r med|udg.r|svarende til|\\bp.$", low) | nchar(lab) > 70
    worth <- grepl("regnskabsm|bogf.rt|carrying", low)
    # A movement in the year is no total, though it names the end of it.
    move <- grepl("^\\W*(\u00e6ndring|\u00e5rets|effekt|regulering|tilgang|afgang|overf\u00f8r)", low)
    total <- (grepl("\\bi ?alt\\b|total|ultimo|saldo", low) | .pdf_at_year_end(low, end) | !nzchar(trimws(lab)) | worth) &
      !prose & !move
    total[1] <- FALSE
    if (!any(total)) return(NULL)
    any_total <<- TRUE
    stamp <- grepl(dates, low) & !worth
    tot <- which(total)
    # The columns each total does not add up in.
    off <- vector("list", length(tot))
    for (c in unique(b$column)) {
      v <- b$value[b$column == c][match(lines, b$line[b$column == c])]
      bad <- integer()
      alone <- integer()
      part <- integer()
      for (k in tot) {
        if (is.na(v[k])) next
        # A sum the table already found is right; it may still tell which
        # line above it, named as a total, is a part of it.
        proven <- role[k] == "sum"
        # A rate in per cent beside the amount is no part of it.
        room <- max(c(2, 2 * b$unit, 1e-4 * abs(v[k])), na.rm = TRUE)
        near <- function(j, x = v[j]) length(j) > 0 && abs(abs(sum(x, na.rm = TRUE)) - abs(v[k])) <= room * length(j)
        above <- seq_len(k - 1)
        prev <- max(c(0, tot[tot < k]))
        seg <- above[above > prev]
        if (near(seg)) next
        # Over parts with sums of their own: all the lines above, or the sums.
        plain <- above[!total[above] & role[above] != "sum"]
        sums <- above[(total[above] | role[above] == "sum") & !worth[above] & !above %in% bad]
        if (length(plain) > length(seg) && near(plain)) next
        if (length(sums) > 1 && near(sums)) next
        # A total above that did not hold, taken in as a line of this one, of
        # either sign, as the stock at the end is taken off.
        if (length(bad)) {
          seg2 <- above[above > max(c(0, setdiff(tot[tot < k], bad)))]
          inn <- intersect(bad, seg2)
          if (length(inn)) {
            x <- v[seg2]
            j <- match(inn, seg2)
            x[j] <- -x[j]
            if (near(seg2) || near(seg2, x)) { part <- c(part, inn); next }
          }
        }
        # Right under another total, a total is what the totals above come to:
        # cost less depreciation, where the line has lost its name.
        w <- worth[k] || (!length(seg) && prev > 0)
        if (w && v[k] == 0) next
        live <- seq_along(lines) < k & !is.na(v) & v != 0
        pool <- unique(c(utils::tail(which(stamp & live), 6), utils::tail(which((total | role == "sum") & live), 4)))
        held <- FALSE
        if (w) for (m in seq_len(min(3, length(pool)))) {
          sg <- as.matrix(expand.grid(rep(list(c(1, -1)), m)))
          for (cmb in utils::combn(pool, m, simplify = FALSE))
            if (isTRUE(any(abs(abs(sg %*% v[cmb]) - abs(v[k])) <= room * m))) {
              held <- TRUE
              part <- c(part, intersect(cmb, alone))
              break
            }
          if (held) break
        }
        if (!held && !proven) {
          bad <- c(bad, k)
          if (!length(seg) && prev > 0) alone <- c(alone, k)
        }
      }
      for (k in setdiff(bad, part)) off[[match(k, tot)]] <- c(off[[match(k, tot)]], c)
    }
    say <- function(wrong) if (any(wrong))
      paste0("note ", b$note[1], " ", b$heading[1], ": ",
             paste(ifelse(nzchar(lab[tot[wrong]]), lab[tot[wrong]], "(the total)"), collapse = ", "))
    hit <- vapply(off, function(o) any(o %in% now), NA)
    where <- if (any(hit)) data.frame(key = key[i][1], line = lines[tot[hit]],
                                      column = vapply(off[hit], function(o) o[o %in% now][1], 1L),
                                      label = lab[tot[hit]], stringsAsFactors = FALSE)
    list(now = say(hit), earlier = say(vapply(off, function(o) length(o) > 0 && !any(o %in% now), NA)),
         where = where)
  })
  if (!any_total) return(NULL)
  bad <- unique(as.character(unlist(lapply(found, `[[`, "now"))))
  attr(bad, "earlier") <- unique(as.character(unlist(lapply(found, `[[`, "earlier"))))
  attr(bad, "where") <- do.call(rbind, lapply(found, `[[`, "where"))
  bad
}


#' @export
print.cvrr_pdf_accounts <- function(x, ...) {
  r <- x$reports
  cat(sprintf("%d report%s, %d verified.\n", nrow(r), if (nrow(r) == 1) "" else "s", sum(r$verified %in% TRUE)))
  # With many reports, what they have in common before any one of them: why
  # those not verified are not, and which checks say no most often.
  if ("why" %in% names(r) && any(r$why != "verified")) {
    w <- table(factor(r$why[r$why != "verified"],
                      c("small", "material", "unknown size", "scan", "not found")))
    w <- w[w > 0]
    cat("Not verified:", paste(w, names(w), collapse = ", "), "\n")
  }
  if (nrow(r) > 20 && !is.null(x$checks) && nrow(x$checks)) {
    no <- x$checks$check[x$checks$ok %in% FALSE & !x$checks$check %in% .PDF_ADVICE]
    if (length(no)) {
      top <- utils::head(sort(table(no), decreasing = TRUE), 5)
      cat("Said no most often:", paste0(names(top), " (", top, ")", collapse = ", "), "\n")
    }
  }
  if (nrow(r)) {
    short <- function(z, n) ifelse(is.na(z), "", ifelse(nchar(z) > n, paste0(substr(z, 1, n - 1), "\u2026"), z))
    shown <- data.frame(name = short(r$name, 28), year_end = format(r$period_end),
                        income = r$income, balance = r$balance, cash_flow = r$cash_flow,
                        equity = r$equity, verified = r$verified,
                        why = if ("why" %in% names(r)) ifelse(r$why == "verified", "", r$why) else "",
                        failed = short(r$failed, 40),
                        check.names = FALSE, stringsAsFactors = FALSE)
    print(utils::head(shown, 20), row.names = FALSE)
    if (nrow(r) > 20) cli::cli_text(cli::col_grey("... and {nrow(r) - 20} more: see {.field reports}."))
  }
  cli::cli_text(cli::col_grey("What to look at: {.code pdf_review(x)}. Next: {.code pdf_extract(x, \"income\")}."))
  invisible(x)
}

# What a report is in: its currency, the unit of its figures, and whether it
# has the accounts of a group beside the parent's. The currency and the unit
# said are read off the words of the report (.pdf_currency()); the unit is the
# one most of the statements' figures were read in, which is what `value` was
# multiplied by. A report in millions is read as if in units: the readers know
# kroner and thousands, and say so rather than multiply by a guess.
.pdf_report_money <- function(reports, docs, accounts) {
  each <- function(col, i) {
    v <- docs[[col]][docs$id == i & !docs$holds %in% "notes"]
    v <- v[!is.na(v)]
    if (length(v)) v[1] else NA
  }
  reports$currency <- vapply(reports$id, function(i) as.character(each("currency", i)), "")
  said <- vapply(reports$id, function(i) as.numeric(each("unit_said", i)), 0)
  st <- accounts[accounts$part %in% "statement", c("id", "unit", "header", "year",
                                                    "period_start", "period_end"), drop = FALSE]
  unit_of <- split(st$unit, factor(st$id, levels = reports$id))
  reports$unit <- vapply(unit_of, function(u)
    if (length(u)) as.numeric(names(which.max(table(u)))) else NA_real_, 0, USE.NAMES = FALSE)
  millions <- said %in% 1e6
  reports$unit[millions] <- 1e6
  if (any(millions))
    cli::cli_warn(c(
      "{sum(millions)} report{?s} {?is/are} in millions: {.file {basename(reports$file[millions])}}.",
      "i" = "Their figures are as printed, in millions, and not in units: see {.field unit} in {.field reports}."))
  reports
}


# A fixed asset note read in kroner that is in thousands. Its sums hold in
# either unit, so only the balance sheet tells: where none of its carrying
# amounts is a line of the assets, and most of them are when multiplied by a
# thousand, the note is in thousands. Of 149 public reports read in 2026, 97
# had a fixed asset note and three were such; held against the cash flow, one
# of them said 4.314 bought where 4.314.000 was. "assets in the balance sheet" let them through, as it
# allows a thousand between documents.
# The reports put right are in attr(, "rescaled"), for measuring.
.pdf_movements_scale <- function(movements, accounts) {
  attr(movements, "rescaled") <- integer()
  if (!nrow(movements) || !nrow(accounts)) return(movements)
  done <- integer()
  bs <- accounts[accounts$part %in% "statement" & accounts$statement %in% "assets" & !is.na(accounts$value), ,
                 drop = FALSE]
  for (i in unique(movements$id[movements$unit %in% 1])) {
    m <- which(movements$id == i)
    c <- abs(movements$value[m][movements$layer[m] %in% "carrying" & movements$item[m] %in% "closing" &
                                  movements$value[m] != 0])
    v <- abs(.pdf_this_year(bs[bs$id %in% i, , drop = FALSE])$value)
    if (!length(c) || !length(v)) next
    c <- c(c, if (length(c) > 1) sum(c))
    exact <- vapply(c, function(x) any(abs(v - x) <= 1.5), NA)
    up <- vapply(c, function(x) any(abs(v - 1000 * x) <= 1000), NA)
    if (any(exact) || mean(up) < 0.5) next
    movements$value[m] <- movements$value[m] * 1000
    movements$unit[m] <- 1000
    done <- c(done, i)
  }
  attr(movements, "rescaled") <- done
  movements
}

# Two amounts a thousand apart, to within a per cent and a half: the unit of
# one of them was read wrong. In 149 public reports read in 2026 the largest
# differences of all were these, as total assets of 8.548.130.000 read for the
# 8.548.130 filed.
.pdf_thousand_apart <- function(x, y) {
  x <- abs(x)
  y <- abs(y)
  if (!length(x) || !length(y) || is.na(x) || is.na(y) || !x || !y) return(FALSE)
  abs(max(x, y) / min(x, y) / 1000 - 1) <= 0.015
}

