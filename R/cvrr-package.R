#' cvrr: from CVR numbers to accounting data
#'
#' Danish annual reports are public documents, and Erhvervsstyrelsen
#' publishes them through a free distribution service. `cvrr` is the route
#' from a list of CVR numbers to data you can analyse.
#'
#' @section Start here:
#' Two functions make the whole route. [fetch_reports()] finds the reports and
#' downloads them, and [read_reports()] reads them, corrects what is
#' demonstrably tagged wrong, checks them and builds the tables.
#'
#' ```r
#' library(cvrr)
#'
#' fetch_reports(c("12345678", "87654321"), 2020:2024, "materiale",
#'               contact = "you@example.com")
#' d <- read_reports("materiale")
#'
#' d$panel             # one row per company and year
#' d$income_statement  # lines, in statement order; also balance, cash_flow
#' d$findings          # what does not hold together, most serious first
#' d$corrections       # what was put right
#' d$left_out          # the reports that are not in the data, and why
#'
#' xbrl_report(d, "12345678.html", cvr = "12345678")
#' ```
#'
#' Every table opens with the same key -- `cvr`, `name`, `period_start`,
#' `period_end` -- so moving between them needs no looking.
#'
#' Everything else in the package is either a step of that route taken on its
#' own, a way of asking whether a filing's figures add up, or the company
#' register, which begins at [cvr_register()].
#'
#' @section Two forms:
#' A filing usually exists as both a PDF and an XML file. The XML is XBRL,
#' the machine-readable form, and [read_xbrl()] turns it into a tibble with
#' one row per reported fact, its context and its unit.
#'
#' The PDF has what the XBRL leaves out, and accounts that were never filed are
#' in a PDF only. Three steps read it: [pdf_text()] the words, scanned pages
#' too; [pdf_verify()] the statements, checked; [pdf_extract()] what is wanted,
#' tidy, and only what holds.
#'
#' @section What the filing does not say:
#' An instance carries facts, contexts and units -- and no readable text. Every
#' label, the statement hierarchy, and the debit/credit marking of each element
#' live in the taxonomy the filing names in a single `schemaRef`. That URI is
#' an identifier, not a download address, so the package is obtained separately
#' and resolved locally: [read_taxonomy()] opens it, [add_taxonomy()] joins a
#' filing to it, and [check_statement()] reconciles the result.
#'
#' It also settles a question the instance answers only by omission. Group
#' figures are tagged; parent-company figures are not tagged at all, and
#' reading their absence correctly depends on the dimension default the
#' taxonomy declares.
#'
#' @section Signs:
#' XBRL amounts often arrive without a meaningful sign: costs can be
#' reported as positive numbers, and the convention varies between
#' preparers. [find_signs()] recovers them, because an income statement
#' has to reconcile -- it searches for the `+1`/`-1`/`0` assignment that
#' makes the line items sum to the reported total. It knows nothing about
#' XBRL and works on any labelled values with a total.
#'
#' @section Using the service well:
#' [cvr_search()] requires a `contact` email address and sends it as the
#' `User-Agent` header, because Erhvervsstyrelsen asks requests to identify
#' their sender. The function refuses an empty contact, but it cannot check
#' that the address is honest -- that part is yours. `vignette("cvrr")`
#' covers the rest of the habits worth having: query volume, `scroll` for
#' complete results, testing small first, and the legal frame.
#'
#' @section The functions:
#' * **Start here:** [fetch_reports()], [read_reports()], [xbrl_report()]
#' * **Find and fetch:** [find_reports()] and [read_hits()]; and, step by step,
#'   [clean_cvr()], [cvr_query()], [cvr_search()], [cvr_hits()],
#'   [cvr_download()]
#' * **Read:** [read_xbrl()] -- one filing, a list of them, or a directory,
#'   with the taxonomy resolved on the way in
#' * **Divide up:** [xbrl_accounts()], and [xbrl_company()], [xbrl_lines()]
#'   and [xbrl_movements()] for one table at a time
#' * **Validate once:** [xbrl_validate()] -- the tagging put right and the
#'   statements checked, carried along to everything below
#' * **Analyse:** [xbrl_panel()] -- one row per company and year, the figures
#'   as named variables -- then [xbrl_ratios()] and [xbrl_robustness()]
#' * **Report:** [xbrl_report()] -- one HTML page, chosen by the data -- and
#'   [xbrl_report_data()] for its content as tables and sentences
#' * **Name and place:** [add_taxonomy()], [read_taxonomy()],
#'   [cvrr_taxonomy_tables]
#' * **Derive:** [xbrl_fill()] and [xbrl_resolve()], which [xbrl_lines()]
#'   uses and which can be run on their own
#' * **Screen:** [xbrl_screen()] -- every check at once, the findings ranked,
#'   after [xbrl_standardise()] has put the tagging right
#' * **Reconcile:** [check_statement()], [check_breakdown()],
#'   [check_cascade()], [check_cashflow()], [check_movement()],
#'   [check_continuity()],
#'   [check_inclusion()], [find_signs()]
#' * **Read the notes:** [xbrl_note_tables()], [xbrl_period()]
#' * **The printed report:** [pdf_text()], [pdf_verify()], [pdf_review()],
#'   [pdf_extract()], [pdf_write()], and against the filing [pdf_compare()] and
#'   [xbrl_extract()]
#' * **The company register:** [cvr_register_fetch()], [cvr_register()]
#'
#' The package stops at the accounting figures. Mapping them onto a statistic's
#' own variable definitions is the user's to make, and depends on the
#' definitions in force.
#'
#' @keywords internal
"_PACKAGE"

