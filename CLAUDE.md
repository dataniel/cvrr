# cvrr

An R package that takes a list of CVR numbers to analysable accounting
data. It searches Erhvervsstyrelsen’s distribution service, downloads
the annual reports, and reads them in one of two ways: the XBRL filing
as structured facts, or the printed PDF as words on a page. Danish and
Greenlandic companies alike.

## Map

Files in `R/` are grouped by prefix. A file named after an exported
function holds that function. Every file opens with a comment that says
what it does: read that before the code.

| Prefix | What | Way in |
|----|----|----|
| `find_reports.R`, `fetch_reports.R`, `cvr_search.R`, `clean_cvr.R` | find published reports, keep the hits, download | [`find_reports()`](https://dataniel.github.io/cvrr/reference/find_reports.md), [`fetch_reports()`](https://dataniel.github.io/cvrr/reference/fetch_reports.md) |
| `cvr_register*.R` | the company register (needs credentials) | [`cvr_register_fetch()`](https://dataniel.github.io/cvrr/reference/cvr_register_fetch.md) → [`cvr_register()`](https://dataniel.github.io/cvrr/reference/cvr_register.md) |
| `read_xbrl.R`, `*taxonomy*.R` | an XBRL file → one row per fact, with labels and signs | [`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md) |
| `xbrl_*.R` | facts → tables, panel, ratios, report | [`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md) runs them all |
| `check_*.R` | reconciliations: does a statement add up | used by [`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md) / [`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md) |
| `find_signs*.R` | sign search (meet in the middle) used by the checks | [`find_signs()`](https://dataniel.github.io/cvrr/reference/find_signs.md) |
| `pdf_*.R` | printed reports → checked statements | [`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md) → [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md) → [`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md) |
| `utils*.R` | shared plumbing: table keys, inputs and names accepted (`utils_args.R`), the standard levels of a line (`utils_levels.R`), progress bars, portions and cores | – |

### XBRL route

[`read_reports()`](https://dataniel.github.io/cvrr/reference/read_reports.md)
(`R/read_reports.R`) is the whole route:
[`read_xbrl()`](https://dataniel.github.io/cvrr/reference/read_xbrl.md)
→
[`xbrl_standardise()`](https://dataniel.github.io/cvrr/reference/xbrl_standardise.md)
→ in portions (`utils_portions.R`):
[`xbrl_validate()`](https://dataniel.github.io/cvrr/reference/xbrl_validate.md)
→
[`xbrl_accounts()`](https://dataniel.github.io/cvrr/reference/xbrl_accounts.md) +
[`xbrl_screen()`](https://dataniel.github.io/cvrr/reference/xbrl_screen.md)
→
[`xbrl_panel()`](https://dataniel.github.io/cvrr/reference/xbrl_panel.md)
→
[`xbrl_ratios()`](https://dataniel.github.io/cvrr/reference/xbrl_ratios.md)
/
[`xbrl_robustness()`](https://dataniel.github.io/cvrr/reference/xbrl_robustness.md).
[`xbrl_report()`](https://dataniel.github.io/cvrr/reference/xbrl_report.md)
renders it as HTML. Every output table opens with the same key columns
(`utils_keys.R`); a report is identified by `cvr` + `period_end`, not by
file.

### PDF route: three steps

1.  [`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
    (`pdf_text.R`, `pdf_ocr.R`): words and their places, scanned pages
    by OCR (tesseract by default, RapidOCR via `inst/python/`). Slow, so
    the result is meant to be saved and reused.
2.  [`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
    / `read_pdf_accounts()` (`pdf_accounts.R`, which brings the rest
    together): `pdf_read.R` is the one way in, `pdf_tables.R` turns
    words into rows, `pdf_reports.R` finds whose report it is, and
    `pdf_income.R`, `pdf_movements.R`, `pdf_rollforward.R`, `pdf_tax.R`
    and `pdf_columns.R` read the statements and check them.
    `pdf_pages.R` parts and joins pages, `pdf_dates.R` reads dates,
    `pdf_key_figures.R` the tables of several years, `pdf_elements.R`
    names the lines, and `pdf_ties.R` holds the statements against each
    other.
3.  [`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
    (`pdf_extract.R`, `pdf_detail.R`, `pdf_lines.R`): what is wanted,
    tidy and verified.
    [`xbrl_extract()`](https://dataniel.github.io/cvrr/reference/xbrl_extract.md)
    gives the same shape from a filing,
    [`pdf_compare()`](https://dataniel.github.io/cvrr/reference/pdf_compare.md)
    holds the two against each other, and
    [`pdf_write()`](https://dataniel.github.io/cvrr/reference/pdf_write.md)
    writes a workbook.

The PDF readers are for confidential internal accounts that are never
shared. They are trained on public reports, where the XBRL filing is the
answer key. No line may need a name known beforehand.

## Generated: do not read or edit by hand

`man/`, `NAMESPACE` (roxygen: run `devtools::document()`), `docs/`
(pkgdown), `R/sysdata.rda`. For an overview of the exported API,
`docs/llms.txt` has every help page in one file.

## Working here

- Tests: `devtools::test(filter = "xbrl_lines")` for one file. Test
  files are `tests/testthat/test-<file>.R`. Test XBRL is written by
  `helper-filing.R` or taken from `fixtures/`.
- `cores > 1` starts mirai workers that load the **installed** cvrr, not
  `load_all()`. When measuring a change to reading code, use `cores = 1`
  or install first.
- On Windows here, do not pipe `Rscript` output into PowerShell
  (`| Select-String`): it hangs. Redirect to files.
- Measure PDF changes with `dev/pdf_facit.R` (coverage and precision
  against XBRL). OCR changes: `dev/ocr_bench/06_facit_scan.R`. Data
  lives outside the repo, in `../cvrr-data/`.

## Folders outside the package

- `dev/` (git-ignored): measurement scripts and notes, in Danish. See
  `dev/README.md`. Some notes name auditors or companies: never copy
  them into tracked files. The repo is public.
- `tmp_pgm/` (git-ignored): old scripts, not used.
- `inst/python/`: the RapidOCR helper. `inst/examples/`: a demo and a
  filing.

## Style

- Code, roxygen and comments in English. Comments say why, in plain
  prose, often with the measurement behind a choice (“over 4,304
  filings, …”). Keep that up when changing code: a rule learned from
  data states the data.
- Internal functions start with `.`. Errors and messages use `cli`.
- Base R and data.table inside; tibbles out. No tidyverse in `Imports`.
