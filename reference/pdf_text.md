# The text of PDFs, scanned pages recognised

The first of three steps: `pdf_text()` reads the words of every page and
their places,
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
finds the statements in them and checks them, and
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
takes out the income statement, the balance sheet, the cash flow, the
fixed assets or the equity, tidy and verified.

A page that is a picture, scanned or pasted in, is recognised on the
machine: nothing leaves it. That takes time, a second or two a page, so
keep what `pdf_text()` gives with
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) and start from it the
next time.

Two engines can do it. tesseract, the default, is an R package. RapidOCR
reads scans better, and somewhat faster for having to read a page again
less often: of 24 scanned annual reports, held against their XBRL
filings, the figures found went from 80 to 84 per cent, two reports with
no statement found were read in full, and a report took 37 seconds
against 43. It is Python, reached through the package reticulate, which
fetches Python and RapidOCR the first time; RapidOCR fetches its models.
That is all that comes over the net, and no page goes out. Choose it
with `ocr = "rapidocr"`, or for the session with
`options(cvrr.ocr_engine = "rapidocr")`. Both are free to use for any
purpose (Apache 2.0).

## Usage

``` r
pdf_text(path, cores = 1, ocr = TRUE)
```

## Arguments

- path:

  PDF files, or folders of them. Accounts in several documents, as the
  statements in one and the notes in another, go in one folder for each
  company, with the year in the file name where the document does not
  say.

- cores:

  Processes to read with. A single file has its pages shared between
  them.

- ocr:

  Recognise pages that are pictures? `TRUE` with the engine of
  `getOption("cvrr.ocr_engine")`, tesseract unless set; `"tesseract"` or
  `"rapidocr"` to name it; `FALSE` not at all. tesseract needs the
  package tesseract with Danish (`tesseract::tesseract_download("dan")`)
  or English; RapidOCR the package reticulate.

## Value

An object of class `cvrr_pdf_text`: `files`, one row per file with
`pages`, `scanned` (pages recognised) and `state` (`"ok"`, `"scanned"`
where its pictures could not be read, or `"not a pdf"`), and `pages`,
the words of each page by file.

## See also

[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md),
the next step.

## Examples

``` r
if (FALSE) { # \dontrun{
t <- pdf_text("internt", cores = 4)
saveRDS(t, "internt-tekst.rds")      # scanned pages are recognised once
a <- pdf_verify(t)
pdf_extract(a, "income")
} # }
```
