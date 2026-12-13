# The text of PDFs, scanned pages recognised

The first of three steps: `pdf_text()` reads the words of every page and
their places,
[`pdf_verify()`](https://dataniel.github.io/cvrr/reference/pdf_verify.md)
finds the statements in them and checks them, and
[`pdf_extract()`](https://dataniel.github.io/cvrr/reference/pdf_extract.md)
takes out the income statement, the balance sheet, the cash flow, the
fixed assets or the equity, tidy and verified.

A page that is a picture, scanned or pasted in, is recognised with the
package tesseract, on the machine: nothing leaves it. That takes time, a
few seconds a page, so keep what `pdf_text()` gives with
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) and start from it the
next time.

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

  Recognise pages that are pictures? Needs the package tesseract, with
  Danish (`tesseract::tesseract_download("dan")`) or English.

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
