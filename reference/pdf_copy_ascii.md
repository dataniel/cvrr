# Copy PDFs to names that R can read

Copies the PDFs of a folder to another, with names in plain letters: æ,
ø and å become ae, oe and aa, and any other letter that is not plain
becomes `_`. The rest of the name is kept, so a CVR number or a year in
it still says whose and when. The files themselves are not changed, and
the folder they are in is left as it is.

## Usage

``` r
pdf_copy_ascii(from, to)
```

## Arguments

- from:

  The folder with the PDFs. Its subfolders are copied too, into the one
  folder `to`.

- to:

  The folder to copy them to. Made if it is not there. Where two files
  come to the same name, the second gets a number: `name (2).pdf`.

## Value

A tibble with one row per file copied: `file`, its new name in `to`, and
`original`, the name it had. It is also written beside `to`, as
`<to>_names.csv`, so that the folder holds only PDFs.

## Details

For files that Windows shows and opens, but that R does not see or
cannot read:
[`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md)
says so where a folder has any. On a network drive the names may come to
R in a form it cannot convert, though R runs in UTF-8. On Windows the
copying is done by PowerShell, which reads the names as Windows does;
elsewhere by R.

## See also

[`pdf_text()`](https://dataniel.github.io/cvrr/reference/pdf_text.md),
which reads the copies.

## Examples

``` r
if (FALSE) { # \dontrun{
n <- pdf_copy_ascii("pdf", "pdf_ascii")
t <- pdf_text("pdf_ascii")
} # }
```
