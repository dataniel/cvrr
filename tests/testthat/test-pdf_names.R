skip_if_not_installed("pdftools")

test_that("PDFs are copied to names in plain letters, with the old names beside them", {
  from <- withr::local_tempdir()
  dir.create(file.path(from, "under"))
  for (f in c("\u00c5rsrapport \u00e6\u00f8\u00e5 2023.pdf", "plain.PDF", file.path("under", "plain.pdf"), "notes.txt"))
    writeLines("%PDF-1.4", file.path(from, f))
  to <- file.path(withr::local_tempdir(), "ascii")
  n <- suppressMessages(pdf_copy_ascii(from, to))
  expect_setequal(n$file, c("Aarsrapport aeoeaa 2023.pdf", "plain.pdf", "plain (2).pdf"))
  expect_setequal(n$original, c("\u00c5rsrapport \u00e6\u00f8\u00e5 2023.pdf", "plain.PDF", "plain.pdf"))
  expect_setequal(list.files(to), n$file)
  expect_true(file.exists(paste0(to, "_names.csv")))
  # The files themselves are the same.
  expect_equal(readLines(file.path(to, "Aarsrapport aeoeaa 2023.pdf")), "%PDF-1.4")
  expect_error(pdf_copy_ascii(from, from), "another folder")
})

test_that("a name in plain letters is the same, and the Danish ones are spelled out", {
  expect_equal(.ascii_name(c("abc 12345678_2023", "\u00c6\u00d8\u00c5 \u00e6\u00f8\u00e5", "caf\u00e9")),
               c("abc 12345678_2023", "AeOeAa aeoeaa", "caf_"))
})

test_that("a file whose name R cannot read is told of, and copied to one it can", {
  skip_on_os(c("mac", "linux", "solaris"))
  from <- withr::local_tempdir()
  writeLines("%PDF-1.4", file.path(from, "plain.pdf"))
  # A name Windows holds and R cannot convert: R does not even list it.
  ps <- sprintf("[System.IO.File]::WriteAllText((Join-Path '%s' ('report ' + [char]0xD800 + '.pdf')), '%%PDF-1.4')",
                normalizePath(from))
  system2("powershell", c("-NoProfile", "-NonInteractive", "-Command", shQuote(ps)), stdout = FALSE)
  skip_if(length(list.files(from)) != 1, "the name could not be made, or R reads it")
  expect_equal(.pdf_unreadable_names(from), 1L)
  expect_warning(f <- .pdf_files(from, NULL), "name R cannot read")
  expect_equal(basename(f), "plain.pdf")
  n <- suppressMessages(pdf_copy_ascii(from, file.path(withr::local_tempdir(), "ascii")))
  expect_setequal(n$file, c("plain.pdf", "report _.pdf"))
})
