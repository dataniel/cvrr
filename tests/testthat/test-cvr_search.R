# These tests are strictly offline: cvr_query() is a pure list builder,
# cvr_hits() is fed a synthetic response fixture, and the cvr_download()
# tests only exercise validation that aborts before any download is
# attempted. cvr_search() is deliberately untested -- it must never be
# called against the live CVR API from tests.

test_that("cvr_query() builds the expected query structure", {
  q <- cvr_query(c("12345678", "87654321"), "2024-01-01", "2024-12-31")

  must <- q$query$bool$must
  expect_equal(must[[1]]$terms$cvrNummer, I(c("12345678", "87654321")))
  expect_equal(must[[2]]$term[["dokumenter.dokumentType"]], "aarsrapport")
  expect_equal(
    must[[3]]$range[["regnskab.regnskabsperiode.slutDato"]],
    list(gte = "2024-01-01T00:00:00.000Z", lte = "2024-12-31T23:59:59.999Z")
  )
  expect_equal(q$size, 2999)
})

test_that("cvr_query() accepts numeric cvr and Date dates", {
  q <- cvr_query(12345678, as.Date("2024-01-01"), as.Date("2024-12-31"))
  expect_equal(q$query$bool$must[[1]]$terms$cvrNummer, I("12345678"))
})

test_that("cvr_query() keeps a single cvr as a JSON array", {
  q <- cvr_query("12345678", "2024-01-01", "2024-12-31")
  json <- as.character(jsonlite::toJSON(q, auto_unbox = TRUE))
  expect_match(json, '"cvrNummer":["12345678"]', fixed = TRUE)
})

test_that("cvr_query() validates cvr numbers", {
  expect_error(cvr_query("1234567", "2024-01-01", "2024-12-31"), "8 digits")
  expect_error(cvr_query("1234567a", "2024-01-01", "2024-12-31"), "8 digits")
  expect_error(
    cvr_query(sprintf("%08d", 1:1001), "2024-01-01", "2024-12-31"),
    "at most 1000"
  )
})

test_that("cvr_query() validates dates", {
  expect_error(cvr_query("12345678", NULL, "2024-12-31"), "valid date")
  expect_error(cvr_query("12345678", "2024-01-01", "ikke en dato"), "valid date")
  expect_error(
    cvr_query("12345678", "2024-12-31", "2024-01-01"),
    "must not be later"
  )
})

test_that(".scroll_url() targets /_search/scroll at the host root", {
  expect_equal(
    .scroll_url("http://distribution.virk.dk/offentliggoerelser/_search"),
    "http://distribution.virk.dk/_search/scroll"
  )
  expect_equal(
    .scroll_url("https://example.com:9200/index/_search"),
    "https://example.com:9200/_search/scroll"
  )
})

test_that("cvr_search() validates its arguments before any request", {
  q <- cvr_query("12345678", "2024-01-01", "2024-12-31")

  expect_error(cvr_search(q, contact = "x@y.dk", scroll = "ja"), "scroll")
  expect_error(cvr_search(q, contact = "x@y.dk", scroll = 0), "scroll")
  expect_error(cvr_search(q, contact = ""), "non-empty")
  expect_error(cvr_search(q, contact = c("a@b.dk", "c@d.dk")), "single non-empty")
})

# Synthetic response shaped like a parsed Elasticsearch reply; never the
# result of a real API call
fake_response <- list(hits = list(hits = list(
  list(`_source` = list(
    cvrNummer = "12345678",
    regnskab = list(regnskabsperiode = list(slutDato = "2024-12-31")),
    dokumenter = list(
      list(dokumentUrl = "http://example.invalid/a.pdf", dokumentType = "aarsrapport"),
      list(dokumentUrl = "http://example.invalid/b.xml", dokumentType = "andet")
    )
  )),
  list(`_source` = list(
    cvrNummer = "87654321",
    dokumenter = list(
      list(dokumentUrl = "http://example.invalid/c.pdf", dokumentType = "aarsrapport")
    )
  ))
)))

test_that("cvr_hits() flattens hits to one row per document", {
  res <- suppressMessages(cvr_hits(fake_response))

  expect_equal(nrow(res), 3)
  expect_true(all(c("cvrnummer", "dokumenturl", "dokumenttype") %in% names(res)))
  expect_equal(res$cvrnummer, c("12345678", "12345678", "87654321"))
  expect_equal(
    res$dokumenturl,
    paste0("http://example.invalid/", c("a.pdf", "b.xml", "c.pdf"))
  )
})

test_that("cvr_hits() recycles single-valued fields across documents", {
  res <- suppressMessages(cvr_hits(fake_response))
  expect_equal(res$slutdato[1:2], c("2024-12-31", "2024-12-31"))
})

# A flattened vector keeps no record of which document a value came from, so a
# document missing one field used to shift every later value up a row.
test_that("cvr_hits() keeps fields on the right document when one is missing", {
  ragged <- list(hits = list(hits = list(list(`_source` = list(
    cvrNummer = "12345678",
    dokumenter = list(
      list(dokumentUrl = "a.pdf",   dokumentMimeType = "application/pdf"),
      list(dokumentUrl = "b.xml"),
      list(dokumentUrl = "c.xhtml", dokumentMimeType = "application/xhtml+xml")
    )
  )))))
  res <- suppressMessages(cvr_hits(ragged))

  expect_equal(res$dokumenturl, c("a.pdf", "b.xml", "c.xhtml"))
  expect_equal(res$dokumentmimetype,
               c("application/pdf", NA, "application/xhtml+xml"))
})

test_that("cvr_hits() keeps a NULL field as NA instead of dropping it", {
  with_null <- list(hits = list(hits = list(list(`_source` = list(
    cvrNummer = "12345678",
    regNummer = NULL,
    dokumenter = list(list(dokumentUrl = "a.pdf"))
  )))))
  res <- suppressMessages(cvr_hits(with_null))

  expect_true("regnummer" %in% names(res))
  expect_true(is.na(res$regnummer))
})

test_that("cvr_hits() warns on empty responses and missing columns", {
  expect_warning(empty <- cvr_hits(list(hits = list(hits = list()))), "no hits")
  expect_equal(nrow(empty), 0)

  no_url <- list(hits = list(hits = list(
    list(`_source` = list(cvrNummer = "12345678"))
  )))
  expect_warning(suppressMessages(cvr_hits(no_url)), "dokumenturl")
})

test_that("cvr_download() validates input before downloading anything", {
  dir <- withr::local_tempdir()

  expect_error(
    cvr_download(tibble::tibble(cvrnummer = "12345678"), dir),
    "dokumenturl"
  )
  expect_error(
    cvr_download(tibble::tibble(cvrnummer = character(), dokumenturl = character()), dir),
    "empty"
  )
  expect_error(
    cvr_download(
      tibble::tibble(cvrnummer = "12345678", dokumenturl = "http://example.invalid/a.pdf"),
      dir,
      sleep = 0
    ),
    "at least 1 second"
  )
  expect_error(
    cvr_download(
      tibble::tibble(cvrnummer = "12345678", dokumenturl = "http://example.invalid/a.pdf"),
      dir,
      overwrite = "maybe"
    ),
    "overwrite"
  )
})

test_that("cvr_download() aborts on existing files before downloading anything", {
  dir <- withr::local_tempdir()
  writeLines("x", file.path(dir, "12345678.pdf"))

  expect_error(
    cvr_download(
      tibble::tibble(cvrnummer = "12345678", dokumenturl = "http://example.invalid/a.pdf"),
      dir
    ),
    "Would overwrite"
  )
})

# An interrupted bulk download has to be resumable without re-fetching
# everything, which the all-or-nothing overwrite guard made impossible.
test_that('cvr_download(overwrite = "skip") leaves existing files alone', {
  dir <- withr::local_tempdir()
  writeLines("x", file.path(dir, "12345678.pdf"))

  hits <- tibble::tibble(cvrnummer = "12345678",
                         dokumenturl = "http://example.invalid/a.pdf")
  res <- suppressMessages(cvr_download(hits, dir, overwrite = "skip"))

  expect_equal(res$path, file.path(dir, "12345678.pdf"))
  expect_true(res$downloaded)
  expect_equal(readLines(res$path), "x")   # untouched
})

test_that("cvr_download() names files from name_by", {
  dir <- withr::local_tempdir()
  hits <- tibble::tibble(
    cvrnummer   = c("12345678", "12345678"),
    slutdato    = c("2023-12-31", "2024-12-31"),
    dokumenturl = c("http://example.invalid/a.xml", "http://example.invalid/b.xml")
  )
  for (p in file.path(dir, paste0("12345678_", c("2023-12-31", "2024-12-31"), ".xml")))
    writeLines("x", p)

  res <- suppressMessages(
    cvr_download(hits, dir, overwrite = "skip", name_by = c("cvrnummer", "slutdato"))
  )
  expect_equal(basename(res$path),
               c("12345678_2023-12-31.xml", "12345678_2024-12-31.xml"))
})

# The mime type is the obvious thing to tell a PDF from its XML by, and its
# slash used to become a directory that did not exist: all 28 downloads of
# one batch failed.
test_that("cvr_download() keeps a slash in name_by out of the path", {
  dir <- withr::local_tempdir()
  hits <- tibble::tibble(cvrnummer = "12345678",
                         dokumentmimetype = "application/xml",
                         dokumenturl = "http://example.invalid/a.xml")
  writeLines("x", file.path(dir, "12345678_application-xml.xml"))

  res <- suppressMessages(cvr_download(hits, dir, overwrite = "skip",
                                       name_by = c("cvrnummer", "dokumentmimetype")))
  expect_equal(normalizePath(dirname(res$path)), normalizePath(dir))
  expect_equal(basename(res$path), "12345678_application-xml.xml")
})

# The host does not answer on 443 at all: an https request hangs until it
# times out. This was changed to https once, on the assumption that it cost
# nothing, and it broke every search.
test_that("cvr_search() defaults to the http endpoint", {
  expect_match(formals(cvr_search)$url, "^http://distribution[.]virk[.]dk/")
})

# The transfer, with .transfer() faked: it writes `body` and answers `status`,
# one of each for every attempt.
fake_transfer <- function(status, body = "<?xml version=\"1.0\"?><xbrl/>", env = parent.frame()) {
  log <- new.env()
  log$n <- 0
  testthat::local_mocked_bindings(.transfer = function(url, to) {
    log$n <- log$n + 1
    s <- status[[min(log$n, length(status))]]
    if (is.character(s)) stop(s)
    writeLines(body, to)
    s
  }, .env = env)
  log
}

test_that("a download that fails for a passing reason is tried again", {
  to <- file.path(withr::local_tempdir(), "a.xml")
  log <- fake_transfer(list("Timeout was reached", 503L, 200L))
  why <- .download_one("u", to, sleep = 0)
  expect_null(why)
  expect_equal(log$n, 3)
  expect_true(file.exists(to))
  expect_equal(list.files(dirname(to)), "a.xml")

  log <- fake_transfer(list(500L))
  why <- .download_one("u", to, sleep = 0)
  expect_match(why, "500")
  expect_equal(log$n, 3)
})

test_that("an address that is not there is not asked for again", {
  to <- file.path(withr::local_tempdir(), "a.xml")
  log <- fake_transfer(list(404L))
  why <- .download_one("u", to, sleep = 0)
  expect_match(why, "HTTP status 404")
  expect_equal(log$n, 1)
  expect_length(list.files(dirname(to)), 0)
})

test_that("an error page is not kept as a report, nor put in place of one", {
  to <- file.path(withr::local_tempdir(), "a.xml")
  writeLines("the report", to)
  fake_transfer(list(200L), body = "<!DOCTYPE html><html><body>Beklager</body></html>")
  expect_match(.download_one("u", to, sleep = 0), "no XML document")
  expect_equal(readLines(to), "the report")
})

test_that("a document is known by how it opens", {
  f <- withr::local_tempfile()
  is <- function(bytes, ext) { writeBin(if (is.character(bytes)) charToRaw(bytes) else bytes, f); .is_document(f, ext) }
  expect_true(is("%PDF-1.7 ...", "pdf"))
  expect_false(is("<html>", "pdf"))
  expect_true(is(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("\n<xbrl>")), "xml"))
  # UTF-16 has a nought between the letters.
  expect_true(is(as.raw(c(0xff, 0xfe, 0x3c, 0, 0x3f, 0, 0x78, 0)), "xml"))
  expect_true(is("<html xmlns=\"http://www.w3.org/1999/xhtml\">", "xhtml"))
  expect_true(is(as.raw(c(0x1f, 0x8b, 8)), "xml"))
  expect_false(is(raw(), "xml"))
})

test_that("a long run says how long before it starts", {
  expect_equal(.about_time(600), "about 10 minutes")
  expect_equal(.about_time(4304 * 3), "about 3.6 hours")
})

test_that("the pause is from one download to the next, and what is missing is said", {
  dir <- withr::local_tempdir()
  hits <- tibble::tibble(cvrnummer = c("1", "2"), dokumenturl = c("http://example.invalid/a.xml", "http://example.invalid/b.xml"))
  fake_transfer(list(200L, 404L))
  said <- capture_messages(t <- system.time(res <- cvr_download(hits, dir, sleep = 1))[["elapsed"]])
  expect_equal(res$downloaded, c(TRUE, FALSE))
  expect_match(said, "2.xml: download failed \\(HTTP status 404\\)", all = FALSE)
  expect_match(said, "Downloaded 1 of 2", all = FALSE)
  expect_match(said, "same call again to fetch the 1 that is missing", all = FALSE)
  # One pause, not two.
  expect_lt(t, 1.9)
})
