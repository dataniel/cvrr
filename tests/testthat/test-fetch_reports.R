# Strictly offline: cvr_search() is replaced by a canned response and the
# transfer by one that writes a file. Neither may reach the live service.

doc <- function(url, mime, type = "AARSRAPPORT")
  list(dokumentUrl = paste0("http://example.invalid/", url),
       dokumentMimeType = mime, dokumentType = type)
hit <- function(cvr, end, published, ...)
  list(`_source` = list(
    cvrNummer = cvr, offentliggoerelsesTidspunkt = published,
    regnskab = list(regnskabsperiode = list(
      startDato = sub("12-31", "01-01", end), slutDato = end)),
    dokumenter = list(...)))
XML <- "application/xml"; PDF <- "application/pdf"; XHTML <- "application/xhtml+xml"

# The corrected report comes first, as the service may well return it.
fr_hits <- list(
  hit(11111111L, "2024-12-31", "2025-07-06T13:00:00.000Z",
      doc("a2.pdf", PDF), doc("a2.xml", XML),
      doc("why.pdf", PDF, "REDEGOERELSE_FOR_OMGOERELSE")),
  hit(11111111L, "2024-12-31", "2025-05-02T11:00:00.000Z",
      doc("a1.pdf", PDF), doc("a1.xml", XML)),
  hit(22222222L, "2023-12-31", "2024-05-01T11:00:00.000Z",
      doc("b.xml", XML), doc("b.pdf", PDF)),
  hit(22222222L, "2022-12-31", "2023-05-01T11:00:00.000Z", doc("c.pdf", PDF)))

# Fakes for the test that calls it. `log$queries` and `log$urls` are what
# would have been sent.
fake_service <- function(hits = fr_hits, fail = character(), env = parent.frame()) {
  log <- new.env()
  log$queries <- list(); log$urls <- character()
  testthat::local_mocked_bindings(
    cvr_search = function(query, contact, scroll = FALSE, ...) {
      stopifnot(isTRUE(scroll), is.character(contact))
      log$queries <- c(log$queries, list(query))
      # Only the first batch finds anything.
      list(hits = list(hits = if (length(log$queries) == 1) hits else list()))
    },
    .download_documents = function(hits, path, filenames, sleep, overwrite) {
      stopifnot(identical(overwrite, "skip"))
      todo <- !file.exists(file.path(path, filenames))
      u <- basename(hits$dokumenturl)
      log$urls <- c(log$urls, u[todo])
      for (i in which(todo & !u %in% fail))
        writeLines(u[i], file.path(path, filenames[i]))
    }, .env = env)
  log
}
fetch <- function(...) suppressMessages(fetch_reports(..., contact = "x@example.com"))

test_that("fetch_reports() downloads the annual reports as XML and returns every hit", {
  log <- fake_service()
  dir <- withr::local_tempdir()
  h <- fetch(c("11111111", "22222222"), 2022:2024, dir)

  expect_setequal(log$urls, c("a1.xml", "a2.xml", "b.xml"))
  expect_equal(nrow(h), 8)
  expect_setequal(basename(h$dokumenturl[h$downloaded]), log$urls)
  expect_setequal(list.files(dir), c("hits.rds", h$file[h$downloaded]))
  expect_equal(readRDS(file.path(dir, "hits.rds")), h)
})

test_that("a report filed again is numbered by when it was published", {
  fake_service()
  h <- fetch("11111111", 2022:2024)
  f <- stats::setNames(h$file, basename(h$dokumenturl))
  expect_equal(f[["a1.xml"]], "11111111_2024-12-31.xml")
  expect_equal(f[["a2.xml"]], "11111111_2024-12-31_2.xml")
  expect_equal(f[["a2.pdf"]], "11111111_2024-12-31_2.pdf")
  expect_equal(f[["why.pdf"]],
               "11111111_2024-12-31_redegoerelse_for_omgoerelse.pdf")
  expect_false(anyDuplicated(h$file) > 0)
})

test_that("without a path nothing is downloaded, and the hits can be given back", {
  log <- fake_service()
  h <- fetch(c("11111111", "22222222"), 2022:2024)
  expect_length(log$urls, 0)
  expect_false("path" %in% names(h))

  dir <- withr::local_tempdir()
  got <- suppressMessages(fetch_reports(h[h$cvrnummer == "22222222", ],
                                        path = dir, type = "pdf"))
  expect_setequal(log$urls, c("b.pdf", "c.pdf"))
  expect_length(log$queries, 1)
  expect_equal(nrow(got), 3)
})

test_that("hits straight from cvr_hits() are taken too", {
  log <- fake_service()
  h <- suppressMessages(cvr_hits(list(hits = list(hits = fr_hits))))
  dir <- withr::local_tempdir()
  suppressMessages(fetch_reports(h, path = dir))
  expect_setequal(log$urls, c("a1.xml", "a2.xml", "b.xml"))
})

test_that("several formats can be asked for, and only annual reports come", {
  log <- fake_service()
  fetch("11111111", 2022:2024, withr::local_tempdir(), type = c("xml", "pdf"))
  expect_false("why.pdf" %in% log$urls)
  expect_true(all(c("a1.xml", "a1.pdf", "c.pdf") %in% log$urls))
})

test_that("running again fetches only what is missing", {
  dir <- withr::local_tempdir()
  local({
    fake_service(fail = "b.xml")
    h <- fetch(c("11111111", "22222222"), 2022:2024, dir)
    expect_false(h$downloaded[basename(h$dokumenturl) == "b.xml"])
  })
  log <- fake_service()
  h <- fetch(c("11111111", "22222222"), 2022:2024, dir)
  expect_equal(log$urls, "b.xml")
  expect_true(h$downloaded[basename(h$dokumenturl) == "b.xml"])
})

test_that("a folder keeps the hits of earlier calls, and the names they had", {
  dir <- withr::local_tempdir()
  local({
    fake_service(fr_hits[1])
    fetch("11111111", 2024, dir)
  })
  # The correction was found first, so it has the plain name and keeps it.
  log <- fake_service(fr_hits[2:3])
  h <- fetch(c("11111111", "22222222"), 2023:2024, dir)
  expect_setequal(log$urls, c("a1.xml", "b.xml"))
  all <- readRDS(file.path(dir, "hits.rds"))
  expect_equal(nrow(all), 7)
  expect_false(anyDuplicated(all$file) > 0)
  expect_equal(all$file[basename(all$dokumenturl) == "a2.xml"],
               "11111111_2024-12-31.xml")
  expect_true(all$downloaded[basename(all$dokumenturl) == "a2.xml"])
  expect_equal(readLines(file.path(dir, "11111111_2024-12-31.xml")), "a2.xml")
})

test_that("any number of CVR numbers goes out in batches of 1000, cleaned", {
  log <- fake_service()
  ids <- as.character(10000000 + 1:1001)
  expect_warning(fetch(c(ids, paste0("DK", ids[1]), NA), 2022:2024), "1 empty")
  sent <- lapply(log$queries, function(q) q$query$bool$must[[1]]$terms$cvrNummer)
  expect_equal(lengths(sent), c(1000, 1))
  expect_setequal(unlist(sent), ids)
})

test_that("only the years asked for are kept", {
  fake_service()
  h <- fetch("22222222", c(2022, 2024))
  expect_setequal(substr(h$slutdato, 1, 4), c("2022", "2024"))
})

test_that("a report that lacks the format is counted out loud", {
  fake_service()
  expect_message(
    fetch_reports("22222222", 2022:2024, withr::local_tempdir(),
                  contact = "x@example.com"),
    "1 report is not there as .*xml.*only as .*pdf")
})

test_that("a missing mime type is read off the address", {
  h <- tibble::tibble(dokumenturl = c("a.XML", "b.pdf?x=1", "c.zip"),
                      dokumentmimetype = c(NA, NA, "application/zip"))
  expect_equal(.document_format(h), c("xml", "pdf", NA))
})

test_that("nothing found is a warning and an empty table, not an error", {
  fake_service(list())
  dir <- withr::local_tempdir()
  expect_warning(h <- fetch("11111111", 2024, dir), "No annual reports")
  expect_equal(nrow(h), 0)
  expect_length(list.files(dir), 0)
})

test_that("a wrong call is refused before anything is sent", {
  log <- fake_service()
  expect_error(fetch("1234567", 2024), "8 digits")
  expect_error(fetch(c(NA, ""), 2024) |> suppressWarnings(), "no CVR numbers")
  expect_error(fetch("11111111"), "year")
  expect_error(fetch("11111111", "i fjor"), "must be years")
  expect_error(fetch("11111111", 2024, type = "xlsx"), "xlsx")
  expect_error(fetch("11111111", 2024, "x", sleep = 0), "at least 1 second")
  expect_error(fetch("11111111", 2024, c("a", "b")), "one folder")
  h <- fetch("11111111", 2022:2024)
  expect_error(fetch_reports(h), "where to download")
  expect_error(fetch_reports(h, 2024, "x"), "slutdato")
  expect_error(fetch_reports(h[0, ], path = "x"), "empty")
  expect_error(fetch_reports(data.frame(cvr = "11111111"), path = "x"), "dokumenturl")
  expect_length(log$queries, 1)
})

test_that("a search needs a contact", {
  # The real cvr_search(), which refuses before it sends anything.
  expect_error(suppressMessages(fetch_reports("11111111", 2024)), "contact")
})

test_that("a hits.rds that is something else is not overwritten", {
  fake_service()
  dir <- withr::local_tempdir()
  saveRDS(1:3, file.path(dir, "hits.rds"))
  expect_error(fetch("11111111", 2024, dir), "would be overwritten")
  expect_equal(readRDS(file.path(dir, "hits.rds")), 1:3)
})
