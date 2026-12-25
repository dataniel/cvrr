# The fake service is in helper-service.R. Nothing here reaches the live one.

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
  fetch("11111111", 2022:2024, withr::local_tempdir(), type = c("xbrl", "pdf"))
  expect_false("why.pdf" %in% log$urls)
  expect_true(all(c("a1.xml", "a1.pdf", "c.pdf") %in% log$urls))
})

test_that("a format goes by the names people give it, and all is all of them", {
  expect_equal(.report_types("xml"), "xbrl")
  expect_equal(.report_types(c("XBRL", "xml", "Pdf")), c("xbrl", "pdf"))
  expect_equal(.report_types("all"), c("xbrl", "pdf", "xhtml"))
  expect_error(.report_types(c("pdf", "docx")), "Not a format: .*docx")
  expect_error(.report_types(character()), "one or more")
})

test_that("with fallback each report comes in the first format it has", {
  log <- fake_service()
  fetch("11111111", 2022:2024, withr::local_tempdir(),
        type = c("xbrl", "pdf"), fallback = TRUE)
  # Both filings of the corrected report; the PDF only where there is no XBRL.
  expect_setequal(log$urls, c("a1.xml", "a2.xml", "b.xml", "c.pdf"))

  log <- fake_service()
  fetch("11111111", 2022:2024, withr::local_tempdir(),
        type = c("pdf", "xbrl"), fallback = TRUE)
  expect_setequal(log$urls, c("a1.pdf", "a2.pdf", "b.pdf", "c.pdf"))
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
    "1 report is not there as XBRL, only as PDF.*type = \"pdf\"")
})

test_that("a missing mime type is read off the address", {
  h <- tibble::tibble(dokumenturl = c("a.XML", "b.pdf?x=1", "c.zip"),
                      dokumentmimetype = c(NA, NA, "application/zip"))
  expect_equal(.document_format(h), c("xbrl", "pdf", NA))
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
  expect_error(fetch_reports(h, 1999, "x"), "None of the hits are for 1999")
  expect_error(fetch_reports(h[0, ], path = "x"), "empty")
  expect_error(fetch_reports(h, path = "x", fallback = NA), "fallback")
  expect_false(dir.exists("x"))
  expect_error(fetch_reports(data.frame(cvr = "11111111"), path = "x"), "dokumenturl")
  expect_length(log$queries, 1)
})

test_that("a search needs a contact, said in the call or once and for all", {
  log <- fake_service()
  expect_error(suppressMessages(fetch_reports("11111111", 2024)), "CVR_CONTACT")
  expect_length(log$queries, 0)

  withr::local_envvar(CVR_CONTACT = "env@example.com")
  expect_equal(.contact(), "env@example.com")
  withr::local_options(cvrr.contact = "option@example.com")
  expect_equal(.contact(), "option@example.com")
  suppressMessages(fetch_reports("11111111", 2024, contact = "call@example.com"))
  expect_equal(log$contact, "call@example.com")
  expect_error(.contact(" "), "email")
})

test_that("hits that were kept in a folder know where they go, and years choose", {
  log <- fake_service()
  dir <- withr::local_tempdir()
  suppressMessages(find_reports("11111111", 2022:2024, dir, contact = "x@example.com"))
  expect_length(log$urls, 0)

  hits <- read_hits(dir)
  got <- suppressMessages(fetch_reports(hits, 2023, type = "pdf"))
  expect_equal(log$urls, "b.pdf")
  expect_true(all(format(got$period_end, "%Y") == "2023"))
  suppressMessages(fetch_reports(hits[hits$cvr == "11111111", ]))
  expect_setequal(log$urls, c("b.pdf", "a1.xml", "a2.xml"))
  # One search in all.
  expect_length(log$queries, 1)
  expect_equal(sum(read_hits(dir)$downloaded), 3)
})

test_that("a hits.rds that is something else is not overwritten", {
  fake_service()
  dir <- withr::local_tempdir()
  saveRDS(1:3, file.path(dir, "hits.rds"))
  expect_error(fetch("11111111", 2024, dir), "would be overwritten")
  expect_equal(readRDS(file.path(dir, "hits.rds")), 1:3)
})
