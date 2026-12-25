# The fake service is in helper-service.R. Nothing here reaches the live one.

find <- function(...) suppressMessages(find_reports(..., contact = "x@example.com"))
shown <- function(x) {
  withr::local_options(cli.width = 100, cli.num_colors = 1)
  paste(utils::capture.output(print(x)), collapse = "\n")
}

test_that("find_reports() says what there is and downloads nothing", {
  log <- fake_service()
  h <- find(c("11111111", "22222222"), 2022:2024)
  expect_s3_class(h, "cvrr_hits")
  expect_length(log$urls, 0)
  expect_equal(nrow(h), 8)
  # The key of every other table first, and the service's own fields kept.
  expect_equal(names(h)[1:6], c("cvr", "period_start", "period_end", "format",
                                "published", "annual_report"))
  expect_true(all(c("cvrnummer", "slutdato", "dokumenturl", "file") %in% names(h)))
  expect_s3_class(h$period_end, "Date")
  expect_equal(as.vector(table(h$format)[c("pdf", "xbrl")]), c(5, 3))
  expect_equal(sum(!h$annual_report), 1)
})

test_that("the hits are kept in the folder and read again, wherever it is", {
  fake_service()
  dir <- normalizePath(withr::local_tempdir(), winslash = "/")
  h <- find("11111111", 2022:2024, file.path(dir, "a"))
  expect_equal(list.files(file.path(dir, "a")), "hits.rds")
  expect_equal(read_hits(file.path(dir, "a")), h)
  expect_equal(read_hits(file.path(dir, "a", "hits.rds")), h)
  expect_false(any(h$downloaded))

  # What is on the disk is what counts, also after the folder is moved.
  writeLines("x", file.path(dir, "a", h$file[1]))
  file.rename(file.path(dir, "a"), file.path(dir, "b"))
  again <- read_hits(file.path(dir, "b"))
  expect_equal(which(again$downloaded), 1)
  expect_equal(unique(dirname(again$path)), file.path(dir, "b"))
})

test_that("summary() has one row per report, and says what of it is here", {
  fake_service()
  dir <- withr::local_tempdir()
  h <- suppressMessages(fetch_reports("11111111", 2022:2024, dir, contact = "x@example.com"))
  s <- summary(h)
  expect_equal(s$cvr, c("11111111", "22222222", "22222222"))
  expect_equal(format(s$period_end, "%Y"), c("2024", "2022", "2023"))
  expect_equal(s$xbrl, c("downloaded", NA, "downloaded"))
  expect_equal(s$pdf, rep("available", 3))
  expect_true(all(is.na(s$xhtml)))
  # Filed twice, and the latest is what counts.
  expect_equal(s$filings, c(2, 1, 1))
  expect_equal(s$published[1], as.Date("2025-07-06"))
})

test_that("the printed hits show the reports, who has none, and the next step", {
  fake_service()
  dir <- withr::local_tempdir()
  h <- find(c("11111111", "22222222", "33333333"), 2022:2024, dir)
  out <- shown(h)
  expect_match(out, "3 reports.*2 companies.*2022-2024")
  expect_match(out, "filed 2 times")
  expect_match(out, "No report: 33333333")
  expect_match(out, "Next: fetch_reports(x, type = \"xbrl\")", fixed = TRUE)
  # A company that was filtered out did have a report.
  one <- shown(h[h$cvr == "22222222", ])
  expect_no_match(one, "11111111")
  expect_match(one, "2 reports.*1 company")
  # Without a folder the next call has to name one.
  fake_service()
  h <- find("11111111", 2022:2024)
  expect_match(shown(h), "path = \"folder\"", fixed = TRUE)
})

test_that("many reports are shown by year", {
  many <- lapply(1:20, function(i)
    hit(10000000L + i, sprintf("%d-12-31", 2020 + i %% 2), "2023-05-01T11:00:00.000Z",
        doc(paste0(i, ".pdf"), PDF), if (i > 5) doc(paste0(i, ".xml"), XML)))
  many <- lapply(many, function(h) {
    h$`_source`$dokumenter <- Filter(Negate(is.null), h$`_source`$dokumenter)
    h
  })
  fake_service(many)
  dir <- withr::local_tempdir()
  h <- suppressMessages(fetch_reports("10000001", 2020:2021, dir, contact = "x@example.com"))
  out <- shown(h)
  expect_match(out, "2020 +10 +8 of 8 +10 +0")
  expect_match(out, "type = \"pdf\"", fixed = TRUE)
})

test_that("a selection of columns prints as the table it is", {
  fake_service()
  h <- find("11111111", 2022:2024)
  expect_match(shown(h[c("cvr", "dokumenturl")]), "example.invalid")
})

test_that("a second search in the folder adds to the first", {
  dir <- withr::local_tempdir()
  local({
    fake_service(fr_hits[1])
    find("11111111", 2024, dir)
  })
  fake_service(fr_hits[3:4])
  h <- find("22222222", 2022:2023, dir)
  expect_equal(unique(h$cvr), "22222222")
  all <- read_hits(dir)
  expect_setequal(all$cvr, c("11111111", "22222222"))
  expect_equal(attr(all, "asked")$cvr, c("11111111", "22222222"))
})

test_that("what is wrong with the call is said, and where to go instead", {
  log <- fake_service()
  h <- find("11111111", 2024)
  expect_error(find(h, 2024), "fetch_reports")
  expect_error(find("11111111"), "year")
  expect_error(find("11111111", 2024, c("a", "b")), "one folder")
  expect_length(log$queries, 1)

  dir <- withr::local_tempdir()
  expect_error(read_hits(dir), "No hits are kept")
  expect_error(read_hits(file.path(dir, "nowhere")), "no folder")
  expect_error(read_hits(NULL), "one folder")
  saveRDS(1:3, file.path(dir, "hits.rds"))
  expect_error(read_hits(dir), "not a record")
})

test_that("a record from before the tidy columns is read as the others", {
  dir <- withr::local_tempdir()
  old <- tibble::tibble(cvrnummer = 11111111L, startdato = "2024-01-01", slutdato = "2024-12-31",
                        dokumenturl = "http://example.invalid/a.xml",
                        dokumentmimetype = "application/xml", file = "11111111_2024-12-31.xml",
                        path = "somewhere/else.xml", downloaded = TRUE)
  saveRDS(old, file.path(dir, "hits.rds"))
  h <- read_hits(dir)
  expect_equal(h$cvr, "11111111")
  expect_equal(h$format, "xbrl")
  expect_false(h$downloaded)
  expect_match(shown(h), "1 report")
})
