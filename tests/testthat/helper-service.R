# Erhvervsstyrelsen's distribution service, faked. Strictly offline:
# cvr_search() is replaced by a canned response and the transfer by one that
# writes a file. Neither may reach the live service.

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
  # The one who runs the tests may have an address of their own.
  withr::local_envvar(CVR_CONTACT = NA, .local_envir = env)
  withr::local_options(cvrr.contact = NULL, .local_envir = env)
  log <- new.env()
  log$queries <- list(); log$urls <- character(); log$contact <- NULL
  testthat::local_mocked_bindings(
    cvr_search = function(query, contact, scroll = FALSE, ...) {
      stopifnot(isTRUE(scroll), is.character(contact))
      log$queries <- c(log$queries, list(query))
      log$contact <- contact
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
