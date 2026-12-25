# One way in for everything that reads PDFs
#
# A file is read once, by itself, for all that is asked of it, so the files can
# be shared between processes. What belongs together across files is found
# afterwards: a document with no income statement of its own is the notes to
# one that has.

# Read the parts asked for out of every file: "income", "statements" (all of
# them, the income statement among them), "movements", "tables".
#
# With `all = FALSE`, or where only the income statement is asked for, a
# scanned report is recognised for the income statement and its notes only.
.pdf_read <- function(path, parts = character(), cores = 1, ocr = TRUE, all = TRUE,
                      call = parent.frame(), text = NULL) {
  force(call)
  ocr <- .pdf_ocr_engine(ocr, call)
  # The text of pdf_text() is all there is to read: recognised already, all of it.
  if (!is.null(text)) all <- TRUE
  focus <- !isFALSE(ocr) && (!all || identical(.pdf_kinds(parts), "income"))
  # The processes have folders of their own; the cache is this session's.
  cache <- if (!isFALSE(ocr)) .pdf_ocr_cache()
  if (is.null(cache)) cache <- FALSE
  cores <- .check_cores(cores, call)
  files <- if (is.null(text)) .pdf_files(path, call) else names(text$pages)
  # One file alone: its pages are shared between the processes instead.
  if (!isFALSE(ocr) && cores > 1L && length(files) == 1L) {
    old <- options(cvrr.ocr_cores = cores)
    on.exit({ options(old); .pdf_ocr_close() }, add = TRUE)
  }
  got <- .run_portions(rep(1L, length(files)),
                       function(i) if (is.null(text)) files[i] else list(file = files[i], pages = text$pages[[i]]),
                       .pdf_read_file_or_error,
                       parts = parts, ocr = ocr, focus = focus, cache = cache,
                       label = "Reading PDFs", cores = cores, name = function(i) basename(files[i]))
  state <- vapply(got, `[[`, "", "state")
  if (any(state == "error")) {
    why <- vapply(got[state == "error"], `[[`, "", "why")
    cli::cli_warn(c(
      "{sum(state == 'error')} file{?s} could not be read for an error in cvrr, and {?is/are} left out: {.file {basename(files[state == 'error'])}}.",
      "x" = .cli_literal(why[1]),
      "i" = "The rest is read. Send the error to the maintainer; the file need not go with it."))
  }
  if (any(state == "bad"))
    cli::cli_warn("{sum(state == 'bad')} file{?s} could not be read as PDF: {.file {basename(files[state == 'bad'])}}.")
  if (any(state == "scan"))
    cli::cli_warn(c(
      "{sum(state == 'scan')} file{?s} {?is/are} scanned and {?has/have} no text to read: {.file {basename(files[state == 'scan'])}}.",
      "i" = if (!isFALSE(ocr) && !.pdf_can_ocr(ocr))
        .pdf_ocr_install(ocr)
      else "The figures are a picture that could not be read. They are left out."))
  got <- got[state == "ok"]
  stack <- function(k) do.call(rbind, lapply(got, `[[`, k))
  reports <- stack("reports")
  if (is.null(reports)) reports <- .pdf_no_reports()
  out <- list(reports = .pdf_belongs(reports), income = stack("income"),
              movements = stack("movements"), tables = stack("tables"),
              amounts = stack("amounts"), tax = stack("tax"), key = stack("key"))
  out$reports$holds[is.na(out$reports$holds)] <- "no statement"

  # Accounts in several documents are read again, as one.
  if (length(.pdf_kinds(parts))) {
    more <- unique(out$reports$id[out$reports$holds %in% "notes"])
    if (length(more)) {
      again <- .run_portions(
        rep(1L, length(more)), function(i) {
          b <- out$reports[out$reports$id == more[i], ]
          if (!is.null(text)) attr(b, "pages") <- text$pages[unique(b$file)]
          b
        },
        .pdf_read_bundle_or_error, kinds = .pdf_kinds(parts), ocr = ocr, focus = focus, cache = cache,
        label = "Putting documents together", cores = cores,
        name = function(i) basename(out$reports$file[out$reports$id == more[i]][1]))
      # Accounts that could not be put together keep what each document gave.
      fine <- !vapply(again, inherits, NA, "cvrr_pdf_failed")
      if (any(!fine)) cli::cli_warn(c(
        "{sum(!fine)} set{?s} of accounts in several documents could not be put together, for an error in cvrr.",
        "x" = .cli_literal(attr(again[!fine][[1]], "why"))))
      more <- more[fine]
      again <- again[fine]
      main <- out$reports[out$reports$id %in% more & out$reports$holds %in% "statement", ]
      gone <- paste(out$income$file, out$income$report) %in% paste(main$file, main$report)
      out$income <- rbind(out$income[!gone, ], do.call(rbind, again))
    }
  }
  for (k in c("income", "movements", "tables", "tax", "key")) if (!is.null(out[[k]])) {
    r <- match(paste(out[[k]]$file, out[[k]]$report), paste(out$reports$file, out$reports$report))
    # The company and the period are the accounts', also for a page of notes
    # that does not say.
    main <- out$reports[out$reports$holds != "notes", ]
    who <- main[match(out$reports$id[r], main$id),
                c("id", "cvr", "name", "period_start", "period_end")]
    out[[k]] <- cbind(who, out[[k]], row.names = NULL)
    out[[k]] <- out[[k]][order(out[[k]]$id), , drop = FALSE]
  }
  out
}

.pdf_files <- function(path, call) {
  if (!requireNamespace("pdftools", quietly = TRUE))
    cli::cli_abort(c("Reading a PDF needs the package {.pkg pdftools}.",
                     "i" = "Install it with {.code install.packages(\"pdftools\")}."),
                   call = call)
  if (!is.character(path) || !length(path) || anyNA(path))
    cli::cli_abort("{.arg path} must be PDF files, or a folder of them.", call = call)
  copy <- "Copy them to names R can read with {.fn pdf_copy_ascii}, and read the copies."
  there <- tryCatch(file.exists(path), error = function(e) NULL)
  if (is.null(there))
    cli::cli_abort(c("R cannot read the names of some of the files in {.arg path}.", "i" = copy), call = call)
  gone <- path[!there]
  if (length(gone))
    cli::cli_abort("{cli::qty(length(gone))}File{?s} not found: {.file {gone}}.", call = call)
  files <- unlist(lapply(path, function(p) if (dir.exists(p))
    list.files(p, "\\.pdf$", full.names = TRUE, recursive = TRUE, ignore.case = TRUE) else p))
  # Names R cannot read are not listed as PDF, and would be left out unsaid:
  # 739 of 1,322 in one folder of internal reports (2026).
  bad <- .pdf_unreadable_names(path)
  if (bad)
    cli::cli_warn(c("{bad} file{?s} in {.file {path[dir.exists(path)]}} {?has a name/have names} R cannot read, and {?is/are} left out.",
                    "i" = copy), call = call)
  if (!length(files))
    cli::cli_abort("There are no PDF files in {.file {path}}.", call = call)
  unique(files)
}

# The words of each page with their places.
# NULL where the file is no PDF that can be read. Only that: a mistake further
# on is to be seen, and not taken for a damaged file.
#
# A page with next to no words is a picture of one. So is a page whose words
# are only a stamp or a heading over a table pasted in as a picture: internal
# accounts are often put together of both. With `ocr`, the engine it names
# (tesseract unless it says RapidOCR) recognises such pages, and what is
# printed as text on them is kept as it is. Attribute "ocr" says which pages were; attribute "focus"
# that only the income statement was read well, in a report that is mostly
# pictures.
.pdf_words <- function(f, ocr = FALSE, focus = FALSE) {
  ocr <- .pdf_ocr_engine(ocr)
  raw <- tryCatch(suppressMessages(pdftools::pdf_data(f)), error = function(e) NULL)
  if (is.null(raw)) return(NULL)
  raw <- lapply(raw, as.data.frame)
  n <- vapply(raw, nrow, 1L)
  # Where most pages have next to no words, they are all pictures, some with a
  # stamp or a number added. Elsewhere a page of few words is a front page, and
  # only one of none may be a page scanned in.
  scanned <- sum(n < 20) > length(n) / 2
  pic <- if (scanned) which(n < 20) else which(n == 0)
  can <- .pdf_can_ocr(ocr)
  # Text that is no text: a font without its letters. Read as a picture.
  bad <- if (can) which(vapply(raw, .pdf_garbled, NA)) else integer()
  if (can) {
    .progress_say(sprintf("looking for pictures on %d page%s", length(raw), if (length(raw) == 1) "" else "s"))
    pic <- sort(unique(c(pic, bad, .pdf_pictured(f, raw, c(pic, bad)))))
  }
  # Only in a report that is mostly pictures is the rest left out.
  focus <- focus && scanned
  if (can && length(pic)) {
    # The engine, for all that recognises pages of this file.
    old <- options(cvrr.ocr_engine = ocr)
    on.exit(options(old), add = TRUE)
    text <- raw
    text[bad] <- lapply(text[bad], function(w) w[0, , drop = FALSE])
    raw[pic] <- if (focus) .pdf_ocr_focus(f, raw, pic) else .pdf_ocr_pages(f, pic)
    raw[pic] <- Map(.pdf_ocr_merge, text[pic], raw[pic])
    raw <- .pdf_ocr_again(f, raw, pic, if (focus) "income" else .PDF_ALL_KINDS, text)
  } else {
    pic <- integer()
    focus <- FALSE
  }
  out <- .pdf_points(raw)
  for (k in pic) attr(out[[k]], "ocr") <- TRUE
  attr(out, "ocr") <- pic
  attr(out, "focus") <- focus
  out
}

# All that is asked of one file. Runs in another process, so it takes only
# what it is handed, and hands back no more than is needed.
# The same, but an error in reading one file leaves that file out and not the
# run: in a run of 1,322 internal reports (2026) one file stopped it all.
.pdf_read_file_or_error <- function(f, ...) {
  tryCatch(.pdf_read_file(f, ...), error = function(e) list(state = "error", why = conditionMessage(e)))
}
.pdf_read_bundle_or_error <- function(r, ...) {
  tryCatch(.pdf_read_bundle(r, ...), error = function(e)
    structure(list(), why = conditionMessage(e), class = "cvrr_pdf_failed"))
}

.pdf_read_file <- function(f, parts, ocr = FALSE, focus = FALSE, cache = NULL) {
  if (!is.null(cache)) {
    old <- options(cvrr.ocr_cache = cache)
    on.exit(options(old), add = TRUE)
  }
  # The text may have been made already, by pdf_text().
  pages <- NULL
  if (is.list(f)) {
    pages <- f$pages
    f <- f$file
  }
  if (is.null(pages)) pages <- .pdf_words(f, ocr, focus)
  pic <- attr(pages, "ocr")
  if (is.null(pages)) return(list(state = "bad"))
  if (sum(vapply(pages, nrow, 1L)) < 20 * length(pages)) return(list(state = "scan"))
  pages <- .pdf_prepare(pages)
  .progress_say(if (length(pic)) sprintf("finding the statements (%d page%s recognised)", length(pic),
                                         if (length(pic) == 1) "" else "s") else "finding the statements")
  s <- .pdf_sets(pages, f)
  s$file <- f
  s$many <- nrow(s) > 1
  s$holds <- NA_character_
  s$lines <- 0L
  s$owns <- NA
  says <- NULL
  out <- list(state = "ok")
  kinds <- .pdf_kinds(parts)
  # Of a scanned report only the income statement and its notes were read well.
  focus <- isTRUE(attr(pages, "focus"))
  if (focus) kinds <- intersect(kinds, "income")
  read <- length(kinds) > 0
  for (k in seq_len(nrow(s))) {
    says <- rbind(says, .pdf_says(pages[s$first_page[k]:s$last_page[k]], f))
    mine <- .pdf_sheets(pages[s$first_page[k]:s$last_page[k]])
    place <- function(r) {
      if (is.null(r)) return(NULL)
      of <- attr(mine, "of")
      r <- .pdf_apart(r, of)
      r$page <- of[r$page] + s$first_page[k] - 1L
      # A figure read off a picture says so.
      r$ocr <- r$page %in% pic
      cbind(report = rep(s$report[k], nrow(r)), r, file = f, row.names = NULL)
    }
    L <- .pdf_all_rows(mine)
    # Which document is the accounts is told by its statements, also where
    # they are not asked for.
    found <- .pdf_find_statements(L, if (read) kinds else "income")
    # The income statement says best how full the accounts are.
    inc <- found[vapply(found, function(x) x$kind == "income", NA)]
    n <- if (length(inc)) max(vapply(inc, function(x) nrow(x$V), 1L)) else if (length(found)) 1L else 0L
    s$holds[k] <- if (n > 0) "statement" else NA
    s$lines[k] <- n
    big <- if (read || "movements" %in% parts) .pdf_in_thousands(mine)
    if (read) {
      out$income <- rbind(out$income, place(.pdf_income(mine, L = L, kinds = kinds, found = found, big = big)))
      out$tax <- rbind(out$tax, place(.pdf_tax(L, big)))
    }
    if ("statements" %in% parts)
      out$key <- rbind(out$key, place(.pdf_key_figures(L, big, unique(unlist(lapply(found, `[[`, "page"))))))
    if ("movements" %in% parts) {
      out$movements <- rbind(out$movements, place(.pdf_notes(mine, big)))
      s$owns[k] <- .pdf_fixed_assets(mine)
      out$amounts <- rbind(out$amounts, place(.pdf_amounts(mine)))
    }
    if ("tables" %in% parts)
      out$tables <- rbind(out$tables, place(do.call(rbind, lapply(seq_along(mine), function(p) {
        cells <- .pdf_cells(.pdf_lines(mine[[p]]))
        if (is.null(cells)) NULL else cbind(page = p, cells)
      }))))
  }
  s$ocr <- vapply(seq_len(nrow(s)), function(k) sum(pic >= s$first_page[k] & pic <= s$last_page[k]), 1L)
  s$focus <- focus & s$ocr > 0
  out$reports <- cbind(s, says)
  out
}

# What to call the reports in a warning.
.pdf_called <- function(r) {
  paste0(basename(r$file), ifelse(r$many, paste0(" (report ", r$report, ")"), ""),
         recycle0 = TRUE)
}

.pdf_no_rows <- function(...) {
  data.frame(id = integer(), cvr = character(), name = character(),
             period_start = as.Date(character()), period_end = as.Date(character()),
             report = integer(), ..., file = character())
}

.pdf_amounts <- function(pages) {
  do.call(rbind, lapply(seq_along(pages), function(p) {
    v <- abs(.pdf_number(pages[[p]]$text[grepl(.PDF_FIGURE, pages[[p]]$text)]))
    v <- unique(v[!is.na(v)])
    if (length(v)) data.frame(page = p, value = v)
  }))
}

# What a document says of whose it is and for when, where it can be relied on:
# in its name, on a front page, and over or under every page. The notes
# themselves speak of parents, banks and leases that run for years.
.pdf_says <- function(pages, f) {
  text <- lapply(pages, .pdf_text)
  edge <- lapply(text, function(t) unique(c(utils::head(t, 5), utils::tail(t, 2))))
  first <- text[[1]]
  front <- sum(lengths(strsplit(first, " +"))) < 130
  who <- .pdf_company(list(if (front) first else edge[[1]]))
  if (!front) who$name <- NA_character_
  # A company named at the edge of most pages.
  named <- vapply(edge, function(t) .pdf_company(list(t))$name, "")
  often <- sort(table(.pdf_plain(named[!is.na(named)])), decreasing = TRUE)
  over <- if (length(often) && often[1] >= 2 && often[1] >= length(pages) / 2) names(often)[1] else NA
  key <- .pdf_key(f)
  year <- regmatches(basename(f), gregexpr("(?<![0-9])20[0-9]{2}(?![0-9])", basename(f), perl = TRUE))[[1]]
  words <- unlist(lapply(utils::head(pages, 3), function(p) p$text))
  data.frame(
    say_cvr = if (is.na(key$cvr)) who$cvr else key$cvr,
    say_name = if (is.na(over)) .pdf_plain(who$name) else over,
    edges = paste(vapply(edge, function(t) .pdf_plain(paste(t, collapse = "")), ""), collapse = "|"),
    file_year = if (length(year)) as.integer(utils::tail(year, 1)) else NA_integer_,
    years = paste(sort(unique(words[grepl("^20[0-9]{2}$", words)])), collapse = " "))
}

# A name without spaces, signs and the number of the page beside it.
.pdf_plain <- function(x) {
  ifelse(is.na(x), NA_character_, gsub("[^[:alpha:]]", "", tolower(x)))
}

# Which accounts each document belongs to. One with a statement is accounts of
# its own. One without is the notes to those of the same company and period.
.pdf_belongs <- function(r) {
  n <- nrow(r)
  if (!n) return(r)
  id <- seq_len(n)
  has <- which(r$holds %in% "statement")
  name <- .pdf_plain(r$name)
  # "ApS" alone is what is left of a name set in two lines.
  name[nchar(sub("(as|aps|ks|is|ps|ivs|amba|fonden)$", "", name)) < 3] <- NA
  who <- ifelse(is.na(r$cvr), name, r$cvr)
  for (i in setdiff(seq_len(n), has)) {
    near <- has[dirname(r$file[has]) == dirname(r$file[i])]
    edge <- strsplit(r$edges[i], "|", fixed = TRUE)[[1]]
    on <- vapply(name[has], function(x) if (is.na(x)) 0 else
      mean(grepl(x, edge, fixed = TRUE)), 1)
    if (r$say_cvr[i] %in% r$cvr[has] && !is.na(r$say_cvr[i])) k <- has[r$cvr[has] %in% r$say_cvr[i]]
    else if (any(on >= .5)) k <- has[on >= .5 & nchar(name[has]) == max(nchar(name[has][on >= .5]))]
    # It says it is somebody else's, or in a folder with one company nothing.
    else if ((!is.na(r$say_cvr[i]) || !is.na(r$say_name[i])) && !anyNA(name[near])) next
    else if (length(near) && !anyNA(who[near]) && length(unique(who[near])) == 1) k <- near
    else next

    end <- as.integer(format(r$period_end[k], "%Y"))
    seen <- as.integer(strsplit(r$years[i], " ")[[1]])
    if (!is.na(r$file_year[i])) k <- k[end %in% r$file_year[i]]
    else if (!is.na(r$period_start[i]) && any(r$period_end[k] %in% r$period_end[i]))
      k <- k[r$period_end[k] %in% r$period_end[i]]
    else if (length(seen) && any(end %in% max(seen))) k <- k[end %in% max(seen)]
    # A year after the accounts' is a lease or a loan; one before it, with the
    # accounts' own not mentioned, is another year's notes.
    else if (length(seen)) k <- if (length(unique(end)) == 1) k[end %in% seen]
    else if (length(unique(r$period_end[k])) > 1) next
    if (!length(k) || length(unique(r$period_end[k])) > 1) next
    # Filed and internal accounts for the same year: the internal ones have
    # more lines, and the specifications are to them.
    id[i] <- k[order(-(dirname(r$file[k]) == dirname(r$file[i])), -r$lines[k])][1]
  }
  own <- id == seq_len(n)
  r$holds[!own] <- "notes"
  r$id <- match(id, unique(id))
  r
}

.pdf_no_reports <- function() {
  r <- .pdf_sets(list(), "x")[0, ]
  cbind(r, file = character(), many = logical(), holds = character(), lines = integer(),
        owns = logical(), ocr = integer(), focus = logical(), id = integer())
}

# Accounts in several documents: the one with the statement, and the pages of
# the others after it.
.pdf_read_bundle <- function(r, kinds = "income", ocr = FALSE, focus = FALSE, cache = NULL) {
  if (!is.null(cache)) {
    old <- options(cvrr.ocr_cache = cache)
    on.exit(options(old), add = TRUE)
  }
  given <- attr(r, "pages")
  focus <- focus && any(r$ocr > 0)
  if (focus) kinds <- intersect(kinds, "income")
  r <- r[order(!r$holds %in% "statement"), ]
  # Only a document that had pictures in it is recognised again.
  words <- lapply(seq_len(nrow(r)), function(k) if (!is.null(given[[r$file[k]]])) given[[r$file[k]]] else
    .pdf_words(r$file[k], if (isTRUE(r$ocr[k] > 0)) ocr else FALSE, focus))
  pic <- lapply(words, attr, "ocr")
  each <- lapply(seq_len(nrow(r)), function(k)
    .pdf_sheets(.pdf_prepare(words[[k]])[r$first_page[k]:r$last_page[k]]))
  doc <- rep(seq_along(each), lengths(each))
  page <- unlist(lapply(seq_along(each), function(k) attr(each[[k]], "of") + r$first_page[k] - 1L))
  x <- .pdf_income(do.call(c, each), doc, kinds = kinds)
  if (is.null(x)) return(NULL)
  at <- x$page
  x$page <- page[at]
  x$ocr <- vapply(seq_along(at), function(i) x$page[i] %in% pic[[doc[at[i]]]], NA)
  cbind(report = r$report[doc[at]], x, file = r$file[doc[at]], row.names = NULL)
}

# The statements a call asks for.
.pdf_kinds <- function(parts) {
  if ("statements" %in% parts) .PDF_ALL_KINDS else if ("income" %in% parts) "income" else character()
}
