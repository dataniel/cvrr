# One way in for everything that reads PDFs
#
# A file is read once, by itself, for all that is asked of it, so the files can
# be shared between processes. What belongs together across files is found
# afterwards: a document with no income statement of its own is the notes to
# one that has.

# Read the parts asked for out of every file: "income", "movements", "tables".
.pdf_read <- function(path, parts = character(), cores = 1, call = parent.frame()) {
  force(call)
  cores <- .check_cores(cores, call)
  files <- .pdf_files(path, call)
  got <- .run_portions(rep(1L, length(files)), function(i) files[i], .pdf_read_file,
                       parts = parts, label = "Reading PDFs", cores = cores)
  state <- vapply(got, `[[`, "", "state")
  if (any(state == "bad"))
    cli::cli_warn("{sum(state == 'bad')} file{?s} could not be read as PDF: {.file {basename(files[state == 'bad'])}}.")
  if (any(state == "scan"))
    cli::cli_warn(c(
      "{sum(state == 'scan')} file{?s} {?is/are} scanned and {?has/have} no text to read: {.file {basename(files[state == 'scan'])}}.",
      "i" = "The figures are a picture. They are left out."))
  got <- got[state == "ok"]
  stack <- function(k) do.call(rbind, lapply(got, `[[`, k))
  reports <- stack("reports")
  if (is.null(reports)) reports <- .pdf_no_reports()
  out <- list(reports = .pdf_belongs(reports), income = stack("income"),
              movements = stack("movements"), tables = stack("tables"),
              amounts = stack("amounts"))
  out$reports$holds[is.na(out$reports$holds)] <- "no statement"

  # Accounts in several documents are read again, as one.
  if ("income" %in% parts) {
    more <- unique(out$reports$id[out$reports$holds %in% "notes"])
    if (length(more)) {
      again <- .run_portions(
        rep(1L, length(more)), function(i) out$reports[out$reports$id == more[i], ],
        .pdf_read_bundle, label = "Putting documents together", cores = cores)
      main <- out$reports[out$reports$id %in% more & out$reports$holds %in% "statement", ]
      gone <- paste(out$income$file, out$income$report) %in% paste(main$file, main$report)
      out$income <- rbind(out$income[!gone, ], do.call(rbind, again))
    }
  }
  for (k in c("income", "movements", "tables")) if (!is.null(out[[k]])) {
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
  gone <- path[!file.exists(path)]
  if (length(gone))
    cli::cli_abort("{cli::qty(length(gone))}File{?s} not found: {.file {gone}}.", call = call)
  files <- unlist(lapply(path, function(p) if (dir.exists(p))
    list.files(p, "\\.pdf$", full.names = TRUE, recursive = TRUE, ignore.case = TRUE) else p))
  if (!length(files))
    cli::cli_abort("There are no PDF files in {.file {path}}.", call = call)
  unique(files)
}

# The words of each page with their places.
.pdf_words <- function(f) .pdf_points(lapply(suppressMessages(pdftools::pdf_data(f)), as.data.frame))

# All that is asked of one file. Runs in another process, so it takes only
# what it is handed, and hands back no more than is needed.
.pdf_read_file <- function(f, parts) {
  pages <- tryCatch(.pdf_words(f), error = function(e) NULL)
  if (is.null(pages)) return(list(state = "bad"))
  if (sum(vapply(pages, nrow, 1L)) < 20 * length(pages)) return(list(state = "scan"))
  s <- .pdf_sets(pages, f)
  s$file <- f
  s$many <- nrow(s) > 1
  s$holds <- NA_character_
  s$lines <- 0L
  s$owns <- NA
  says <- NULL
  out <- list(state = "ok")
  for (k in seq_len(nrow(s))) {
    mine <- pages[s$first_page[k]:s$last_page[k]]
    place <- function(r) {
      if (is.null(r)) return(NULL)
      r$page <- r$page + s$first_page[k] - 1L
      cbind(report = rep(s$report[k], nrow(r)), r, file = f, row.names = NULL)
    }
    L <- .pdf_all_rows(mine)
    found <- .pdf_find_statements(L)
    n <- if (length(found)) max(vapply(found, function(x) nrow(x$V), 1L)) else 0L
    s$holds[k] <- if (n > 0) "statement" else NA
    s$lines[k] <- n
    says <- rbind(says, .pdf_says(mine, f))
    if ("income" %in% parts) out$income <- rbind(out$income, place(.pdf_income(mine, L = L, found = found)))
    if ("movements" %in% parts) {
      out$movements <- rbind(out$movements, place(.pdf_notes(mine)))
      s$owns[k] <- .pdf_fixed_assets(mine)
      out$amounts <- rbind(out$amounts, place(.pdf_amounts(mine)))
    }
    if ("tables" %in% parts)
      out$tables <- rbind(out$tables, place(do.call(rbind, lapply(seq_along(mine), function(p) {
        cells <- .pdf_cells(.pdf_lines(mine[[p]]))
        if (is.null(cells)) NULL else cbind(page = p, cells)
      }))))
  }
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
        owns = logical(), id = integer())
}

# Accounts in several documents: the one with the statement, and the pages of
# the others after it.
.pdf_read_bundle <- function(r) {
  r <- r[order(!r$holds %in% "statement"), ]
  each <- lapply(seq_len(nrow(r)), function(k) .pdf_words(r$file[k])[r$first_page[k]:r$last_page[k]])
  doc <- rep(seq_along(each), lengths(each))
  page <- unlist(lapply(seq_along(each), function(k) seq_along(each[[k]]) + r$first_page[k] - 1L))
  x <- .pdf_income(do.call(c, each), doc)
  if (is.null(x)) return(NULL)
  at <- x$page
  x$page <- page[at]
  cbind(report = r$report[doc[at]], x, file = r$file[doc[at]], row.names = NULL)
}
