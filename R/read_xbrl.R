#' Read XBRL filings
#'
#' Reads one filing, a vector of them, or a whole directory, and returns a
#' single tibble with one row per reported fact. The taxonomy is resolved as
#' the filings are read, so labels, the statement hierarchy and the
#' debit/credit marking arrive with the facts rather than in a second step.
#'
#' @section What an instance does and does not contain:
#' An XBRL instance holds facts, contexts and units -- and no human-readable
#' text at all. That is by design: the meaning of every element lives in the
#' *taxonomy* the filing points to with a single `link:schemaRef`. Labels, the
#' statement hierarchy and the debit/credit balance are published there, and
#' [add_taxonomy()] is what joins them on. XBRL also has a place for
#' calculation weights, and the Danish taxonomy leaves it empty for the
#' ordinary statements -- see [find_signs()].
#'
#' Because the taxonomy is keyed by qualified name, the element's namespace is
#' returned alongside its local name. A Danish filing binds six or more
#' namespaces at once (`fsa` for the financial statements, `gsd` for company
#' data, `mrv` for management's review, `arr` for the auditor's report, ...),
#' and `elementid` alone cannot be looked up.
#'
#' @section Many filings, one table:
#' Every row carries the filing it came from: `file`, `cvr` and the four dates
#' of `period_start`, `period_end`, `prev_start` and `prev_end`. That is what
#' makes a directory of filings usable as one table, and it is why nothing
#' downstream takes a `period` argument any more -- the period is a column.
#'
#' Binding filings needs `fill`: each contributes only the dimension columns it
#' actually uses, so a filing tagging classes of equity has a
#' `dim_ClassesOfEquity` column and one that does not, does not.
#' `do.call(rbind, ...)` fails on that, which is reason enough for this
#' function to do the binding itself.
#'
#' A filing that cannot be parsed does not stop the read. Its path is collected
#' and all of them are reported once at the end, in `attr(x, "failed")`: the
#' paths, each named by the reason it could not be read, so
#' `table(names(attr(x, "failed")))` says whether they share one cause.
#'
#' @section Amounts are absolute:
#' A monetary fact is stated in its `unit` -- kroner, not thousands. The
#' `decimals` attribute says how *precise* the figure is, not what scale it is
#' on: `decimals = "-3"` means accurate to the nearest thousand, and the value
#' is still in kroner. The "tkr." at the head of a printed note is a
#' presentation choice for the human-readable text and does not reach the tags.
#'
#' Confirmed against a filing whose note prints its fixed assets as `62.113`
#' with the column headed tkr.: the tagged figure is `62113000`.
#'
#' A filing scaled wrong throughout is harder to catch than that, because it
#' stays internally consistent: its balance sheet still balances and its income
#' statement still reconciles. Registered capital looks like a check -- an A/S
#' must hold 400,000 kr, an ApS 40,000 -- but it only works for the A/S. Danish
#' entrepreneur companies (IVS) could be founded on a single krone until the
#' form was abolished in 2021, and 75 filings in a corpus of 4,304 report
#' capital under 1,000 kr with entirely ordinary assets. They are not scaled;
#' they are IVS, and the filing does not state its own legal form.
#'
#' What does catch it is a ratio between two reported figures that has to fall
#' in a known range. Payroll divided by the employee count is the readiest one:
#' a year of work costs somewhere between 100,000 and 1,500,000 kr, and a
#' filing claiming 194 kr has scaled one of the two.
#'
#' @section Dimensions:
#' A context may carry several `explicitMember` elements, and in Danish
#' filings roughly a fifth of them do. One of the common pairs is
#' `ConsolidatedSoloDimension`, which says whether a figure is the group's or
#' the parent's alone -- so keeping only the first member would silently mix
#' consolidated and solo amounts. All members are returned in
#' `explicit_member`, semicolon-separated, with the dimension each belongs to
#' in `dimensions` in the same order.
#'
#' A `typedMember` is in there with them: a dimension whose members the filer
#' makes up, most often a number. That is how a filing tells its auditors, its
#' board and its subsidiaries apart, so without it the equity of a subsidiary
#' is the company's own, stated a second time. In 4,304 filings 26 state the
#' equity and the result of related companies that way, and 73 name cash flow
#' lines of their own.
#'
#' @param path A directory, a path to a single filing, or a vector of either.
#'   Directories contribute every `.xml` file they hold.
#' @param taxonomy Resolve the taxonomy while reading. `TRUE`, the default,
#'   uses the tables packaged with cvrr -- see [cvrr_taxonomy_tables]. Pass a
#'   `cvrr_taxonomy` from [read_taxonomy()] for a version those do not cover,
#'   or `FALSE` for the facts alone; [add_taxonomy()] does the same job
#'   afterwards.
#' @param recurse Descend into subdirectories. Default `TRUE`, because filings
#'   are usually filed by year.
#' @param encoding Character encoding of the files. Defaults to `"UTF-8"`.
#' @param cores How many processes to read with. `1`, the default, reads in
#'   this session, 1,500 filings in six seconds. More needs the package
#'   \pkg{mirai}, and is for folders larger than that. See [read_reports()].
#'
#' @return A [`tibble`][tibble::tibble] with one row per fact: `file`, `cvr`,
#'   `period_start`, `period_end`, `prev_start`, `prev_end`, `elementid` (local
#'   name), `prefix` and `namespace`, `contextid`, `fact` (the text as tagged)
#'   and `value` (the same figure as a number, `NA` where the fact is text),
#'   `unitid`, `unit`, `decimals`, `schemaref`, `startdate`, `enddate`,
#'   `instant`, `dimensions` and `explicit_member`. With `taxonomy`, the
#'   columns [add_taxonomy()] adds. Dates are `Date`.
#'
#' @examples
#' \dontrun{
#' # a whole directory, taxonomy and all
#' x <- read_xbrl("materiale/xbrl")
#'
#' # one filing, facts only
#' read_xbrl("13645183_2024-12-31.xml", taxonomy = FALSE)
#' }
#'
#' @seealso [xbrl_accounts()] for the tables this feeds, [add_taxonomy()] to
#'   resolve the taxonomy separately, [cvr_download()] for fetching the
#'   filings.
#'
#' @importFrom xml2 read_xml xml_find_all xml_name xml_attr xml_text xml_ns
#' @importFrom xml2 xml_find_first
#' @importFrom cli cli_abort cli_warn cli_alert_success cli_progress_bar
#' @importFrom cli cli_progress_update cli_progress_done
#' @importFrom data.table data.table rbindlist
#' @importFrom tibble as_tibble
#' @export
read_xbrl <- function(path, taxonomy = TRUE, recurse = TRUE,
                      encoding = "UTF-8", cores = 1) {
  cores <- .check_cores(cores)
  files <- .xbrl_files(path, recurse)
  many  <- length(files) > 1L
  t0    <- Sys.time()

  # Biggest files spread out: a listed group's filing holds as much as two
  # hundred small ones, so portions are cut by bytes as well as by number.
  size <- file.size(files)
  size[is.na(size)] <- 0
  load <- cumsum(size / max(mean(size), 1) + 1)
  part <- ceiling(load / 50)
  part <- split(seq_along(files), match(part, unique(part)))
  got <- .run_portions(lengths(part), function(i) files[part[[i]]], .read_files,
                       encoding = encoding, label = "Reading reports",
                       cores = cores)
  why <- unlist(lapply(got, `[[`, "why"), use.names = FALSE)

  # The path and the reason together: a list of paths says which files to look
  # at and nothing about whether they share one cause.
  bad <- !is.na(why)
  failed <- stats::setNames(files[bad], why[bad])
  n_read <- sum(!bad)
  if (n_read == 0) {
    reason <- unique(names(failed))[1]
    cli::cli_abort(c("No filing in {.arg path} could be read.",
                     "x" = "{reason}"))
  }

  # The progress bar covers the parsing and stops there, but two of the slowest
  # steps come after it: binding a directory's worth of tables, and resolving
  # the taxonomy. Left silent they read as a hang -- the bar has finished, so
  # the work looks finished.
  if (many) cli::cli_progress_message("Putting {n_read} reports together")
  x <- tibble::as_tibble(data.table::rbindlist(lapply(got, `[[`, "facts")))
  got <- NULL
  if (many) cli::cli_progress_done()

  .warn_unparsed(x)
  if (!isFALSE(taxonomy))
    x <- add_taxonomy(x, if (isTRUE(taxonomy)) NULL else taxonomy)

  if (length(failed)) {
    first <- sprintf("%s: %s", basename(failed), names(failed))
    first <- .cli_literal(utils::head(first, 3))
    cli::cli_warn(c(
      "{length(failed)} filing{?s} could not be read.",
      stats::setNames(first, rep("x", length(first))),
      "i" = "Their paths are in {.code attr(x, \"failed\")}, each named by the reason."))
  }
  attr(x, "failed") <- failed

  if (many) {
    elapsed <- .format_elapsed(Sys.time() - t0)
    cli::cli_alert_success(
      "{n_read} filing{?s}, {nrow(x)} fact{?s}, {elapsed}.")
  }
  x
}

# A fact carrying a unit or a `decimals` attribute is one the filer declares to
# be a number. If it will not parse as one, that is worth saying out loud.
#
# The reason to check rather than assume: XBRL requires canonical `xs:decimal`,
# so a Danish thousands separator cannot occur -- and across 4,304 filings none
# does. The one that would be dangerous is `1.234` for 1234, because it parses
# silently as 1.234, off by a thousand. All 895 occurrences of that shape in the
# corpus are ratios (`ReturnOnEquity`, `OperatingMargin`) where the decimal is
# real, and the ten commas are house numbers ("7,1" is a first floor). The
# figures are written by filing software, not typed. This guard is what would
# catch a tool that stops doing so.
.warn_unparsed <- function(x) {
  declared <- !is.na(x$unitid) | !is.na(x$decimals)
  bad <- which(declared & is.na(x$value) & nzchar(x$fact))
  bad <- bad[grepl("[0-9]", x$fact[bad])]
  if (!length(bad)) return(invisible(NULL))

  ex <- unique(paste0(x$elementid[bad], " = ", x$fact[bad]))
  cli::cli_warn(c(
    "{length(bad)} numeric fact{?s} did not parse as {?a number/numbers}.",
    "i" = "{.val {utils::head(ex, 3)}}",
    "i" = "They are {.field NA} in {.field value}; {.field fact} keeps the text."))
  invisible(NULL)
}

# A directory contributes its files; a file contributes itself. Mixing the two
# in one call is what makes "everything I downloaded, plus this one" easy.
.xbrl_files <- function(path, recurse) {
  if (!is.character(path) || length(path) == 0)
    cli::cli_abort("{.arg path} must be a character vector of files or directories.")

  missing <- path[!file.exists(path)]
  if (length(missing))
    cli::cli_abort(c("{length(missing)} path{?s} do{?es/} not exist.",
                     "x" = "{.path {missing[1]}}"))

  dirs  <- path[dir.exists(path)]
  files <- path[!dir.exists(path)]
  from_dirs <- unlist(lapply(dirs, list.files, pattern = "[.]xml$",
                             recursive = recurse, full.names = TRUE))
  files <- unique(c(files, from_dirs))
  if (length(files) == 0)
    cli::cli_abort(c("No {.field .xml} file in {.arg path}.",
                     "i" = if (!recurse) "Try {.code recurse = TRUE}."))
  files
}

# One instance document as it stands: its facts, and what its contexts and
# units say, as text. Nothing is worked out here. That is done in
# .assemble_facts() for many documents at once, because a filing is a few
# hundred facts, and most of the time went to setting up a table for each and
# joining it: 21.5 milliseconds a filing that way, and 3.8 this way.
.parse_instance <- function(path, encoding = "UTF-8") {
  # As bytes: from a path, xml2 is slower to the same document.
  doc <- xml2::read_xml(.file_bytes(path), encoding = encoding)
  ns  <- xml2::xml_ns(doc)

  facts <- xml2::xml_find_all(doc, "//*[@contextRef]")
  if (length(facts) == 0)
    cli::cli_warn(c(
      "No XBRL facts in {.path {basename(path)}}.",
      "i" = "A fact is an element carrying a {.field contextRef} attribute; this file has none."
    ))
  # The rest is contexts, units and what they hold. They come in the order of
  # the document, so what belongs to a context is what follows it. Taken all
  # together and picked by name here: naming them in the search took three
  # times as long.
  rest <- xml2::xml_find_all(doc, "/*//*[not(@contextRef)]")
  part <- xml2::xml_name(rest)
  schema <- which(part == "schemaRef")
  keep <- part %in% .PARTS
  rest <- rest[keep]
  list(
    # The taxonomy the filing declares. Carried on every row rather than as an
    # attribute because a panel binds many filings together and each names its
    # own: the version follows when the filing was prepared, not its year.
    schemaref = if (length(schema)) .xattr(rest[match(schema[1], which(keep))], "href") else
      NA_character_,
    prefix = names(ns), uri = as.character(ns),
    name = xml2::xml_name(facts, ns = ns), fact = xml2::xml_text(facts),
    contextref = xml2::xml_attr(facts, "contextRef"),
    unitref = xml2::xml_attr(facts, "unitRef"),
    decimals = xml2::xml_attr(facts, "decimals"),
    part = part[keep], id = xml2::xml_attr(rest, "id"),
    dimension = xml2::xml_attr(rest, "dimension"), text = xml2::xml_text(rest))
}

.PARTS <- c("schemaRef", "context", "startDate", "endDate", "instant",
            "explicitMember", "typedMember", "unit", "measure")

# The bytes of a file, unpacked where it is packed: a server may send a file
# gzipped, and a tool that saves it as it comes leaves an .xml that is not one
# yet.
.file_bytes <- function(path) {
  b <- readBin(path, "raw", file.size(path))
  if (!length(b)) stop("The file is empty", call. = FALSE)
  if (length(b) > 2 && b[1] == 0x1f && b[2] == 0x8b) memDecompress(b, "gzip") else b
}

# The facts of many documents as one table, one row per fact.
.assemble_facts <- function(docs, files) {
  of <- function(what) unlist(lapply(docs, `[[`, what), use.names = FALSE)
  count <- function(what) lengths(lapply(docs, `[[`, what), use.names = FALSE)
  doc <- rep(seq_along(docs), count("name"))

  # Prefixes are the document's own, so each is looked up where it was bound.
  bound <- paste(rep(seq_along(docs), count("prefix")), of("prefix"))
  uris <- of("uri")
  uri_of <- function(doc, prefix) uris[match(paste(doc, prefix), bound)]

  # -- what each context and unit says
  part <- of("part")
  text <- of("text")
  part_doc <- rep(seq_along(docs), count("part"))
  is_owner <- part %in% c("context", "unit")
  owner <- cumsum(is_owner)
  owner_doc <- part_doc[is_owner]
  # Ids are stripped on both sides of the join, so an id that does contain a
  # colon cannot break it. In valid XBRL neither side ever does.
  id <- .strip_prefix(of("id")[is_owner])
  kind <- part[is_owner]
  held <- which(!is_owner & owner > 0)
  held <- held[owner_doc[owner[held]] == part_doc[held]]
  first_text <- function(what) {
    i <- held[part[held] == what]
    .trim(text[i[match(seq_along(id), owner[i])]])
  }

  # The members of a context, joined in document order, so nothing is
  # discarded: a context with two dimensions gets both.
  dims <- members <- rep(NA_character_, length(id))
  i <- held[part[held] %in% c("explicitMember", "typedMember")]
  if (length(i)) {
    canonical <- function(qnames) .canonical_qname(qnames, function(prefix) uri_of(part_doc[i], prefix))
    dim <- canonical(of("dimension")[i])
    # A typed member is a value of the filer's own, most often a number. It is
    # given as it stands, but for the sign that parts one member from the next.
    said <- .trim(text[i])
    typed <- gsub(";", ",", said, fixed = TRUE)
    member <- ifelse(part[i] == "typedMember", ifelse(nzchar(typed), typed, "?"),
                     canonical(said))
    at <- owner[i]
    nth <- sequence(rle(at)$lengths)
    for (k in seq_len(max(nth))) {
      j <- which(nth == k)
      dims[at[j]] <- if (k == 1) dim[j] else paste(dims[at[j]], dim[j], sep = ";")
      members[at[j]] <- if (k == 1) member[j] else paste(members[at[j]], member[j], sep = ";")
    }
  }
  refer <- function(ref, what) {
    j <- which(kind == what)
    j[match(paste(doc, ref), paste(owner_doc[j], id[j]))]
  }
  contextid <- .strip_prefix(of("contextref"))
  unitid <- .strip_prefix(of("unitref"))
  context <- refer(contextid, "context")

  name <- of("name")
  each <- unique(name)
  prefix <- sub(":.*$", "", each)[match(name, each)]
  elementid <- sub("^[^:]*:", "", each)[match(name, each)]
  fact <- .trim(of("fact"))

  # -- the filing's own identity, so that a bound table can be split again
  cvr <- which(elementid == "IdentificationNumberCvrOfReportingEntity" & nzchar(fact))
  cvr <- fact[cvr[match(seq_along(docs), doc[cvr])]]
  dates <- .declared_dates(elementid, fact, doc, length(docs))

  data.table::data.table(
    file = files[doc], cvr = cvr[doc],
    period_start = dates$start[doc], period_end = dates$end[doc],
    prev_start = dates$prev_start[doc], prev_end = dates$prev_end[doc],
    elementid = elementid, prefix = prefix, namespace = uri_of(doc, prefix),
    schemaref = vapply(docs, `[[`, "", "schemaref")[doc],
    contextid = contextid, fact = fact,
    # The figure as a number, once, here. Every caller used to write this line
    # itself, and the ones that forgot compared amounts as text.
    value = suppressWarnings(as.numeric(fact)),
    unitid = unitid, unit = first_text("measure")[refer(unitid, "unit")],
    decimals = of("decimals"),
    startdate = .as_date(first_text("startDate"))[context],
    enddate = .as_date(first_text("endDate"))[context],
    instant = .as_date(first_text("instant"))[context],
    dimensions = dims[context], explicit_member = members[context])
}

# White space at either end. The text of a note can be long, and a pattern that
# only looks at the ends is ten times quicker than the one xml2 trims with.
.trim <- function(x) gsub("^[\\h\\v]+|[\\h\\v]+$", "", x, perl = TRUE)

# Dates are Date. A filing occasionally writes a datetime or a malformed date;
# that becomes NA rather than stopping the read of 4,000 other filings.
# Each different date once. A corpus has a million of them and a few hundred
# that differ, and reading text as a date is slow: 1.5 million took 14.8
# seconds one by one and 0.03 this way.
.as_date <- function(x) {
  u <- unique(x)
  as.Date(suppressWarnings(substr(u, 1, 10)), format = "%Y-%m-%d")[match(x, u)]
}

# The other way, for the same reason.
.date_text <- function(x) {
  u <- unique(x)
  as.character(u)[match(x, u)]
}

# The columns of `d` as one key per row.
.row_key <- function(d, sep = "\r") {
  cols <- lapply(as.list(d), function(v) if (inherits(v, "Date")) .date_text(v) else v)
  do.call(paste, c(unname(cols), sep = sep))
}

# Rewrite a QName's prefix to the last segment of the namespace it resolves to,
# so the same dimension reads the same way in every filing. Prefixes are
# document-local and filers pick them freely: the member written
# `fsa:LandAndBuildingsMember` in one filing is `g:LandAndBuildingsMember` in
# the next, and `e:` means two different namespaces in two different filings.
# `uri_of` says which namespace a prefix is, name by name.
.canonical_qname <- function(qnames, uri_of) {
  has_prefix <- grepl(":", qnames, fixed = TRUE)
  uri <- uri_of(sub(":.*$", "", qnames))
  loc <- sub("^[^:]*:", "", qnames)
  ifelse(has_prefix & !is.na(uri), paste0(sub(".*/", "", uri), ":", loc), qnames)
}

.strip_prefix <- function(x) sub("^[^:]+:", "", x)

# A portion of the files: the facts of those that could be read, and for each
# file the reason it could not be, or NA.
.read_files <- function(files, encoding) {
  why <- rep(NA_character_, length(files))
  docs <- lapply(seq_along(files), function(i)
    tryCatch(.parse_instance(files[i], encoding),
             error = function(e) {
               why[i] <<- conditionMessage(e)
               NULL
             }))
  read <- is.na(why)
  list(facts = if (any(read)) .assemble_facts(docs[read], files[read]), why = why)
}
