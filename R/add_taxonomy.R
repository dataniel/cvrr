#' Give a filing's facts their names, place and sign convention
#'
#' Joins facts from [read_xbrl()] to the taxonomy they declare, so every
#' reported figure arrives with the statement it belongs to, a stable
#' accounting code, its Danish label, whether it is debit or credit, and
#' whether it is the group's figure or the parent company's.
#'
#' [read_xbrl()] calls this itself unless told not to. Reach for it directly
#' when the filings need a taxonomy package the cvrr tables do not hold, or
#' when the facts were read once and are to be joined more than one way.
#'
#' @section The join key is the namespace, not the prefix:
#' Filers bind namespace prefixes freely -- `d`, `e`, `f`, `g`,
#' `EOGS_202040000` all appear -- and the same letter means different
#' namespaces in different filings. Joining on the prefix looks equivalent and
#' silently attaches the wrong element definition, so the join runs on the
#' namespace URI.
#'
#' @section Parent company versus group:
#' Consolidated figures are tagged with a member of
#' `ConsolidatedSoloDimension`. Parent-company figures are **not tagged at
#' all**, and reading their absence as "parent" is only legitimate because the
#' taxonomy declares a default member for that dimension. This function reads
#' the declared default rather than assuming one, and records in
#' `basis_source` whether the filing said so (`"tagged"`) or the default
#' decided it (`"default"`) -- a figure that is the parent's only by default is
#' worth being able to find again.
#'
#' @section Codes:
#' The code comes from the taxonomy's own numbering: the role URI gives the
#' statement (`.../role/400.00/BalanceSheetAccountForm`) and the presentation
#' arcs' `order` values give the levels, so `400.00.020.010.020` is
#' "Assets, non-current, property plant and equipment" and sorts into statement
#' order on its own.
#'
#' @section Nothing is dropped:
#' A fact keeps its row whether or not the taxonomy has anything to say about
#' it. Two kinds do not:
#'
#' * **Facts in no statement** -- company data, the management's review, the
#'   auditor's report. They are the whole of what [xbrl_company()] reads, so
#'   dropping them would mean reading every filing twice. They come back with
#'   `statement` `NA`.
#' * **Facts whose taxonomy is unknown**, because the filing declares an entry
#'   point no version has. Every taxonomy column is `NA` and one warning names
#'   it, so the filing degrades to its raw facts instead of disappearing.
#'
#' A filing that is merely newer than the packaged tables is placed by the
#' newest version they hold, and a message says so -- see
#' [cvrr_taxonomy_tables] for how close that comes.
#'
#' @section One row per statement:
#' An element belongs to every statement that presents it, and many do:
#' `ProfitLoss` is the income statement's bottom line, the figure the proposed
#' distribution starts from, and a key figure. A fact therefore comes back once
#' per statement it appears in. Filter on `statement` before working with a
#' statement, and never sum across them.
#'
#' @param x A tibble from [read_xbrl()].
#' @param taxonomy A `cvrr_taxonomy` from [read_taxonomy()], or a list of them,
#'   for taxonomies newer than those packaged with cvrr. They are used for the
#'   filings that declare them, and the packaged ones for the rest. `NULL`, the
#'   default, uses the packaged ones alone -- see [cvrr_taxonomy_tables] --
#'   which cover 20121001 to 20251001 and need nothing on disk.
#' @param dimensions If `TRUE` (default), each dimension present in the data
#'   gets its own column holding the member that applies, named `dim_` plus
#'   the dimension's local name -- `dim_ClassesOfPropertyPlantAndEquipment`,
#'   `dim_ConsolidatedSolo`. The prefix is how [check_breakdown()] finds them
#'   again without having to guess.
#'
#' @return `x` with `statement`, `code`, `depth`, `label`, `is_total`,
#'   `is_leaf`, `balance`, `periodtype`, `basis`, `basis_source`, `is_line`
#'   (whether the fact is the statement line itself rather than a breakdown of
#'   it) and `period` added.
#'
#' @examples
#' \dontrun{
#' # normally not needed -- read_xbrl() does it
#' x <- read_xbrl("materiale/xbrl", taxonomy = FALSE)
#' x <- add_taxonomy(x)
#'
#' # a taxonomy version the packaged tables do not cover
#' add_taxonomy(x, read_taxonomy("XBRL20251001.zip"))
#' }
#'
#' @seealso [read_xbrl()], which calls this by default, [xbrl_accounts()] for
#'   the tables built on top of it, [read_taxonomy()].
#' @family taxonomy
#'
#' @importFrom cli cli_abort cli_warn cli_alert_success cli_progress_bar
#' @importFrom cli cli_progress_done cli_progress_message
#' @importFrom data.table rbindlist
#' @importFrom tibble as_tibble
#' @export
add_taxonomy <- function(x, taxonomy = NULL, dimensions = TRUE) {
  if (inherits(taxonomy, "cvrr_taxonomy")) taxonomy <- list(taxonomy)
  if (!is.null(taxonomy) &&
      !all(vapply(taxonomy, inherits, logical(1), "cvrr_taxonomy")))
    cli::cli_abort("{.arg taxonomy} must be a {.cls cvrr_taxonomy} or a list of them.")
  if (!"schemaref" %in% names(x))
    cli::cli_abort(c(
      "{.arg x} has no {.field schemaref} column.",
      "i" = "Read the filings with {.fn read_xbrl}; it records the taxonomy each declares."
    ))
  # Twice would give every fact one row for each pair of statements.
  if ("statement" %in% names(x))
    cli::cli_abort(c(
      "{.arg x} has its taxonomy already.",
      "i" = "{.fn read_xbrl} joins it on. Read with {.code taxonomy = FALSE} to join another."))

  refs <- unique(x$schemaref)
  refs <- refs[!is.na(refs)]
  # A filing that names no taxonomy is not an error: it is a filing nothing can
  # be said about beyond its own facts, and that is what comes back.
  if (length(refs) == 0)
    cli::cli_warn(c(
      "No filing in {.arg x} declares a taxonomy.",
      "i" = "A filing names one in {.field link:schemaRef}; these do not.",
      "i" = "The facts come back with every taxonomy column {.field NA}."))

  # Said out loud: on a corpus this comes after read_xbrl()'s progress bar has
  # finished, and silence there reads as a hang.
  many <- length(refs) > 1L
  if (many) cli::cli_progress_message("Placing the facts in the statements")

  tables <- lapply(refs, .structure_for, taxonomy = taxonomy)
  own <- vapply(refs, function(r) !is.null(.taxonomy_for(r, taxonomy)), NA)
  .say_standins(refs[!own])
  unknown <- unique(basename(refs[vapply(tables, is.null, NA)]))
  if (length(unknown))
    cli::cli_warn(c(
      "No packaged taxonomy holds {.val {unknown}}.",
      "i" = "Those facts keep their values; every taxonomy column is {.field NA}.",
      "i" = "Read the published package with {.fn read_taxonomy} and pass it in."))

  at <- .place_facts(x, refs, tables)
  by <- c("namespace", "elementid")
  period <- x$instant
  period[is.na(period)] <- x$enddate[is.na(period)]
  said <- append(.read_dimensions(x, refs, taxonomy, dimensions),
                 list(period = period), after = 3)
  out <- tibble::as_tibble(c(
    lapply(as.list(x)[c(by, setdiff(names(x), by))], `[`, at$row),
    lapply(at$lines, `[`, at$line),
    lapply(said, `[`, at$row)))
  out <- .own_lines(out)
  attr(out, "failed") <- attr(x, "failed")

  if (many) {
    cli::cli_progress_done()
    placed <- sum(!is.na(out$statement))
    cli::cli_alert_success(
      "{length(refs)} taxonom{?y/ies}, {nrow(out)} rows, {placed} placed in a statement.")
  }
  out
}

# The versions the packaged tables do not hold, and the one read in their
# place. Not a warning: nothing is missing, and there is nothing that must be
# done about it.
.say_standins <- function(refs) {
  use <- vapply(refs, .standin_ref, "", USE.NAMES = FALSE)
  if (all(use == refs)) return(invisible(NULL))
  was <- .taxonomy_version(refs[use != refs])
  now <- .taxonomy_version(use[use != refs])
  said <- unique(sprintf("Taxonomy %s is not packaged with cvrr; read with %s.", was, now))
  cli::cli_inform(c(
    stats::setNames(said, rep("i", length(said))),
    " " = "{.fn read_taxonomy} on the published package gives the filings their own."))
}

# What the taxonomy says of a fact. The columns are there for every filing,
# empty where no taxonomy explains it: code downstream asks whether a fact is a
# statement line, not whether the column exists, and a corpus that spans a
# taxonomy release must not change shape halfway through.
.STRUCTURE_COLS <- c("statement", "code", "depth", "label", "balance",
                     "periodtype", "is_total", "is_leaf", "abstract")

# Each fact on the lines that present its element: `row` of `x` and `line` of
# `lines`, once for every statement it is in. A fact in no statement keeps one
# row, without a line -- they are what xbrl_company() reads -- and so does one
# whose filing names no taxonomy, or one that is not held.
#
# The facts stay in the order of the filing. Where a filing states one line
# with two amounts the checks take the first, and which one that is must not
# depend on which other filings were read with it.
.place_facts <- function(x, refs, tables) {
  key <- paste(x$namespace, x$elementid)
  rows <- split(seq_len(nrow(x)), factor(match(x$schemaref, refs), seq_along(refs)))
  times <- rep(1L, nrow(x))
  first <- rep(NA_integer_, nrow(x))
  above <- 0L
  for (k in seq_along(refs)) {
    st <- tables[[k]]
    if (is.null(st)) next
    # The lines of an element together, so that its first one and their number
    # say where they all are.
    of <- paste(st$namespace, st$elementid)
    o <- order(of, st$statement, st$code, method = "radix")
    of <- of[o]
    tables[[k]] <- st[o, .STRUCTURE_COLS]
    i <- rows[[k]]
    j <- match(key[i], of)
    hit <- !is.na(j)
    first[i[hit]] <- above + j[hit]
    times[i[hit]] <- tabulate(match(of, of), length(of))[j[hit]]
    above <- above + length(of)
  }
  lines <- as.list(data.table::rbindlist(tables))
  if (!length(lines))
    lines <- list(statement = NA_character_, code = NA_character_, depth = NA_integer_,
                  label = NA_character_, balance = NA_character_,
                  periodtype = NA_character_, is_total = NA, is_leaf = NA, abstract = NA)
  row <- rep(seq_len(nrow(x)), times)
  list(row = row, line = first[row] + sequence(times) - 1L, lines = lines)
}

# Which of the supplied packages can resolve this schemaRef, by catalog rule.
.taxonomy_for <- function(ref, taxonomy) {
  for (tax in taxonomy) {
    hit <- tax$rewrites$from[startsWith(ref, tax$rewrites$from)]
    if (length(hit) && basename(ref) %in% names(tax$entry_paths)) return(tax)
  }
  NULL
}

# The statements an entry point carries, read from its own linkbaseRefs rather
# than from a list of file names: which linkbases apply is the entry point's
# statement, and it differs between account form and current/long-term form,
# by-nature and by-function, and the "Excluding..." point that has none.
.entry_structure <- function(tax, ref) {
  key <- basename(ref)
  if (!is.null(tax$cache[[key]])) return(tax$cache[[key]])

  entry <- tax$entry_paths[[key]]
  doc   <- xml2::read_xml(entry)
  hrefs <- .xattr(xml2::xml_find_all(doc, ".//*[local-name()='linkbaseRef']"), "href")
  pre   <- hrefs[grepl("_pre[.]xml$", hrefs)]
  if (length(pre) == 0)
    cli::cli_abort("Entry point {.val {key}} declares no presentation linkbase.")

  base <- dirname(entry)
  tbl <- data.table::rbindlist(lapply(pre, function(h) {
    f <- file.path(base, h)
    if (!file.exists(f)) return(NULL)
    .presentation_table(f, base)
  }), fill = TRUE)
  tbl <- as.data.frame(tbl)

  codes <- tbl$code
  n_below <- vapply(codes, function(cd) sum(startsWith(codes, paste0(cd, "."))),
                    integer(1))
  tbl$is_leaf <- n_below == 0L

  # An element belongs to every statement that presents it, and many do:
  # ProfitLoss is the income statement's bottom line, the figure the proposed
  # distribution starts from, and a key figure. Forcing one home means choosing
  # arbitrarily -- first wins hands the balance sheet's own headline to a note,
  # most-descendants hands ProfitLoss to the distribution schedule -- so a fact
  # is returned once per statement it appears in. Filter on `statement`, and
  # never sum across them.
  tbl <- tbl[order(tbl$statement, tbl$code), ]
  tbl <- tbl[!duplicated(tbl[c("statement", "namespace", "elementid")]), ]

  tax$cache[[key]] <- tbl
  tbl
}

# One presentation linkbase -> one row per statement line, with the label,
# balance and hierarchical code attached.
.presentation_table <- function(path, base) {
  doc   <- xml2::read_xml(path)
  links <- xml2::xml_find_all(doc, ".//*[local-name()='presentationLink']")

  arcs <- do.call(rbind, lapply(links, function(lk) {
    role <- .xattr(lk, "role")
    locs <- xml2::xml_find_all(lk, ".//*[local-name()='loc']")
    map  <- stats::setNames(sub(".*#", "", .xattr(locs, "href")), .xattr(locs, "label"))
    a    <- xml2::xml_find_all(lk, ".//*[local-name()='presentationArc']")
    if (length(a) == 0) return(NULL)
    data.frame(
      statement = sub(".*/", "", role),
      prefix_code = sub(".*/role/([^/]+)/.*", "\\1", role),
      parent_id = unname(map[.xattr(a, "from")]),
      child_id  = unname(map[.xattr(a, "to")]),
      order     = as.numeric(xml2::xml_attr(a, "order")),
      stringsAsFactors = FALSE
    )
  }))
  if (is.null(arcs)) return(NULL)

  tree <- do.call(rbind, lapply(split(arcs, arcs$statement), .flatten_tree))
  ns   <- unique(sub("_.*$", "", tree$id))

  labels   <- do.call(rbind, lapply(ns, function(p) .labels_for(base, p)))
  balances <- do.call(rbind, lapply(ns, function(p) .balances_for(base, p)))

  out <- merge(tree, labels,   by = "id", all.x = TRUE, sort = FALSE)
  out <- merge(out,  balances, by = "id", all.x = TRUE, sort = FALSE)
  out$is_total[is.na(out$is_total)] <- FALSE
  out$elementid <- sub("^[^_]+_", "", out$id)
  # Abstract nodes are kept. They are never reported, so they cannot join to a
  # fact, but the statement's roots are abstract and the closing identity --
  # assets against liabilities and equity -- hangs below one of them.
  out[c("statement", "code", "depth", "namespace", "elementid", "label",
        "is_total", "balance", "periodtype", "abstract")]
}

# Walk parent/child arcs into one row per line, with a code built from the
# statement's own number and the arc orders.
.flatten_tree <- function(pre) {
  roots <- setdiff(pre$parent_id, pre$child_id)
  out <- list()
  walk <- function(node, depth, code) {
    out[[length(out) + 1L]] <<- data.frame(
      id = node, depth = depth, code = code,
      statement = pre$statement[1], stringsAsFactors = FALSE)
    kids <- pre[pre$parent_id == node, ]
    kids <- kids[order(kids$order), ]
    for (i in seq_len(nrow(kids)))
      walk(kids$child_id[i], depth + 1L,
           paste0(code, ".", formatC(kids$order[i], width = 3, flag = "0",
                                     format = "d")))
  }
  for (r in roots) walk(r, 0L, pre$prefix_code[1])
  do.call(rbind, out)
}

.labels_for <- function(base, prefix, lang = "da") {
  f <- list.files(file.path(base, prefix),
                  pattern = sprintf("^%s[-_]lab[-_]%s[.]xml$", prefix, lang),
                  full.names = TRUE)
  if (length(f) == 0) return(NULL)
  doc  <- xml2::read_xml(f[1])
  locs <- xml2::xml_find_all(doc, ".//*[local-name()='loc']")
  map  <- stats::setNames(sub(".*#", "", .xattr(locs, "href")), .xattr(locs, "label"))
  labs <- xml2::xml_find_all(doc, ".//*[local-name()='label']")
  lab  <- data.frame(id = .xattr(labs, "label"), role = .xattr(labs, "role"),
                     lang = xml2::xml_attr(labs, "lang"),
                     text = xml2::xml_text(labs, trim = TRUE),
                     stringsAsFactors = FALSE)
  arcs <- xml2::xml_find_all(doc, ".//*[local-name()='labelArc']")
  arc  <- data.frame(from = .xattr(arcs, "from"), to = .xattr(arcs, "to"),
                     stringsAsFactors = FALSE)
  arc$elementid <- unname(map[arc$from])

  m <- merge(arc, lab, by.x = "to", by.y = "id")
  m <- m[m$lang %in% lang & !is.na(m$elementid), ]
  std <- m[m$role == "http://www.xbrl.org/2003/role/label", ]
  std <- std[!duplicated(std$elementid), ]
  # An element given a totalLabel is used somewhere as a total of its siblings.
  tot <- unique(m$elementid[m$role == "http://www.xbrl.org/2003/role/totalLabel"])
  data.frame(id = std$elementid, label = std$text,
             is_total = std$elementid %in% tot, stringsAsFactors = FALSE)
}

.balances_for <- function(base, prefix) {
  f <- file.path(base, prefix, paste0(prefix, ".xsd"))
  if (!file.exists(f)) return(NULL)
  doc <- xml2::read_xml(f)
  els <- xml2::xml_find_all(doc, ".//*[local-name()='element']")
  data.frame(
    id         = xml2::xml_attr(els, "id"),
    namespace  = xml2::xml_attr(doc, "targetNamespace"),
    balance    = xml2::xml_attr(els, "balance"),
    periodtype = xml2::xml_attr(els, "periodType"),
    abstract   = !is.na(xml2::xml_attr(els, "abstract")) &
                   xml2::xml_attr(els, "abstract") == "true",
    stringsAsFactors = FALSE
  )
}

# -- the lines a filer has named itself ----------------------------------------

# A cash flow that fits no element of the taxonomy is tagged as a component of
# its activity. All of them have the same element, and are told apart by a
# number of the filer's own, with the name in a fact beside it. Each is a line
# of the statement, so it gets the name it has in print and a code of its own
# below the element's.
.COMPONENTS <- paste0("AmountOfComponentOfCashFlowsFromUsedIn",
                      c("Operating", "Investing", "Financing"), "Activities")

.own_lines <- function(x) {
  i <- which(x$elementid %in% .COMPONENTS)
  if (!length(i)) return(x)
  own <- "IdentificationOfComponentOfCashFlows"
  number <- function(k) .dimension_member(x$dimensions[k], x$explicit_member[k], own)
  id <- number(i)
  i <- i[!is.na(id)]
  id <- id[!is.na(id)]
  rest <- gsub("^;|;$", "", gsub(paste0("(^|;)[^;]*", own, "[^;]*"), "", x$dimensions[i]))
  x$is_line[i] <- .is_statement_line(ifelse(nzchar(rest), rest, NA_character_))

  j <- which(x$elementid %in% sub("^Amount", "Name", .COMPONENTS) & nzchar(x$fact))
  key <- function(k, id) paste(x$file[k], sub("^(Amount|Name)", "", x$elementid[k]), id, sep = "\r")
  name <- x$fact[j][match(key(i, id), key(j, number(j)))]
  x$label[i] <- ifelse(is.na(name), x$label[i], name)
  # The filer's number, or for one that is not a number its place among them.
  n <- suppressWarnings(as.integer(id))
  n[is.na(n)] <- 900L + match(id[is.na(n)], unique(id[is.na(n)]))
  x$code[i] <- ifelse(is.na(x$code[i]), NA_character_, sprintf("%s.%03d", x$code[i], n))
  x$depth[i] <- x$depth[i] + 1L
  x
}

# What tells one line of a statement from another: its element, and for one the
# filer has named itself the code too, because those share theirs.
.line_id <- function(elementid, code)
  ifelse(elementid %in% .COMPONENTS, paste(elementid, code), elementid)

# What the dimensions of each fact say: consolidated or parent, whether it is
# the statement line itself, and with `spread` a column for every dimension.
#
# Worked out once for every combination there is. A corpus has a few thousand
# of them in more than a million facts.
.read_dimensions <- function(x, refs, taxonomy, spread) {
  code <- function(v) match(v, unique(v))
  d <- code(x$dimensions)
  m <- code(x$explicit_member)
  r <- match(x$schemaref, refs, nomatch = 0L)
  key <- d + max(d, 0) * (m + max(m, 0) * r)
  one <- which(!duplicated(key))
  back <- match(key, key[one])
  dims <- x$dimensions[one]
  members <- x$explicit_member[one]

  # From the tag if there is one, and from the default the filing's own
  # taxonomy declares if there is not. Its own: with the default taken from the
  # first filing for all of them, one with an unknown taxonomy at the head of a
  # folder left every figure in it neither the parent's nor the group's.
  dflt <- vapply(refs, function(ref) {
    of <- .defaults_for(ref, taxonomy)
    of$default_member[grepl("ConsolidatedSolo", of$dimension)][1] %||% NA_character_
  }, "")
  tagged <- .dimension_member(dims, members, "ConsolidatedSolo")
  member <- ifelse(is.na(tagged), c(NA, dflt)[r[one] + 1L], tagged)
  out <- list(
    basis = ifelse(is.na(member), NA_character_,
                   ifelse(grepl("ConsolidatedMember$", member), "consolidated", "parent")),
    basis_source = ifelse(is.na(tagged), "default", "tagged"),
    is_line = .is_statement_line(dims))
  if (spread) out <- c(out, .spread_dimensions(dims, members))
  lapply(out, `[`, back)
}

# A figure carrying no dimension beyond consolidated/solo is the statement line
# itself; anything else is a breakdown of it and must not be added alongside.
.is_statement_line <- function(dimensions) {
  is.na(dimensions) | !grepl(";", dimensions) &
    grepl("ConsolidatedSolo", dimensions)
}

# One column per dimension actually present, named after the dimension and
# prefixed `dim_`. The prefix is what makes them findable again: identifying
# them by excluding the known column names instead means any character column
# a caller adds -- a taxonomy version, a source file -- is mistaken for a
# dimension and silently checked as one.
.spread_dimensions <- function(dims, members) {
  long <- .dimension_pairs(dims, members)
  each <- unique(long$dimension)
  if (!length(each)) return(list())
  names(each) <- paste0("dim_", sub("Dimension$", "", sub("^[^:]+:", "", each)))
  lapply(each[!duplicated(names(each))], function(d)
    sub("Member$", "", sub("^[^:]+:", "", .member_of(long, length(dims), d))))
}

# Every (fact, dimension, member) triple, split once. The dimensions and their
# members are stored as parallel `;`-joined strings, and the member of a
# dimension is the one in the same position. Splitting them again for every
# fact and every dimension was 84% of add_taxonomy() and two minutes of a
# corpus read.
.dimension_pairs <- function(dims, members) {
  has <- which(!is.na(dims))
  if (length(has) == 0)
    return(list(row = integer(), dimension = character(), member = character()))
  d <- strsplit(dims[has], ";", fixed = TRUE)
  m <- strsplit(members[has], ";", fixed = TRUE)
  n_d <- lengths(d)
  n_m <- lengths(m)
  pos <- sequence(n_d)
  owner <- rep(seq_along(has), n_d)
  # The member at the same position, NA where a context lists fewer members
  # than dimensions.
  start <- c(0L, cumsum(n_m))[owner]
  member <- unlist(m, use.names = FALSE)[start + pos]
  member[pos > n_m[owner]] <- NA_character_
  list(row = has[owner], dimension = unlist(d, use.names = FALSE),
       member = member)
}

# The member of one named dimension for every fact, NA where the fact does not
# carry it. A dimension is found by substring, and the first match in the
# context's own order wins.
.dimension_member <- function(dims, members, want)
  .member_of(.dimension_pairs(dims, members), length(dims), want)

# The same, from pairs already split: what .spread_dimensions() uses, so that
# every dimension column is read from one split.
.member_of <- function(long, n, want) {
  out <- rep(NA_character_, n)
  hit <- which(grepl(want, long$dimension, fixed = TRUE))
  hit <- hit[!duplicated(long$row[hit])]
  out[long$row[hit]] <- long$member[hit]
  out
}
